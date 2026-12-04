/* This file is part of RTags (https://github.com/Andersbakken/rtags).

   RTags is free software: you can redistribute it and/or modify
   it under the terms of the GNU General Public License as published by
   the Free Software Foundation, either version 3 of the License, or
   (at your option) any later version.

   RTags is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with RTags.  If not, see <https://www.gnu.org/licenses/>. */

#include "CompilerManager.h"

#include <assert.h>
#include <ctype.h>
#include <mutex>
#include <stdlib.h>
#include <string.h>

#include "Source.h"
#include "rct/Hash.h"
#include "rct/Log.h"
#include "rct/Path.h"
#include "rct/Process.h"
#include "rct/Set.h"
#include "rct/String.h"

#define TO_STR1(x) #x
#define TO_STR(x) TO_STR1(x)

static std::mutex sMutex;

struct Compiler
{
    bool inited { false };
    bool isEmscripten { false };
    bool isClang { false };
    int clangMajorVersion { 0 };

    // There are three include-path-limiting options:
    //   1. -nostdinc      -- disables all default system include paths
    //                        Example: <string.h> (stuff under /usr/include, etc.)
    //   2. -nostdinc++    -- disables C++ standard include path
    //                        Example: <vector> (stuff under /usr/lib/c++/v1)
    //   3. -nobuiltininc  -- (clang only?) disables compiler-provided includes
    //                        Example: limits.h, float.h

    Set<Source::Define> defines;
    List<Source::Include> includePaths;
    List<Source::Include> stdincxxPaths;
    List<Source::Include> builtinPaths;
};

static Hash<Path, Compiler> sCompilers;

namespace CompilerManager {

List<Path> compilers()
{
    std::lock_guard<std::mutex> lock(sMutex);
    return sCompilers.keys();
}

void applyToSource(Source &source, Flags<CompilerManager::Flag> flags)
{
    std::lock_guard<std::mutex> lock(sMutex);
    Path cpath         = source.compiler();
    Compiler &compiler = sCompilers[cpath];
    if (!compiler.inited) {
        compiler.inited = true;

        List<String> overrides;
        List<String> out, err;
        List<String> args;
        List<String> environ({ "RTAGS_DISABLED=1" });
        args << "-x" << "c++" << "-v" << "-E" << "-dM" << "-";

        for (size_t i = 0; i < 4; /* see below */) {
            Process proc;
            proc.exec(cpath, args, environ);
            assert(proc.isFinished());
            if (!proc.returnCode()) {
                out << proc.readAllStdOut().split('\n');
                err << proc.readAllStdErr().split('\n');

                // proc success. What's next?
                switch (i) {
                    case 0:
                        // C++ ok .. see which path is controlled by -nostdinc++
                        args.prepend("-nostdinc++");
                        err << "@@@@\n"; // magic separator
                        i = 2;
                        break;

                    case 1:
                        // "-x c++" not ok. Goto -nobuiltininc.
                        err << "@@@@\n"; // magic separator
                        args.prepend("-nobuiltininc");
                        i = 3;
                        break;

                    case 2:
                        args.removeFirst(); // clear -nostdinc++
                        err << "@@@@\n";    // magic separator
                        args.prepend("-nobuiltininc");
                        i = 3;
                        break;

                    default:
                        err << "@@@@\n"; // magic separator
                        i = 4;
                        break;
                }
            } else if (i == 0) {
                // Strip -x c++ and try again
                args.removeFirst();
                args.removeFirst();
                i = 1;
            } else if (i == 3) {
                // GCC does not support -nobuiltininc flag.
                // Remove and retry
                args.removeFirst();
            } else {
                error() << "CompilerManager: Cannot extract standard include paths.\n";
                return;
            }
        }
        for (size_t i = 0; i < out.size(); ++i) {
            const String &line = out.at(i);
            if (line.startsWith("#define ")) {
                Source::Define def;
                const size_t space = line.indexOf(' ', 8);
                if (space == std::numeric_limits<size_t>::max()) {
                    def.define = line.mid(8);
                } else {
                    def.define = line.mid(8, space - 8);
                    def.value  = line.mid(space + 1);
                }
                compiler.defines.insert(def);
                if (def.define == "EMSCRIPTEN" || def.define == "__EMSCRIPTEN__") {
                    compiler.isEmscripten = true;
                    debug() << "[CompilerManager] Detected Emscripten compiler:" << cpath;
                } else if (def.define == "__clang__") {
                    compiler.isClang = true;
                    debug() << "[CompilerManager] Detected Clang compiler:" << cpath;
                } else if (def.define == "__clang_major__") {
                    compiler.clangMajorVersion = atoi(def.value.constData());
                }
            }
        }

        enum
        {
            eNormal,
            eNoStdInc,
            eNoBuiltin
        } mode = eNormal;

        List<Source::Include> copy;
        for (size_t i = 0; i < err.size(); ++i) {
            const String &line = err.at(i);
            if (line.startsWith("@@@@")) { // magic separator
                if (mode == eNoStdInc) {
                    // What's left in copy are the std c++ paths
                    compiler.stdincxxPaths = copy;
                    mode                   = eNoBuiltin;
                } else if (mode == eNoBuiltin) {
                    // What's left in copy are the builtin paths
                    compiler.builtinPaths = copy;
                    // Set the includePaths exclusive of stdinc/builtin
                    for (auto &inc : compiler.stdincxxPaths)
                        compiler.includePaths.remove(inc);
                    for (auto &inc : compiler.builtinPaths)
                        compiler.includePaths.remove(inc);
                    break; // we're done
                } else {
                    mode = eNoStdInc;
                }
                copy = compiler.includePaths;
            }
            size_t j = 0;
            while (j < line.size() && isspace(line.at(j)))
                ++j;
            size_t end                 = line.lastIndexOf(" (framework directory)");
            Source::Include::Type type = Source::Include::Type::Type_System;
            if (end != std::numeric_limits<size_t>::max()) {
                end  = end - j;
                type = Source::Include::Type_SystemFramework;
            }
            Path path = line.mid(j, end);
            // error() << "looking at" << line << path << path.isDir();
            if (path.isDir()) {
                path.resolve();
                if (mode == eNormal) {
                    compiler.includePaths.push_back(Source::Include(type, path));
                } else {
                    copy.remove(Source::Include(type, path));
                }
            }
        }
        debug() << "[CompilerManager]" << cpath << "got includepaths\n"
                << compiler.includePaths;
        debug() << "StdInc++: " << compiler.stdincxxPaths << "\nBuiltin: " << compiler.builtinPaths;
        debug() << "[CompilerManager] returning.\n";
    }
    if (flags & IncludeDefines)
        source.defines << compiler.defines;
    if (flags & IncludeIncludePaths) {
        // If the source sets a sysroot, the real compiler resolves its
        // default /usr, /System and /Library paths inside that sysroot. We
        // probed the compiler without it, so it reported the host's versions
        // instead. Those can shadow the sysroot ones, e.g. on newer macOS
        // the host's /System/Library/Frameworks/CoreFoundation.framework has
        // no Headers, and clang stops at the first matching framework dir.
        Path sysroot;
        for (const auto &inc : source.includePaths) {
            if (inc.type == Source::Include::Type_Sysroot)
                sysroot = inc.path;
        }
        for (size_t i = 0; i < source.arguments.size(); ++i) {
            const String &arg = source.arguments.at(i);
            if (arg.startsWith("--sysroot=")) {
                sysroot = arg.mid(10);
            } else if (arg == "--sysroot" && i + 1 < source.arguments.size()) {
                sysroot = source.arguments.at(++i);
            }
        }
        auto addPaths = [&source, &sysroot](const List<Source::Include> &paths)
        {
            size_t added = 0;
            for (const auto &inc : paths) {
                if (!sysroot.empty() && !inc.path.startsWith(sysroot) && (inc.path.startsWith("/usr/") || inc.path.startsWith("/System/") || inc.path.startsWith("/Library/"))) {
                    debug() << "[CompilerManager] Skipping host include path" << inc.path << "for sysroot" << sysroot;
                    continue;
                }
                source.includePaths.push_back(inc);
                ++added;
            }
            return added;
        };

        if (!source.arguments.contains("-nostdinc")) {
            if (!source.arguments.contains("-nostdinc++")) {
                addPaths(compiler.stdincxxPaths);
                // When the project's compiler provides its own C++ stdlib
                // paths that differ from the system's (e.g. a cross-compiler
                // or custom GCC), add -nostdinc++ to prevent libclang's
                // driver from also discovering the system GCC's C++ stdlib
                // paths. Without this, both sets of headers get included,
                // causing redefinition errors (e.g. chrono.h).
                // Only do this when the stdlib paths are non-standard
                // (outside /usr/) to avoid affecting system compiler projects.
                for (const auto &inc : compiler.stdincxxPaths) {
                    if (!inc.path.startsWith("/usr/")) {
                        source.arguments.push_back("-nostdinc++");
                        break;
                    }
                }
            }
            // These are the compiler's own builtin headers, so libclang must
            // not add its resource dir on top of them.
            if (!source.arguments.contains("-nobuiltininc") && addPaths(compiler.builtinPaths))
                source.flags |= Source::HasBuiltinIncludes;
            addPaths(compiler.includePaths);
        } else if (!strncmp("clang", cpath.fileName(), 5)) {
            // Module.map causes errors when -nostdinc is used, as it
            // can't find some mappings to compiler provided headers
            source.arguments.push_back("-fno-modules");
        }
    }
    source.flags |= (compiler.isClang ? Source::Clang : Source::NoFlag);
    if (compiler.isEmscripten && !source.arguments.contains("--target=wasm32-unknown-emscripten")) {
        source.arguments.push_back("--target=wasm32-unknown-emscripten");
        debug() << "[CompilerManager] Added --target=wasm32-unknown-emscripten for Emscripten source";
    }

#ifdef CLANG_VERSION
    {
        // When the libclang used for indexing is newer than the project's
        // compiler, it may produce diagnostics (including fixits) for
        // warnings that the compiler wouldn't emit — e.g. an expanded
        // -Wunsafe-buffer-usage in clang 22 vs 18. Suppress these so the
        // user only sees warnings their compiler would actually produce.
        // -Wno-unknown-warning-option (added by default) makes it safe to
        // pass these even if the libclang doesn't recognize them yet.
        static const int libclangMajor = atoi(TO_STR(CLANG_VERSION));
        if (libclangMajor > compiler.clangMajorVersion) {
            static const char *const warnings[] = {
                "-Wno-unsafe-buffer-usage",
            };
            for (const char *w : warnings) {
                const String positive = String("-W") + (w + 5); // "-Wno-X" -> "-WX"
                if (!source.arguments.contains(positive))
                    source.arguments.push_back(w);
            }
            debug() << "[CompilerManager] Suppressed newer-clang warnings"
                    << "(libclang" << libclangMajor
                    << "vs compiler" << compiler.clangMajorVersion << ")";
        }
    }
#endif
}

} // namespace CompilerManager

# FindLibClang
#
# This module searches libclang and llvm-config, the llvm-config tool is used to
# get information about the installed llvm/clang package to compile LLVM based
# programs.
#
# It defines the following variables
#
# ``LIBCLANG_LLVM_CONFIG_EXECUTABLE``
#   the llvm-config tool to get various information.
# ``LIBCLANG_LIBRARIES``
#   the clang libraries to link against to use Clang/LLVM.
# ``LIBCLANG_LIBDIR``
#   the directory where the clang libraries are located.
# ``LIBCLANG_FOUND``
#   true if libclang was found
# ``LIBCLANG_VERSION_STRING``
#   version number as a string
# ``LIBCLANG_CXXFLAGS``
#   the compiler flags for files that include LLVM headers
#
#=============================================================================
# Copyright (C) 2011, 2012, 2013 Jan Erik Hanssen and Anders Bakken
# Copyright (C) 2015 Christian Schwarzgruber <c.schwarzgruber.cs@gmail.com>
#
# This file is part of RTags (https://github.com/Andersbakken/rtags).
#
# RTags is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# RTags is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with RTags.  If not, see <https://www.gnu.org/licenses/>.

if (NOT LIBCLANG_ROOT_DIR)
    set(LIBCLANG_ROOT_DIR $ENV{LIBCLANG_ROOT_DIR})
endif ()

# Find every llvm-config we can and pick the one with the highest version
# that also has libclang and its headers installed. Distros often install
# several llvm versions side by side (e.g. /usr/bin/llvm-config-18 and
# /usr/bin/llvm-config-21) and the unversioned llvm-config is not
# necessarily the newest one.
function(_libclang_find_best_llvm_config result)
    set(candidates)

    # Everything that looks like an llvm-config in PATH
    if (WIN32)
        set(path_dirs $ENV{PATH})
    else ()
        string(REPLACE ":" ";" path_dirs "$ENV{PATH}")
    endif ()
    set(globs)
    foreach (dir ${path_dirs})
        if (dir)
            list(APPEND globs
                "${dir}/llvm-config"
                "${dir}/llvm-config-*"
                "${dir}/llvm-config[0-9]*")
        endif ()
    endforeach ()

    # Common install locations that are often not in PATH
    list(APPEND globs
        "/usr/lib/llvm-*/bin/llvm-config"          # debian/ubuntu
        "/usr/lib/llvm/*/bin/llvm-config"          # gentoo
        "/usr/lib64/llvm*/bin/llvm-config"         # fedora compat packages
        "/usr/local/opt/llvm*/bin/llvm-config"     # homebrew (intel)
        "/opt/homebrew/opt/llvm*/bin/llvm-config"  # homebrew (arm)
        "/home/linuxbrew/.linuxbrew/opt/llvm*/bin/llvm-config"
        "/opt/local/bin/llvm-config-mp-*"          # macports
        "/usr/local/bin/llvm-config*")             # freebsd

    if (APPLE)
        execute_process(COMMAND brew --prefix llvm
            OUTPUT_VARIABLE brew_llvm_path
            RESULT_VARIABLE brew_llvm_result
            OUTPUT_STRIP_TRAILING_WHITESPACE
            ERROR_QUIET)
        if (brew_llvm_result EQUAL 0 AND brew_llvm_path)
            list(APPEND globs "${brew_llvm_path}/bin/llvm-config")
        endif ()
    endif ()

    # Dedupe on the resolved path but keep the path as found. With Homebrew
    # /opt/homebrew/opt/llvm is a stable symlink into the versioned
    # Cellar/llvm/<version> dir, which goes away on "brew upgrade".
    set(seen)
    foreach (glob ${globs})
        file(GLOB matches "${glob}")
        foreach (match ${matches})
            if (NOT IS_DIRECTORY "${match}" AND EXISTS "${match}")
                get_filename_component(real "${match}" REALPATH)
                list(FIND seen "${real}" idx)
                if (idx EQUAL -1)
                    list(APPEND seen "${real}")
                    list(APPEND candidates "${match}")
                endif ()
            endif ()
        endforeach ()
    endforeach ()

    set(best "")
    set(best_version "0")
    foreach (candidate ${candidates})
        execute_process(COMMAND "${candidate}" --version
            OUTPUT_VARIABLE version
            RESULT_VARIABLE rc
            OUTPUT_STRIP_TRAILING_WHITESPACE
            ERROR_QUIET)
        if (NOT rc EQUAL 0 OR NOT version MATCHES "^([0-9]+(\\.[0-9]+)*)")
            continue ()
        endif ()
        set(version "${CMAKE_MATCH_1}")
        execute_process(COMMAND "${candidate}" --libdir
            OUTPUT_VARIABLE libdir OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET)
        execute_process(COMMAND "${candidate}" --includedir
            OUTPUT_VARIABLE includedir OUTPUT_STRIP_TRAILING_WHITESPACE ERROR_QUIET)
        file(GLOB libs
            "${libdir}/libclang.so" "${libdir}/libclang.so.*" "${libdir}/libclang-*.so*"
            "${libdir}/libclang.dylib" "${libdir}/libclang.dll.a" "${libdir}/libclang.lib")
        set(has_lib FALSE)
        foreach (lib ${libs})
            if (EXISTS "${lib}") # skip dangling symlinks
                set(has_lib TRUE)
            endif ()
        endforeach ()
        if (NOT has_lib OR NOT EXISTS "${includedir}/clang-c/Index.h")
            message(STATUS "Skipping ${candidate} (${version}), libclang or its headers are not installed")
            continue ()
        endif ()
        message(STATUS "Found llvm-config candidate ${candidate} (${version})")
        if (version VERSION_GREATER best_version)
            set(best "${candidate}")
            set(best_version "${version}")
        endif ()
    endforeach ()
    set(${result} "${best}" PARENT_SCOPE)
endfunction ()

if (NOT LIBCLANG_LLVM_CONFIG_EXECUTABLE)
    set(LIBCLANG_LLVM_CONFIG_EXECUTABLE $ENV{LIBCLANG_LLVM_CONFIG_EXECUTABLE})
    if (NOT LIBCLANG_LLVM_CONFIG_EXECUTABLE)
        _libclang_find_best_llvm_config(_libclang_best_llvm_config)
        if (_libclang_best_llvm_config)
            set(LIBCLANG_LLVM_CONFIG_EXECUTABLE "${_libclang_best_llvm_config}" CACHE FILEPATH "Path to llvm-config" FORCE)
        else ()
            # Fall back to whatever is in PATH, even if we couldn't verify
            # that it comes with libclang.
            find_program(LIBCLANG_LLVM_CONFIG_EXECUTABLE NAMES llvm-config)
        endif ()
        unset(_libclang_best_llvm_config)
    endif ()
    if (LIBCLANG_LLVM_CONFIG_EXECUTABLE)
        message(STATUS "llvm-config executable found: ${LIBCLANG_LLVM_CONFIG_EXECUTABLE}")
    endif ()
endif ()

if (NOT LIBCLANG_CXXFLAGS)
    if (NOT LIBCLANG_LLVM_CONFIG_EXECUTABLE)
        message(FATAL_ERROR "Could NOT find llvm-config executable and LIBCLANG_CXXFLAGS is not set ")
    endif ()
    execute_process(COMMAND ${LIBCLANG_LLVM_CONFIG_EXECUTABLE} --cxxflags OUTPUT_VARIABLE LIBCLANG_CXXFLAGS OUTPUT_STRIP_TRAILING_WHITESPACE)
    if (NOT LIBCLANG_CXXFLAGS)
        find_path(LIBCLANG_CXXFLAGS_HACK_CMAKECACHE_DOT_TEXT_BULLSHIT clang-c/Index.h HINTS ${LIBCLANG_ROOT_DIR}/include NO_DEFAULT_PATH)
        if (NOT EXISTS ${LIBCLANG_CXXFLAGS_HACK_CMAKECACHE_DOT_TEXT_BULLSHIT})
            find_path(LIBCLANG_CXXFLAGS clang-c/Index.h)
            if (NOT EXISTS ${LIBCLANG_CXXFLAGS})
                message(FATAL_ERROR "Could NOT find clang include path. You can fix this by setting LIBCLANG_CXXFLAGS in your shell or as a cmake variable.")
            endif ()
        else ()
            set(LIBCLANG_CXXFLAGS ${LIBCLANG_CXXFLAGS_HACK_CMAKECACHE_DOT_TEXT_BULLSHIT})
        endif ()
        set(LIBCLANG_CXXFLAGS "-I${LIBCLANG_CXXFLAGS}")
    endif ()
    string(REGEX MATCHALL "-(D__?[a-zA-Z_=0-9]*|I([^\" ]+|\"[^\"]+\"))" LIBCLANG_CXXFLAGS "${LIBCLANG_CXXFLAGS}")
    string(REGEX REPLACE ";" " " LIBCLANG_CXXFLAGS "${LIBCLANG_CXXFLAGS}")
    set(LIBCLANG_CXXFLAGS ${LIBCLANG_CXXFLAGS} CACHE STRING "The LLVM C++ compiler flags needed to compile LLVM based applications.")
    unset(LIBCLANG_CXXFLAGS_HACK_CMAKECACHE_DOT_TEXT_BULLSHIT CACHE)
endif ()

if (NOT EXISTS ${LIBCLANG_LIBDIR})
    if (NOT LIBCLANG_LLVM_CONFIG_EXECUTABLE)
        message(FATAL_ERROR "Could NOT find llvm-config executable and LIBCLANG_LIBDIR is not set ")
    endif ()
    execute_process(COMMAND ${LIBCLANG_LLVM_CONFIG_EXECUTABLE} --libdir OUTPUT_VARIABLE LIBCLANG_LIBDIR OUTPUT_STRIP_TRAILING_WHITESPACE)
    if (NOT EXISTS ${LIBCLANG_LIBDIR})
        message(FATAL_ERROR "Could NOT find clang libdir. You can fix this by setting LIBCLANG_LIBDIR in your shell or as a cmake variable.")
    endif ()
    set(LIBCLANG_LIBDIR ${LIBCLANG_LIBDIR} CACHE STRING "Path to the clang library.")
endif ()

if (NOT LIBCLANG_LIBRARIES)
    find_library(LIBCLANG_LIB_HACK_CMAKECACHE_DOT_TEXT_BULLSHIT NAMES clang libclang HINTS ${LIBCLANG_LIBDIR} ${LIBCLANG_ROOT_DIR}/lib NO_DEFAULT_PATH)
    if (LIBCLANG_LIB_HACK_CMAKECACHE_DOT_TEXT_BULLSHIT)
        set(LIBCLANG_LIBRARIES "${LIBCLANG_LIB_HACK_CMAKECACHE_DOT_TEXT_BULLSHIT}")
    else ()
        find_library(LIBCLANG_LIBRARIES NAMES clang libclang)
        if (NOT EXISTS ${LIBCLANG_LIBRARIES})
            set (LIBCLANG_LIBRARIES "-L${LIBCLANG_LIBDIR}" "-lclang" "-Wl,-rpath,${LIBCLANG_LIBDIR}")
        endif ()
    endif ()
    unset(LIBCLANG_LIB_HACK_CMAKECACHE_DOT_TEXT_BULLSHIT CACHE)
endif ()
set(LIBCLANG_LIBRARY ${LIBCLANG_LIBRARIES} CACHE FILEPATH "Path to the libclang library")

if (NOT LIBCLANG_SYSTEM_LIBS)
    execute_process(COMMAND ${LIBCLANG_LLVM_CONFIG_EXECUTABLE} --system-libs OUTPUT_VARIABLE LIBCLANG_SYSTEM_LIBS OUTPUT_STRIP_TRAILING_WHITESPACE)
    if (LIBCLANG_SYSTEM_LIBS)
        set (LIBCLANG_LIBRARIES ${LIBCLANG_LIBRARIES} ${LIBCLANG_SYSTEM_LIBS})
    endif ()
endif ()

if (LIBCLANG_LLVM_CONFIG_EXECUTABLE)
    execute_process(COMMAND ${LIBCLANG_LLVM_CONFIG_EXECUTABLE} --version OUTPUT_VARIABLE LIBCLANG_VERSION_STRING OUTPUT_STRIP_TRAILING_WHITESPACE)
    # LIBCLANG_VERSION_STRING ends up as CLANG_VERSION, which rdm uses to find
    # libclang's builtin headers. If LIBCLANG_LIBDIR came from somewhere else
    # (cache, environment) and points to a different llvm the version is wrong.
    execute_process(COMMAND ${LIBCLANG_LLVM_CONFIG_EXECUTABLE} --libdir OUTPUT_VARIABLE _libclang_config_libdir OUTPUT_STRIP_TRAILING_WHITESPACE)
    get_filename_component(_libclang_config_libdir "${_libclang_config_libdir}" REALPATH)
    get_filename_component(_libclang_libdir "${LIBCLANG_LIBDIR}" REALPATH)
    if (NOT _libclang_config_libdir STREQUAL _libclang_libdir)
        message(WARNING "LIBCLANG_LIBDIR (${LIBCLANG_LIBDIR}) does not match the libdir of ${LIBCLANG_LLVM_CONFIG_EXECUTABLE} (${_libclang_config_libdir}). "
            "Set LIBCLANG_LLVM_CONFIG_EXECUTABLE to the llvm-config that matches your libclang.")
    endif ()
    unset(_libclang_config_libdir)
    unset(_libclang_libdir)
else ()
    set(LIBCLANG_VERSION_STRING "Unknown")
endif ()
message("-- Using Clang version ${LIBCLANG_VERSION_STRING} from ${LIBCLANG_LIBDIR} with CXXFLAGS ${LIBCLANG_CXXFLAGS}")

# Handly the QUIETLY and REQUIRED arguments and set LIBCLANG_FOUND to TRUE if all listed variables are TRUE
include(FindPackageHandleStandardArgs)
find_package_handle_standard_args(LibClang DEFAULT_MSG LIBCLANG_LIBRARY LIBCLANG_CXXFLAGS LIBCLANG_LIBDIR)
mark_as_advanced(LIBCLANG_CXXFLAGS LIBCLANG_LIBRARY LIBCLANG_LLVM_CONFIG_EXECUTABLE LIBCLANG_LIBDIR)

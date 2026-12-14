# SPDX-License-Identifier: GPL-3.0-or-later
cmake_minimum_required(VERSION 3.29)
project(portal-ghostty LANGUAGES C)

if(NOT APPLE)
    message(FATAL_ERROR "Portal-Ghostty requires macOS with AppKit")
endif()

find_program(EMACS NAMES emacs REQUIRED)
set(EMACS_INCLUDE "$ENV{EMACS_INCLUDE}" CACHE PATH "Directory containing emacs-module.h")
if(NOT EMACS_INCLUDE)
    execute_process(COMMAND "${EMACS}" --batch -Q --eval
        "(princ (expand-file-name \"../include\" data-directory))"
        OUTPUT_VARIABLE emacs_include OUTPUT_STRIP_TRAILING_WHITESPACE
        COMMAND_ERROR_IS_FATAL ANY)
    unset(EMACS_INCLUDE CACHE)
    find_path(EMACS_INCLUDE emacs-module.h HINTS "${emacs_include}" REQUIRED)
endif()
file(WRITE "${CMAKE_BINARY_DIR}/emacs-include.txt" "${EMACS_INCLUDE}\n")

set(native "${CMAKE_CURRENT_SOURCE_DIR}/native")
set(ghostty_pin "${native}/libghostty-spm.json")
set(ghostty_patches "${native}/patches/libghostty-spm")
set(ghostty_source "${CMAKE_BINARY_DIR}/libghostty-spm")
set(swift "${CMAKE_BINARY_DIR}/swift")
set(bundle "${CMAKE_BINARY_DIR}/portal.bundle/Contents")
set(swift_build "${CMAKE_COMMAND}" -E env "EMACS_INCLUDE=${EMACS_INCLUDE}"
    "PORTAL_LIBGHOSTTY_SPM=${ghostty_source}" xcrun swift build --package-path "${native}"
    --scratch-path "${swift}" -c release)

file(GLOB ghostty_patch_files CONFIGURE_DEPENDS "${ghostty_patches}/*.patch")
set(patch_tool "${CMAKE_CURRENT_SOURCE_DIR}/tools/patch-libghostty-spm.sh")
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS
    "${ghostty_pin}" "${patch_tool}" ${ghostty_patch_files})
execute_process(COMMAND sh "${patch_tool}" "${ghostty_pin}" "${ghostty_patches}" "${ghostty_source}"
    COMMAND_ERROR_IS_FATAL ANY)
execute_process(COMMAND ${swift_build} --show-bin-path
    OUTPUT_VARIABLE native_bin OUTPUT_STRIP_TRAILING_WHITESPACE COMMAND_ERROR_IS_FATAL ANY)

set(build_record "${EMACS}" --batch -Q -l "${CMAKE_CURRENT_SOURCE_DIR}/portal-build.el" -f)
add_custom_target(portal-ghostty ALL
    COMMAND ${build_record} portal-build--start-batch "${CMAKE_BINARY_DIR}"
    COMMAND ${swift_build} --product portal --force-resolved-versions
    COMMAND "${CMAKE_COMMAND}" -E make_directory "${bundle}/MacOS" "${bundle}/Resources"
    COMMAND "${CMAKE_COMMAND}" -E copy "${native}/Info.plist" "${bundle}/Info.plist"
    COMMAND "${CMAKE_COMMAND}" -E copy_directory "${native_bin}/GhosttyKit_GhosttyTerminal.bundle"
        "${bundle}/Resources/GhosttyKit_GhosttyTerminal.bundle"
    COMMAND "${CMAKE_COMMAND}" -E copy "${native_bin}/libportal.dylib" "${bundle}/MacOS/.portal.dylib"
    COMMAND "${CMAKE_COMMAND}" -E rename "${bundle}/MacOS/.portal.dylib" "${bundle}/MacOS/portal.dylib"
    COMMAND "${CMAKE_COMMAND}" -E copy_directory "${CMAKE_CURRENT_SOURCE_DIR}/licenses"
        "${CMAKE_BINARY_DIR}/licenses"
    COMMAND "${CMAKE_COMMAND}" -E copy "${CMAKE_CURRENT_SOURCE_DIR}/LICENSE" "${CMAKE_BINARY_DIR}/licenses/LICENSE"
    COMMAND ${build_record} portal-build--finish-batch "${CMAKE_BINARY_DIR}"
    BYPRODUCTS "${bundle}/MacOS/portal.dylib"
    VERBATIM)

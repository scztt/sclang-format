cmake_minimum_required(VERSION 3.18)

# Extracted files get the extraction time as their timestamp, so a changed download rebuilds everything.
if(POLICY CMP0135)
    cmake_policy(SET CMP0135 NEW)
endif()

project(sclang-format VERSION 0.0.1 LANGUAGES C CXX)
set(CMAKE_CXX_STANDARD 20)
set(CMAKE_CXX_STANDARD_REQUIRED ON)

if(EXISTS "${CMAKE_SOURCE_DIR}/.git")
    execute_process(
        COMMAND git rev-parse --abbrev-ref HEAD
        WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
        OUTPUT_VARIABLE GIT_BRANCH
        OUTPUT_STRIP_TRAILING_WHITESPACE
    )
    execute_process(
        COMMAND git log -1 --format=%h
        WORKING_DIRECTORY ${CMAKE_SOURCE_DIR}
        OUTPUT_VARIABLE GIT_COMMIT_HASH
        OUTPUT_STRIP_TRAILING_WHITESPACE
    )
else()
    set(GIT_BRANCH "not_a_git_checkout")
    set(GIT_COMMIT_HASH "na")
endif()

message(STATUS "${PROJECT_NAME} v${PROJECT_VERSION}, ${GIT_BRANCH}@${GIT_COMMIT_HASH}")

# The ANTLR tool (which generates the lexer/parser) and the C++ runtime must be the same version.
set(ANTLR4_VERSION 4.13.2)

# Windows: link the CRT statically, so the binary runs without the VC++ redistributable.
# (The ANTLR runtime does the same in its own directory when WITH_STATIC_CRT is ON.)
set(CMAKE_MSVC_RUNTIME_LIBRARY "MultiThreaded$<$<CONFIG:Debug>:Debug>")

# WebAssembly (emcmake cmake ...): the ANTLR lexer recovers from unrecognised input by throwing and catching an
# exception, which Emscripten aborts on unless exception support is compiled into everything, the runtime included.
# Set before the runtime is added, so it applies there too.
if(EMSCRIPTEN)
    add_compile_options(-fwasm-exceptions)
    add_link_options(-fwasm-exceptions)
endif()

#######################################################################################################################
# ANTLR C++ runtime
#
# Built in-tree with FetchContent, rather than through sparkler's ExternalAntlr4Cpp.cmake (a nested ExternalProject
# whose arguments can only be changed by patching sparkler). In-tree, its options are ordinary cache variables, and it
# builds with whatever generator / compiler this project uses. (4.13.2, not 4.11.1 as sparkler pins: 4.11.1's
# CMakeLists.txt sets policies to OLD behaviours that CMake 4 no longer accepts.)
set(ANTLR_BUILD_CPP_TESTS OFF CACHE BOOL "" FORCE) # its tests fetch and build googletest
set(ANTLR_BUILD_SHARED OFF CACHE BOOL "" FORCE)    # only the static library is used
set(WITH_DEMO OFF CACHE BOOL "" FORCE)
set(WITH_STATIC_CRT ON CACHE BOOL "" FORCE)
set(DISABLE_WARNINGS ON CACHE BOOL "" FORCE)

include(FetchContent)
FetchContent_Declare(
    antlr4_runtime
    URL https://github.com/antlr/antlr4/archive/refs/tags/${ANTLR4_VERSION}.zip
    URL_HASH SHA256=42d1268524a9c972f5ca1ad1633372ea02a812ff66c1e992925edea5e5cf9c81
    SOURCE_SUBDIR runtime/Cpp
)
FetchContent_MakeAvailable(antlr4_runtime)

# ANTLR 4.13.2's ProfilingATNSimulator.cpp uses std::chrono without including <chrono>; GCC/Clang get it transitively,
# current MSVC does not ("'high_resolution_clock': is not a class or namespace name").
if(MSVC)
    target_compile_options(antlr4_static PRIVATE /FIchrono)
endif()

#######################################################################################################################
# ANTLR tool
#
# Use the complete jar of the runtime's version, downloaded at configure time unless ANTLR_EXECUTABLE points at one.
# Setting ANTLR_COMMAND_LINE first keeps sparkler's FindANTLR from picking up an `antlr` on the PATH, which may be a
# different version.
find_package(Java 11 REQUIRED COMPONENTS Runtime)

if(NOT ANTLR_EXECUTABLE)
    set(ANTLR_EXECUTABLE "${CMAKE_BINARY_DIR}/antlr-${ANTLR4_VERSION}-complete.jar")
    if(NOT EXISTS "${ANTLR_EXECUTABLE}")
        message(STATUS "Downloading antlr-${ANTLR4_VERSION}-complete.jar")
        file(DOWNLOAD
            https://www.antlr.org/download/antlr-${ANTLR4_VERSION}-complete.jar
            "${ANTLR_EXECUTABLE}"
            EXPECTED_HASH SHA256=eae2dfa119a64327444672aff63e9ec35a20180dc5b8090b7a6ab85125df4d76
            TLS_VERIFY ON
        )
    endif()
endif()

set(ANTLR_COMMAND_LINE "${Java_JAVA_EXECUTABLE};-jar;${ANTLR_EXECUTABLE}")

list(APPEND CMAKE_MODULE_PATH ${CMAKE_CURRENT_SOURCE_DIR}/external/sparkler/cmake)
find_package(ANTLR REQUIRED)

if(NOT ANTLR_VERSION VERSION_EQUAL ANTLR4_VERSION)
    message(FATAL_ERROR "ANTLR tool is ${ANTLR_VERSION} (${ANTLR_COMMAND_LINE}), but the runtime is ${ANTLR4_VERSION}")
endif()

#######################################################################################################################
# sprklr: the SuperCollider lexer/parser, generated from sparkler's grammar (the same target sparkler's own
# grammar/CMakeLists.txt defines)
set(SPRKLR_GRAMMAR_DIR ${CMAKE_CURRENT_SOURCE_DIR}/external/sparkler/grammar)

antlr_target(SCLexer ${SPRKLR_GRAMMAR_DIR}/SCLexer.g4 LEXER
             PACKAGE sprklr)
antlr_target(SCParser ${SPRKLR_GRAMMAR_DIR}/SCParser.g4 PARSER
             PACKAGE sprklr
             DEPENDS_ANTLR SCLexer
             COMPILE_FLAGS -lib ${ANTLR_SCLexer_OUTPUT_DIR}
             LISTENER
             VISITOR)

add_library(sprklr STATIC
            ${ANTLR_SCLexer_CXX_OUTPUTS}
            ${ANTLR_SCParser_CXX_OUTPUTS})

target_include_directories(sprklr PUBLIC
    ${antlr4_runtime_SOURCE_DIR}/runtime/Cpp/runtime/src
    ${ANTLR_SCLexer_OUTPUT_DIR}
    ${ANTLR_SCParser_OUTPUT_DIR}
)

target_compile_definitions(sprklr PUBLIC ANTLR4CPP_STATIC)
target_link_libraries(sprklr PUBLIC antlr4_static)

add_subdirectory(src)

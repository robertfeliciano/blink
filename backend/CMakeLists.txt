# clang++ -std=c++20 -fPIC -shared -Iinclude -I$(ocamlc -where) src/bridge/*.cpp main.cpp -o my_ast_bindings.so

cmake_minimum_required(VERSION 3.16)
project(blink LANGUAGES C CXX)

set(CMAKE_CXX_STANDARD 20)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
# set(CMAKE_BUILD_TYPE Debug)
set(CMAKE_POSITION_INDEPENDENT_CODE ON)

execute_process(
    COMMAND which clang++
    OUTPUT_VARIABLE CLANG
    OUTPUT_STRIP_TRAILING_WHITESPACE
)

set(CMAKE_CXX_COMPILER ${CLANG})

execute_process(
    COMMAND ocamlc -where
    OUTPUT_VARIABLE OCAML_INCLUDE_DIR
    OUTPUT_STRIP_TRAILING_WHITESPACE
)

include_directories(
    include
    ${OCAML_INCLUDE_DIR}
)

file(GLOB_RECURSE SOURCES
    src/bridge/*.cpp
    src/util/*.cpp
    src/codegen/*.cpp
    main.cpp
)

find_package(LLVM REQUIRED CONFIG)
find_package(Clang REQUIRED CONFIG HINTS "${LLVM_DIR}/../clang")
find_package(LLD REQUIRED CONFIG HINTS "${LLVM_DIR}/../lld")

message(STATUS "Found LLVM ${LLVM_PACKAGE_VERSION}")
message(STATUS "Using LLVMConfig.cmake in: ${LLVM_DIR}")


include_directories(${LLVM_INCLUDE_DIRS})
add_definitions(${LLVM_DEFINITIONS})

llvm_map_components_to_libnames(llvm_libs
    core
    irreader
    support
    bitreader
    asmparser
    passes
    instcombine
    scalaropts
    analysis
    transformutils
    ipo
    aggressiveinstcombine
    vectorize
    native
    frontendopenmp
    globalisel
)

set(CUDA_LAUNCH_SOURCE "${CMAKE_CURRENT_SOURCE_DIR}/../runtime/cuda_launch.c")
set_property(DIRECTORY APPEND PROPERTY CMAKE_CONFIGURE_DEPENDS "${CUDA_LAUNCH_SOURCE}")
file(READ "${CUDA_LAUNCH_SOURCE}" CUDA_LAUNCH_SOURCE_TEXT)
configure_file(include/codegen/cuda_launch_source.h.in generated/cuda_launch_source.h @ONLY)

add_library(backend STATIC ${SOURCES})
target_include_directories(backend PRIVATE "${CMAKE_CURRENT_BINARY_DIR}/generated")
target_compile_definitions(backend PRIVATE CAML_NAME_SPACE
    BLINK_CLANG_EXECUTABLE="${LLVM_TOOLS_BINARY_DIR}/clang")
set_target_properties(backend PROPERTIES
    OUTPUT_NAME "backend"
    ARCHIVE_OUTPUT_DIRECTORY ${CMAKE_SOURCE_DIR}/../frontend/lib
)

foreach(gpu_target NVPTX AMDGPU)
    if(gpu_target IN_LIST LLVM_TARGETS_TO_BUILD)
        target_compile_definitions(backend PRIVATE BLINK_ENABLE_${gpu_target})
        llvm_map_components_to_libnames(gpu_libs ${gpu_target})
        list(APPEND llvm_libs ${gpu_libs})
    endif()
endforeach()

target_link_libraries(backend PRIVATE clang-cpp lldELF ${llvm_libs} ${SYSTEM_LIBS})

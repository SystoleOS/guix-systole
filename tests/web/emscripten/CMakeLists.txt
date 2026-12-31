# Built by tests/web/test-emscripten.sh with emcmake.
cmake_minimum_required(VERSION 3.24)
project(EmscriptenTest CXX)

add_executable(exceptions exceptions.cpp)
target_compile_features(exceptions PRIVATE cxx_std_20)
target_compile_options(exceptions PRIVATE
  -fwasm-exceptions -sSUPPORT_LONGJMP=wasm)
target_link_options(exceptions PRIVATE -fwasm-exceptions -sSUPPORT_LONGJMP=wasm)

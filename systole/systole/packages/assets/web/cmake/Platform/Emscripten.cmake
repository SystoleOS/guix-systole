# Toolchain file: that of Emscripten, but with shared libraries, which for
# Pyodide are WebAssembly side modules.
#
# Set EMSCRIPTEN_ROOT_PATH to the lib/emscripten directory of the package.
#
# CMake also loads this file as its platform module of the same name, after
# project(), hence the location in Platform/.
list(APPEND CMAKE_TRY_COMPILE_PLATFORM_VARIABLES EMSCRIPTEN_ROOT_PATH)
include("${EMSCRIPTEN_ROOT_PATH}/cmake/Modules/Platform/Emscripten.cmake")
list(PREPEND CMAKE_MODULE_PATH "${CMAKE_CURRENT_LIST_DIR}/..")

set_property(GLOBAL PROPERTY TARGET_SUPPORTS_SHARED_LIBS TRUE)
foreach(_kind IN ITEMS LIBRARY MODULE)
  set(CMAKE_SHARED_${_kind}_SUFFIX ".so")
  set(CMAKE_SHARED_${_kind}_CREATE_C_FLAGS "-sSIDE_MODULE=1")
  set(CMAKE_SHARED_${_kind}_CREATE_CXX_FLAGS "-sSIDE_MODULE=1")
endforeach()
unset(_kind)
# libX.so rather than libX.so.1 with a link: a wheel cannot hold links.
set(CMAKE_PLATFORM_NO_VERSIONED_SONAME TRUE)

# Emscripten looks in its sysroot only; packages are elsewhere.
foreach(_kind IN ITEMS LIBRARY INCLUDE PACKAGE)
  set(CMAKE_FIND_ROOT_PATH_MODE_${_kind} BOTH)
endforeach()
unset(_kind)

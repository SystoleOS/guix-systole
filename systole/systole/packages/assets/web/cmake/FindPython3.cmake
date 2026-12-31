# The Python that runs during the build (Python3_EXECUTABLE) is not the one to
# build for (Python3_INCLUDE_DIR, Python3_SOABI).  The module of CMake wants
# both to have the same version.
if(NOT TARGET Python3::Interpreter)
  add_executable(Python3::Interpreter IMPORTED)
  set_target_properties(Python3::Interpreter PROPERTIES
    IMPORTED_LOCATION "${Python3_EXECUTABLE}")
endif()
file(STRINGS "${Python3_INCLUDE_DIR}/patchlevel.h" _python3_version
  REGEX "^#define PY_VERSION +\"")
string(REGEX REPLACE ".*\"([0-9.]+).*" "\\1" Python3_VERSION "${_python3_version}")
unset(_python3_version)
string(REPLACE "." ";" _python3_parts "${Python3_VERSION}")
list(GET _python3_parts 0 Python3_VERSION_MAJOR)
list(GET _python3_parts 1 Python3_VERSION_MINOR)
list(GET _python3_parts 2 Python3_VERSION_PATCH)
unset(_python3_parts)
if(NOT TARGET Python3::Module)
  add_library(Python3::Module INTERFACE IMPORTED)
  set_target_properties(Python3::Module PROPERTIES
    INTERFACE_INCLUDE_DIRECTORIES "${Python3_INCLUDE_DIR}")
endif()
set(Python3_INCLUDE_DIRS "${Python3_INCLUDE_DIR}")
set(Python3_LIBRARIES "")
foreach(_python3_part IN ITEMS Interpreter Development Development.Module)
  set(Python3_${_python3_part}_FOUND TRUE)
endforeach()
unset(_python3_part)
set(Python3_FOUND TRUE)

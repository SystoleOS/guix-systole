# filters.h as a module for Pyodide or, with NATIVE, as a program.
cmake_minimum_required(VERSION 3.20)
project(itk_probe CXX)
option(NATIVE "Compile for this computer")
set(CMAKE_CXX_STANDARD 17)

find_package(ITK REQUIRED COMPONENTS
  ITKCommon ITKConnectedComponents ITKDistanceMap ITKIONIFTI ITKImageStatistics
  ITKSmoothing ITKThresholding)
include(${ITK_USE_FILE})

if(NATIVE)
  add_executable(native native.cpp)
  target_link_libraries(native ${ITK_LIBRARIES})
else()
  add_library(itk_probe MODULE extension.cpp)
  set_target_properties(itk_probe PROPERTIES PREFIX "")
  target_include_directories(itk_probe PRIVATE ${PYTHON_INCLUDE})
  target_link_libraries(itk_probe ${ITK_LIBRARIES})
  # ITK's templates are compiled into each library that uses them.  Hide them,
  # as SlicerWeb does, else dynamic_cast may compare the wrong copies.
  target_compile_definitions(itk_probe PRIVATE
    "ITK_TEMPLATE_EXPORT=__attribute__((visibility(\"hidden\")))")
endif()

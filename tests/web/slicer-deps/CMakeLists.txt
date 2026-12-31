# A Python extension for Pyodide that uses each of the smaller libraries of
# Slicer (systole packages slicer-web-deps).
cmake_minimum_required(VERSION 3.20)
project(slicer_deps_probe C CXX)
set(CMAKE_CXX_STANDARD 17)

find_package(ITK REQUIRED COMPONENTS ITKCommon ITKIOXML ITKExpat)
find_package(Teem REQUIRED NO_MODULE)
find_package(LibArchive REQUIRED)
find_package(jsoncpp REQUIRED)
find_package(RapidJSON REQUIRED NO_MODULE)
find_package(SlicerExecutionModel REQUIRED)
find_package(vtkAddon REQUIRED NO_MODULE)

# As for a command-line module of Slicer: the code that reads its command line
# is generated from its description.
add_custom_command(OUTPUT ScaleCLP.h
  COMMAND ${GENERATECLP_EXE} --InputXML ${CMAKE_CURRENT_SOURCE_DIR}/Scale.xml
          --OutputCxx ${CMAKE_CURRENT_BINARY_DIR}/ScaleCLP.h
  DEPENDS Scale.xml)

# Two files with the parser, as SlicerWeb links many modules together.
add_library(slicer_deps_probe MODULE
  probe.cpp scale.cpp scale-again.cpp ${CMAKE_CURRENT_BINARY_DIR}/ScaleCLP.h)
set_target_properties(slicer_deps_probe PROPERTIES PREFIX "")
target_include_directories(slicer_deps_probe PRIVATE
  ${Python3_INCLUDE_DIR} ${CMAKE_CURRENT_BINARY_DIR} ${Teem_INCLUDE_DIRS}
  ${LibArchive_INCLUDE_DIRS} ${RapidJSON_INCLUDE_DIRS}
  ${SlicerExecutionModel_INCLUDE_DIRS} ${TCLAP_INCLUDE_DIRS})
target_link_libraries(slicer_deps_probe
  teem ${LibArchive_LIBRARIES} jsoncpp_static ModuleDescriptionParser vtkAddon)

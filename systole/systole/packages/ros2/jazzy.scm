;;
;; Copyright @ 2026 Oslo University Hospital
;;
;; This file is part of SystoleOS.
;;
;; SystoleOS is free software: you can redistribute it and/or modify it under the
;; terms of the GNU General Public License as published by the Free Software
;; Foundation, either version 3 of the License, or (at your option) any later version.
;;
;; SystoleOS is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY;
;; without even the implied warranty of MERCHANTABILITY or FITNESS FOR A PARTICULAR
;; PURPOSE. See the GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License along
;; with SystoleOS. If not, see <https://www.gnu.org/licenses/>.
;;

;;; Commentary:
;;;
;;; ROS 2 Jazzy Jalisco distribution data and packages for guix-systole.
;;;
;;; This module instantiates (systole packages ros2) factories with
;;; jazzy-specific version pins.  It is currently a skeleton — upcoming
;;; commits will populate it tier by tier (ament, rosidl, rmw, messages,
;;; rcl, rclcpp/rclpy) culminating in a usable `ros-jazzy' meta-package.
;;;
;;; Code:

(define-module (systole packages ros2 jazzy)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system trivial)
  #:use-module (systole build-system nonfree)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)               ; substitute-keyword-arguments
  #:use-module (gnu packages algebra)      ; eigen
  #:use-module (gnu packages check)        ; python-pytest
  #:use-module (gnu packages cpp)          ; pybind11
  #:use-module (gnu packages engineering)  ; orocos-kinematics-dynamics
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-science) ; python-numpy
  #:use-module (gnu packages python-build) ; python-packaging
  #:use-module (gnu packages qt)           ; qtbase-5 (for turtlesim)
  #:use-module (gnu packages python-xyz)   ; python-empy, python-pyyaml, python-lark,
                                           ; python-psutil, python-importlib-metadata,
                                           ; python-importlib-resources, python-argcomplete
  #:use-module (gnu packages compression)  ; zstd
  #:use-module (gnu packages sqlite)       ; sqlite
  #:use-module (gnu packages serialization) ; libyaml, yaml-cpp
  #:use-module (gnu packages xml)          ; tinyxml2
  #:use-module (systole packages ros2)
  #:use-module (systole packages ros2-helpers) ; urdfdom, urdfdom-headers, console-bridge
  #:use-module ((systole licenses) #:select (cisst-license))
  #:use-module (systole packages cisst)         ; cisst, cisst-netlib, saw-* (Touch demo)
  #:use-module (gnu packages qt)                ; qtbase-5 for the saw-*-ros wrappers
  #:use-module (gnu packages code)              ; uncrustify
  #:use-module (gnu packages game-development)  ; bullet
  #:use-module (gnu packages graphviz)
  #:use-module (gnu packages logging)           ; spdlog
  #:use-module (gnu packages python-check)      ; python-flake8-* plugins
  #:use-module (gnu packages python-crypto)     ; python-cryptography
  #:use-module (srfi srfi-1)               ; delete-duplicates, append-map
  #:use-module (ice-9 match)               ; match-lambda
  #:export (jazzy-distro))

;;;
;;; Distribution record.
;;;
;;; REPOS-SNAPSHOT is the commit SHA of ros2/ros2 on branch `jazzy' from
;;; which per-package commits were harvested.  Bump it (and the per-package
;;; pins below) as a single lockfile update.

(define %ros2-jazzy-repos-snapshot
  ;; TODO: pin to a concrete SHA from https://github.com/ros2/ros2 branch
  ;; `jazzy' once the first real package is added.
  "unpinned")

(define jazzy-distro
  (make-ros-distro
   #:name "jazzy"
   #:suffix "jazzy"
   #:python python
   #:repos-snapshot %ros2-jazzy-repos-snapshot
   #:patch-subdir "ros2/jazzy"))

;;;
;;; Tier 1 — ament build tooling (first two packages).
;;;

(define-public ros-ament-package-jazzy
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "ament_package"
   #:version "0.16.5"
   #:repo "https://github.com/ament/ament_package"
   #:commit "ee3c5eda4fbc4df2c7a135d0ac1385e4a53fa0ee"
   #:hash (base32 "0nay6winngy4nrv2d708scyimk1jkxcql02awdvnxs9bqifbmx8c")
   #:propagated-inputs (list python-catkin-pkg)
   #:home-page "https://github.com/ament/ament_package"
   #:synopsis "ROS 2 ament package manifest parser"
   #:description
   "@code{ament_package} provides the Python parser for ROS 2 package
manifest files (@file{package.xml}, format 2 and 3) and the helpers used
by the ament build system to discover sibling packages via the AMENT
resource index.  It is the first dependency of every other ament-built
ROS 2 package."))

;;;
;;; Shared upstream coordinates for all packages built from ament/ament_cmake.
;;;

(define %ament-cmake-repo "https://github.com/ament/ament_cmake")
(define %ament-cmake-commit "76aae4bfa793194acf3fb52a6e2fc15158c91f87")
(define %ament-cmake-hash
  (base32 "091srf3sd3myh90wqz119ci9r69mjr9i609kssbllxfl3jq8wbap"))
(define %ament-cmake-version "2.5.8")

;; Override the licence of a factory-built package.  The ROS factories
;; default to Apache-2.0; packages whose package.xml declares something
;; else are wrapped with this, which leaves the derivation unchanged.
(define (with-license pkg license)
  (package
    (inherit pkg)
    (license license)))

(define* (ament-cmake-subpkg ros-name #:key
                             (propagated-inputs '())
                             synopsis description)
  "Helper that builds a sub-package of the ament/ament_cmake monorepo for
the jazzy distribution.  ROS-NAME doubles as the upstream package name and
the source sub-directory."
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name ros-name
   #:version %ament-cmake-version
   #:repo %ament-cmake-repo
   #:commit %ament-cmake-commit
   #:hash %ament-cmake-hash
   #:module-subdir ros-name
   #:propagated-inputs propagated-inputs
   #:home-page "https://github.com/ament/ament_cmake"
   #:synopsis synopsis
   #:description description))

(define-public ros-ament-cmake-core-jazzy
  (ament-cmake-subpkg
   "ament_cmake_core"
   #:propagated-inputs (list ros-ament-package-jazzy)
   #:synopsis "Core CMake helpers for ROS 2 ament builds"
   #:description
   "@code{ament_cmake_core} provides the foundational CMake macros used
by every other ament_cmake-based ROS 2 package: package registration in
the AMENT resource index, environment-hook installation, and helpers for
declaring exported targets, dependencies, and include directories."))

;;;
;;; Tier 1A — leaves of ament_cmake (depend only on ament_cmake_core).
;;;

(define-public ros-ament-cmake-export-definitions-jazzy
  (ament-cmake-subpkg
   "ament_cmake_export_definitions"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for exporting compile definitions"
   #:description
   "Provides @code{ament_export_definitions} for ament_cmake packages."))

(define-public ros-ament-cmake-export-dependencies-jazzy
  (ament-cmake-subpkg
   "ament_cmake_export_dependencies"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for exporting CMake dependencies"
   #:description
   "Provides @code{ament_export_dependencies} so downstream packages
re-find a package's transitive @code{find_package} dependencies."))

(define-public ros-ament-cmake-export-include-directories-jazzy
  (ament-cmake-subpkg
   "ament_cmake_export_include_directories"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for exporting include directories"
   #:description
   "Provides @code{ament_export_include_directories}."))

(define-public ros-ament-cmake-export-interfaces-jazzy
  (ament-cmake-subpkg
   "ament_cmake_export_interfaces"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for exporting interface targets"
   #:description
   "Provides @code{ament_export_interfaces}."))

(define-public ros-ament-cmake-export-libraries-jazzy
  (ament-cmake-subpkg
   "ament_cmake_export_libraries"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for exporting libraries"
   #:description
   "Provides @code{ament_export_libraries}."))

(define-public ros-ament-cmake-export-link-flags-jazzy
  (ament-cmake-subpkg
   "ament_cmake_export_link_flags"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for exporting linker flags"
   #:description
   "Provides @code{ament_export_link_flags}."))

(define-public ros-ament-cmake-export-targets-jazzy
  (ament-cmake-subpkg
   "ament_cmake_export_targets"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for exporting CMake targets"
   #:description
   "Provides @code{ament_export_targets} for installable target sets."))

(define-public ros-ament-cmake-include-directories-jazzy
  (ament-cmake-subpkg
   "ament_cmake_include_directories"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for include-directory ordering"
   #:description
   "Provides @code{ament_include_directories_order}."))

(define-public ros-ament-cmake-libraries-jazzy
  (ament-cmake-subpkg
   "ament_cmake_libraries"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for library list manipulation"
   #:description
   "Provides @code{ament_libraries_deduplicate} and friends."))

(define-public ros-ament-cmake-target-dependencies-jazzy
  (ament-cmake-subpkg
   "ament_cmake_target_dependencies"
   ;; -extras.cmake transitively find_package()s these.
   #:propagated-inputs (list ros-ament-cmake-core-jazzy
                             ros-ament-cmake-include-directories-jazzy
                             ros-ament-cmake-libraries-jazzy)
   #:synopsis "ament_cmake helper for declaring target dependencies"
   #:description
   "Provides @code{ament_target_dependencies}."))

(define-public ros-ament-cmake-version-jazzy
  (ament-cmake-subpkg
   "ament_cmake_version"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for accessing the package version"
   #:description
   "Provides CMake variables exposing the current package's version."))

(define-public ros-ament-cmake-python-jazzy
  (ament-cmake-subpkg
   "ament_cmake_python"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helpers for installing Python code"
   #:description
   "Provides @code{ament_python_install_package} and related macros for
installing Python modules from ament_cmake-based packages."))

(define-public ros-ament-cmake-gtest-jazzy
  (ament-cmake-subpkg
   "ament_cmake_gtest"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:synopsis "ament_cmake helper for declaring GoogleTest tests"
   #:description
   "Provides @code{ament_add_gtest} and related macros."))

(define-public ros-ament-cmake-gmock-jazzy
  (ament-cmake-subpkg
   "ament_cmake_gmock"
   #:propagated-inputs (list ros-ament-cmake-gtest-jazzy)
   #:synopsis "ament_cmake helper for declaring GoogleMock tests"
   #:description
   "Provides @code{ament_add_gmock} and related macros."))

;;;
;;; Tier 1B — small set that builds on Tier 1A.
;;;

(define-public ros-ament-cmake-test-jazzy
  (ament-cmake-subpkg
   "ament_cmake_test"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy
                             ros-ament-cmake-python-jazzy)
   #:synopsis "ament_cmake helper for declaring tests"
   #:description
   "Provides @code{ament_add_test} and the underlying test-runner glue."))

(define-public ros-ament-cmake-gen-version-h-jazzy
  (ament-cmake-subpkg
   "ament_cmake_gen_version_h"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy
                             ros-ament-package-jazzy)
   #:synopsis "ament_cmake helper to generate version.h headers"
   #:description
   "Generates @code{<package>/version.h} headers from package.xml at
configure time."))

(define-public ros-ament-cmake-pytest-jazzy
  (ament-cmake-subpkg
   "ament_cmake_pytest"
   ;; pytest is propagated because consumers (e.g. rcutils tests) call
   ;; find_package(ament_cmake_pytest) which transitively requires it.
   #:propagated-inputs (list ros-ament-cmake-core-jazzy
                             ros-ament-cmake-test-jazzy
                             python-pytest)
   #:synopsis "ament_cmake helper for declaring pytest tests"
   #:description
   "Provides @code{ament_add_pytest_test} for ament_cmake-based ROS 2
packages."))

(define-public ros-ament-cmake-vendor-package-jazzy
  (ament-cmake-subpkg
   "ament_cmake_vendor_package"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy
                             ros-ament-cmake-export-dependencies-jazzy)
   #:synopsis "ament_cmake helper for vendoring upstream CMake packages"
   #:description
   "Provides @code{ament_vendor} for ROS 2 vendor packages that wrap
upstream CMake projects."))

;;;
;;; Tier 1C — ament_cmake meta-package.
;;;

(define-public ros-ament-cmake-jazzy
  (ament-cmake-subpkg
   "ament_cmake"
   #:propagated-inputs
   (list ros-ament-cmake-core-jazzy
         ros-ament-cmake-export-definitions-jazzy
         ros-ament-cmake-export-dependencies-jazzy
         ros-ament-cmake-export-include-directories-jazzy
         ros-ament-cmake-export-interfaces-jazzy
         ros-ament-cmake-export-libraries-jazzy
         ros-ament-cmake-export-link-flags-jazzy
         ros-ament-cmake-export-targets-jazzy
         ros-ament-cmake-gen-version-h-jazzy
         ros-ament-cmake-libraries-jazzy
         ros-ament-cmake-python-jazzy
         ros-ament-cmake-target-dependencies-jazzy
         ros-ament-cmake-test-jazzy
         ros-ament-cmake-version-jazzy)
   #:synopsis "Entry-point package for the ament_cmake build system"
   #:description
   "@code{ament_cmake} is the meta-package every ament_cmake-based ROS 2
package depends on.  It pulls in the full set of ament_cmake_* helpers."))

;;;
;;; ament_index — package discovery at runtime.
;;;

(define %ament-index-repo "https://github.com/ament/ament_index")
(define %ament-index-commit "2ccdcb8fd19a364fc793273b5793459207a440b9")
(define %ament-index-hash
  (base32 "0xvc0rkvazvkn1ab93zmgzzqhf7dy209z94hdb360qnwmjbvgxgf"))
(define %ament-index-version "1.8.4")

(define-public ros-ament-index-python-jazzy
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "ament_index_python"
   #:version %ament-index-version
   #:repo %ament-index-repo
   #:commit %ament-index-commit
   #:hash %ament-index-hash
   #:module-subdir "ament_index_python"
   #:home-page "https://github.com/ament/ament_index"
   #:synopsis "Python API for the ROS 2 ament resource index"
   #:description
   "@code{ament_index_python} reads the AMENT resource index installed by
ament_cmake-based ROS 2 packages, exposing it through a Python API used
by tools like @code{ros2cli} and @code{rclpy}."))

(define-public ros-ament-index-cpp-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "ament_index_cpp"
   #:version %ament-index-version
   #:repo %ament-index-repo
   #:commit %ament-index-commit
   #:hash %ament-index-hash
   #:module-subdir "ament_index_cpp"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-gen-version-h-jazzy)
   #:home-page "https://github.com/ament/ament_index"
   #:synopsis "C++ API for the ROS 2 ament resource index"
   #:description
   "@code{ament_index_cpp} reads the AMENT resource index installed by
ament_cmake-based ROS 2 packages, exposing it through a C++ API used by
@code{rcl} and other client libraries."))

;;;
;;; ament_cmake_ros — adds ROS-specific test fixtures on top of ament_cmake.
;;;

(define %ament-cmake-ros-repo "https://github.com/ros2/ament_cmake_ros")
(define %ament-cmake-ros-commit "5b77a227b940a25be5224d78d37591c8baccd756")
(define %ament-cmake-ros-hash
  (base32 "0j52j3pjjr1lyzndgzrsms66hlgqkxa77wl3kwy2vqpy08n1p05l"))
(define %ament-cmake-ros-version "0.12.2")

(define-public ros-domain-coordinator-jazzy
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "domain_coordinator"
   #:version %ament-cmake-ros-version
   #:repo %ament-cmake-ros-repo
   #:commit %ament-cmake-ros-commit
   #:hash %ament-cmake-ros-hash
   #:module-subdir "domain_coordinator"
   #:home-page "https://github.com/ros2/ament_cmake_ros"
   #:synopsis "ROS 2 helper for coordinating DDS domain IDs in tests"
   #:description
   "@code{domain_coordinator} is a small Python helper used by ROS 2 test
suites to allocate non-overlapping DDS domain IDs across parallel test
runs."))

(define-public ros-ament-cmake-ros-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "ament_cmake_ros"
   #:version %ament-cmake-ros-version
   #:repo %ament-cmake-ros-repo
   #:commit %ament-cmake-ros-commit
   #:hash %ament-cmake-ros-hash
   #:module-subdir "ament_cmake_ros"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-gtest-jazzy
                             ros-ament-cmake-gmock-jazzy
                             ros-ament-cmake-pytest-jazzy
                             ros-domain-coordinator-jazzy)
   #:home-page "https://github.com/ros2/ament_cmake_ros"
   #:synopsis "ament_cmake helpers for ROS 2-specific test fixtures"
   #:description
   "@code{ament_cmake_ros} layers ROS 2-specific helpers (notably DDS
domain coordination via @code{domain_coordinator}) on top of the generic
ament_cmake test helpers."))

;;;
;;; Tier 3a — core C/C++ libraries.
;;;

(define-public ros-rcutils-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rcutils"
   #:version "6.7.7"
   #:repo "https://github.com/ros2/rcutils"
   #:commit "10ae877bb83c09555b6006b17794477376779a7b"
   #:hash (base32 "0vrirjz78ivq35h5ajv22zs1m7ynvnii1ng0p9qhf5dhcjcm0cy1")
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy)
   #:extra-native-inputs (list python-empy)
   #:home-page "https://github.com/ros2/rcutils"
   #:license (list license:asl2.0
                   license:bsd-2)       ;stdatomic.h, from FreeBSD
   #:synopsis "ROS 2 C-language utility library"
   #:description
   "@code{rcutils} provides logging, allocator abstractions, string
manipulation, time helpers, and other low-level C utilities used by the
ROS 2 client support library (@code{rcl}) and the rosidl runtime."))

(define-public ros-rcpputils-jazzy
  ;; package.xml declares: Apache License 2.0 | BSD-3-Clause
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rcpputils"
   #:version "2.11.4"
   #:repo "https://github.com/ros2/rcpputils"
   #:commit "67590324311ce4c60fef774205d55c93fe3cf1b6"
   #:hash (base32 "1273srwjp1hm676zknv42mw2pqiyhpsdicym5h0mj6nzwfj07lxn")
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-gen-version-h-jazzy
                             ros-rcutils-jazzy)
   #:home-page "https://github.com/ros2/rcpputils"
   #:synopsis "ROS 2 C++ utility library"
   #:description
   "@code{rcpputils} is the C++ companion to @code{rcutils}, providing
filesystem helpers, thread-safety primitives, version macros, and other
C++ utilities used throughout the ROS 2 stack.")
   (list license:asl2.0
         license:bsd-3
         license:cc0)))                 ;tl_expected/expected.hpp

;;;
;;; rosidl — interface generation framework.  All sub-packages share a
;;; common source archive (ros2/rosidl).
;;;

(define %rosidl-repo "https://github.com/ros2/rosidl")
(define %rosidl-commit "74d03fe78bcd275d05813bd11477b5e152ab61c7")
(define %rosidl-hash
  (base32 "0pmz9rc52drjz0dd65qw1d64bgbbng0y761iryyb14jwwjx2ydg1"))
(define %rosidl-version "4.6.11")

(define* (rosidl-cmake-subpkg ros-name #:key
                              (propagated-inputs '())
                              (extra-inputs '())
                              (extra-native-inputs '())
                              synopsis description)
  "Helper for cmake-built sub-packages of ros2/rosidl (jazzy)."
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name ros-name
   #:version %rosidl-version
   #:repo %rosidl-repo
   #:commit %rosidl-commit
   #:hash %rosidl-hash
   #:module-subdir ros-name
   #:propagated-inputs propagated-inputs
   #:extra-inputs extra-inputs
   #:extra-native-inputs extra-native-inputs
   #:home-page "https://github.com/ros2/rosidl"
   #:synopsis synopsis
   #:description description))

(define* (rosidl-python-subpkg ros-name #:key
                               (propagated-inputs '())
                               (extra-native-inputs '())
                               synopsis description)
  "Helper for pure-python sub-packages of ros2/rosidl (jazzy)."
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name ros-name
   #:version %rosidl-version
   #:repo %rosidl-repo
   #:commit %rosidl-commit
   #:hash %rosidl-hash
   #:module-subdir ros-name
   #:propagated-inputs propagated-inputs
   #:extra-native-inputs extra-native-inputs
   #:home-page "https://github.com/ros2/rosidl"
   #:synopsis synopsis
   #:description description))

;;; rosidl Tier A: small C/C++ runtime leaves.

(define-public ros-rosidl-typesupport-interface-jazzy
  (rosidl-cmake-subpkg
   "rosidl_typesupport_interface"
   #:propagated-inputs (list ros-ament-cmake-jazzy)
   #:synopsis "Interface header for the rosidl typesupport ABI"
   #:description
   "Header-only interface library defining the C ABI shared between
generated rosidl typesupport implementations and their consumers."))

(define-public ros-rosidl-runtime-c-jazzy
  (rosidl-cmake-subpkg
   "rosidl_runtime_c"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-rcutils-jazzy
                             ros-rosidl-typesupport-interface-jazzy)
   #:synopsis "ROS 2 rosidl C runtime support library"
   #:description
   "Runtime support library for ROS 2 message types in C: type
descriptions, primitives sequence functions, message and service type
support helpers."))

(define-public ros-rosidl-runtime-cpp-jazzy
  (rosidl-cmake-subpkg
   "rosidl_runtime_cpp"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-rosidl-runtime-c-jazzy)
   #:synopsis "ROS 2 rosidl C++ runtime support library"
   #:description
   "Header-only C++ runtime support for ROS 2 generated message types:
traits, bounded sequences and strings, message initializers."))

;;; rosidl Tier B: Python tooling.

(define-public ros-rosidl-cli-jazzy
  (rosidl-python-subpkg
   "rosidl_cli"
   #:propagated-inputs (list python-argcomplete
                             python-importlib-metadata
                             python-pyyaml)
   #:synopsis "Command-line entry points for rosidl tooling"
   #:description
   "@code{rosidl_cli} is the @code{rosidl} command-line dispatcher used
to invoke language-specific generators (C, C++, Python, ...) and the
@code{translate} sub-command for converting between IDL formats."))

;; rosidl_adapter and rosidl_parser ship a CMakeLists.txt and install
;; their Python code via ament_cmake_python — they are not pure-Python
;; setuptools packages.
(define-public ros-rosidl-adapter-jazzy
  (rosidl-cmake-subpkg
   "rosidl_adapter"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             python-empy
                             ros-rosidl-cli-jazzy)
   #:synopsis "Translate ROS-style .msg/.srv/.action files into IDL"
   #:description
   "@code{rosidl_adapter} converts the ROS @file{.msg}, @file{.srv}, and
@file{.action} interface definition formats into the OMG IDL files
consumed by the rest of the rosidl pipeline."))

(define-public ros-rosidl-parser-jazzy
  (rosidl-cmake-subpkg
   "rosidl_parser"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             python-lark
                             ros-rosidl-adapter-jazzy)
   #:synopsis "Parser for OMG IDL used by ROS 2 rosidl"
   #:description
   "@code{rosidl_parser} parses OMG IDL files into a structured
representation that the rosidl generators consume to emit
language-specific bindings."))

(define-public ros-rosidl-pycommon-jazzy
  (rosidl-python-subpkg
   "rosidl_pycommon"
   #:propagated-inputs (list ros-rosidl-parser-jazzy)
   #:synopsis "Common Python utilities shared by rosidl generators"
   #:description
   "Helper module providing path resolution, file generation, and CMake
import-file writing utilities used by the rosidl C/C++/Python generators."))

(define-public ros-rosidl-cmake-jazzy
  (rosidl-cmake-subpkg
   "rosidl_cmake"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-rosidl-pycommon-jazzy)
   #:synopsis "CMake macros and templates for the rosidl pipeline"
   #:description
   "@code{rosidl_cmake} provides the CMake macros that drive the rosidl
generation pipeline from interface (.msg/.srv/.action) source files,
including @code{rosidl_generate_interfaces} and the templates used by
language-specific generator packages."))

;;; rosidl Tier C: code generators and introspection typesupport.

(define-public ros-rosidl-generator-type-description-jazzy
  (rosidl-cmake-subpkg
   "rosidl_generator_type_description"
   #:propagated-inputs (list ros-ament-cmake-python-jazzy
                             ros-ament-cmake-ros-jazzy
                             ros-rosidl-cli-jazzy
                             ros-rosidl-parser-jazzy
                             ros-rosidl-pycommon-jazzy)
   #:synopsis "Generate type description hashes for ROS 2 interfaces"
   #:description
   "Computes type-hash and type-description metadata for ROS 2 interface
packages.  Used by other generators (C, C++) to embed stable type IDs."))

(define-public ros-rosidl-generator-c-jazzy
  (rosidl-cmake-subpkg
   "rosidl_generator_c"
   #:propagated-inputs (list ros-ament-cmake-python-jazzy
                             ros-ament-cmake-ros-jazzy
                             ros-rcutils-jazzy
                             ros-rosidl-cmake-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-typesupport-interface-jazzy
                             ros-rosidl-generator-type-description-jazzy)
   #:synopsis "C code generator for ROS 2 interface packages"
   #:description
   "Generates C structs, message-init/destroy functions, and the C
typesupport glue for ROS 2 messages, services, and actions."))

(define-public ros-rosidl-generator-cpp-jazzy
  (rosidl-cmake-subpkg
   "rosidl_generator_cpp"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-rosidl-cmake-jazzy
                             ros-rosidl-runtime-cpp-jazzy
                             ros-rosidl-generator-type-description-jazzy)
   #:synopsis "C++ code generator for ROS 2 interface packages"
   #:description
   "Generates C++ message classes for ROS 2 messages, services, and
actions, on top of the C generator's output."))

(define-public ros-rosidl-typesupport-introspection-c-jazzy
  (rosidl-cmake-subpkg
   "rosidl_typesupport_introspection_c"
   #:propagated-inputs (list ros-ament-cmake-python-jazzy
                             ros-ament-cmake-ros-jazzy
                             ros-rosidl-cmake-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-typesupport-interface-jazzy
                             ros-rosidl-generator-c-jazzy)
   #:synopsis "Runtime introspection typesupport (C) for ROS 2 messages"
   #:description
   "Generates C type-introspection metadata used by middlewares such as
@code{rmw_cyclonedds_cpp} to (de)serialize ROS 2 messages without
language-binding-specific typesupport."))

(define-public ros-rosidl-typesupport-introspection-cpp-jazzy
  (rosidl-cmake-subpkg
   "rosidl_typesupport_introspection_cpp"
   #:propagated-inputs (list ros-ament-cmake-python-jazzy
                             ros-ament-cmake-ros-jazzy
                             ros-rosidl-cmake-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-runtime-cpp-jazzy
                             ros-rosidl-typesupport-interface-jazzy
                             ros-rosidl-generator-cpp-jazzy
                             ros-rosidl-typesupport-introspection-c-jazzy)
   #:synopsis "Runtime introspection typesupport (C++) for ROS 2 messages"
   #:description
   "C++ counterpart to @code{rosidl_typesupport_introspection_c}."))

(define-public ros-rosidl-dynamic-typesupport-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rosidl_dynamic_typesupport"
   #:version "0.1.2"
   #:repo "https://github.com/ros2/rosidl_dynamic_typesupport"
   #:commit "cb8c54d12c678daa70410bb0626ed8626f561e45"
   #:hash (base32 "0m8bsr9vbjkxiik4ylmyknmph4vx0yxda5wnzj24kxiy1yyy7a50")
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-rcutils-jazzy
                             ros-rosidl-runtime-c-jazzy)
   #:home-page "https://github.com/ros2/rosidl_dynamic_typesupport"
   #:synopsis "Dynamic (runtime-built) typesupport for ROS 2 messages"
   #:description
   "Provides the C ABI used by ROS 2 middlewares to handle messages whose
type description is only known at runtime (deferred / dynamic types)."))

;;;
;;; rmw — middleware abstraction layer.
;;;

(define-public ros-rmw-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rmw"
   #:version "7.3.4"
   #:repo "https://github.com/ros2/rmw"
   #:commit "8cb94a87cf3f4049abe2d563af893517bf336930"
   #:hash (base32 "0ikawks3d20q6z6frfgf92ijlmn7s36cpbr45jjf5jn566i6cy24")
   #:module-subdir "rmw"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-version-jazzy
                             ros-rcutils-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-dynamic-typesupport-jazzy)
   #:home-page "https://github.com/ros2/rmw"
   #:synopsis "ROS 2 middleware abstraction interface"
   #:description
   "@code{rmw} defines the C ABI shared between the ROS 2 client support
library (@code{rcl}) and the underlying DDS-based middleware
implementations.  Concrete middleware bindings such as
@code{rmw_cyclonedds_cpp} implement this interface."))

;;;
;;; rosidl_typesupport — generic typesupport implementations.
;;;

(define %rosidl-typesupport-repo "https://github.com/ros2/rosidl_typesupport")
(define %rosidl-typesupport-commit
  "9fcbb58b797b35a69dcc8ba111049a08eaa4aba1")
(define %rosidl-typesupport-hash
  (base32 "1hlqxhm632sxwg5mlg1fvw2g722lsyx7bbfhx4qsy8gsp4yxgkh5"))
(define %rosidl-typesupport-version "3.2.3")

(define-public ros-rosidl-typesupport-c-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rosidl_typesupport_c"
   #:version %rosidl-typesupport-version
   #:repo %rosidl-typesupport-repo
   #:commit %rosidl-typesupport-commit
   #:hash %rosidl-typesupport-hash
   #:module-subdir "rosidl_typesupport_c"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-rcutils-jazzy
                             ros-rcpputils-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-typesupport-interface-jazzy
                             ros-rosidl-typesupport-introspection-c-jazzy)
   #:home-page "https://github.com/ros2/rosidl_typesupport"
   #:synopsis "Generic C typesupport for ROS 2 messages"
   #:description
   "Multiplexes between concrete C typesupport implementations
(introspection, fastrtps, ...) at runtime via the AMENT resource index."))

(define-public ros-rosidl-typesupport-cpp-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rosidl_typesupport_cpp"
   #:version %rosidl-typesupport-version
   #:repo %rosidl-typesupport-repo
   #:commit %rosidl-typesupport-commit
   #:hash %rosidl-typesupport-hash
   #:module-subdir "rosidl_typesupport_cpp"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-rcutils-jazzy
                             ros-rcpputils-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-typesupport-c-jazzy
                             ros-rosidl-typesupport-introspection-cpp-jazzy)
   #:home-page "https://github.com/ros2/rosidl_typesupport"
   #:synopsis "Generic C++ typesupport for ROS 2 messages"
   #:description
   "C++ counterpart to @code{rosidl_typesupport_c}."))

;;;
;;; rosidl_core / rosidl_defaults — meta-packages declaring which
;;; generators and typesupports a ROS 2 distribution provides.  Their
;;; -extras.cmake files use ament_index_get_resources to discover
;;; installed implementations dynamically, so missing optional pieces
;;; (e.g. fastrtps, generator_py) are silently skipped.
;;;

(define %rosidl-core-repo "https://github.com/ros2/rosidl_core")
(define %rosidl-core-commit "c6eb22b0e77cf57b19e9c6ffd114a00749404215")
(define %rosidl-core-hash
  (base32 "0xv2xv13y30q4cai72fs946zh0al8902i5mmjr7jalf37ifd3lw3"))
(define %rosidl-core-version "0.2.1")

;;;
;;; Python-side rosidl generator (must come before rosidl_core_generators
;;; because the latter's propagated-inputs reference it).
;;;

(define-public ros-python-cmake-module-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "python_cmake_module"
   #:version "0.11.1"
   #:repo "https://github.com/ros2/python_cmake_module"
   #:commit "25a28a647061476c78dd6d46eeac87a9bc5db888"
   #:hash (base32 "0ylywl19rzl5ln7q6lwwakk0c3506r4sk50zwnlrdyvssga9wp1a")
   #:propagated-inputs (list ros-ament-cmake-jazzy)
   #:home-page "https://github.com/ros2/python_cmake_module"
   #:synopsis "CMake helpers for finding Python in ROS 2 packages"
   #:description
   "Provides @code{find_package(python_cmake_module)}, a small wrapper
that locates a usable Python 3 development environment for cmake-based
ROS 2 packages that ship Python extensions."))

(define-public ros-rpyutils-jazzy
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "rpyutils"
   #:version "0.4.2"
   #:repo "https://github.com/ros2/rpyutils"
   #:commit "973dbcc0a0a18299d840d089e47372d569264c31"
   #:hash (base32 "0h3i9pv3p06ys7rrb4pjcxsx21x1ci35vkxd11kqnhmazvhrhv6m")
   #:home-page "https://github.com/ros2/rpyutils"
   #:synopsis "Common Python utilities for ROS 2 Python packages"
   #:description
   "Small collection of Python helpers used by @code{rclpy} and other
Python ROS 2 packages: dynamic library loading, attribute import."))

(define-public ros-rosidl-generator-py-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rosidl_generator_py"
   #:version "0.22.2"
   #:repo "https://github.com/ros2/rosidl_python"
   #:commit "fe4e01f2007d3451bf73c0cb334b96a7de759ef2"
   #:hash (base32 "1vlkd0yqsx3p1q82m467j6gm57whk7dql0svn27brhsi4g4ysv8g")
   #:module-subdir "rosidl_generator_py"
   ;; rmw is build_export_depend upstream: rosidl_generator_py's
   ;; ament_cmake_export_dependencies-extras.cmake calls find_package(rmw)
   ;; at consumer build time.
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-ament-index-python-jazzy
                             ros-python-cmake-module-jazzy
                             ros-rmw-jazzy
                             ros-rosidl-cli-jazzy
                             ros-rosidl-cmake-jazzy
                             ros-rosidl-generator-c-jazzy
                             ros-rosidl-parser-jazzy
                             ros-rosidl-pycommon-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-typesupport-c-jazzy
                             ros-rosidl-typesupport-interface-jazzy
                             ros-rpyutils-jazzy
                             python-numpy)
   #:home-page "https://github.com/ros2/rosidl_python"
   #:synopsis "Python code generator for ROS 2 interface packages"
   #:description
   "Generates Python message classes and (de)serialisation glue from
ROS 2 @file{.msg}, @file{.srv}, and @file{.action} files.  Used by
interface packages whose buildtool_depend list includes
@code{rosidl_default_generators}."))

(define-public ros-rosidl-runtime-py-jazzy
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "rosidl_runtime_py"
   #:version "0.13.3"
   #:repo "https://github.com/ros2/rosidl_runtime_py"
   #:commit "819e5c9c33b8f1986b1dcd6c9c792d95f8e9f486"
   #:hash (base32 "1zw0nymxj1n9lp92115zn6npdn1p6ifi4gn7sf78rqhnj56n11iw")
   ;; Upstream package.xml under-declares ament_index_python; the code
   ;; imports it unconditionally at module load time.
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-rosidl-parser-jazzy
                             python-numpy
                             python-pyyaml)
   #:home-page "https://github.com/ros2/rosidl_runtime_py"
   #:synopsis "Runtime Python utilities for rosidl message manipulation"
   #:description
   "Python helpers for introspecting and manipulating ROS 2 messages
at runtime: YAML (de)serialization, dict conversion, field walking.
Used by @code{ros2topic}, @code{ros2interface}, and friends to
pretty-print messages."))

(define-public ros-rosidl-core-generators-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rosidl_core_generators"
   #:version %rosidl-core-version
   #:repo %rosidl-core-repo
   #:commit %rosidl-core-commit
   #:hash %rosidl-core-hash
   #:module-subdir "rosidl_core_generators"
   ;; rosidl_generator_py is a buildtool_export_depend of
   ;; rosidl_core_generators upstream; propagate it so interface packages
   ;; get Python bindings generated in addition to C/C++.
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-rosidl-cmake-jazzy
                             ros-rosidl-generator-c-jazzy
                             ros-rosidl-generator-cpp-jazzy
                             ros-rosidl-generator-py-jazzy
                             ros-rosidl-typesupport-c-jazzy
                             ros-rosidl-typesupport-cpp-jazzy
                             ros-rosidl-typesupport-introspection-c-jazzy
                             ros-rosidl-typesupport-introspection-cpp-jazzy)
   #:home-page "https://github.com/ros2/rosidl_core"
   #:synopsis "Meta-package declaring core ROS 2 rosidl generators"
   #:description
   "Pulls in the C and C++ rosidl generators and typesupports that any
ROS 2 distribution must provide.  Optional generators (Python, Rust,
Fast DDS) are discovered at consumer build time via the AMENT resource
index and are silently skipped if absent."))

(define-public ros-rosidl-core-runtime-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rosidl_core_runtime"
   #:version %rosidl-core-version
   #:repo %rosidl-core-repo
   #:commit %rosidl-core-commit
   #:hash %rosidl-core-hash
   #:module-subdir "rosidl_core_runtime"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-runtime-cpp-jazzy
                             ros-rosidl-typesupport-c-jazzy
                             ros-rosidl-typesupport-cpp-jazzy
                             ros-rosidl-typesupport-introspection-c-jazzy
                             ros-rosidl-typesupport-introspection-cpp-jazzy)
   #:home-page "https://github.com/ros2/rosidl_core"
   #:synopsis "Meta-package declaring core ROS 2 rosidl runtime support"
   #:description
   "Runtime counterpart to @code{rosidl_core_generators}: pulls in the
C/C++ rosidl runtime and typesupport libraries used at message
serialization time."))

(define %rosidl-defaults-repo "https://github.com/ros2/rosidl_defaults")
(define %rosidl-defaults-commit
  "9749b5919add7e5960cd931ec547d45f06bd0025")
(define %rosidl-defaults-hash
  (base32 "0vcqp8z91mnc2gc7fdr6r53p2sjz55ydpgz1sar08sqvfa85r4ss"))
(define %rosidl-defaults-version "1.6.1")

(define-public ros-rosidl-default-generators-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rosidl_default_generators"
   #:version %rosidl-defaults-version
   #:repo %rosidl-defaults-repo
   #:commit %rosidl-defaults-commit
   #:hash %rosidl-defaults-hash
   #:module-subdir "rosidl_default_generators"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-rosidl-core-generators-jazzy)
   #:home-page "https://github.com/ros2/rosidl_defaults"
   #:synopsis "Meta-package: default rosidl generators for ROS 2"
   #:description
   "Adds @code{action_msgs} and @code{service_msgs} on top of
@code{rosidl_core_generators}, allowing interface packages to declare a
single buildtool dependency that brings in everything needed to generate
messages, services, and actions."))

(define-public ros-rosidl-default-runtime-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rosidl_default_runtime"
   #:version %rosidl-defaults-version
   #:repo %rosidl-defaults-repo
   #:commit %rosidl-defaults-commit
   #:hash %rosidl-defaults-hash
   #:module-subdir "rosidl_default_runtime"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-rosidl-core-runtime-jazzy)
   #:home-page "https://github.com/ros2/rosidl_defaults"
   #:synopsis "Meta-package: default rosidl runtime support for ROS 2"
   #:description
   "Runtime counterpart to @code{rosidl_default_generators}."))

;;;
;;; Interface packages — first real users of the rosidl pipeline.
;;;
;;; The rcl_interfaces monorepo hosts most of the base messages; std_msgs
;;; lives in common_interfaces; unique_identifier_msgs has its own repo.

(define %rcl-interfaces-repo "https://github.com/ros2/rcl_interfaces")
(define %rcl-interfaces-commit "7aa3caf43377ea6ad615bc1040832e2c7566bfbe")
(define %rcl-interfaces-hash
  (base32 "0plaq5hx8zprf93hd96ijy4bgd1c0n915vyzshs675aywf3z2x96"))
(define %rcl-interfaces-version "2.0.4")

(define* (rcl-interfaces-msg ros-name #:key
                             (message-deps '())
                             synopsis description)
  "Helper for sub-packages of ros2/rcl_interfaces (jazzy)."
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name ros-name
   #:version %rcl-interfaces-version
   #:repo %rcl-interfaces-repo
   #:commit %rcl-interfaces-commit
   #:hash %rcl-interfaces-hash
   #:module-subdir ros-name
   #:message-deps (cons ros-rosidl-default-runtime-jazzy
                        (cons ros-rosidl-default-generators-jazzy
                              message-deps))
   #:home-page "https://github.com/ros2/rcl_interfaces"
   #:synopsis synopsis
   #:description description))

(define-public ros-builtin-interfaces-jazzy
  (rcl-interfaces-msg
   "builtin_interfaces"
   #:synopsis "Built-in primitive interfaces (Time, Duration) for ROS 2"
   #:description
   "@code{builtin_interfaces} provides the @code{Time} and
@code{Duration} message types used throughout ROS 2."))

(define-public ros-service-msgs-jazzy
  (rcl-interfaces-msg
   "service_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy)
   #:synopsis "Service-related metadata message types for ROS 2"
   #:description
   "@code{service_msgs} provides @code{ServiceEventInfo} and related
metadata types used by ROS 2 service introspection."))

(define-public ros-type-description-interfaces-jazzy
  (rcl-interfaces-msg
   "type_description_interfaces"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-service-msgs-jazzy)
   #:synopsis "Type description interfaces for ROS 2"
   #:description
   "Provides @code{TypeDescription}, @code{TypeSource}, and the
@code{GetTypeDescription} service used by ROS 2 type introspection."))

(define-public ros-rcl-interfaces-jazzy
  (rcl-interfaces-msg
   "rcl_interfaces"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-service-msgs-jazzy)
   #:synopsis "rcl-level message and service definitions"
   #:description
   "Interfaces consumed directly by @code{rcl}: parameter
descriptors, log messages, list-parameters service definitions, etc."))

(define-public ros-rosgraph-msgs-jazzy
  (rcl-interfaces-msg
   "rosgraph_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-rcl-interfaces-jazzy)
   #:synopsis "ROS computation graph message types"
   #:description
   "Messages such as @code{Clock} used by tools that interact with the
ROS computation graph."))

(define-public ros-statistics-msgs-jazzy
  (rcl-interfaces-msg
   "statistics_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy)
   #:synopsis "Statistics message types for ROS 2 monitoring"
   #:description
   "Message types used by @code{libstatistics_collector} to publish
runtime metrics from ROS 2 nodes."))

(define-public ros-lifecycle-msgs-jazzy
  (rcl-interfaces-msg
   "lifecycle_msgs"
   ;; lifecycle_msgs declares services (e.g. ChangeState), so service_msgs
   ;; must be available at code-generation time.  Upstream's package.xml
   ;; under-declares this — it relies on rosidl_default_generators
   ;; transitively providing it.
   #:message-deps (list ros-service-msgs-jazzy)
   #:synopsis "Lifecycle node state and transition messages"
   #:description
   "Message and service definitions used by ROS 2 managed (lifecycle)
nodes."))

(define-public ros-unique-identifier-msgs-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name "unique_identifier_msgs"
   #:version "2.5.1"
   #:repo "https://github.com/ros2/unique_identifier_msgs"
   #:commit "901599ee92c2ee949f42a5c5d821c92b3e515d69"
   #:hash (base32 "054ni7lby2zbfzwgf0hjwgqba2r6n5jsak4akbra55nvzzjygyc1")
   #:message-deps (list ros-rosidl-default-generators-jazzy
                        ros-rosidl-default-runtime-jazzy)
   #:home-page "https://github.com/ros2/unique_identifier_msgs"
   #:synopsis "Unique identifier (UUID) message types for ROS 2"
   #:description
   "Provides the @code{UUID} message used by ROS 2 actions and other
APIs that need stable globally unique identifiers.")
   license:bsd-3))

(define-public ros-action-msgs-jazzy
  (rcl-interfaces-msg
   "action_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-service-msgs-jazzy
                        ros-unique-identifier-msgs-jazzy)
   #:synopsis "Generic action server / client message types"
   #:description
   "Generic messages and services used by ROS 2 action server and
client implementations: goal info, goal status, cancel goal."))

;;;
;;; ros2/common_interfaces — std_msgs (Phase 1) plus the larger
;;; common-interface message families that ros_base needs (Phase 2).
;;;

(define %common-interfaces-repo "https://github.com/ros2/common_interfaces")
(define %common-interfaces-commit "a941f14bb318d8d904505ed935ccbb97f24a70a4")
(define %common-interfaces-hash
  (base32 "156hl1z4j3ic63q3d6km1hys612qcw2mzf432dy41swa8xajj9m9"))
(define %common-interfaces-version "5.3.8")

(define* (common-interfaces-msg ros-name #:key
                                (message-deps '())
                                synopsis description)
  "Helper for sub-packages of ros2/common_interfaces (jazzy)."
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name ros-name
   #:version %common-interfaces-version
   #:repo %common-interfaces-repo
   #:commit %common-interfaces-commit
   #:hash %common-interfaces-hash
   #:module-subdir ros-name
   #:message-deps (cons ros-rosidl-default-runtime-jazzy
                        (cons ros-rosidl-default-generators-jazzy
                              message-deps))
   #:home-page %common-interfaces-repo
   #:synopsis synopsis
   #:description description))

(define-public ros-std-msgs-jazzy
  (common-interfaces-msg
   "std_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy)
   #:synopsis "Standard primitive message types for ROS 2"
   #:description
   "Standard messages: @code{String}, @code{Bool}, @code{Int32},
@code{Float64}, @code{Header}, etc.  These are the most commonly used
message types in ROS 2 demonstration code."))

(define-public ros-std-srvs-jazzy
  (common-interfaces-msg
   "std_srvs"
   #:message-deps (list ros-service-msgs-jazzy)
   #:synopsis "Standard primitive service types for ROS 2"
   #:description
   "Standard services: @code{Empty}, @code{SetBool}, @code{Trigger}.
The minimal service set ROS 2 nodes use for simple control APIs."))

(define-public ros-geometry-msgs-jazzy
  (common-interfaces-msg
   "geometry_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-std-msgs-jazzy)
   #:synopsis "Geometric primitive messages for ROS 2"
   #:description
   "Vector, Point, Quaternion, Pose, Twist, Wrench, Transform and the
stamped/covariance variants used by tf2 and most navigation stacks."))

(define-public ros-actionlib-msgs-jazzy
  (common-interfaces-msg
   "actionlib_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-std-msgs-jazzy)
   #:synopsis "Legacy actionlib message types"
   #:description
   "Legacy message types from ROS 1 actionlib, kept for compatibility
with ports that haven't migrated to the new ROS 2 actions API."))

(define-public ros-shape-msgs-jazzy
  (common-interfaces-msg
   "shape_msgs"
   #:message-deps (list ros-geometry-msgs-jazzy
                        ros-std-msgs-jazzy)
   #:synopsis "Geometric shape messages for ROS 2"
   #:description
   "Plane, SolidPrimitive, Mesh, MeshTriangle — used by motion planners
and collision-checking libraries."))

(define-public ros-trajectory-msgs-jazzy
  (common-interfaces-msg
   "trajectory_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-geometry-msgs-jazzy
                        ros-std-msgs-jazzy)
   #:synopsis "Trajectory messages (joint and multi-DOF) for ROS 2"
   #:description
   "JointTrajectory, MultiDOFJointTrajectory and their @code{*Point}
companions, used by motion controllers and trajectory planners."))

(define-public ros-sensor-msgs-jazzy
  (with-license
  (common-interfaces-msg
   "sensor_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-geometry-msgs-jazzy
                        ros-service-msgs-jazzy
                        ros-std-msgs-jazzy)
   #:synopsis "Sensor message types (Image, IMU, LaserScan, ...) for ROS 2"
   #:description
   "The standard ROS 2 sensor messages: @code{Image}, @code{Imu},
@code{LaserScan}, @code{PointCloud2}, @code{CameraInfo}, @code{Joy},
plus a small set of services like @code{SetCameraInfo}.")
   (list license:asl2.0
         license:bsd-3)))               ;C++ headers of Willow Garage

(define-public ros-stereo-msgs-jazzy
  (common-interfaces-msg
   "stereo_msgs"
   #:message-deps (list ros-sensor-msgs-jazzy
                        ros-std-msgs-jazzy)
   #:synopsis "Stereo-vision messages for ROS 2"
   #:description
   "@code{DisparityImage} and the small set of stereo-vision-specific
messages used by stereo cameras."))

(define-public ros-nav-msgs-jazzy
  (common-interfaces-msg
   "nav_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-geometry-msgs-jazzy
                        ros-service-msgs-jazzy
                        ros-std-msgs-jazzy)
   #:synopsis "Navigation message types for ROS 2"
   #:description
   "@code{OccupancyGrid}, @code{Odometry}, @code{Path}, @code{MapMetaData},
plus the @code{GetMap} / @code{GetPlan} services used by navigation
stacks."))

(define-public ros-diagnostic-msgs-jazzy
  (common-interfaces-msg
   "diagnostic_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-service-msgs-jazzy
                        ros-std-msgs-jazzy)
   #:synopsis "Diagnostic message and service types for ROS 2"
   #:description
   "@code{DiagnosticStatus}, @code{DiagnosticArray}, @code{KeyValue},
plus the @code{AddDiagnostics} / @code{SelfTest} services used by
the @code{diagnostics} stack."))

(define-public ros-visualization-msgs-jazzy
  (common-interfaces-msg
   "visualization_msgs"
   #:message-deps (list ros-builtin-interfaces-jazzy
                        ros-geometry-msgs-jazzy
                        ros-sensor-msgs-jazzy
                        ros-service-msgs-jazzy
                        ros-std-msgs-jazzy)
   #:synopsis "Visualization message types (Marker, MarkerArray, ...) for ROS 2"
   #:description
   "@code{Marker}, @code{MarkerArray}, @code{InteractiveMarker} and
related types used by RViz and other visualization tools."))

;;;
;;; rmw_dds_common — shared helpers and common message types for DDS
;;; based rmw implementations.
;;;

(define-public ros-rmw-dds-common-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rmw_dds_common"
   #:version "3.1.1"
   #:repo "https://github.com/ros2/rmw_dds_common"
   #:commit "2e3ebf31850a8b05430fb44230ead2d566b8ff1d"
   #:hash (base32 "1fgjim663jhpp59xjkvynwfdalxv7cpk4d2bp7c33686789qck55")
   #:module-subdir "rmw_dds_common"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-rcutils-jazzy
                             ros-rcpputils-jazzy
                             ros-rmw-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-runtime-cpp-jazzy
                             ros-rosidl-default-generators-jazzy
                             ros-rosidl-default-runtime-jazzy)
   #:home-page "https://github.com/ros2/rmw_dds_common"
   #:synopsis "Common helpers and message types for DDS-based rmw"
   #:description
   "Provides @code{Gid}, @code{ParticipantEntitiesInfo}, and other shared
message types and C++ helpers used by every DDS-based @code{rmw}
implementation (Cyclone DDS, Fast DDS, ...)."))

;;;
;;; tracetools — instrumentation API used by rclcpp/rcl/rmw_*.
;;; Built with LTTng support disabled in Phase 1 (TRACETOOLS_DISABLED=ON).
;;;

(define-public ros-tracetools-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "tracetools"
   #:version "8.2.7"
   #:repo "https://github.com/ros2/ros2_tracing"
   #:commit "6db8041ca74bfe25b748ca194f3fa4048f9f2df7"
   #:hash (base32 "1vx8nw8rx0jifj5vh7pivbr9j503mxlcbvahf67xim0h9gxxzc5m")
   #:module-subdir "tracetools"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-gen-version-h-jazzy)
   #:extra-configure-flags
   #~(list "-DTRACETOOLS_DISABLED=ON")
   #:home-page "https://github.com/ros2/ros2_tracing"
   #:synopsis "ROS 2 instrumentation API (LTTng support disabled)"
   #:description
   "@code{tracetools} provides the C/C++ instrumentation API used by
@code{rclcpp}, @code{rcl}, and the rmw implementations to emit trace
events.  Built here with @code{TRACETOOLS_DISABLED=ON}, so the
tracepoints become no-ops and we avoid pulling in @code{lttng-ust}."))

;;;
;;; rmw_implementation_cmake — small CMake helper from the rmw repo.
;;;

(define-public ros-rmw-implementation-cmake-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rmw_implementation_cmake"
   #:version "7.3.4"
   #:repo "https://github.com/ros2/rmw"
   #:commit "8cb94a87cf3f4049abe2d563af893517bf336930"
   #:hash (base32 "0ikawks3d20q6z6frfgf92ijlmn7s36cpbr45jjf5jn566i6cy24")
   #:module-subdir "rmw_implementation_cmake"
   #:propagated-inputs (list ros-ament-cmake-jazzy ros-rmw-jazzy)
   #:home-page "https://github.com/ros2/rmw"
   #:synopsis "CMake helpers for selecting an rmw implementation"
   #:description
   "Provides @code{find_package(rmw_implementation_cmake)} hooks used by
@code{rmw_implementation} and downstream consumers to discover the
installed @code{rmw} bindings via the AMENT resource index."))

;;;
;;; rmw_cyclonedds_cpp — Cyclone DDS rmw binding.
;;;

(define-public ros-rmw-cyclonedds-cpp-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rmw_cyclonedds_cpp"
   #:version "2.2.4"
   #:repo "https://github.com/ros2/rmw_cyclonedds"
   #:commit "2659b2bf9b453bd40cf4e255da559256f388427e"
   #:hash (base32 "1msi9sq59dvwvzlxkxa1fm0lb96lk518jrcm0c1hlbfgsrkc7y3w")
   #:module-subdir "rmw_cyclonedds_cpp"
   ;; cyclonedds must be propagated, not just an input: rmw_cyclonedds_cpp's
   ;; exported -extras.cmake calls find_package(CycloneDDS) at consumer
   ;; build time (e.g. from rmw_implementation).
   #:propagated-inputs (list eclipse-cyclonedds
                             ros-ament-cmake-ros-jazzy
                             ros-rcutils-jazzy
                             ros-rcpputils-jazzy
                             ros-rmw-jazzy
                             ros-rmw-dds-common-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-typesupport-introspection-c-jazzy
                             ros-rosidl-typesupport-introspection-cpp-jazzy
                             ros-tracetools-jazzy)
   #:home-page "https://github.com/ros2/rmw_cyclonedds"
   #:synopsis "Eclipse Cyclone DDS implementation of the ROS 2 rmw API"
   #:description
   "@code{rmw_cyclonedds_cpp} implements the @code{rmw} C interface on
top of Eclipse Cyclone DDS.  This is the default DDS middleware in the
guix-systole ROS 2 Jazzy distribution; users select it by setting
@env{RMW_IMPLEMENTATION=rmw_cyclonedds_cpp}."))

;;;
;;; rmw_implementation — runtime dispatcher between installed rmw bindings.
;;;

(define-public ros-rmw-implementation-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rmw_implementation"
   #:version "2.15.8"
   #:repo "https://github.com/ros2/rmw_implementation"
   #:commit "dcee781a56a6f7e3da143d671607bb75a9a168a0"
   #:hash (base32 "1isjz69axxys7zqwrrjv9gy7a8wv8bjnbcnwb70c3xcjxq19kfcq")
   #:module-subdir "rmw_implementation"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-index-cpp-jazzy
                             ros-rcpputils-jazzy
                             ros-rcutils-jazzy
                             ros-rmw-jazzy
                             ros-rmw-implementation-cmake-jazzy
                             ros-rmw-cyclonedds-cpp-jazzy)
   #:home-page "https://github.com/ros2/rmw_implementation"
   #:synopsis "ROS 2 runtime dispatcher between rmw implementations"
   #:description
   "Resolves the @env{RMW_IMPLEMENTATION} environment variable to one of
the installed @code{rmw_*} libraries (Cyclone DDS, Fast DDS, ...) and
forwards every rmw call to it."))

;;;
;;; rcl tier — ROS 2 client support library and its prerequisites.
;;;

(define-public ros-libyaml-vendor-jazzy
  ;; package.xml declares: Apache License 2.0 | MIT
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "libyaml_vendor"
   #:version "1.6.4"
   #:repo "https://github.com/ros2/libyaml_vendor"
   #:commit "57b7deca1fa34ea95a6456c0cc08070c4ab389c2"
   #:hash (base32 "1cii4pkh8mfcf51gn9phb1hcjx4vdjnnk3s86hf0q1h0w6yflbzn")
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-vendor-package-jazzy
                             pkg-config
                             libyaml)
   #:home-page "https://github.com/ros2/libyaml_vendor"
   #:synopsis "Vendor wrapper around libyaml for ROS 2"
   #:description
   "Provides @code{find_package(libyaml_vendor)} that downstream ROS 2
packages use to depend on libyaml.  In guix-systole the system libyaml
is detected via pkg-config and re-used (no external project build).")
   (list license:asl2.0 license:expat)))

;;; rcl is a sub-package of the ros2/rcl monorepo.

(define %rcl-repo "https://github.com/ros2/rcl")
(define %rcl-commit "91a0deb9dcea5c05c9f5081c5306027af6b0e80c")
(define %rcl-hash
  (base32 "1zxzkqg237qq0gkgn51sgkg6k90w360y81rq3d8w1amnfpphyaj9"))
(define %rcl-version "9.2.12")

(define-public ros-rcl-yaml-param-parser-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rcl_yaml_param_parser"
   #:version %rcl-version
   #:repo %rcl-repo
   #:commit %rcl-commit
   #:hash %rcl-hash
   #:module-subdir "rcl_yaml_param_parser"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-gen-version-h-jazzy
                             ros-libyaml-vendor-jazzy
                             ros-rcutils-jazzy
                             ros-rmw-jazzy)
   #:home-page "https://github.com/ros2/rcl"
   #:synopsis "Parse ROS 2 parameter YAML files"
   #:description
   "C library used by @code{rcl} to parse parameter files
(@file{*.yaml}) at node initialisation time."))

;;; rcl_logging from ros2/rcl_logging.

(define %rcl-logging-repo "https://github.com/ros2/rcl_logging")
(define %rcl-logging-commit "727920c2592be6deb6983f0fe1b57cbc929cbb70")
(define %rcl-logging-hash
  (base32 "1s9j3641sw2mknnx41r8fv2d4bd8m8vsng945g3ghm5cdsqx2f4n"))
(define %rcl-logging-version "3.1.1")

(define-public ros-rcl-logging-interface-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rcl_logging_interface"
   #:version %rcl-logging-version
   #:repo %rcl-logging-repo
   #:commit %rcl-logging-commit
   #:hash %rcl-logging-hash
   #:module-subdir "rcl_logging_interface"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-rcutils-jazzy)
   #:home-page "https://github.com/ros2/rcl_logging"
   #:synopsis "Interface header for ROS 2 logging back-ends"
   #:description
   "Defines the C ABI shared between @code{rcl} and concrete logging
back-end implementations (@code{rcl_logging_noop},
@code{rcl_logging_spdlog}, ...)."))

(define-public ros-rcl-logging-noop-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rcl_logging_noop"
   #:version %rcl-logging-version
   #:repo %rcl-logging-repo
   #:commit %rcl-logging-commit
   #:hash %rcl-logging-hash
   #:module-subdir "rcl_logging_noop"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-rcl-logging-interface-jazzy
                             ros-rcutils-jazzy)
   #:extra-native-inputs (list python-empy)
   #:home-page "https://github.com/ros2/rcl_logging"
   #:synopsis "No-op logging back-end for ROS 2"
   #:description
   "@code{rcl_logging_noop} discards every log message it receives.
Kept for users who select it at build time; rcl is built with
@code{rcl_logging_spdlog}, Jazzy's default."))

;;; spdlog logging back-end (Jazzy's default for rcl).

(define-public ros-spdlog-vendor-jazzy
  ;; package.xml declares: Apache License 2.0 | MIT
  (with-license
   (make-ros2-ament-cmake-package
    #:distro jazzy-distro
    #:ros-name "spdlog_vendor"
    #:version "1.6.2"
    #:repo "https://github.com/ros2/spdlog_vendor"
    #:commit "cd399009a655b88a16b2a2c3a9cd0c9f64140d38"
    #:hash (base32 "17xq7lkrnsdmw3qn81yfrvyq8niw2v9v3w8629kjhzp4ikb72cwc")
    #:propagated-inputs (list ros-ament-cmake-jazzy
                              ros-ament-cmake-vendor-package-jazzy
                              spdlog)
    #:home-page "https://github.com/ros2/spdlog_vendor"
    #:synopsis "ROS 2 vendor wrapper around system spdlog"
    #:description
    "Thin shim that lets ROS 2 packages depend on @code{spdlog_vendor}
and find the spdlog library shipped by Guix; no external project is
built.")
   (list license:asl2.0 license:expat)))

(define-public ros-rcl-logging-spdlog-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rcl_logging_spdlog"
   #:version %rcl-logging-version
   #:repo %rcl-logging-repo
   #:commit %rcl-logging-commit
   #:hash %rcl-logging-hash
   #:module-subdir "rcl_logging_spdlog"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-rcl-logging-interface-jazzy
                             ros-rcpputils-jazzy
                             ros-rcutils-jazzy
                             ros-spdlog-vendor-jazzy
                             spdlog)
   #:home-page %rcl-logging-repo
   #:synopsis "spdlog logging back-end for ROS 2"
   #:description
   "@code{rcl_logging_spdlog} implements the rcl logging interface with
spdlog: node log messages also go to a file under @file{~/.ros/log}."))

(define-public ros-rcl-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rcl"
   #:version %rcl-version
   #:repo %rcl-repo
   #:commit %rcl-commit
   #:hash %rcl-hash
   #:module-subdir "rcl"
   #:extra-configure-flags
   #~(list "-DRCL_LOGGING_IMPLEMENTATION=rcl_logging_spdlog")
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-gen-version-h-jazzy
                             ros-libyaml-vendor-jazzy
                             ros-rcl-interfaces-jazzy
                             ros-rcl-logging-interface-jazzy
                             ros-rcl-logging-spdlog-jazzy
                             ros-rcl-yaml-param-parser-jazzy
                             ros-rcutils-jazzy
                             ros-rmw-jazzy
                             ros-rmw-implementation-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-service-msgs-jazzy
                             ros-tracetools-jazzy
                             ros-type-description-interfaces-jazzy)
   #:home-page "https://github.com/ros2/rcl"
   #:synopsis "ROS 2 client support library"
   #:description
   "@code{rcl} is the C client support library for ROS 2: it sits
between the higher-level client libraries (@code{rclcpp}, @code{rclpy})
and the @code{rmw} middleware abstraction.  Provides nodes, publishers,
subscribers, services, clients, timers, parameter handling and the main
event loop primitives.  Built with @code{rcl_logging_spdlog}, which also
writes node logs to @file{~/.ros/log}."))

(define-public ros-rcl-lifecycle-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rcl_lifecycle"
   #:version %rcl-version
   #:repo %rcl-repo
   #:commit %rcl-commit
   #:hash %rcl-hash
   #:module-subdir "rcl_lifecycle"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-gen-version-h-jazzy
                             ros-lifecycle-msgs-jazzy
                             ros-rcl-jazzy
                             ros-rcutils-jazzy
                             ros-rmw-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-tracetools-jazzy)
   #:home-page "https://github.com/ros2/rcl"
   #:synopsis "Lifecycle (managed-node) state machine for rcl"
   #:description
   "Implements the ROS 2 managed-node state machine on top of @code{rcl},
exposing it via @file{lifecycle_msgs} services."))

(define-public ros-rcl-action-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rcl_action"
   #:version %rcl-version
   #:repo %rcl-repo
   #:commit %rcl-commit
   #:hash %rcl-hash
   #:module-subdir "rcl_action"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-gen-version-h-jazzy
                             ros-action-msgs-jazzy
                             ros-rcl-jazzy
                             ros-rcutils-jazzy
                             ros-rmw-jazzy
                             ros-rosidl-runtime-c-jazzy)
   #:home-page "https://github.com/ros2/rcl"
   #:synopsis "Action (long-running RPC) support for rcl"
   #:description
   "Implements the ROS 2 action server and client primitives on top of
@code{rcl}, using @file{action_msgs} for goal/feedback/result delivery."))

;;;
;;; libstatistics_collector and rclcpp.
;;;

(define-public ros-libstatistics-collector-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "libstatistics_collector"
   #:version "1.7.4"
   #:repo "https://github.com/ros-tooling/libstatistics_collector"
   #:commit "150e1b0e1fbf920a97e4319f98eaf02be27fa892"
   #:hash (base32 "1q5n6fy857g1gm2pkdpkpgrsmgjz3v9kcd2qmb4ljiqxy2a03w2a")
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-builtin-interfaces-jazzy
                             ros-rcl-jazzy
                             ros-rcpputils-jazzy
                             ros-rmw-jazzy
                             ros-statistics-msgs-jazzy)
   #:home-page "https://github.com/ros-tooling/libstatistics_collector"
   #:synopsis "Collect runtime statistics for ROS 2 nodes"
   #:description
   "Library used by @code{rclcpp} to collect and publish runtime
metrics (message age, period, ...) using the @file{statistics_msgs}
message types."))

(define %rclcpp-repo "https://github.com/ros2/rclcpp")
(define %rclcpp-commit "c1144a10c533c7aefda67482a967ef2b6202c23c")
(define %rclcpp-hash
  (base32 "1qcfdb0q9fsmdhy6g6afx51cz5l7qgvlyvs4xk1jd9x44cicv57v"))
(define %rclcpp-version "28.1.24")

(define-public ros-rclcpp-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rclcpp"
   #:version %rclcpp-version
   #:repo %rclcpp-repo
   #:commit %rclcpp-commit
   #:hash %rclcpp-hash
   #:module-subdir "rclcpp"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-gen-version-h-jazzy
                             ros-ament-index-cpp-jazzy
                             ros-builtin-interfaces-jazzy
                             ros-libstatistics-collector-jazzy
                             ros-rcl-jazzy
                             ros-rcl-interfaces-jazzy
                             ros-rcl-logging-interface-jazzy
                             ros-rcl-yaml-param-parser-jazzy
                             ros-rcpputils-jazzy
                             ros-rcutils-jazzy
                             ros-rmw-jazzy
                             ros-rosgraph-msgs-jazzy
                             ros-rosidl-dynamic-typesupport-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-runtime-cpp-jazzy
                             ros-rosidl-typesupport-c-jazzy
                             ros-rosidl-typesupport-cpp-jazzy
                             ros-statistics-msgs-jazzy
                             ros-tracetools-jazzy)
   #:home-page "https://github.com/ros2/rclcpp"
   #:synopsis "ROS 2 C++ client library"
   #:description
   "@code{rclcpp} is the C++ ROS 2 client library: provides
@code{rclcpp::Node}, executors, publishers/subscribers, services,
clients, parameters, and the high-level RAII wrappers used by virtually
every C++ ROS 2 program."))

(define-public ros-rclcpp-lifecycle-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rclcpp_lifecycle"
   #:version %rclcpp-version
   #:repo %rclcpp-repo
   #:commit %rclcpp-commit
   #:hash %rclcpp-hash
   #:module-subdir "rclcpp_lifecycle"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-lifecycle-msgs-jazzy
                             ros-rcl-jazzy
                             ros-rcl-interfaces-jazzy
                             ros-rcl-lifecycle-jazzy
                             ros-rclcpp-jazzy
                             ros-rcutils-jazzy
                             ros-rmw-jazzy
                             ros-rosidl-typesupport-cpp-jazzy)
   #:home-page "https://github.com/ros2/rclcpp"
   #:synopsis "Lifecycle (managed) node helpers for rclcpp"
   #:description
   "C++ wrappers around @code{rcl_lifecycle} that expose the ROS 2
managed-node state machine through the @code{rclcpp_lifecycle::Node}
class."))

(define-public ros-rclcpp-action-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rclcpp_action"
   #:version %rclcpp-version
   #:repo %rclcpp-repo
   #:commit %rclcpp-commit
   #:hash %rclcpp-hash
   #:module-subdir "rclcpp_action"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-action-msgs-jazzy
                             ros-rcl-jazzy
                             ros-rcl-action-jazzy
                             ros-rclcpp-jazzy
                             ros-rcpputils-jazzy
                             ros-rosidl-runtime-c-jazzy)
   #:home-page "https://github.com/ros2/rclcpp"
   #:synopsis "C++ action server and client helpers for rclcpp"
   #:description
   "Higher-level wrappers around @code{rcl_action} for writing C++ ROS 2
action servers and clients."))

;;;
;;; Python helpers needed downstream (rclpy, interface Python generation).
;;; pybind11_vendor lives with rclpy since only rclpy uses it.
;;;

(define-public ros-pybind11-vendor-jazzy
  ;; package.xml declares: Apache License 2.0 | BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "pybind11_vendor"
   #:version "3.1.3"
   #:repo "https://github.com/ros2/pybind11_vendor"
   #:commit "f67c58969e6033c737f1bbd0edd1fe018fd1d9ad"
   #:hash (base32 "0zg8svvhcbjv7y8zh61pcglaghwq9lvmn258rm7xlh5yb17alr1m")
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-vendor-package-jazzy
                             pybind11)
   #:home-page "https://github.com/ros2/pybind11_vendor"
   #:synopsis "ROS 2 vendor wrapper around pybind11"
   #:description
   "Thin wrapper that lets ROS 2 packages depend on a known-good
@code{pybind11} version.  In guix-systole the upstream pybind11 is used
directly via @code{find_package(pybind11)}; no external project is
built.")
   (list license:asl2.0 license:bsd-3)))

;;;
;;; rclpy — Python client library.
;;;

(define-public ros-rclpy-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rclpy"
   #:version "7.1.13"
   #:repo "https://github.com/ros2/rclpy"
   #:commit "521012e60ba21319ef29141f8f521a0e072fe652"
   #:hash (base32 "0qqsppl79n922j48r7kk5fspkfl16r7kaj3d4cvxagbz7lf60pn7")
   #:module-subdir "rclpy"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-index-python-jazzy
                             ros-action-msgs-jazzy
                             ros-builtin-interfaces-jazzy
                             ros-lifecycle-msgs-jazzy
                             ros-pybind11-vendor-jazzy
                             ros-python-cmake-module-jazzy
                             ros-rcl-jazzy
                             ros-rcl-action-jazzy
                             ros-rcl-interfaces-jazzy
                             ros-rcl-lifecycle-jazzy
                             ros-rcl-logging-interface-jazzy
                             ros-rcl-yaml-param-parser-jazzy
                             ros-rcpputils-jazzy
                             ros-rcutils-jazzy
                             ros-rmw-jazzy
                             ros-rmw-implementation-jazzy
                             ros-rmw-implementation-cmake-jazzy
                             ros-rosgraph-msgs-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rpyutils-jazzy
                             ros-unique-identifier-msgs-jazzy
                             python-pyyaml)
   #:home-page "https://github.com/ros2/rclpy"
   #:synopsis "ROS 2 Python client library"
   #:description
   "@code{rclpy} is the Python client library for ROS 2.  It exposes
@code{rclpy.Node}, executors, publishers, subscribers, services,
clients, parameters, and timers via a pybind11 C++ extension built on
top of @code{rcl}."))

;;;
;;; ============================================================
;;; Phase 2 — ros_base components.
;;; ============================================================
;;; Everything below is layered on top of the Phase 1 ros_core stack.
;;; ============================================================

;;;
;;; tinyxml2_vendor and console_bridge_vendor — vendor wrappers around
;;; system libraries used by class_loader / urdf / kdl_parser.
;;;

(define-public ros-tinyxml2-vendor-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "tinyxml2_vendor"
   #:version "0.9.2"
   #:repo "https://github.com/ros2/tinyxml2_vendor"
   #:commit "576ca46707b6e183911daac625910ee6d6be2f45"
   #:hash (base32 "1wzsaf0nsf5d4fpazi5dspg5rwz8yqpmxgmly3gbyb6sa56i274l")
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             tinyxml2)
   #:home-page "https://github.com/ros2/tinyxml2_vendor"
   #:synopsis "ROS 2 vendor wrapper around system tinyxml2"
   #:description
   "Thin shim that lets ROS 2 packages depend on @code{tinyxml2_vendor}
and have @code{find_package(TinyXML2)} succeed via the upstream
@code{tinyxml2} library shipped by Guix."))

(define-public ros-console-bridge-vendor-jazzy
  ;; package.xml declares: Apache License 2.0 | BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "console_bridge_vendor"
   #:version "1.7.2"
   #:repo "https://github.com/ros2/console_bridge_vendor"
   #:commit "f25fd1103fcd839e796822892e267559f5e336a7"
   #:hash (base32 "1gs8bp8l3z124cs2riq18gqf93ixrh1hc292rcfal701qj9bi08f")
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-vendor-package-jazzy
                             console-bridge)
   #:home-page "https://github.com/ros2/console_bridge_vendor"
   #:synopsis "ROS 2 vendor wrapper around console_bridge"
   #:description
   "Vendor wrapper around the upstream @code{console_bridge} logging
shim.  Resolved via @code{find_package(console_bridge)} against the
package shipped by guix-systole.")
   (list license:asl2.0 license:bsd-3)))

;;;
;;; class_loader / pluginlib — runtime plugin loading framework.
;;;

(define-public ros-class-loader-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "class_loader"
   #:version "2.7.1"
   #:repo "https://github.com/ros/class_loader"
   #:commit "c404b82f04e6b0cce5c6205626b2d35fdf4dc882"
   #:hash (base32 "0j1ixdrbgq3rzs8l7r6nq6vhjsr2wsl0b22lfpsy5bah1j02f70n")
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-console-bridge-vendor-jazzy
                             console-bridge
                             ros-rcpputils-jazzy)
   #:home-page "https://github.com/ros/class_loader"
   #:synopsis "Runtime C++ class loader (foundation of pluginlib)"
   #:description
   "ROS-independent C++ library for loading plugins via dlopen at
runtime.  Used as the foundation of @code{pluginlib} and the wider
@code{rclcpp_components} infrastructure.")
   license:bsd-3))

(define-public ros-pluginlib-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "pluginlib"
   #:version "5.4.6"
   #:repo "https://github.com/ros/pluginlib"
   #:commit "d09dc3eb672b6b4ea3a7c8f2c1189e08bbbfa1e1"
   #:hash (base32 "1h95da4kf6b5m0r9pfbmypsga31lixwph230b5pzi6nmls80wh4i")
   #:module-subdir "pluginlib"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-index-cpp-jazzy
                             ros-class-loader-jazzy
                             ros-rcutils-jazzy
                             ros-rcpputils-jazzy
                             ros-tinyxml2-vendor-jazzy)
   #:home-page "https://github.com/ros/pluginlib"
   #:synopsis "ROS 2 plugin loading library"
   #:description
   "@code{pluginlib} is the higher-level ROS 2 plugin loading library
built on top of @code{class_loader}, used for runtime discovery and
loading of plugins declared via @file{plugin_description.xml} files.")
   license:bsd-3))

;;;
;;; urdf — ROS 2 wrapper around upstream urdfdom.
;;;

(define %urdf-repo "https://github.com/ros2/urdf")
(define %urdf-commit "2c6f1d0ed42890a0e30ef182c9055972cb8b883c")
(define %urdf-hash
  (base32 "05qzdah583qba42mdp38bkd34sqr4pfkcaf7gw2rjxpqb95cia23"))
(define %urdf-version "2.10.1")

(define-public ros-urdf-parser-plugin-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "urdf_parser_plugin"
   #:version %urdf-version
   #:repo %urdf-repo
   #:commit %urdf-commit
   #:hash %urdf-hash
   #:module-subdir "urdf_parser_plugin"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             urdfdom-headers)
   #:home-page "https://github.com/ros2/urdf"
   #:synopsis "Plugin interface for ROS 2 URDF parsers"
   #:description
   "Defines the C++ plugin interface that ROS 2 URDF parsers implement,
allowing @code{urdf} to dispatch to multiple parser back-ends.")
   license:bsd-3))

(define-public ros-urdf-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "urdf"
   #:version %urdf-version
   #:repo %urdf-repo
   #:commit %urdf-commit
   #:hash %urdf-hash
   #:module-subdir "urdf"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-pluginlib-jazzy
                             ros-tinyxml2-vendor-jazzy
                             ros-urdf-parser-plugin-jazzy
                             urdfdom
                             urdfdom-headers
                             tinyxml2)
   #:home-page "https://github.com/ros2/urdf"
   #:synopsis "ROS 2 URDF parser"
   #:description
   "@code{urdf} is the ROS 2 entry point for parsing Unified Robot
Description Format (URDF) files.  It dispatches to upstream
@code{urdfdom} via @code{urdf_parser_plugin}.")
   license:bsd-3))

;;;
;;; eigen3_cmake_module / orocos_kdl_vendor / kdl_parser.
;;;

(define-public ros-eigen3-cmake-module-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "eigen3_cmake_module"
   #:version "0.3.1"
   #:repo "https://github.com/ros2/eigen3_cmake_module"
   #:commit "0c41e7d02cf61e066e9cb886e19652ab39a94042"
   #:hash (base32 "14ksykbadvykkzg2syi8w4akrjamhxr8y77z7fk0ykwvj77qzzg4")
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             eigen)
   #:home-page "https://github.com/ros2/eigen3_cmake_module"
   #:synopsis "CMake module for finding Eigen3 in ROS 2 packages"
   #:description
   "Thin ament_cmake helper that makes @code{find_package(Eigen3)}
available to downstream ROS 2 packages via @code{find_package
(eigen3_cmake_module)} + @code{ament_export_dependencies(Eigen3)}."))

(define-public ros-orocos-kdl-vendor-jazzy
  ;; package.xml declares: Apache License 2.0 | LGPL-2.1-or-later
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "orocos_kdl_vendor"
   #:version "0.5.2"
   #:repo "https://github.com/ros2/orocos_kdl_vendor"
   #:commit "54d67325699a06bf9d2e7ba66161526f09138d63"
   #:hash (base32 "0rzi2qm24fvxsxfjgah7sqa5v0b43fn19cfw3s8isafj95h3kms5")
   #:module-subdir "orocos_kdl_vendor"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-vendor-package-jazzy
                             ros-eigen3-cmake-module-jazzy
                             orocos-kinematics-dynamics
                             eigen)
   #:home-page "https://github.com/ros2/orocos_kdl_vendor"
   #:synopsis "ROS 2 vendor wrapper around Orocos KDL"
   #:description
   "Vendor wrapper around the upstream Orocos Kinematics and Dynamics
Library (KDL).  In guix-systole this resolves to the
@code{orocos-kinematics-dynamics} package shipped by upstream Guix; no
external project is built.")
   (list license:asl2.0 license:lgpl2.1+)))

(define-public ros-kdl-parser-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "kdl_parser"
   #:version "2.11.0"
   #:repo "https://github.com/ros/kdl_parser"
   #:commit "c6f0299344afd1afbeb442fe37e073be69dd5e47"
   #:hash (base32 "0wrczffl4418pp7dklhwnimlh1w1f9mz20f7ym8yr13qakjzkqhq")
   #:module-subdir "kdl_parser"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-orocos-kdl-vendor-jazzy
                             ros-rcutils-jazzy
                             ros-urdf-jazzy
                             urdfdom-headers)
   #:home-page "https://github.com/ros/kdl_parser"
   #:synopsis "Build KDL trees from URDF robot models"
   #:description
   "@code{kdl_parser} converts URDF robot descriptions into KDL
@code{Tree} objects used by motion planners and kinematic solvers.")
   license:bsd-3))

;;;
;;; composition_interfaces / rclcpp_components / message_filters.
;;; composition_interfaces is a sibling of rcl_interfaces in the
;;; ros2/rcl_interfaces monorepo, deferred from Phase 1.  rclcpp_components
;;; was deferred from the Phase 1 rclcpp tier because it needs class_loader
;;; and composition_interfaces.
;;;

(define-public ros-composition-interfaces-jazzy
  (rcl-interfaces-msg
   "composition_interfaces"
   #:message-deps (list ros-rcl-interfaces-jazzy
                        ros-service-msgs-jazzy)
   #:synopsis "Node composition (load/unload component) service definitions"
   #:description
   "Service definitions used by @code{rclcpp_components} to manage
loading, listing, and unloading composable nodes at runtime."))

(define-public ros-rclcpp-components-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "rclcpp_components"
   #:version %rclcpp-version
   #:repo %rclcpp-repo
   #:commit %rclcpp-commit
   #:hash %rclcpp-hash
   #:module-subdir "rclcpp_components"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-index-cpp-jazzy
                             ros-class-loader-jazzy
                             ros-composition-interfaces-jazzy
                             ros-rclcpp-jazzy
                             ros-rcpputils-jazzy)
   #:home-page "https://github.com/ros2/rclcpp"
   #:synopsis "Composable-node loader for rclcpp"
   #:description
   "@code{rclcpp_components} provides the runtime machinery for
loading and unloading ROS 2 nodes as plugins at runtime via
@code{class_loader}, exposed through the
@file{composition_interfaces} service API."))

(define-public ros-message-filters-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "message_filters"
   #:version "4.11.18"
   #:repo "https://github.com/ros2/message_filters"
   #:commit "05a6b5fee7beaf5c3c0334ee371eacdcd2e43a9d"
   #:hash (base32 "08ld9dyqlqvdhl2nnb66c761lwlnq5rcg239xarws53gifg71bmd")
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-python-cmake-module-jazzy
                             ros-rclcpp-jazzy
                             ros-rcutils-jazzy
                             ros-std-msgs-jazzy
                             ros-builtin-interfaces-jazzy
                             ros-rclpy-jazzy)
   #:home-page "https://github.com/ros2/message_filters"
   #:synopsis "Incoming-message queue filters (synchronizer, cache, ...)"
   #:description
   "@code{message_filters} provides filters that operate on ROS 2
subscription message streams: exact/approximate time synchronisers,
caches, chainable filters.  Used by @code{tf2_ros} and many
perception/fusion pipelines.")
   license:bsd-3))

;;;
;;; tf2 stack (ros2/geometry2@f702874 = 0.36.23).
;;;

(define %geometry2-repo "https://github.com/ros2/geometry2")
(define %geometry2-commit "f702874b1c8535d6a038230ab2cda0ba5d521ebd")
(define %geometry2-hash
  (base32 "1d3z0vf5y2a576pmp3bgc5gv2sxwzmnz9z47gq5gfqs1kk0ijvkf"))
(define %geometry2-version "0.36.23")

(define* (geometry2-subpkg ros-name #:key
                           (propagated-inputs '())
                           synopsis description)
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name ros-name
   #:version %geometry2-version
   #:repo %geometry2-repo
   #:commit %geometry2-commit
   #:hash %geometry2-hash
   #:module-subdir ros-name
   #:propagated-inputs propagated-inputs
   #:home-page %geometry2-repo
   #:synopsis synopsis
   #:description description))

(define-public ros-tf2-msgs-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name "tf2_msgs"
   #:version %geometry2-version
   #:repo %geometry2-repo
   #:commit %geometry2-commit
   #:hash %geometry2-hash
   #:module-subdir "tf2_msgs"
   #:message-deps (list ros-rosidl-default-generators-jazzy
                        ros-rosidl-default-runtime-jazzy
                        ros-builtin-interfaces-jazzy
                        ros-geometry-msgs-jazzy
                        ros-action-msgs-jazzy
                        ros-service-msgs-jazzy)
   #:home-page %geometry2-repo
   #:synopsis "Transform tree message types"
   #:description
   "Message and service definitions used by @code{tf2_ros} to
publish, lookup, and transform coordinate-frame data on the ROS 2
transform graph.")
   license:bsd-3))

(define-public ros-tf2-jazzy
  ;; package.xml declares: BSD
  (with-license
  (geometry2-subpkg
   "tf2"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-builtin-interfaces-jazzy
                             ros-console-bridge-vendor-jazzy
                             ros-geometry-msgs-jazzy
                             ros-rcutils-jazzy
                             ros-rosidl-runtime-cpp-jazzy)
   #:synopsis "Core C++ transform library"
   #:description
   "Core C++ transform library: maintains a buffer of coordinate-frame
transforms and answers queries for the transform between two frames at
a given time.")
   (list license:bsd-3
         license:zlib                   ;LinearMath, from Bullet
         license:asl2.0)))              ;utils.hpp

(define-public ros-tf2-eigen-kdl-jazzy
  ;; package.xml declares: BSD
  (with-license
  (geometry2-subpkg
   "tf2_eigen_kdl"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-eigen3-cmake-module-jazzy
                             ros-orocos-kdl-vendor-jazzy
                             ros-tf2-jazzy
                             eigen)
   #:synopsis "Conversions between Eigen and KDL geometric types"
   #:description
   "Conversion utilities between Eigen and Orocos KDL geometric
types.")
   license:bsd-3))

(define-public ros-tf2-ros-jazzy
  ;; package.xml declares: BSD
  (with-license
  (geometry2-subpkg
   "tf2_ros"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-builtin-interfaces-jazzy
                             ros-geometry-msgs-jazzy
                             ros-message-filters-jazzy
                             ros-rcl-interfaces-jazzy
                             ros-rclcpp-jazzy
                             ros-rclcpp-action-jazzy
                             ros-rclcpp-components-jazzy
                             ros-tf2-jazzy
                             ros-tf2-msgs-jazzy)
   #:synopsis "ROS 2 client interface for the tf2 transform library"
   #:description
   "C++ publisher/listener API for the ROS 2 transform graph on top of
@code{tf2}, plus the @code{static_transform_publisher} executable.")
   license:bsd-3))

(define-public ros-tf2-eigen-jazzy
  ;; package.xml declares: BSD
  (with-license
  (geometry2-subpkg
   "tf2_eigen"
   ;; tf2_eigen's CMakeLists find_package()s tf2_ros REQUIRED even
   ;; though its package.xml only declares tf2; propagate tf2_ros.
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-eigen3-cmake-module-jazzy
                             ros-geometry-msgs-jazzy
                             ros-tf2-jazzy
                             ros-tf2-ros-jazzy
                             eigen)
   #:synopsis "Eigen <-> tf2 conversions"
   #:description
   "Conversion utilities between @code{tf2} transforms and Eigen
geometric types.")
   license:bsd-3))

(define-public ros-tf2-geometry-msgs-jazzy
  ;; package.xml declares: BSD
  (with-license
  (geometry2-subpkg
   "tf2_geometry_msgs"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-python-cmake-module-jazzy
                             ros-geometry-msgs-jazzy
                             ros-orocos-kdl-vendor-jazzy
                             ros-tf2-jazzy
                             ros-tf2-ros-jazzy)
   #:synopsis "Conversions between tf2 transforms and geometry_msgs types"
   #:description
   "Glue code that converts between @code{tf2}'s internal transform
types and @file{geometry_msgs/PointStamped}, @file{PoseStamped},
@file{Vector3Stamped}, etc.")
   license:bsd-3))

(define-public ros-tf2-kdl-jazzy
  ;; package.xml declares: BSD
  (with-license
  (geometry2-subpkg
   "tf2_kdl"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-builtin-interfaces-jazzy
                             ros-geometry-msgs-jazzy
                             ros-orocos-kdl-vendor-jazzy
                             ros-tf2-jazzy
                             ros-tf2-ros-jazzy)
   #:synopsis "Conversions between tf2 transforms and KDL types"
   #:description
   "Glue code that converts between @code{tf2} internal transforms and
Orocos KDL geometric types.")
   license:bsd-3))

(define-public ros-tf2-py-jazzy
  ;; package.xml declares: BSD
  (with-license
  (geometry2-subpkg
   "tf2_py"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-python-cmake-module-jazzy
                             ros-pybind11-vendor-jazzy
                             ros-tf2-jazzy
                             ros-builtin-interfaces-jazzy
                             ros-geometry-msgs-jazzy
                             ros-rclpy-jazzy
                             ros-rpyutils-jazzy)
   #:synopsis "Python bindings for tf2"
   #:description
   "pybind11-based Python bindings for @code{tf2}.")
   license:bsd-3))

(define-public ros-tf2-sensor-msgs-jazzy
  ;; package.xml declares: BSD
  (with-license
  (geometry2-subpkg
   "tf2_sensor_msgs"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-python-cmake-module-jazzy
                             ros-eigen3-cmake-module-jazzy
                             ros-geometry-msgs-jazzy
                             ros-sensor-msgs-jazzy
                             ros-std-msgs-jazzy
                             ros-tf2-jazzy
                             ros-tf2-ros-jazzy
                             eigen)
   #:synopsis "Conversions between tf2 transforms and sensor_msgs types"
   #:description
   "Glue that transforms @file{sensor_msgs/PointCloud2} and related
sensor messages between coordinate frames using @code{tf2}.")
   license:bsd-3))

(define-public ros-tf2-ros-py-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "tf2_ros_py"
   #:version %geometry2-version
   #:repo %geometry2-repo
   #:commit %geometry2-commit
   #:hash %geometry2-hash
   #:module-subdir "tf2_ros_py"
   #:propagated-inputs (list ros-builtin-interfaces-jazzy
                             ros-geometry-msgs-jazzy
                             ros-rclpy-jazzy
                             ros-sensor-msgs-jazzy
                             ros-std-msgs-jazzy
                             ros-tf2-msgs-jazzy
                             ros-tf2-py-jazzy)
   #:home-page %geometry2-repo
   #:synopsis "Python tf2 ROS 2 client library"
   #:description
   "Python client library for publishing and listening to the ROS 2
transform graph, built on top of @code{tf2_py}.")
   license:bsd-3))

;;;
;;; diagnostic_updater + robot_state_publisher.
;;;

(define-public ros-diagnostic-updater-jazzy
  ;; package.xml declares: BSD-3-Clause
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "diagnostic_updater"
   #:version "4.2.7"
   #:repo "https://github.com/ros/diagnostics"
   #:commit "809c7da54886cc2cca8923125282e6a73e1fa276"
   #:hash (base32 "1gsw8gnqjyi5xgdfi358aryxns8g695zcachv8626x1zgiwa25la")
   #:module-subdir "diagnostic_updater"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-diagnostic-msgs-jazzy
                             ros-rclcpp-jazzy
                             ros-rclpy-jazzy
                             ros-std-msgs-jazzy)
   #:home-page "https://github.com/ros/diagnostics"
   #:synopsis "Helper for publishing ROS 2 diagnostic_msgs/DiagnosticStatus"
   #:description
   "@code{diagnostic_updater} is a C++/Python helper for publishing
@file{diagnostic_msgs/DiagnosticStatus} at a regular rate, used by
nodes that report driver/sensor health.")
   license:bsd-3))

(define-public ros-robot-state-publisher-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "robot_state_publisher"
   #:version "3.3.4"
   #:repo "https://github.com/ros/robot_state_publisher"
   #:commit "d1b994d2d2eb19e4d2886be57211114134f25b50"
   #:hash (base32 "0w169vq40rmhvasakw123yb8wndax5660xw8x8cc98y6spm4mpa0")
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-builtin-interfaces-jazzy
                             ros-geometry-msgs-jazzy
                             ros-kdl-parser-jazzy
                             ros-orocos-kdl-vendor-jazzy
                             ros-rcl-interfaces-jazzy
                             ros-rclcpp-jazzy
                             ros-rclcpp-components-jazzy
                             ros-sensor-msgs-jazzy
                             ros-std-msgs-jazzy
                             ros-tf2-ros-jazzy
                             ros-urdf-jazzy)
   #:home-page "https://github.com/ros/robot_state_publisher"
   #:synopsis "Publish forward kinematics of a URDF robot to /tf"
   #:description
   "@code{robot_state_publisher} reads a URDF model and publishes the
corresponding forward-kinematic transforms to the @code{tf2} graph as
joint states change.  Essential for any mobile-manipulator or
multi-joint robot in ROS 2.")
   license:bsd-3))

;;;
;;; launch framework (ros2/launch + ros2/launch_ros).
;;;

(define %launch-repo "https://github.com/ros2/launch")
(define %launch-commit "db325da4585d5646273c927fe55c24d1527051d0")
(define %launch-hash
  (base32 "0k7wz3r1mg7iwdsjpr1qgcqz7nbv9q563nk7ik4rghid5l4hgf69"))
(define %launch-version "3.4.13")

(define* (launch-py-subpkg ros-name #:key
                           (propagated-inputs '())
                           synopsis description)
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name ros-name
   #:version %launch-version
   #:repo %launch-repo
   #:commit %launch-commit
   #:hash %launch-hash
   #:module-subdir ros-name
   #:propagated-inputs propagated-inputs
   #:home-page %launch-repo
   #:synopsis synopsis
   #:description description))

(define-public ros-launch-jazzy
  (launch-py-subpkg
   "launch"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             python-osrf-pycommon
                             python-lark
                             python-importlib-metadata
                             python-pyyaml)
   #:synopsis "ROS 2 launch system core"
   #:description
   "@code{launch} is the ROS 2 declarative launch framework.  It
describes process-launch graphs as Python actions/substitutions and
drives them from a single @code{launch} call."))

(define-public ros-launch-xml-jazzy
  (launch-py-subpkg
   "launch_xml"
   #:propagated-inputs (list ros-launch-jazzy)
   #:synopsis "XML frontend for ROS 2 launch files"
   #:description
   "Enables the ROS 2 launch system to consume @file{.launch.xml}
files in addition to Python launch descriptions."))

(define-public ros-launch-yaml-jazzy
  (launch-py-subpkg
   "launch_yaml"
   #:propagated-inputs (list ros-launch-jazzy)
   #:synopsis "YAML frontend for ROS 2 launch files"
   #:description
   "Enables the ROS 2 launch system to consume @file{.launch.yaml}
files in addition to Python launch descriptions."))

(define-public ros-launch-testing-jazzy
  (launch-py-subpkg
   "launch_testing"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-launch-jazzy
                             ros-launch-xml-jazzy
                             ros-launch-yaml-jazzy
                             python-osrf-pycommon
                             python-pytest)
   #:synopsis "pytest harness for ROS 2 launch-based tests"
   #:description
   "Utilities for writing launch-aware integration tests in ROS 2,
with pytest as the driver and the @code{launch} framework as the
process manager."))

(define-public ros-launch-pytest-jazzy
  (launch-py-subpkg
   "launch_pytest"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-launch-jazzy
                             ros-launch-testing-jazzy
                             python-osrf-pycommon
                             python-pytest)
   #:synopsis "pytest plugin that runs launch descriptions as fixtures"
   #:description
   "pytest plugin offered by the ROS 2 launch framework for describing
launch descriptions as test fixtures."))

(define-public ros-launch-testing-ament-cmake-jazzy
  ;; package.xml declares: Apache License 2.0 | BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "launch_testing_ament_cmake"
   #:version %launch-version
   #:repo %launch-repo
   #:commit %launch-commit
   #:hash %launch-hash
   #:module-subdir "launch_testing_ament_cmake"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-test-jazzy
                             ros-launch-testing-jazzy
                             ros-python-cmake-module-jazzy)
   #:home-page %launch-repo
   #:synopsis "ament_cmake integration for launch_testing"
   #:description
   "CMake macros (@code{add_launch_test}) that register
@code{launch_testing} pytest-based integration tests with the ament
test framework.")
   (list license:asl2.0 license:bsd-3)))

;;; ros2/launch_ros — ROS-aware launch actions (Node, LifecycleNode, ...).

(define-public ros-launch-ros-jazzy
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "launch_ros"
   #:version "0.26.13"
   #:repo "https://github.com/ros2/launch_ros"
   #:commit "97b758478d8bf343a1e83ab419210d790da53d80"
   #:hash (base32 "08c6wswy6iv529r1z1slynki90mx49zcy5bwb8kc2gs1r6ghjfxp")
   #:module-subdir "launch_ros"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-composition-interfaces-jazzy
                             ros-launch-jazzy
                             ros-lifecycle-msgs-jazzy
                             ros-rclpy-jazzy
                             python-importlib-metadata
                             python-osrf-pycommon
                             python-pyyaml)
   #:home-page "https://github.com/ros2/launch_ros"
   #:synopsis "ROS 2-aware launch actions (Node, LifecycleNode, ...)"
   #:description
   "Extends @code{launch} with ROS-aware actions for spawning ROS 2
nodes, lifecycle nodes, and composable components."))

;;;
;;; ros2cli suite (ros2/ros2cli@0f3060e = 0.32.14).
;;;

(define %ros2cli-repo "https://github.com/ros2/ros2cli")
(define %ros2cli-commit "0f3060e070d2fdef5ebf996b5cd233171fb36641")
(define %ros2cli-hash
  (base32 "1x3q9c8ickgwp94q6prnb0n5rbr5vhywq09y694qrpghkikiy4ah"))
(define %ros2cli-version "0.32.14")

(define* (ros2cli-subpkg ros-name #:key
                         (propagated-inputs '())
                         synopsis description)
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name ros-name
   #:version %ros2cli-version
   #:repo %ros2cli-repo
   #:commit %ros2cli-commit
   #:hash %ros2cli-hash
   #:module-subdir ros-name
   #:propagated-inputs propagated-inputs
   #:home-page %ros2cli-repo
   #:synopsis synopsis
   #:description description))

(define %ros2cli-base
  (ros2cli-subpkg
   "ros2cli"
   #:propagated-inputs (list python-argcomplete
                             python-importlib-metadata
                             python-packaging
                             python-psutil
                             ros-rclpy-jazzy)
   #:synopsis "ROS 2 command-line tool and plugin framework"
   #:description
   "@code{ros2cli} provides the @command{ros2} command and the
plugin framework that every @code{ros2 <subcommand>} package hooks
into.  @command{ros2} sets @env{ROS_DISTRO}, @env{ROS_VERSION} and
@env{ROS_PYTHON_VERSION} for the commands it runs."))

(define-public ros-ros2cli-jazzy
  (package
    (inherit %ros2cli-base)
    (arguments
     (substitute-keyword-arguments (package-arguments %ros2cli-base)
       ((#:phases phases)
        ;; ros_environment sets these from hooks that only run when a
        ;; workspace's setup script is sourced, which a Guix profile never
        ;; does, and a profile can only carry search paths, not values.
        ;; Set them for every ros2 subcommand (ros2 doctor needs
        ;; ROS_DISTRO); the values are those of ros_environment.
        #~(modify-phases #$phases
            (add-after 'wrap 'wrap-ros-environment
              (lambda _
                (wrap-program (string-append #$output "/bin/ros2")
                  '("ROS_DISTRO" = ("jazzy"))
                  '("ROS_VERSION" = ("2"))
                  '("ROS_PYTHON_VERSION" = ("3")))))))))))

(define-public ros-ros2pkg-jazzy
  (ros2cli-subpkg
   "ros2pkg"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-ros2cli-jazzy
                             python-catkin-pkg
                             python-empy
                             python-importlib-resources)
   #:synopsis "ros2 pkg — list / find / create ROS 2 packages"
   #:description
   "Implements @command{ros2 pkg list}, @command{ros2 pkg prefix},
@command{ros2 pkg xml}, and @command{ros2 pkg create}."))

(define-public ros-ros2run-jazzy
  (ros2cli-subpkg
   "ros2run"
   #:propagated-inputs (list ros-ros2cli-jazzy
                             ros-ros2pkg-jazzy)
   #:synopsis "ros2 run — execute a package's installed binaries"
   #:description
   "Implements @command{ros2 run <pkg> <executable>}."))

(define-public ros-ros2node-jazzy
  (ros2cli-subpkg
   "ros2node"
   #:propagated-inputs (list ros-rclpy-jazzy
                             ros-ros2cli-jazzy)
   #:synopsis "ros2 node — introspect running ROS 2 nodes"
   #:description
   "Implements @command{ros2 node list} and @command{ros2 node info}."))

(define-public ros-ros2topic-jazzy
  ;; package.xml declares: Apache License 2.0 | BSD-3-Clause
  (with-license
  (ros2cli-subpkg
   "ros2topic"
   #:propagated-inputs (list ros-rclpy-jazzy
                             ros-ros2cli-jazzy
                             ros-rosidl-runtime-py-jazzy
                             python-numpy
                             python-pyyaml)
   #:synopsis "ros2 topic — introspect and interact with ROS 2 topics"
   #:description
   "Implements @command{ros2 topic list}, @command{ros2 topic echo},
@command{ros2 topic pub}, @command{ros2 topic hz}, ...")
   (list license:asl2.0 license:bsd-3)))

(define-public ros-ros2service-jazzy
  (ros2cli-subpkg
   "ros2service"
   #:propagated-inputs (list ros-rclpy-jazzy
                             ros-ros2cli-jazzy
                             ros-ros2topic-jazzy
                             ros-rosidl-runtime-py-jazzy
                             python-pyyaml)
   #:synopsis "ros2 service — introspect and call ROS 2 services"
   #:description
   "Implements @command{ros2 service list}, @command{ros2 service call}
and friends."))

(define-public ros-ros2param-jazzy
  (ros2cli-subpkg
   "ros2param"
   #:propagated-inputs (list ros-rcl-interfaces-jazzy
                             ros-rclpy-jazzy
                             ros-ros2cli-jazzy
                             ros-ros2node-jazzy
                             ros-ros2service-jazzy)
   #:synopsis "ros2 param — interact with ROS 2 parameters"
   #:description
   "Implements @command{ros2 param list}, @command{ros2 param get},
@command{ros2 param set}, @command{ros2 param dump}, and
@command{ros2 param load}."))

(define-public ros-ros2interface-jazzy
  (ros2cli-subpkg
   "ros2interface"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-ros2cli-jazzy
                             ros-rosidl-adapter-jazzy
                             ros-rosidl-runtime-py-jazzy)
   #:synopsis "ros2 interface — inspect message, service and action definitions"
   #:description
   "Implements @command{ros2 interface list}, @command{ros2 interface show},
@command{ros2 interface package}, and @command{ros2 interface proto}."))

(define-public ros-ros2action-jazzy
  (ros2cli-subpkg
   "ros2action"
   #:propagated-inputs (list ros-action-msgs-jazzy
                             ros-ament-index-python-jazzy
                             ros-rclpy-jazzy
                             ros-ros2cli-jazzy
                             ros-rosidl-runtime-py-jazzy)
   #:synopsis "ros2 action — interact with ROS 2 actions"
   #:description
   "Implements @command{ros2 action list}, @command{ros2 action send_goal},
@command{ros2 action info}, ..."))

(define-public ros-ros2lifecycle-jazzy
  (ros2cli-subpkg
   "ros2lifecycle"
   #:propagated-inputs (list ros-lifecycle-msgs-jazzy
                             ros-rclpy-jazzy
                             ros-ros2cli-jazzy
                             ros-ros2node-jazzy
                             ros-ros2service-jazzy)
   #:synopsis "ros2 lifecycle — manage lifecycle-node state"
   #:description
   "Implements @command{ros2 lifecycle list}, @command{ros2 lifecycle get},
@command{ros2 lifecycle set}."))

(define-public ros-ros2component-jazzy
  (ros2cli-subpkg
   "ros2component"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-composition-interfaces-jazzy
                             ros-rcl-interfaces-jazzy
                             ros-rclcpp-components-jazzy
                             ros-rclpy-jazzy
                             ros-ros2cli-jazzy
                             ros-ros2node-jazzy
                             ros-ros2param-jazzy
                             ros-ros2pkg-jazzy)
   #:synopsis "ros2 component — load/unload composable nodes at runtime"
   #:description
   "Implements @command{ros2 component load}, @command{ros2 component unload},
@command{ros2 component list}, @command{ros2 component types}."))

(define-public ros-ros2multicast-jazzy
  (ros2cli-subpkg
   "ros2multicast"
   #:propagated-inputs (list ros-ros2cli-jazzy)
   #:synopsis "ros2 multicast — check multicast UDP connectivity"
   #:description
   "Small helper for diagnosing DDS multicast discovery failures."))

;;; ros2launch lives in ros2/launch_ros but depends on ros2cli+ros2pkg,
;;; so we define it here after the ros2cli stack.

(define-public ros-ros2launch-jazzy
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "ros2launch"
   #:version "0.26.13"
   #:repo "https://github.com/ros2/launch_ros"
   #:commit "97b758478d8bf343a1e83ab419210d790da53d80"
   #:hash (base32 "08c6wswy6iv529r1z1slynki90mx49zcy5bwb8kc2gs1r6ghjfxp")
   #:module-subdir "ros2launch"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-launch-jazzy
                             ros-launch-ros-jazzy
                             ros-launch-xml-jazzy
                             ros-launch-yaml-jazzy
                             ros-ros2cli-jazzy
                             ros-ros2pkg-jazzy)
   #:home-page "https://github.com/ros2/launch_ros"
   #:synopsis "ros2 launch — run ROS 2 launch files"
   #:description
   "Implements @command{ros2 launch <pkg> <launch-file>} on top of the
@code{launch} and @code{launch_ros} frameworks."))

;;;
;;; Small leaf packages: angles, example_interfaces.
;;;

(define-public ros-angles-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "angles"
   #:version "1.16.1"
   #:repo "https://github.com/ros/angles"
   #:commit "a96224f9ab3ac51fe8fd981c1e1554528dc4345a"
   #:hash (base32 "164lzdj8mi2q9w8qs19lrdp88bahq3yzmb2rm4fnp4m7pcls05m2")
   #:module-subdir "angles"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy)
   #:home-page "https://github.com/ros/angles"
   #:synopsis "C++/Python helpers for manipulating angles"
   #:description
   "Small library of helpers for wrapping/unwrapping angles, computing
shortest angular distances, and converting between degrees and
radians.  Used by many ROS 2 control and navigation packages.")
   license:bsd-3))

(define-public ros-example-interfaces-jazzy
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name "example_interfaces"
   #:version "0.12.1"
   #:repo "https://github.com/ros2/example_interfaces"
   #:commit "4ed406d1277df78be01a31005306d69e7592a993"
   #:hash (base32 "0k3af2x8sw99yyab1nkxm53cwa8fi7gzapnmf9gkaq4gkf4dqzr6")
   ;; Contains actions, so service_msgs must be available at generation time.
   #:message-deps (list ros-rosidl-default-generators-jazzy
                        ros-rosidl-default-runtime-jazzy
                        ros-action-msgs-jazzy
                        ros-service-msgs-jazzy
                        ros-builtin-interfaces-jazzy
                        ros-unique-identifier-msgs-jazzy)
   #:home-page "https://github.com/ros2/example_interfaces"
   #:synopsis "Example message/service/action interfaces for ROS 2 demos"
   #:description
   "Trivial message, service, and action definitions used by the
@code{demo_nodes_*} packages and most ROS 2 tutorials.  Provides
@code{AddTwoInts.srv}, @code{Fibonacci.action}, and friends."))

;;;
;;; rosbag2 prerequisites: yaml_cpp_vendor + keyboard_handler.
;;;

(define-public ros-yaml-cpp-vendor-jazzy
  ;; package.xml declares: Apache License 2.0 | MIT
  (with-license
  (package
    (inherit
     (make-ros2-ament-cmake-package
      #:distro jazzy-distro
      #:ros-name "yaml_cpp_vendor"
      #:version "9.0.1"
      #:repo "https://github.com/ros2/yaml_cpp_vendor"
      #:commit "867dd6b7305e2e812a24249c03fba2af62a32c5b"
      #:hash (base32 "01bjcgxgg4ilpdqnpjdmshb69j4kdb8k8pd72l12jxix15cjj1i7")
      #:propagated-inputs (list ros-ament-cmake-jazzy
                                ros-ament-cmake-vendor-package-jazzy
                                yaml-cpp)
      #:home-page "https://github.com/ros2/yaml_cpp_vendor"
      #:synopsis "ROS 2 vendor wrapper around yaml-cpp"
      #:description
      "Thin shim that makes @code{find_package(yaml-cpp)} resolve to
the upstream @code{yaml-cpp} library shipped by Guix."))
    (arguments
     (list #:tests? #f
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'relax-yaml-cpp-version
                 (lambda _
                   ;; Upstream pins find_package(yaml-cpp 0.8.0 EXACT),
                   ;; but Guix ships 0.9.0.  Drop the version check so
                   ;; ament_vendor's SATISFIED path fires against the
                   ;; system library.
                   (substitute* "CMakeLists.txt"
                     (("find_package\\(yaml-cpp 0\\.8\\.0 QUIET")
                      "find_package(yaml-cpp QUIET")))))
           #:configure-flags
           #~(list "-DCMAKE_BUILD_TYPE=Release"
                   "-DBUILD_TESTING=OFF"
                   "-DCMAKE_INSTALL_RPATH=$ORIGIN;$ORIGIN/..;$ORIGIN/../../.."
                   "-DCMAKE_INSTALL_RPATH_USE_LINK_PATH=ON"))))
   (list license:asl2.0 license:expat)))

(define-public ros-keyboard-handler-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "keyboard_handler"
   #:version "0.3.2"
   #:repo "https://github.com/ros-tooling/keyboard_handler"
   #:commit "b007b08de43ecb9fe12bf72c406b4345de8d42b4"
   #:hash (base32 "14b4q0xhdfvxqnvw70203gnfg7g99la2664927f1qd9xis5cfnv0")
   #:module-subdir "keyboard_handler"
   #:propagated-inputs (list ros-ament-cmake-jazzy)
   #:home-page "https://github.com/ros-tooling/keyboard_handler"
   #:synopsis "Cross-platform keyboard event handler"
   #:description
   "Small C++ library for non-blocking keyboard input, used by
@code{rosbag2_transport} for the play/pause/step keybindings of
@command{ros2 bag play --interactive}."))

;;;
;;; rosbag2 stack (ros2/rosbag2@cb8fa19 = 0.26.11).
;;;
;;; Skipped: rosbag2_examples, rosbag2_performance, rosbag2_tests.

(define %rosbag2-repo "https://github.com/ros2/rosbag2")
(define %rosbag2-commit "cb8fa198b93bfed90e2417b52b8645fb9ef89c2b")
(define %rosbag2-hash
  (base32 "08c46lxpdmpng75wikkcndwps32arjcdrl6392l74adgcrwc5c54"))
(define %rosbag2-version "0.26.11")

(define* (rosbag2-subpkg ros-name #:key
                         (propagated-inputs '())
                         (extra-configure-flags #~'())
                         (python? #f)
                         synopsis description)
  ((if python?
       make-ros2-ament-python-package
       make-ros2-ament-cmake-package)
   #:distro jazzy-distro
   #:ros-name ros-name
   #:version %rosbag2-version
   #:repo %rosbag2-repo
   #:commit %rosbag2-commit
   #:hash %rosbag2-hash
   #:module-subdir ros-name
   #:propagated-inputs propagated-inputs
   #:home-page %rosbag2-repo
   #:synopsis synopsis
   #:description description))

;;; readerwriterqueue archive that shared_queues_vendor would otherwise
;;; fetch from GitHub at build time; we supply it as a native-input.
(define %readerwriterqueue-archive
  (origin
    (method url-fetch)
    (uri "https://github.com/cameron314/readerwriterqueue/archive/ef7dfbf553288064347d51b8ac335f1ca489032a.zip")
    (file-name "readerwriterqueue-ef7dfbf.zip")
    (sha256
     (base32 "1255n51y1bjry97n4w60mgz6b9h14flfrxb01ihjf6pwvvfns8ag"))))

(define-public ros-shared-queues-vendor-jazzy
  (package
    (inherit
     (rosbag2-subpkg
      "shared_queues_vendor"
      #:propagated-inputs (list ros-ament-cmake-jazzy)
      #:synopsis "Header-only SPSC/MPSC queue vendor for rosbag2"
      #:description
      "Vendors a small header-only shared-queues C++ library used by
@code{rosbag2_compression}."))
    (license (list license:asl2.0
                   license:bsd-2        ;readerwriterqueue
                   license:zlib))       ;semaphore of its atomicops.h
    (native-inputs (list %readerwriterqueue-archive python))
    (arguments
     (list #:tests? #f
           #:phases
           #~(modify-phases %standard-phases
               (add-after 'unpack 'use-local-archive
                 (lambda* (#:key inputs #:allow-other-keys)
                   ;; Replace the remote URL with a file:// URL pointing at
                   ;; the pre-fetched archive, so the build sandbox doesn't
                   ;; need network access.
                   (substitute* "shared_queues_vendor/CMakeLists.txt"
                     (("URL https://github.com/cameron314/readerwriterqueue[^\n]*")
                      (string-append
                       "URL file://"
                       #$%readerwriterqueue-archive)))))
               (replace 'configure
                 (lambda* (#:key outputs configure-flags
                           #:allow-other-keys)
                   (let ((source (getcwd))
                         (out (assoc-ref outputs "out")))
                     (apply invoke "cmake"
                            "-S" (string-append source "/shared_queues_vendor")
                            "-B" "build"
                            (string-append "-DCMAKE_INSTALL_PREFIX=" out)
                            configure-flags)
                     (chdir "build"))))
               (add-after 'install 'register-ament-package
                 (lambda* (#:key outputs #:allow-other-keys)
                   (let ((out (assoc-ref outputs "out")))
                     (mkdir-p (string-append out
                              "/share/ament_index/resource_index/packages"))
                     (call-with-output-file
                         (string-append out
                          "/share/ament_index/resource_index/packages/shared_queues_vendor")
                       (lambda (_) #t))))))
           #:configure-flags
           #~(list "-DCMAKE_BUILD_TYPE=Release"
                   "-DBUILD_TESTING=OFF"
                   "-DCMAKE_INSTALL_RPATH=$ORIGIN;$ORIGIN/..;$ORIGIN/../../.."
                   "-DCMAKE_INSTALL_RPATH_USE_LINK_PATH=ON")))))

(define-public ros-sqlite3-vendor-jazzy
  (rosbag2-subpkg
   "sqlite3_vendor"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-vendor-package-jazzy
                             sqlite)
   #:synopsis "ROS 2 vendor wrapper around SQLite3"
   #:description
   "Vendor wrapper around the upstream SQLite3 library (provided by
Guix); used by @code{rosbag2_storage_sqlite3}."))

(define-public ros-zstd-vendor-jazzy
  ;; package.xml declares: Apache License 2.0 | BSD
  (with-license
  ;; Upstream Guix zstd ships headers in the "lib" output, not "out",
  ;; so we must explicitly request it via the (pkg output) tuple.
  (rosbag2-subpkg
   "zstd_vendor"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-vendor-package-jazzy
                             `(,zstd "lib"))
   #:synopsis "ROS 2 vendor wrapper around libzstd"
   #:description
   "Vendor wrapper around the upstream Zstandard compression library
(provided by Guix); used by @code{rosbag2_compression_zstd}.")
   (list license:asl2.0 license:bsd-3)))

(define-public ros-rosbag2-interfaces-jazzy
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name "rosbag2_interfaces"
   #:version %rosbag2-version
   #:repo %rosbag2-repo
   #:commit %rosbag2-commit
   #:hash %rosbag2-hash
   #:module-subdir "rosbag2_interfaces"
   #:message-deps (list ros-rosidl-default-generators-jazzy
                        ros-rosidl-default-runtime-jazzy
                        ros-builtin-interfaces-jazzy
                        ros-service-msgs-jazzy)
   #:home-page %rosbag2-repo
   #:synopsis "rosbag2 service/message definitions"
   #:description
   "Message and service definitions used by @code{rosbag2_transport}
to expose play/pause/seek control via ROS 2 services."))

(define-public ros-rosbag2-storage-jazzy
  (rosbag2-subpkg
   "rosbag2_storage"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-pluginlib-jazzy
                             ros-rcutils-jazzy
                             ros-rclcpp-jazzy
                             ros-rmw-jazzy
                             ros-yaml-cpp-vendor-jazzy)
   #:synopsis "Storage abstraction layer for rosbag2"
   #:description
   "C++ interface for pluggable rosbag2 storage back-ends (SQLite,
MCAP, ...)."))

(define-public ros-rosbag2-cpp-jazzy
  (rosbag2-subpkg
   "rosbag2_cpp"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-index-cpp-jazzy
                             ros-pluginlib-jazzy
                             ros-rclcpp-jazzy
                             ros-rcutils-jazzy
                             ros-rcpputils-jazzy
                             ros-rmw-jazzy
                             ros-rmw-implementation-jazzy
                             ros-rosbag2-storage-jazzy
                             ros-rosidl-runtime-c-jazzy
                             ros-rosidl-runtime-cpp-jazzy
                             ros-rosidl-typesupport-cpp-jazzy
                             ros-rosidl-typesupport-introspection-cpp-jazzy
                             ros-shared-queues-vendor-jazzy)
   #:synopsis "C++ high-level API for rosbag2 (read/write bags)"
   #:description
   "High-level C++ API for reading and writing rosbag2 bags: message
writers, readers, converters, storage factories."))

(define-public ros-rosbag2-compression-jazzy
  (rosbag2-subpkg
   "rosbag2_compression"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-pluginlib-jazzy
                             ros-rcpputils-jazzy
                             ros-rcutils-jazzy
                             ros-rosbag2-cpp-jazzy
                             ros-rosbag2-storage-jazzy
                             ros-shared-queues-vendor-jazzy)
   #:synopsis "Compression abstraction layer for rosbag2"
   #:description
   "C++ interface for pluggable rosbag2 compression back-ends (zstd,
lz4, ...)."))

(define-public ros-rosbag2-compression-zstd-jazzy
  (rosbag2-subpkg
   "rosbag2_compression_zstd"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-pluginlib-jazzy
                             ros-rcutils-jazzy
                             ros-rosbag2-compression-jazzy
                             ros-zstd-vendor-jazzy)
   #:synopsis "Zstandard compression plugin for rosbag2"
   #:description
   "@code{rosbag2_compression} plugin that compresses bag contents
with Zstandard."))

(define-public ros-rosbag2-storage-sqlite3-jazzy
  (rosbag2-subpkg
   "rosbag2_storage_sqlite3"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-pluginlib-jazzy
                             ros-rcpputils-jazzy
                             ros-rcutils-jazzy
                             ros-rosbag2-storage-jazzy
                             ros-sqlite3-vendor-jazzy
                             ros-yaml-cpp-vendor-jazzy)
   #:synopsis "SQLite3 storage plugin for rosbag2"
   #:description
   "@code{rosbag2_storage} plugin that reads and writes bags as
@file{*.db3} SQLite3 files.  Historically the default rosbag2 storage
format before MCAP; still fully supported in jazzy."))

(define-public ros-rosbag2-transport-jazzy
  (rosbag2-subpkg
   "rosbag2_transport"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-keyboard-handler-jazzy
                             ros-rclcpp-jazzy
                             ros-rclcpp-components-jazzy
                             ros-rcpputils-jazzy
                             ros-rcutils-jazzy
                             ros-rmw-jazzy
                             ros-rosbag2-compression-jazzy
                             ros-rosbag2-cpp-jazzy
                             ros-rosbag2-interfaces-jazzy
                             ros-rosbag2-storage-jazzy
                             ros-yaml-cpp-vendor-jazzy)
   #:synopsis "ROS 2 transport layer for rosbag2 (record/play)"
   #:description
   "Bridges the @code{rosbag2_cpp} high-level API to live ROS 2
topics/services, providing the @code{Recorder} and @code{Player}
components used by @command{ros2 bag record} and @command{ros2 bag play}."))

;;; MCAP storage for rosbag2 (Jazzy's default bag format).

(define-public ros-liblz4-vendor-jazzy
  ;; package.xml declares: Apache License 2.0 | BSD | GPLv2
  (with-license
   (rosbag2-subpkg
    "liblz4_vendor"
    #:propagated-inputs (list ros-ament-cmake-jazzy
                              ros-ament-cmake-vendor-package-jazzy
                              lz4)
    #:synopsis "ROS 2 vendor wrapper around system LZ4"
    #:description
    "Thin shim that lets ROS 2 packages depend on @code{liblz4_vendor}
and find the LZ4 library shipped by Guix; no external project is
built.")
   (list license:asl2.0 license:bsd-2 license:gpl2)))

;;; mcap_vendor downloads this release at configure time; we hand it
;;; the source instead.  The snippet is upstream's
;;; patches/0001-fix-gcc15.patch, which mcap_vendor applies with
;;; `git apply' in the download directory.
(define %mcap-cpp-source
  (origin
    (method git-fetch)
    (uri (git-reference
          (url "https://github.com/foxglove/mcap")
          (commit "releases/cpp/v1.3.1")))
    (file-name "mcap-cpp-1.3.1-checkout")
    (sha256
     (base32 "0sdbc6zw7rbhhax35qvqcywm31ny6ncsj7kpv1zc3kqknvkm2bgw"))
    (modules '((guix build utils)))
    (snippet
     '(substitute* "cpp/mcap/include/mcap/types.hpp"
        (("#include <cstddef>")
         "#include <cstddef>\n#include <cstdint>")))))

(define-public ros-mcap-vendor-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "mcap_vendor"
   #:version %rosbag2-version
   #:repo %rosbag2-repo
   #:commit %rosbag2-commit
   #:hash %rosbag2-hash
   #:module-subdir "mcap_vendor"
   #:home-page %rosbag2-repo
   #:extra-configure-flags
   #~(list (string-append "-DFETCHCONTENT_SOURCE_DIR_MCAP="
                          #$%mcap-cpp-source))
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-liblz4-vendor-jazzy
                             ros-zstd-vendor-jazzy
                             lz4
                             `(,zstd "lib"))
   #:license (list license:asl2.0
                   license:expat)       ;the MCAP library
   #:synopsis "MCAP C++ library for rosbag2"
   #:description
   "@code{mcap_vendor} builds the header-based MCAP C++ library from
Foxglove into a shared library for rosbag2."))

(define-public ros-rosbag2-storage-mcap-jazzy
  (rosbag2-subpkg
   "rosbag2_storage_mcap"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-ament-index-cpp-jazzy
                             ros-mcap-vendor-jazzy
                             ros-pluginlib-jazzy
                             ros-rcutils-jazzy
                             ros-rosbag2-storage-jazzy
                             ros-yaml-cpp-vendor-jazzy)
   #:synopsis "MCAP storage plugin for rosbag2"
   #:description
   "@code{rosbag2_storage_mcap} lets @command{ros2 bag} record to and
play from MCAP files, the default bag format of Jazzy."))

(define-public ros-rosbag2-storage-default-plugins-jazzy
  (rosbag2-subpkg
   "rosbag2_storage_default_plugins"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-rosbag2-storage-mcap-jazzy
                             ros-rosbag2-storage-sqlite3-jazzy)
   #:synopsis "Meta-package aggregating the default rosbag2 storage plugins"
   #:description
   "Meta-package that pulls in the default @code{rosbag2} storage
plugins: MCAP, the default format, and SQLite 3."))

(define-public ros-rosbag2-py-jazzy
  (rosbag2-subpkg
   "rosbag2_py"
   #:propagated-inputs (list ros-ament-cmake-ros-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-python-cmake-module-jazzy
                             ros-pybind11-vendor-jazzy
                             ros-rclpy-jazzy
                             ros-rosbag2-compression-jazzy
                             ros-rosbag2-cpp-jazzy
                             ros-rosbag2-storage-jazzy
                             ros-rosbag2-transport-jazzy
                             ros-rpyutils-jazzy)
   #:synopsis "Python bindings for rosbag2"
   #:description
   "pybind11 bindings for the rosbag2 C++ API, used by the
@code{ros2bag} CLI plugin."))

(define-public ros-ros2bag-jazzy
  (rosbag2-subpkg
   "ros2bag"
   #:python? #t
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-rclpy-jazzy
                             ros-ros2cli-jazzy
                             ros-rosbag2-py-jazzy
                             ros-rosbag2-storage-default-plugins-jazzy
                             python-pyyaml)
   #:synopsis "ros2 bag — record, play, and inspect ROS 2 bags"
   #:description
   "Implements @command{ros2 bag record}, @command{ros2 bag play},
@command{ros2 bag info}, @command{ros2 bag list}, and other subcommands
for working with @code{rosbag2} bags."))

;;;
;;; SlicerROS2 prerequisites: turtlesim, object_recognition_msgs,
;;; octomap_msgs, moveit_msgs.  None are strictly part of ros_core or
;;; ros_base, but all are declared dependencies of the upstream
;;; SlicerROS2 module (rosmed/slicer_ros2_module).
;;;

(define-public ros-turtlesim-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "turtlesim"
   #:version "1.8.4"
   #:repo "https://github.com/ros/ros_tutorials"
   #:commit "c83136eb8d0d3ed52eb0906183dd86ca309a4ed2"
   #:hash (base32 "0l374c0dv2lb43by6rf4kzd5xawhvz5f5z3irx38f6dg1qa5jvyg")
   #:module-subdir "turtlesim"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-index-cpp-jazzy
                             ros-geometry-msgs-jazzy
                             ros-rcl-interfaces-jazzy
                             ros-rclcpp-jazzy
                             ros-rclcpp-action-jazzy
                             ros-rosidl-default-generators-jazzy
                             ros-rosidl-default-runtime-jazzy
                             ros-std-msgs-jazzy
                             ros-std-srvs-jazzy
                             ros-action-msgs-jazzy
                             ros-service-msgs-jazzy
                             ros-builtin-interfaces-jazzy
                             ros-unique-identifier-msgs-jazzy
                             qtbase-5)
   #:home-page "https://github.com/ros/ros_tutorials"
   #:synopsis "Classic ROS 2 turtle simulation node (Qt5)"
   #:description
   "@code{turtlesim} is the canonical ROS 2 tutorial node: a small Qt5
window with a turtle that responds to @file{geometry_msgs/Twist}
commands.  Declared as a required dependency by the upstream
@code{slicer_ros2_module} CMakeLists so it's needed to build the
SlicerROS2 extension against @code{ros-jazzy}.")
   license:bsd-3))

(define-public ros-object-recognition-msgs-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name "object_recognition_msgs"
   #:version "2.0.0"
   #:repo "https://github.com/wg-perception/object_recognition_msgs"
   #:commit "19e949778095f35ca1cd3369596409f5a3e22558"
   #:hash (base32 "10783ny1qqhigyz92mw8s8v56c4ga6lmddnbz41878y5zil3sdyp")
   #:message-deps (list ros-rosidl-default-generators-jazzy
                        ros-rosidl-default-runtime-jazzy
                        ros-action-msgs-jazzy
                        ros-service-msgs-jazzy
                        ros-builtin-interfaces-jazzy
                        ros-unique-identifier-msgs-jazzy
                        ros-geometry-msgs-jazzy
                        ros-sensor-msgs-jazzy
                        ros-shape-msgs-jazzy
                        ros-std-msgs-jazzy)
   #:home-page "https://github.com/wg-perception/object_recognition_msgs"
   #:synopsis "Object-recognition message types for ROS 2"
   #:description
   "Message, service, and action definitions used by ROS 2 object
recognition pipelines (@code{RecognizedObject}, @code{Table},
@code{ObjectType}).  Dependency of @code{moveit_msgs} and
SlicerROS2.")
   license:bsd-3))

(define-public ros-octomap-msgs-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name "octomap_msgs"
   #:version "2.0.1"
   #:repo "https://github.com/OctoMap/octomap_msgs"
   #:commit "50eece2bfc2f3163b2fb70b9157356e12d375dff"
   #:hash (base32 "1bbahfr8cb6jc1zj2f8xbfql538nafrf3hnyf7cpfl4pxqsnrqib")
   ;; octomap_msgs ships a service (GetOctomap) so service_msgs is
   ;; required at code-generation time, even though package.xml
   ;; under-declares it.
   #:message-deps (list ros-rosidl-default-generators-jazzy
                        ros-rosidl-default-runtime-jazzy
                        ros-builtin-interfaces-jazzy
                        ros-geometry-msgs-jazzy
                        ros-service-msgs-jazzy
                        ros-std-msgs-jazzy)
   #:home-page "https://github.com/OctoMap/octomap_msgs"
   #:synopsis "OctoMap message types for ROS 2"
   #:description
   "@code{Octomap} and related message types used to transport octree
occupancy maps between ROS 2 nodes; required by @code{moveit_msgs}.")
   license:bsd-3))

(define-public ros-moveit-msgs-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name "moveit_msgs"
   #:version "2.6.0"
   #:repo "https://github.com/moveit/moveit_msgs"
   #:commit "55f802fe3ac455123efcdba1037d3abf2c8e4dcb"
   #:hash (base32 "10h1sww1d1fj1iwljkrkc45s1ncllnqxj3adslmiqacxla29crbr")
   #:message-deps (list ros-rosidl-default-generators-jazzy
                        ros-rosidl-default-runtime-jazzy
                        ros-action-msgs-jazzy
                        ros-service-msgs-jazzy
                        ros-builtin-interfaces-jazzy
                        ros-unique-identifier-msgs-jazzy
                        ros-geometry-msgs-jazzy
                        ros-object-recognition-msgs-jazzy
                        ros-octomap-msgs-jazzy
                        ros-sensor-msgs-jazzy
                        ros-shape-msgs-jazzy
                        ros-std-msgs-jazzy
                        ros-trajectory-msgs-jazzy)
   #:home-page "https://github.com/moveit/moveit_msgs"
   #:synopsis "MoveIt 2 motion-planning message types"
   #:description
   "Message, service, and action definitions used by MoveIt 2
(@code{RobotState}, @code{PlanningScene}, @code{Constraints},
@code{MotionPlanRequest}, @code{CollisionObject}, ...).  Pure interface
package; required by the SlicerROS2 module.")
   license:bsd-3))

;;;
;;; Touch haptic-device demo support (Laura Connolly's VirtualFixture
;;; reproducer).  The stack is:
;;;
;;;   xacro + joint_state_publisher + robot_state_publisher
;;;     -> parses ros2_sensable_omni_model URDF and publishes /tf
;;;   cisst + sawSensablePhantom[ROS2]  (packaged separately)
;;;     -> drives the 3D Systems Touch via OpenHaptics HD
;;;        and bridges CRTK topics onto ROS 2
;;;
;;; These are the pure-ament helpers required even before we tackle the
;;; cisst/saw stack; they are useful independent of the Touch demo too.
;;;

(define-public ros-xacro-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "xacro"
   #:version "2.2.0"
   #:repo "https://github.com/ros/xacro"
   #:commit "4328397b74af72791f4b15016600271c7b92f68d"
   #:hash (base32 "0dqxxxrsd0biifhf8kyzy6mlg8jlbqrz8x1qc8nb45sn9gx15hc6")
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-python-jazzy
                             ros-ament-index-python-jazzy
                             python-pyyaml)
   #:home-page "https://github.com/ros/xacro"
   #:synopsis "XML macro language for URDF"
   #:description
   "@code{xacro} is the standard XML macro language used by ROS robot
description files to generate URDF from parameterised templates.  The
@command{xacro} command is invoked at launch time by the Touch demo's
@code{sensable_phantom_rviz.launch.py} to expand the URDF shipped in
@code{sensable_omni_model}.")
   license:bsd-3))

(define-public ros-joint-state-publisher-jazzy
  ;; package.xml declares: BSD
  (with-license
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "joint_state_publisher"
   #:version "2.4.3"
   #:repo "https://github.com/ros/joint_state_publisher"
   #:commit "17aa21a4d51fec04047f50ab5ec3931f59f42fab"
   #:hash (base32 "0jjw8ngagqhy86bdgjawgpk97mg60ib0mprpf9fida9wljrz7win")
   #:module-subdir "joint_state_publisher"
   #:propagated-inputs (list ros-rclpy-jazzy
                             ros-sensor-msgs-jazzy
                             ros-std-msgs-jazzy)
   #:home-page "https://github.com/ros/joint_state_publisher"
   #:synopsis "Aggregate joint state sources into a single /joint_states topic"
   #:description
   "@code{joint_state_publisher} is a ROS 2 node that subscribes to one
or more @code{sensor_msgs/JointState} topics (its @var{source_list}
parameter) and republishes the merged state on @code{/joint_states}.
Used by the Touch demo to forward @code{/arm/measured_js} from the
Sensable Phantom driver into @code{robot_state_publisher}.")
   license:bsd-3))

;;
;; jhu-cisst/cisst-ros is a monorepo containing cisst_msgs,
;; cisst_ros_bridge and cisst_ros_crtk as three ament sub-packages.
;; It supersedes the deprecated ros2_cisst_msgs / cisst_ros2_bridge /
;; cisst_ros2_crtk repos and matches the names sawControllers/ros
;; and sawSensablePhantom/ros actually use (and provides the
;; cisst_ral ROS 1/2 abstraction they require).
;;
;; Pinned to post-3.0.0 commit f6184aa — introduces the
;; required_interface_name_for helper and the 6-argument
;; bridge_interface_provided overload needed by saw_controllers_ros,
;; but stops before 4.0.0's CartesianState/servo_cs additions which
;; depend on an unreleased crtk_msgs with the new message type.
(define %cisst-ros-commit "f6184aa310f230e2853ef252a3b52a5bca81a09e")
(define %cisst-ros-hash
  (base32 "105n9iqlark1yj0smjdffshxgac57qagi3ycww822vn86i72qi0d"))

(define-public ros-crtk-msgs-jazzy
  ;; package.xml declares: MIT
  (with-license
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name "crtk_msgs"
   #:version "1.1.0"
   #:repo "https://github.com/collaborative-robotics/ros2_crtk_msgs"
   #:commit "444014f8f63544a59f34e78e8fd1891256f10dac"
   #:hash (base32 "0015ipvrk14ab713sy48p0ygw4mm99afsh45snx25ppfh2h6aakh")
   #:message-deps (list ros-rosidl-default-generators-jazzy
                        ros-rosidl-default-runtime-jazzy
                        ros-builtin-interfaces-jazzy
                        ros-rclcpp-jazzy
                        ros-std-msgs-jazzy
                        ros-geometry-msgs-jazzy)
   #:home-page "https://github.com/collaborative-robotics/ros2_crtk_msgs"
   #:synopsis "CRTK (collaborative-robotics) ROS 2 message definitions"
   #:description
   "Interface package for the Collaborative Robotics Toolkit (CRTK)
naming convention used by the JHU cisst-SAW stack.")
   license:expat))

(define-public ros-cisst-msgs-jazzy
  ;; package.xml declares: CISST
  (with-license
  (make-ros2-rosidl-interface-package
   #:distro jazzy-distro
   #:ros-name "cisst_msgs"
   #:version "3.0.0"
   #:repo "https://github.com/jhu-cisst/cisst-ros"
   #:commit %cisst-ros-commit
   #:hash %cisst-ros-hash
   #:module-subdir "cisst_msgs"
   #:message-deps (list ros-rosidl-default-generators-jazzy
                        ros-rosidl-default-runtime-jazzy
                        ros-builtin-interfaces-jazzy
                        ros-rclcpp-jazzy
                        ros-std-msgs-jazzy
                        ros-sensor-msgs-jazzy
                        ros-geometry-msgs-jazzy)
   #:home-page "https://github.com/jhu-cisst/cisst-ros"
   #:synopsis "JHU cisst-specific ROS 2 message definitions"
   #:description
   "Interface package for cisst-specific ROS 2 messages (BoolStamped,
DoubleVec, IntervalStatistics, ConvertFloat64Array).  Sub-package of
the jhu-cisst/cisst-ros monorepo.")
   cisst-license))

(define-public ros-cisst-ros-bridge-jazzy
  ;; package.xml declares: CISST
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "cisst_ros_bridge"
   #:version "3.0.0"
   #:repo "https://github.com/jhu-cisst/cisst-ros"
   #:commit %cisst-ros-commit
   #:hash %cisst-ros-hash
   #:module-subdir "cisst_ros_bridge"
   ;; cisst 1.4's prmStateJoint::Name() returns std::vector<std::string>&;
   ;; patch mtsROSToCISST.cpp to call resize() instead of SetSize().
   #:patches '("cisst-ros-fix-name-resize.patch")
   #:extra-inputs (list cisst cisst-netlib)
   #:extra-configure-flags
   #~(list (string-append "-Dcisst_DIR="
                          #$cisst
                          "/share/cisst-1.4/cmake"))
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-rclcpp-jazzy
                             ros-std-msgs-jazzy
                             ros-std-srvs-jazzy
                             ros-geometry-msgs-jazzy
                             ros-sensor-msgs-jazzy
                             ros-diagnostic-msgs-jazzy
                             ros-cisst-msgs-jazzy
                             ros-tf2-ros-jazzy
                             ros-tf2-msgs-jazzy)
   #:home-page "https://github.com/jhu-cisst/cisst-ros"
   #:synopsis "Bridge cisst/SAW multi-task components to ROS 2 topics"
   #:description
   "@code{cisst_ros_bridge} (from the jhu-cisst/cisst-ros monorepo)
provides @code{mtsROSBridge} — the translation layer between cisst's
@code{mtsComponent} interfaces and ROS 2 publishers/subscribers — plus
the @code{cisst_ral} ROS 1/2 abstraction namespace consumed by the
saw-components' ROS wrappers.")
   cisst-license))

(define-public ros-cisst-ros-crtk-jazzy
  ;; package.xml declares: CISST
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "cisst_ros_crtk"
   #:version "3.0.0"
   #:repo "https://github.com/jhu-cisst/cisst-ros"
   #:commit %cisst-ros-commit
   #:hash %cisst-ros-hash
   #:module-subdir "cisst_ros_crtk"
   #:extra-inputs (list cisst cisst-netlib)
   #:extra-configure-flags
   #~(list (string-append "-Dcisst_DIR="
                          #$cisst
                          "/share/cisst-1.4/cmake"))
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-cisst-ros-bridge-jazzy
                             ros-crtk-msgs-jazzy
                             ros-rclcpp-jazzy
                             ros-std-msgs-jazzy
                             ros-std-srvs-jazzy
                             ros-geometry-msgs-jazzy
                             ros-sensor-msgs-jazzy
                             ros-diagnostic-msgs-jazzy
                             ros-cisst-msgs-jazzy
                             ros-tf2-ros-jazzy
                             ros-tf2-msgs-jazzy)
   #:home-page "https://github.com/jhu-cisst/cisst-ros"
   #:synopsis "CRTK (collaborative robotics) ROS 2 bridge for cisst"
   #:description
   "@code{cisst_ros_crtk} (from the jhu-cisst/cisst-ros monorepo)
layers the CRTK naming convention on top of @code{cisst_ros_bridge}:
@code{mts_ros_crtk_bridge_provided} exposes all CRTK interfaces
(@code{measured_js}, @code{measured_cp}, @code{servo_cf},
@code{operating_state}, ...) of an @code{mtsComponent} as ROS 2
topics/services.")
   cisst-license))

(define-public ros-sensable-omni-model-jazzy
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "sensable_omni_model"
   #:version "0.0.0"
   #:repo "https://github.com/jhu-saw/ros2_sensable_omni_model"
   #:commit "0af819b9b7547ebe5b6ad0c316b81faa5a321b14"
   #:hash (base32 "0ijyryar7fmxinfm2lg2fi0vvxrs8cnzam592yh3bsmq4w26vdks")
   #:propagated-inputs (list ros-rclpy-jazzy
                             ros-sensor-msgs-jazzy)
   #:license license:expat
   #:home-page "https://github.com/jhu-saw/ros2_sensable_omni_model"
   #:synopsis "URDF and mesh model of the 3D Systems Touch (Sensable Omni)"
   #:description
   "Pure-data ament package containing the URDF, xacro, STL meshes, and
an RViz config for the 3D Systems Touch haptic device (formerly the
Sensable Phantom Omni).  Consumed by @code{robot_state_publisher} when
running Laura Connolly's SlicerROS2 Touch teleoperation demo."))

(define-public ros-saw-controllers-ros-jazzy
  ;; package.xml declares: cisst
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "saw_controllers_ros"
   #:version "2.3.0"
   #:repo "https://github.com/jhu-saw/sawControllers"
   #:commit "cc8870e20ef0954745a83cbc4eda7d167e3bda9a"
   #:hash (base32 "0ih28k1b09hnqn4crk0ffpk6rrjxcnnld0y8xcsxyfk0vijnly3n")
   #:module-subdir "ros"
   #:extra-inputs (list cisst cisst-netlib saw-keyboard saw-controllers
                        qtbase-5 qtxmlpatterns-5)
   #:extra-configure-flags
   #~(list (string-append "-Dcisst_DIR="
                          #$cisst
                          "/share/cisst-1.4/cmake")
           (string-append "-DsawControllers_DIR="
                          #$saw-controllers
                          "/share/sawControllers")
           (string-append "-DsawKeyboard_DIR="
                          #$saw-keyboard
                          "/share/sawKeyboard"))
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-cisst-ros-bridge-jazzy
                             ros-cisst-ros-crtk-jazzy
                             ros-crtk-msgs-jazzy
                             ros-rclcpp-jazzy)
   #:home-page "https://github.com/jhu-saw/sawControllers"
   #:synopsis "ROS 2 bridge for cisst/SAW controllers"
   #:description
   "@code{saw_controllers_ros} exposes the JHU sawControllers PID /
gravity-compensation / teleop components as ROS 2 CRTK-bridged nodes.
Sub-package of jhu-saw/sawControllers built from the @file{ros/}
subdirectory against our saw-controllers core package.")
   cisst-license))

(define-public ros-sensable-phantom-jazzy
  ;; package.xml declares: cisst
  (with-license
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "sensable_phantom"
   #:version "1.1.0"
   ;; Links libHD; its closure holds the OpenHaptics SDK and the Touch
   ;; driver, whose EULAs forbid redistribution.
   #:substitutable? #f
   #:repo "https://github.com/jhu-saw/sawSensablePhantom"
   #:commit "64c8b05ec2263a93a1ebd1a2bd508c2c46d024a9"
   #:hash (base32 "1a32y6qdsrpyvq9i2v0w5kw1xbngbi4nkm4rxvn83kaddwy4jm6b")
   #:module-subdir "ros"
   #:extra-inputs (list cisst cisst-netlib
                        saw-keyboard saw-controllers saw-sensable-phantom
                        qtbase-5 qtxmlpatterns-5
                        ;; libHD; the sensable_phantom executable
                        ;; links against it directly, not just through
                        ;; libsawSensablePhantom.so's NEEDED.
                        (@ (systole packages openhaptics) openhaptics-sdk)
                        ;; libPhantomIOLib42.so — libHD's DT_NEEDED
                        ;; that's dlopen'd at runtime, but the final
                        ;; executable link requires its symbols
                        ;; (get_phantom_rate, get_status_light, ...).
                        (@ (systole packages openhaptics) touch-driver))
   #:extra-configure-flags
   #~(list (string-append "-Dcisst_DIR="
                          #$cisst
                          "/share/cisst-1.4/cmake")
           (string-append "-DsawSensablePhantom_DIR="
                          #$saw-sensable-phantom
                          "/share/sawSensablePhantom")
           (string-append "-DsawControllers_DIR="
                          #$saw-controllers
                          "/share/sawControllers")
           (string-append "-DsawKeyboard_DIR="
                          #$saw-keyboard
                          "/share/sawKeyboard")
           ;; libHD DT_NEEDED's libPhantomIOLib42.so (from touch-driver),
           ;; which is only dlopen'd at runtime.  Tell ld to ignore
           ;; unresolved symbols from shared libs at executable link.
           "-DCMAKE_EXE_LINKER_FLAGS=-Wl,--unresolved-symbols=ignore-in-shared-libs")
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-cisst-ros-bridge-jazzy
                             ros-cisst-ros-crtk-jazzy
                             ros-crtk-msgs-jazzy
                             ros-rclcpp-jazzy
                             ros-xacro-jazzy
                             ros-joint-state-publisher-jazzy
                             ros-robot-state-publisher-jazzy
                             ros-sensable-omni-model-jazzy)
   #:home-page "https://github.com/jhu-saw/sawSensablePhantom"
   #:synopsis "3D Systems Touch haptic device ROS 2 node (sensable_phantom)"
   #:description
   "@code{sensable_phantom} is the JHU cisst-SAW ROS 2 executable that
drives the 3D Systems Touch haptic device over OpenHaptics and
publishes the device state on CRTK topics (@code{/arm/measured_js},
@code{/arm/measured_cp}, @code{/arm/measured_cf}, @code{/arm/operating_state})
while subscribing to @code{/arm/servo_cf} for haptic feedback.  Ships
the @file{sensable_phantom_rviz.launch.py} launch file used by Laura
Connolly's SlicerROS2 Touch teleoperation demo.

At runtime this package pulls in @code{touch-driver} and
@code{openhaptics-sdk} transitively through @code{saw-sensable-phantom},
so installing @code{ros-sensable-phantom-jazzy} into a profile gives
a complete Touch ROS 2 node ready to @code{ros2 run sensable_phantom
sensable_phantom}.")
   cisst-license))

;;;
;;; Completing ros_base.
;;;
;;; The packages below are the remaining non-meta members of the
;;; ros_core and ros_base variants (ros2/variants) for Jazzy.  Not
;;; packaged, on purpose: the Fast DDS middleware and its typesupports
;;; (Cyclone DDS is the middleware here), RTI Connext (proprietary),
;;; iceoryx (optional shared-memory transport of Cyclone DDS),
;;; rosidl_generator_rs (Rust bindings), gtest_vendor/gmock_vendor
;;; (Guix's googletest is used directly) and the pure meta-packages
;;; (ros_core, ros_base, common_interfaces, geometry2, rosbag2,
;;; ros2cli_common_extensions), whose role ros-jazzy plays.

(define-public ros-ament-cmake-auto-jazzy
  (ament-cmake-subpkg
   "ament_cmake_auto"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-gmock-jazzy
                             ros-ament-cmake-gtest-jazzy)
   #:synopsis "Convenience CMake functions for ament packages"
   #:description
   "@code{ament_cmake_auto} provides @code{ament_auto_find_build_dependencies},
@code{ament_auto_add_library} and related functions that derive the build
from the dependencies declared in @file{package.xml}."))

;;; ament/ament_lint — linters and their CMake test integration.

(define %ament-lint-repo "https://github.com/ament/ament_lint")
(define %ament-lint-commit "9121ac787058642730206a52daba614f9c86b0fb")
(define %ament-lint-hash
  (base32 "1ndw339ihj7rkszl5vyd0a2a198m11l0fx58gfrrv0ryxqlninwi"))
(define %ament-lint-version "0.17.5")

(define* (ament-lint-subpkg ros-name #:key
                            (python? #f)
                            (propagated-inputs '())
                            synopsis description)
  "Helper for the sub-packages of ament/ament_lint (jazzy).  PYTHON?
selects the ament_python factory for the linters themselves; their
ament_cmake_* wrappers are CMake packages."
  ((if python?
       make-ros2-ament-python-package
       make-ros2-ament-cmake-package)
   #:distro jazzy-distro
   #:ros-name ros-name
   #:version %ament-lint-version
   #:repo %ament-lint-repo
   #:commit %ament-lint-commit
   #:hash %ament-lint-hash
   #:module-subdir ros-name
   #:propagated-inputs propagated-inputs
   #:home-page %ament-lint-repo
   #:synopsis synopsis
   #:description description))

(define-public ros-ament-lint-jazzy
  (ament-lint-subpkg
   "ament_lint"
   #:python? #t
   #:synopsis "Common API of the ament linters"
   #:description
   "@code{ament_lint} holds the code shared by the ament linter
packages, such as the xUnit result file writer."))

(define-public ros-ament-copyright-jazzy
  (ament-lint-subpkg
   "ament_copyright"
   #:python? #t
   #:propagated-inputs (list ros-ament-lint-jazzy
                             python-importlib-metadata)
   #:synopsis "Copyright and license checker for ROS 2 sources"
   #:description
   "@command{ament_copyright} checks that source files carry copyright
and license notices."))

(define-public ros-ament-cppcheck-jazzy
  (ament-lint-subpkg
   "ament_cppcheck"
   #:python? #t
   #:propagated-inputs (list cppcheck)
   #:synopsis "Cppcheck static analysis for ROS 2 packages"
   #:description
   "@command{ament_cppcheck} runs Cppcheck on C and C++ code and writes
xUnit result files."))

(define-public ros-ament-cpplint-jazzy
  ;; package.xml declares: Apache License 2.0 | BSD (bundled cpplint)
  (with-license
   (ament-lint-subpkg
    "ament_cpplint"
    #:python? #t
    #:synopsis "Google C++ style checking for ROS 2 packages"
    #:description
    "@command{ament_cpplint} checks C and C++ code against the Google
style conventions with a bundled copy of cpplint and writes xUnit result
files.")
   (list license:asl2.0 license:bsd-3)))

;; Guix removed this package in a2dbd24cdd (2026-12-15): its upstream is
;; unmaintained.  ament_flake8 still depends on it, so its last definition
;; lives here, for this module only.
(define python-flake8-docstrings
  (package
    (name "python-flake8-docstrings")
    (version "1.7.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/pycqa/flake8-docstrings")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0a9cx11rz9asb4xkz7dg65kx8mpa74xqh5qp3lsiy74y4idwp9qi"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))      ;there are no tests
    (propagated-inputs (list python-flake8 python-pydocstyle))
    (native-inputs (list python-setuptools))
    (home-page "https://github.com/pycqa/flake8-docstrings")
    (synopsis "Extension for flake8 which uses pydocstyle to check docstrings")
    (description
     "This package provides an extension for flake8 which uses pydocstyle to
check docstrings.")
    (license license:expat)))

(define-public ros-ament-flake8-jazzy
  (ament-lint-subpkg
   "ament_flake8"
   #:python? #t
   #:propagated-inputs (list ros-ament-lint-jazzy
                             python-flake8
                             python-flake8-builtins
                             python-flake8-comprehensions
                             python-flake8-docstrings
                             python-flake8-import-order
                             python-flake8-quotes)
   #:synopsis "flake8 checking for ROS 2 Python code"
   #:description
   "@command{ament_flake8} checks Python code for style and syntax with
flake8 and the plugins ROS 2 enables by default."))

(define-public ros-ament-lint-cmake-jazzy
  (ament-lint-subpkg
   "ament_lint_cmake"
   #:python? #t
   #:synopsis "CMake code linting for ROS 2 packages"
   #:description
   "@command{ament_lint_cmake} lints CMake code with a bundled copy of
cmakelint and writes xUnit result files."))

(define-public ros-ament-pep257-jazzy
  ;; package.xml declares: Apache License 2.0 | MIT
  (with-license
   (ament-lint-subpkg
    "ament_pep257"
    #:python? #t
    #:propagated-inputs (list ros-ament-lint-jazzy
                              python-pydocstyle)
    #:synopsis "PEP 257 docstring checking for ROS 2 Python code"
    #:description
    "@command{ament_pep257} checks Python docstrings against PEP 257
with pydocstyle and writes xUnit result files.")
   (list license:asl2.0 license:expat)))

(define-public ros-uncrustify-vendor-jazzy
  ;; package.xml declares: Apache License 2.0 | GNU General Public License v2.0
  (with-license
   (make-ros2-ament-cmake-package
    #:distro jazzy-distro
    #:ros-name "uncrustify_vendor"
    #:version "3.0.1"
    #:repo "https://github.com/ament/uncrustify_vendor"
    #:commit "e3492bf8846c36e8686a11f2af45f361be8a790b"
    #:hash (base32 "0d273ff76ckyrk9181flx1a13zy4b94ck4nyspra73a6dqhsg4j9")
    #:propagated-inputs (list ros-ament-cmake-jazzy
                              ros-ament-cmake-vendor-package-jazzy
                              uncrustify)
    #:home-page "https://github.com/ament/uncrustify_vendor"
    #:synopsis "ROS 2 vendor wrapper around system uncrustify"
    #:description
    "Thin shim that lets ROS 2 packages depend on
@code{uncrustify_vendor} and find the @command{uncrustify} shipped by
Guix; no external project is built.")
   (list license:asl2.0 license:gpl2)))

(define-public ros-ament-uncrustify-jazzy
  (ament-lint-subpkg
   "ament_uncrustify"
   #:python? #t
   #:propagated-inputs (list ros-uncrustify-vendor-jazzy)
   #:synopsis "uncrustify style checking for ROS 2 C and C++ code"
   #:description
   "@command{ament_uncrustify} checks and reformats C and C++ code with
uncrustify and the ROS 2 configuration, and writes xUnit result
files."))

(define-public ros-ament-xmllint-jazzy
  (ament-lint-subpkg
   "ament_xmllint"
   #:python? #t
   #:propagated-inputs (list ros-ament-lint-jazzy
                             libxml2)
   #:synopsis "XML checking for ROS 2 packages"
   #:description
   "@command{ament_xmllint} validates XML files, such as package
manifests, with xmllint and writes xUnit result files."))

(define-public ros-ament-lint-auto-jazzy
  (ament-lint-subpkg
   "ament_lint_auto"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy
                             ros-ament-cmake-test-jazzy)
   #:synopsis "Run the linters a ROS 2 package declares"
   #:description
   "@code{ament_lint_auto} adds a test for every linter listed as a test
dependency in @file{package.xml}."))

(define* (ament-cmake-linter ros-name linter what)
  (ament-lint-subpkg
   ros-name
   #:propagated-inputs (list ros-ament-cmake-core-jazzy
                             ros-ament-cmake-test-jazzy
                             linter)
   #:synopsis (string-append "CMake API for " what " in ROS 2 packages")
   #:description
   (string-append "@code{" ros-name "} registers " what " as a CTest
test of an ament_cmake package.")))

(define-public ros-ament-cmake-copyright-jazzy
  (ament-cmake-linter "ament_cmake_copyright" ros-ament-copyright-jazzy
                      "the copyright check"))

(define-public ros-ament-cmake-cppcheck-jazzy
  (ament-cmake-linter "ament_cmake_cppcheck" ros-ament-cppcheck-jazzy
                      "Cppcheck"))

(define-public ros-ament-cmake-cpplint-jazzy
  (ament-cmake-linter "ament_cmake_cpplint" ros-ament-cpplint-jazzy
                      "cpplint"))

(define-public ros-ament-cmake-flake8-jazzy
  (ament-cmake-linter "ament_cmake_flake8" ros-ament-flake8-jazzy
                      "flake8"))

(define-public ros-ament-cmake-lint-cmake-jazzy
  (ament-cmake-linter "ament_cmake_lint_cmake" ros-ament-lint-cmake-jazzy
                      "cmakelint"))

(define-public ros-ament-cmake-pep257-jazzy
  (ament-cmake-linter "ament_cmake_pep257" ros-ament-pep257-jazzy
                      "the PEP 257 check"))

(define-public ros-ament-cmake-uncrustify-jazzy
  (ament-cmake-linter "ament_cmake_uncrustify" ros-ament-uncrustify-jazzy
                      "uncrustify"))

(define-public ros-ament-cmake-xmllint-jazzy
  (ament-cmake-linter "ament_cmake_xmllint" ros-ament-xmllint-jazzy
                      "xmllint"))

(define-public ros-ament-lint-common-jazzy
  (ament-lint-subpkg
   "ament_lint_common"
   #:propagated-inputs (list ros-ament-cmake-core-jazzy
                             ros-ament-cmake-export-dependencies-jazzy
                             ros-ament-cmake-copyright-jazzy
                             ros-ament-cmake-cppcheck-jazzy
                             ros-ament-cmake-cpplint-jazzy
                             ros-ament-cmake-flake8-jazzy
                             ros-ament-cmake-lint-cmake-jazzy
                             ros-ament-cmake-pep257-jazzy
                             ros-ament-cmake-uncrustify-jazzy
                             ros-ament-cmake-xmllint-jazzy)
   #:synopsis "The linters ROS 2 packages commonly enable"
   #:description
   "@code{ament_lint_common} depends on the set of linters most ROS 2
packages run through @code{ament_lint_auto}."))

;;; Environment, launch testing and command-line extensions.

(define-public ros-ros-environment-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "ros_environment"
   #:version "4.2.1"
   #:repo "https://github.com/ros/ros_environment"
   #:commit "700bc3fe477cbe64cf50863968a4fbee2833ecff"
   #:hash (base32 "1a11d71g0hy0pkp2smcrc9gwqbca9z0fx2cpxjixi572dv16f0bp")
   #:propagated-inputs (list ros-ament-cmake-core-jazzy)
   #:home-page "https://github.com/ros/ros_environment"
   #:synopsis "ROS_VERSION and ROS_DISTRO environment hooks"
   #:description
   "@code{ros_environment} installs the environment hooks that set
@env{ROS_VERSION}, @env{ROS_DISTRO}, @env{ROS_PYTHON_VERSION} and
@env{ROS_AUTOMATIC_DISCOVERY_RANGE} when a ROS 2 workspace is
sourced."))

(define-public ros-launch-testing-ros-jazzy
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "launch_testing_ros"
   #:version "0.26.13"
   #:repo "https://github.com/ros2/launch_ros"
   #:commit "97b758478d8bf343a1e83ab419210d790da53d80"
   #:hash (base32 "08c6wswy6iv529r1z1slynki90mx49zcy5bwb8kc2gs1r6ghjfxp")
   #:module-subdir "launch_testing_ros"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-launch-ros-jazzy
                             ros-launch-testing-jazzy
                             ros-rclpy-jazzy)
   #:home-page "https://github.com/ros2/launch_ros"
   #:synopsis "ROS 2 helpers for launch_testing"
   #:description
   "@code{launch_testing_ros} adds ROS-aware helpers, such as message
waiting and node fixtures, to @code{launch_testing}."))

(define-public ros-ros2doctor-jazzy
  (ros2cli-subpkg
   "ros2doctor"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-rclpy-jazzy
                             ros-ros2cli-jazzy
                             ros-ros-environment-jazzy
                             ros-std-msgs-jazzy
                             python-catkin-pkg
                             python-importlib-metadata
                             python-psutil
                             python-rosdistro)
   #:synopsis "ros2 doctor — check a ROS 2 setup for problems"
   #:description
   "Implements @command{ros2 doctor}, which reports platform, network,
middleware and package information and warns about common problems."))

(define-public ros-ros2plugin-jazzy
  ;; Lives in ros/pluginlib, not ros2/ros2cli.
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "ros2plugin"
   #:version "5.4.6"
   #:repo "https://github.com/ros/pluginlib"
   #:commit "d09dc3eb672b6b4ea3a7c8f2c1189e08bbbfa1e1"
   #:hash (base32 "1h95da4kf6b5m0r9pfbmypsga31lixwph230b5pzi6nmls80wh4i")
   #:module-subdir "ros2plugin"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-rclpy-jazzy
                             ros-ros2cli-jazzy
                             ros-ros2pkg-jazzy)
   #:home-page "https://github.com/ros/pluginlib"
   #:synopsis "ros2 plugin — list pluginlib plugins"
   #:description
   "Implements @command{ros2 plugin list}, which lists the plugins
registered with pluginlib."))

(define %sros2-repo "https://github.com/ros2/sros2")
(define %sros2-commit "80a08ffa1bccd2de602c2acd120b209ad5f8ce83")
(define %sros2-hash
  (base32 "0705xib018gl9kb1zskfy280vawsr2ajpn0l53v981y7rgvfg8ml"))
(define %sros2-version "0.13.6")

(define %sros2-base
  (make-ros2-ament-python-package
   #:distro jazzy-distro
   #:ros-name "sros2"
   #:version %sros2-version
   #:repo %sros2-repo
   #:commit %sros2-commit
   #:hash %sros2-hash
   #:module-subdir "sros2"
   #:propagated-inputs (list ros-ament-index-python-jazzy
                             ros-rclpy-jazzy
                             ros-ros2cli-jazzy
                             python-argcomplete
                             python-cryptography
                             python-importlib-resources
                             python-lxml)
   #:home-page %sros2-repo
   #:synopsis "ros2 security — manage ROS 2 security keys"
   #:description
   "@code{sros2} implements @command{ros2 security}, which creates the
keystore, enclaves and permission files of secure ROS 2 (DDS
Security)."))

(define-public ros-sros2-jazzy
  (package
    (inherit %sros2-base)
    (arguments
     (substitute-keyword-arguments (package-arguments %sros2-base)
       ((#:phases phases)
        ;; Importing sros2 looks its own share directory up in the ament
        ;; index, so the import check needs the output on the path.
        #~(modify-phases #$phases
            (add-before 'sanity-check 'add-output-to-ament-prefix-path
              (lambda _
                (setenv "AMENT_PREFIX_PATH"
                        (string-append #$output ":"
                                       (or (getenv "AMENT_PREFIX_PATH")
                                           "")))))))))))

(define-public ros-sros2-cmake-jazzy
  (make-ros2-ament-cmake-package
   #:distro jazzy-distro
   #:ros-name "sros2_cmake"
   #:version %sros2-version
   #:repo %sros2-repo
   #:commit %sros2-commit
   #:hash %sros2-hash
   #:module-subdir "sros2_cmake"
   #:propagated-inputs (list ros-ament-cmake-jazzy
                             ros-ament-cmake-test-jazzy
                             ros-ros2cli-jazzy
                             ros-sros2-jazzy)
   #:home-page %sros2-repo
   #:synopsis "CMake macros to set up ROS 2 security for tests"
   #:description
   "@code{sros2_cmake} provides @code{ros2_secure_node}, which generates
the security files a node needs when tests run with DDS Security."))

;;; More of common_interfaces and geometry2.

(define-public ros-sensor-msgs-py-jazzy
  ;; package.xml declares: BSD
  (with-license
   (make-ros2-ament-python-package
    #:distro jazzy-distro
    #:ros-name "sensor_msgs_py"
    #:version %common-interfaces-version
    #:repo %common-interfaces-repo
    #:commit %common-interfaces-commit
    #:hash %common-interfaces-hash
    #:module-subdir "sensor_msgs_py"
    #:propagated-inputs (list ros-sensor-msgs-jazzy
                              ros-std-msgs-jazzy
                              python-numpy)
    #:home-page %common-interfaces-repo
    #:synopsis "Python helpers for sensor_msgs point clouds"
    #:description
    "@code{sensor_msgs_py} creates and reads @code{PointCloud2} messages
from Python, converting to and from NumPy arrays.")
   license:bsd-3))

(define-public ros-tf2-bullet-jazzy
  ;; package.xml declares: BSD
  (with-license
   (geometry2-subpkg
    "tf2_bullet"
    #:propagated-inputs (list ros-ament-cmake-jazzy
                              ros-geometry-msgs-jazzy
                              ros-tf2-jazzy
                              ros-tf2-ros-jazzy
                              bullet)
    #:synopsis "tf2 conversions for Bullet types"
    #:description
    "@code{tf2_bullet} converts between tf2 transforms and the vector and
transform types of the Bullet physics library.")
   license:bsd-3))

(define-public ros-tf2-tools-jazzy
  ;; package.xml declares: BSD
  (with-license
   (make-ros2-ament-python-package
    #:distro jazzy-distro
    #:ros-name "tf2_tools"
    #:version %geometry2-version
    #:repo %geometry2-repo
    #:commit %geometry2-commit
    #:hash %geometry2-hash
    #:module-subdir "tf2_tools"
    #:propagated-inputs (list ros-rclpy-jazzy
                              ros-tf2-msgs-jazzy
                              ros-tf2-py-jazzy
                              ros-tf2-ros-py-jazzy
                              graphviz
                              python-pyyaml)
    #:home-page %geometry2-repo
    #:synopsis "Inspection tools for the tf2 transform tree"
    #:description
    "@code{tf2_tools} provides @command{view_frames}, which draws the
current tf2 transform tree to a PDF with Graphviz.")
   license:bsd-3))

(define-public ros-python-orocos-kdl-vendor-jazzy
  ;; package.xml declares: Apache License 2.0 | LGPL-2.1-or-later
  (with-license
   (make-ros2-ament-cmake-package
    #:distro jazzy-distro
    #:ros-name "python_orocos_kdl_vendor"
    #:version "0.5.2"
    #:repo "https://github.com/ros2/orocos_kdl_vendor"
    #:commit "54d67325699a06bf9d2e7ba66161526f09138d63"
    #:hash (base32 "0rzi2qm24fvxsxfjgah7sqa5v0b43fn19cfw3s8isafj95h3kms5")
    #:module-subdir "python_orocos_kdl_vendor"
    ;; PyKDL from Guix must be importable at configure time, or the
    ;; package fetches and builds its own copy.
    #:propagated-inputs (list ros-ament-cmake-jazzy
                              ros-ament-cmake-python-jazzy
                              ros-orocos-kdl-vendor-jazzy
                              ros-pybind11-vendor-jazzy
                              ros-python-cmake-module-jazzy
                              python-orocos-kinematics-dynamics)
    #:home-page "https://github.com/ros2/orocos_kdl_vendor"
    #:synopsis "ROS 2 vendor wrapper around PyKDL"
    #:description
    "Thin shim that lets ROS 2 packages depend on
@code{python_orocos_kdl_vendor} and import the PyKDL bindings shipped
by Guix; no external project is built.")
   (list license:asl2.0 license:lgpl2.1+)))

;;;
;;; Aggregation meta-package.
;;;
;;; Phase 1 will grow this package's propagated-inputs tier by tier until
;;; it pulls in all of `ros_core'.  For now it is an empty meta that
;;; carries the native-search-paths so downstream profiles are correctly
;;; configured from day one.

;;;
;;; Phase 1 ros_core package list — every public ROS 2 Jazzy package
;;; defined above.  ros-jazzy propagates this set so installing the
;;; meta-package gives you a complete usable ROS 2 environment.

(define %ros-core-jazzy-packages
  (list
   ;; ament tooling
   ros-ament-package-jazzy
   ros-ament-cmake-core-jazzy
   ros-ament-cmake-export-definitions-jazzy
   ros-ament-cmake-export-dependencies-jazzy
   ros-ament-cmake-export-include-directories-jazzy
   ros-ament-cmake-export-interfaces-jazzy
   ros-ament-cmake-export-libraries-jazzy
   ros-ament-cmake-export-link-flags-jazzy
   ros-ament-cmake-export-targets-jazzy
   ros-ament-cmake-include-directories-jazzy
   ros-ament-cmake-libraries-jazzy
   ros-ament-cmake-target-dependencies-jazzy
   ros-ament-cmake-version-jazzy
   ros-ament-cmake-python-jazzy
   ros-ament-cmake-gtest-jazzy
   ros-ament-cmake-gmock-jazzy
   ros-ament-cmake-test-jazzy
   ros-ament-cmake-pytest-jazzy
   ros-ament-cmake-gen-version-h-jazzy
   ros-ament-cmake-vendor-package-jazzy
   ros-ament-cmake-jazzy
   ros-ament-index-python-jazzy
   ros-ament-index-cpp-jazzy
   ros-domain-coordinator-jazzy
   ros-ament-cmake-ros-jazzy

   ;; core C/C++ utility libraries
   ros-rcutils-jazzy
   ros-rcpputils-jazzy

   ;; rosidl pipeline
   ros-rosidl-typesupport-interface-jazzy
   ros-rosidl-runtime-c-jazzy
   ros-rosidl-runtime-cpp-jazzy
   ros-rosidl-cli-jazzy
   ros-rosidl-adapter-jazzy
   ros-rosidl-parser-jazzy
   ros-rosidl-pycommon-jazzy
   ros-rosidl-cmake-jazzy
   ros-rosidl-generator-type-description-jazzy
   ros-rosidl-generator-c-jazzy
   ros-rosidl-generator-cpp-jazzy
   ros-rosidl-typesupport-introspection-c-jazzy
   ros-rosidl-typesupport-introspection-cpp-jazzy
   ros-rosidl-dynamic-typesupport-jazzy
   ros-rosidl-typesupport-c-jazzy
   ros-rosidl-typesupport-cpp-jazzy
   ros-rosidl-core-generators-jazzy
   ros-rosidl-core-runtime-jazzy
   ros-rosidl-default-generators-jazzy
   ros-rosidl-default-runtime-jazzy

   ;; rmw + DDS middleware
   ros-rmw-jazzy
   ros-rmw-implementation-cmake-jazzy
   ros-rmw-dds-common-jazzy
   ros-tracetools-jazzy
   ros-rmw-cyclonedds-cpp-jazzy
   ros-rmw-implementation-jazzy

   ;; base interface messages
   ros-builtin-interfaces-jazzy
   ros-service-msgs-jazzy
   ros-type-description-interfaces-jazzy
   ros-rosgraph-msgs-jazzy
   ros-rcl-interfaces-jazzy
   ros-statistics-msgs-jazzy
   ros-lifecycle-msgs-jazzy
   ros-unique-identifier-msgs-jazzy
   ros-action-msgs-jazzy
   ros-std-msgs-jazzy

   ;; rcl tier
   ros-libyaml-vendor-jazzy
   ros-rcl-yaml-param-parser-jazzy
   ros-rcl-logging-interface-jazzy
   ros-rcl-logging-noop-jazzy
   ros-rcl-jazzy
   ros-rcl-lifecycle-jazzy
   ros-rcl-action-jazzy

   ;; rclcpp tier
   ros-libstatistics-collector-jazzy
   ros-rclcpp-jazzy
   ros-rclcpp-lifecycle-jazzy
   ros-rclcpp-action-jazzy

   ;; rclpy tier
   ros-python-cmake-module-jazzy
   ros-pybind11-vendor-jazzy
   ros-rpyutils-jazzy
   ros-rosidl-generator-py-jazzy
   ros-rclpy-jazzy

   ;; logging, linters, environment, security, tooling
   ros-spdlog-vendor-jazzy
   ros-rcl-logging-spdlog-jazzy
   ros-ament-cmake-auto-jazzy
   ros-ament-lint-auto-jazzy
   ros-ament-lint-common-jazzy
   ros-ros-environment-jazzy
   ros-launch-testing-ros-jazzy
   ros-ros2doctor-jazzy
   ros-ros2plugin-jazzy
   ros-sros2-jazzy
   ros-sros2-cmake-jazzy))

;;;
;;; Phase 2 ros_base package list — layered on top of ros_core.
;;;

(define %ros-base-jazzy-packages
  (list
   ;; common_interfaces messages (std_msgs is already in ros_core)
   ros-std-srvs-jazzy
   ros-geometry-msgs-jazzy
   ros-actionlib-msgs-jazzy
   ros-shape-msgs-jazzy
   ros-trajectory-msgs-jazzy
   ros-sensor-msgs-jazzy
   ros-stereo-msgs-jazzy
   ros-nav-msgs-jazzy
   ros-diagnostic-msgs-jazzy
   ros-visualization-msgs-jazzy

   ;; plugin framework
   ros-tinyxml2-vendor-jazzy
   ros-console-bridge-vendor-jazzy
   ros-class-loader-jazzy
   ros-pluginlib-jazzy

   ;; URDF
   ros-urdf-parser-plugin-jazzy
   ros-urdf-jazzy

   ;; KDL
   ros-eigen3-cmake-module-jazzy
   ros-orocos-kdl-vendor-jazzy
   ros-kdl-parser-jazzy

   ;; composition / message_filters (deferred from Phase 1)
   ros-composition-interfaces-jazzy
   ros-rclcpp-components-jazzy
   ros-message-filters-jazzy

   ;; tf2 stack
   ros-tf2-msgs-jazzy
   ros-tf2-jazzy
   ros-tf2-ros-jazzy
   ros-tf2-eigen-jazzy
   ros-tf2-eigen-kdl-jazzy
   ros-tf2-geometry-msgs-jazzy
   ros-tf2-kdl-jazzy
   ros-tf2-py-jazzy
   ros-tf2-sensor-msgs-jazzy
   ros-tf2-ros-py-jazzy

   ;; diagnostics + robot_state_publisher
   ros-diagnostic-updater-jazzy
   ros-robot-state-publisher-jazzy

   ;; launch framework
   ros-launch-jazzy
   ros-launch-xml-jazzy
   ros-launch-yaml-jazzy
   ros-launch-testing-jazzy
   ros-launch-pytest-jazzy
   ros-launch-testing-ament-cmake-jazzy
   ros-launch-ros-jazzy

   ;; ros2cli suite
   ros-rosidl-runtime-py-jazzy
   ros-ros2cli-jazzy
   ros-ros2pkg-jazzy
   ros-ros2run-jazzy
   ros-ros2node-jazzy
   ros-ros2topic-jazzy
   ros-ros2service-jazzy
   ros-ros2param-jazzy
   ros-ros2interface-jazzy
   ros-ros2action-jazzy
   ros-ros2lifecycle-jazzy
   ros-ros2component-jazzy
   ros-ros2multicast-jazzy
   ros-ros2launch-jazzy

   ;; small leaves
   ros-angles-jazzy
   ros-example-interfaces-jazzy

   ;; rosbag2 stack
   ros-yaml-cpp-vendor-jazzy
   ros-keyboard-handler-jazzy
   ros-shared-queues-vendor-jazzy
   ros-sqlite3-vendor-jazzy
   ros-zstd-vendor-jazzy
   ros-rosbag2-interfaces-jazzy
   ros-rosbag2-storage-jazzy
   ros-rosbag2-cpp-jazzy
   ros-rosbag2-compression-jazzy
   ros-rosbag2-compression-zstd-jazzy
   ros-rosbag2-storage-sqlite3-jazzy
   ros-rosbag2-transport-jazzy
   ros-liblz4-vendor-jazzy
   ros-mcap-vendor-jazzy
   ros-rosbag2-storage-mcap-jazzy
   ros-rosbag2-storage-default-plugins-jazzy
   ros-rosbag2-py-jazzy
   ros-ros2bag-jazzy

   ;; SlicerROS2 prerequisites
   ros-turtlesim-jazzy
   ros-object-recognition-msgs-jazzy
   ros-octomap-msgs-jazzy
   ros-moveit-msgs-jazzy

   ;; rest of ros_base
   ros-sensor-msgs-py-jazzy
   ros-tf2-bullet-jazzy
   ros-tf2-tools-jazzy
   ros-python-orocos-kdl-vendor-jazzy))

;;;
;;; ros-jazzy aggregation meta-package.
;;;
;;; Implemented as a trivial-build-system package that symlinks every
;;; ros_core component into a single output directory via union-build.
;;; This matters for UX: we intentionally do NOT use `propagated-inputs'
;;; because Guix's `guix shell' builds the profile via hooks that call
;;; `manifest-inputs', which walks the propagated-inputs DAG without
;;; memoization.  For a dense graph like ros_core, that visit is
;;; quadratic-ish in the number of edges and produces hundreds of MB of
;;; allocations per hook invocation — `guix shell ros-jazzy' turns into
;;; a multi-minute, multi-GB ordeal.
;;;
;;; By shipping ros-jazzy as a single store output (a union of all 80
;;; component prefixes), the profile manifest has exactly one entry for
;;; ros-jazzy and the hooks walk it once.  The downside is an extra
;;; copy-on-build step, but union-build is symlink-only and runs in
;;; seconds.  Individual components remain independently installable
;;; (ros-rclcpp-jazzy, ros-rclpy-jazzy, ...) for users who don't want
;;; the full stack.

(define-public ros-jazzy
  (package
    (name "ros-jazzy")
    (version "0.1.0")
    (source #f)
    (build-system trivial-build-system)
    (arguments
     (list #:modules '((guix build union)
                       (guix build utils)
                       (srfi srfi-1))
           #:builder
           (with-imported-modules '((guix build union)
                                    (guix build utils))
             #~(begin
                 (use-modules (guix build union)
                              (guix build utils)
                              (srfi srfi-1)
                              (ice-9 match))
                 (let ((out #$output)
                       (inputs (map cdr %build-inputs)))
                   (union-build out inputs
                                #:create-all-directories? #t)
                   #t)))))
    ;; inputs = direct ros_core + ros_base packages plus the union of
    ;; their transitive propagated-inputs, so the resulting union
    ;; contains every runtime dependency (python, numpy, pyyaml, eigen,
    ;; orocos-kinematics-dynamics, urdfdom, ..., glibc, gcc-lib) of each
    ;; ROS component.  Deduplicated by package object.
    (inputs
     (let ((direct (append %ros-core-jazzy-packages
                           %ros-base-jazzy-packages)))
       (delete-duplicates
        (append direct
                (append-map
                 (lambda (pkg)
                   (map (match-lambda ((_ p . _) p))
                        (package-transitive-propagated-inputs pkg)))
                 direct))
        eq?)))
    (native-search-paths (ros2-native-search-paths jazzy-distro))
    (synopsis "ROS 2 Jazzy Jalisco meta-package (guix-systole)")
    (description
     "Aggregation meta-package for the ROS 2 Jazzy Jalisco distribution
provided by the guix-systole channel.  Installing @code{ros-jazzy}
yields a single store output that is a symlink-union of the full
@code{ros_base} stack: all of @code{ros_core} (ament build tooling, the
rosidl C/C++/Python interface generators, the rmw middleware abstraction
plus an Eclipse Cyclone DDS implementation, @code{rcl}, @code{rclcpp},
@code{rclpy}) plus the standard @code{ros2/common_interfaces} message
families (@code{geometry_msgs}, @code{sensor_msgs}, @code{nav_msgs},
@code{std_srvs}, ...), the URDF parser, the Orocos KDL kinematics
stack, @code{pluginlib}, the @code{tf2} transform graph,
@code{rclcpp_components}, @code{diagnostic_updater}, and
@code{robot_state_publisher}.

The package configures the relevant search paths
(@env{AMENT_PREFIX_PATH}, @env{CMAKE_PREFIX_PATH},
@env{ROS_PACKAGE_PATH}, @env{PYTHONPATH}, @env{LD_LIBRARY_PATH}) so
downstream packages discover ROS components via the Guix profile.

Set @env{RMW_IMPLEMENTATION=rmw_cyclonedds_cpp} to select the bundled
DDS middleware (this is currently the only @code{rmw} implementation
provided by guix-systole).")
    (home-page "https://docs.ros.org/en/jazzy/")
    ;; The licences of the packages in the union.
    (license (list license:asl2.0 license:bsd-3 license:expat
                   license:lgpl2.1+ license:epl2.0 cisst-license))))

;;;
;;; ros-jazzy-touch — union meta-package for Laura Connolly's Touch demo.
;;; Same union-build pattern as ros-jazzy to avoid quadratic RAM during
;;; `guix shell'.  One store path = one profile entry = fast hooks.
;;;

(define %ros-jazzy-touch-packages
  (list ros-jazzy
        ros-sensable-phantom-jazzy
        ros-saw-controllers-ros-jazzy
        ros-cisst-ros-bridge-jazzy
        ros-cisst-ros-crtk-jazzy
        ros-cisst-msgs-jazzy
        ros-crtk-msgs-jazzy
        ros-xacro-jazzy
        ros-joint-state-publisher-jazzy
        ros-sensable-omni-model-jazzy
        ;; Explicitly include the proprietary driver + SDK so the
        ;; Touch_Setup, Touch_Diagnostic, and ListUSBHapticDevices
        ;; utilities land in the union's bin/.
        (@ (systole packages openhaptics) openhaptics-sdk)
        (@ (systole packages openhaptics) touch-driver)
        ;; saw-sensable-phantom (core) for its share/ JSON configs.
        (@ (systole packages cisst) saw-sensable-phantom)
        ;; Slicer + all loadable/scripted modules + SlicerROS2.
        (@ (systole packages slicer) slicer-bundle-5.12)
        (@ (systole packages slicer-ros2) slicer-ros2-jazzy-5.12)))

(define-public ros-jazzy-touch
  (package
    (name "ros-jazzy-touch")
    (version "0.1.0")
    (source #f)
    ;; The union holds the OpenHaptics SDK and the Touch driver, whose
    ;; EULAs forbid redistribution: never substitute.
    (build-system nonsubstitutable-trivial-build-system)
    (arguments
     (list #:modules '((guix build union)
                       (guix build utils)
                       (srfi srfi-1))
           #:builder
           (with-imported-modules '((guix build union)
                                    (guix build utils))
             #~(begin
                 (use-modules (guix build union)
                              (guix build utils)
                              (srfi srfi-1)
                              (ice-9 match))
                 (let ((out #$output)
                       (inputs (map cdr %build-inputs)))
                   (union-build out inputs
                                #:create-all-directories? #t)
                   ;; Install the touch-demo launcher script.
                   (let ((bin (string-append out "/bin/touch-demo")))
                     (call-with-output-file bin
                       (lambda (port)
                         (display
                          (string-append
                           "#!/usr/bin/env bash\n"
                           "# SlicerROS2 + 3D Systems Touch demo launcher.\n"
                           "# Usage: guix shell ros-jazzy-touch -- touch-demo\n"
                           "set -e\n"
                           "export RMW_IMPLEMENTATION=rmw_cyclonedds_cpp\n"
                           "export CYCLONEDDS_URI='<CycloneDDS><Domain><General>"
                           "<Interfaces><NetworkInterface name=\"lo\"/></Interfaces>"
                           "</General><Discovery><ParticipantIndex>auto</ParticipantIndex>"
                           "</Discovery></Domain></CycloneDDS>'\n"
                           "P=${GUIX_ENVIRONMENT:-$(dirname $(dirname $(which ros2)))}\n"
                           "JSON=$P/share/sawSensablePhantom/sawSensablePhantomDefaultDevice.json\n"
                           "URDF=$P/share/sensable_omni_model/omni.urdf\n"
                           "cleanup() { kill $SP $RSP $JSP 2>/dev/null; }\n"
                           "trap cleanup EXIT\n"
                           "echo '=== Touch node ==='\n"
                           "ros2 run sensable_phantom sensable_phantom -j $JSON \"$@\" &\n"
                           "SP=$!; sleep 8\n"
                           "echo '=== robot_state_publisher ==='\n"
                           "ros2 run robot_state_publisher robot_state_publisher "
                           "--ros-args -p robot_description:=\"$(cat $URDF)\" &\n"
                           "RSP=$!\n"
                           "echo '=== joint_state_publisher ==='\n"
                           "$P/bin/joint_state_publisher "
                           "--ros-args -p \"source_list:=['/arm/measured_js']\" &\n"
                           "JSP=$!; sleep 3\n"
                           "echo '=== Slicer + ROS2 ==='\n"
                           "Slicer &\n"
                           "echo 'All started. Ctrl+C to stop.'\n"
                           "wait\n")
                          port)))
                     (chmod bin #o755))
                   #t)))))
    (inputs
     (let ((direct %ros-jazzy-touch-packages))
       (delete-duplicates
        (append direct
                (append-map
                 (lambda (pkg)
                   (map (match-lambda ((_ p . _) p))
                        (package-transitive-propagated-inputs pkg)))
                 direct))
        eq?)))
    (native-search-paths
     (append (ros2-native-search-paths jazzy-distro)
             ;; Slicer module discovery — same paths as slicer-5.12's
             ;; native-search-paths so the profile hooks set
             ;; SLICER_ADDITIONAL_MODULE_PATHS without needing
             ;; slicer-bundle-5.12 as a separate manifest entry.
             (list (search-path-specification
                    (variable "SLICER_ADDITIONAL_MODULE_PATHS")
                    (files '("lib/Slicer-5.12/qt-loadable-modules"
                             "lib/Slicer-5.12/cli-modules")))
                   (search-path-specification
                    (variable "SLICER_INIT_DIR")
                    (files '("share/slicer-init"))
                    (separator #f)))))
    (synopsis "ROS 2 Jazzy + 3D Systems Touch haptic device demo")
    (description
     "Union meta-package bundling @code{ros-jazzy} with the full Touch
haptic device stack: the @code{sensable_phantom} ROS 2 node, the
cisst/SAW framework, the CRTK bridge, the Touch URDF model, and the
proprietary OpenHaptics SDK + USB driver.  Run with:

@example
guix shell ros-jazzy-touch
ros2 run sensable_phantom sensable_phantom -D
@end example")
    (home-page "https://github.com/jhu-saw/sawSensablePhantom")
    (license (list license:asl2.0 license:bsd-3 license:expat
                   (@ (systole licenses) openhaptics-eula)
                   (@ (systole licenses) 3ds-touch-driver-eula)))))

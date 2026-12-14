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
;;; Non-distribution-specific helper packages required by the ROS 2
;;; tooling but not (yet) provided by upstream Guix.
;;;
;;; Code:

(define-module (systole packages ros2-helpers)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system pyproject)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (gnu packages check)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages tls)        ; openssl
  #:use-module (gnu packages time)
  #:use-module (gnu packages xml))       ; tinyxml2

(define-public python-catkin-pkg
  (package
    (name "python-catkin-pkg")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "catkin_pkg" version))
       (sha256
        (base32 "0g5lpsld9nkd2282fnsyhns0iicgrq9nc2hh19vjwxrska3vc76z"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))
    (propagated-inputs
     (list python-docutils
           python-packaging
           python-pyparsing
           python-dateutil
           python-setuptools))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://wiki.ros.org/catkin_pkg")
    (synopsis "ROS catkin package library")
    (description
     "@code{catkin_pkg} provides Python tools for parsing and validating
ROS package manifests (@file{package.xml}).  It is required by the ROS 2
ament build system.")
    (license license:bsd-3)))

(define-public python-osrf-pycommon
  (package
    (name "python-osrf-pycommon")
    ;; The version Jazzy releases; PyPI stops at 2.0.2.
    (version "2.1.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/osrf/osrf_pycommon")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hy5mz1f489ml53wf4rk54ynwfybvsnyq3z6v0b9j309yw51x9l0"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://osrf-pycommon.readthedocs.org/")
    (synopsis "Common Python modules used by OSRF software")
    (description
     "@code{osrf_pycommon} is a small collection of Python utilities used
by software developed at the Open Source Robotics Foundation, including
ROS 2 build tooling.")
    (license license:asl2.0)))

(define-public python-rospkg
  (package
    (name "python-rospkg")
    (version "1.6.3")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "rospkg" version))
       (sha256
        (base32 "15zp6d2nappwgfxx4wa63cdjprikj9v95bqi6w7dagp3kjhzafq2"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))
    (propagated-inputs (list python-catkin-pkg python-distro python-pyyaml))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://wiki.ros.org/rospkg")
    (synopsis "ROS package and stack library")
    (description
     "@code{rospkg} is a Python library for locating and inspecting ROS
packages and stacks, and for detecting the host operating system.")
    (license license:bsd-3)))

(define-public python-rosdistro
  (package
    (name "python-rosdistro")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "rosdistro" version))
       (sha256
        (base32 "08pqqilbzhqi2km5cywa75x8fpz5782s0rb30amxryqv3bjw9841"))))
    (build-system pyproject-build-system)
    (arguments (list #:tests? #f))
    (propagated-inputs
     (list python-catkin-pkg
           python-packaging
           python-pyyaml
           python-rospkg
           python-setuptools))
    (native-inputs (list python-setuptools python-wheel))
    (home-page "https://wiki.ros.org/rosdistro")
    (synopsis "Library for the ROS distribution index")
    (description
     "@code{rosdistro} reads and writes the ROS distribution index
(@file{distribution.yaml} and its caches), which lists the repositories
and package versions of each ROS distribution.  @command{ros2 doctor}
uses it to compare the installed packages with the distribution.")
    (license license:bsd-3)))

(define-public console-bridge
  ;; Tiny C++ logging shim used by class_loader/urdfdom/...  Not in
  ;; upstream Guix at the time of writing; track upstream master.
  (let ((commit "0828d846f2d4940b4e2b5075c6c724991d0cd308"))
    (package
      (name "console-bridge")
      (version "1.0.2")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference (url "https://github.com/ros/console_bridge")
                             (commit commit)))
         (file-name (git-file-name name commit))
         (sha256
          (base32 "18rjjzkg1ml2p4aa41kvfgamkxc88g0iv3fd94vxr8917mqshw9k"))))
      (build-system cmake-build-system)
      (arguments
       (list #:tests? #f
             #:configure-flags
             #~(list "-DCMAKE_BUILD_TYPE=Release"
                     "-DBUILD_SHARED_LIBS=ON")))
      (home-page "https://github.com/ros/console_bridge")
      (synopsis "Lightweight C++ console-output abstraction")
      (description
       "@code{console_bridge} provides a tiny logging facade used by
ROS-adjacent libraries (notably @code{class_loader}, @code{urdfdom},
@code{kdl_parser}) so they can emit log messages without hard-coding a
specific logging back-end.")
      (license license:bsd-3))))

(define-public urdfdom-headers
  ;; Header-only library, plain CMake project (no ament).  Pinned to
  ;; the jazzy branch tip.
  (let ((commit "1c364b5f62b5886ae9849909a7add20fab12c218"))
    (package
      (name "urdfdom-headers")
      (version "1.1.2")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference (url "https://github.com/ros/urdfdom_headers")
                             (commit commit)))
         (file-name (git-file-name name commit))
         (sha256
          (base32 "1zs3k95n4vnbyhsk5m3wamyba2czrgp08d117a71wc1z0nwhx0rm"))))
      (build-system cmake-build-system)
      (arguments
       (list #:tests? #f
             #:configure-flags
             #~(list "-DCMAKE_BUILD_TYPE=Release")))
      (home-page "https://github.com/ros/urdfdom_headers")
      (synopsis "URDF parser data structures (headers only)")
      (description
       "Header-only C++ data structures shared by every consumer of the
URDF (Unified Robot Description Format) parser.")
      (license license:bsd-3))))

(define-public urdfdom
  ;; Plain CMake project (no ament).  Pinned to the jazzy branch tip.
  (let ((commit "79f079d1fd403f8102a4053b818719b966b5f49d"))
    (package
      (name "urdfdom")
      (version "4.0.2")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference (url "https://github.com/ros/urdfdom")
                             (commit commit)))
         (file-name (git-file-name name commit))
         (sha256
          (base32 "1pv6lzgws5sr4pwzb3gmnchrcck0ppwfbiis5n4z2n0bq084lgpm"))))
      (build-system cmake-build-system)
      (arguments
       (list #:tests? #f
             #:configure-flags
             #~(list "-DCMAKE_BUILD_TYPE=Release"
                     "-DBUILD_SHARED_LIBS=ON"
                     "-DBUILD_TESTING=OFF")))
      (propagated-inputs (list urdfdom-headers console-bridge tinyxml2))
      (home-page "https://github.com/ros/urdfdom")
      (synopsis "C++ parser for the URDF (Unified Robot Description Format)")
      (description
       "@code{urdfdom} parses URDF XML descriptions of robots into the
in-memory data structures defined by @code{urdfdom_headers}.  Used by
@code{urdf}, @code{kdl_parser}, and most ROS robot-description tools.")
      (license license:bsd-3))))

(define-public eclipse-cyclonedds
  ;; Pinned to ros2/jazzy's ros2.repos: branch releases/0.10.x.
  (let ((commit "5041f3560c088c99e5088b2b8520b69169621196"))
    (package
      (name "eclipse-cyclonedds")
      (version "0.10.5")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/eclipse-cyclonedds/cyclonedds")
               (commit commit)))
         (file-name (git-file-name name commit))
         (sha256
          (base32 "0jj0l92v01rj236yig2xdvw841b8wrjxw6lhsz7y4cs78yad457r"))))
      (build-system cmake-build-system)
      (arguments
       (list #:tests? #f
             #:configure-flags
             #~(list "-DCMAKE_BUILD_TYPE=Release"
                     "-DBUILD_TESTING=OFF"
                     ;; Skip the iceoryx-based shared-memory transport so we
                     ;; don't need to package iceoryx_binding_c.
                     "-DENABLE_SHM=OFF"
                     "-DENABLE_SECURITY=OFF"
                     "-DENABLE_SSL=OFF"
                     "-DBUILD_IDLC=ON"
                     "-DBUILD_DDSPERF=OFF")))
      (home-page "https://cyclonedds.io/")
      (synopsis "Eclipse Cyclone DDS — OMG DDS implementation in C")
      (description
       "Eclipse Cyclone DDS is an open-source implementation of the
Object Management Group's Data Distribution Service (DDS).  It is the
default middleware behind @code{rmw_cyclonedds_cpp} in the ROS 2 Jazzy
distribution provided by guix-systole.")
      ;; Dual-licensed EPL-2.0 or EDL-1.0; Guix has no EDL-1.0, which is
      ;; the BSD-3-Clause text.
      (license (list license:epl2.0 license:bsd-3)))))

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
;;; Dependencies of Slicer built as the Slicer superbuild builds them: same
;;; repository, same commit and same options as its
;;; SuperBuild/External_<project>.cmake, so that the Slicer packages run on
;;; what upstream Slicer is developed and tested with, and need no patch to
;;; accommodate a different version.
;;;
;;; Code:

(define-module (systole packages slicer-dependencies)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix build-system cmake)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages icu4c)
  #:use-module (gnu packages image)
  #:use-module (gnu packages image-processing)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages web))

;; RapidJSON of Slicer 5.12 (SuperBuild/External_RapidJSON.cmake): the
;; Slicer fork, RapidJSON master of 2024 with CMake fixes.  Unlike the 1.1.0
;; release, it exports the "RapidJSON" target Slicer links to and loads with
;; CMake 4.
(define-public rapidjson-for-slicer
  (let ((commit "4da93e4b581f88fecc460e2259f468faaa438554") ;slicer-2024-12-22-24b5e7a8
        (revision "0"))
    (package
      (inherit rapidjson)
      (name "rapidjson-for-slicer")
      (version (git-version "1.1.0" revision commit))
      (source
       (origin
         (inherit (package-source rapidjson))
         (uri (git-reference
               (url "https://github.com/Slicer/rapidjson")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0jqd6qdpbmwg3k405midvi9iwki0s5h8i7417g8dkzdbhazzkm4h"))))
      (arguments
       ;; The options of the superbuild: the headers and the CMake package
       ;; only, for C++17.  (The unit tests do not build with GCC 14 anyway:
       ;; -Werror=stringop-overflow in pointertest.cpp.)
       (list
        #:tests? #f
        #:configure-flags
        #~(list "-DRAPIDJSON_BUILD_CXX11:BOOL=OFF"
                "-DRAPIDJSON_BUILD_CXX17:BOOL=ON"
                "-DRAPIDJSON_BUILD_CXX20:BOOL=OFF"
                "-DRAPIDJSON_BUILD_DOC:BOOL=OFF"
                "-DRAPIDJSON_BUILD_EXAMPLES:BOOL=OFF"
                "-DRAPIDJSON_BUILD_TESTS:BOOL=OFF"
                "-DRAPIDJSON_ENABLE_INSTRUMENTATION_OPT:BOOL=OFF"
                (string-append "-DCMAKE_INSTALL_DIR:PATH=" #$output
                               "/lib/cmake/RapidJSON"))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'keep-rapidjson-dir
              ;; The installed RapidJSONConfig.cmake sets RapidJSON_DIR to an
              ;; empty string, so that every later find_package(RapidJSON) of
              ;; the project fails, e.g. in the modules of a project built
              ;; against Slicer, whose SlicerConfig.cmake finds RapidJSON
              ;; first.  find_package() sets RapidJSON_DIR itself; leave it.
              (lambda _
                (substitute* "RapidJSONConfig.cmake.in"
                  (("^set\\( RapidJSON_DIR .*$") "")))))))
      (home-page "https://github.com/Slicer/rapidjson"))))

;; DCMTKcs, community-supported DCMTK modules: the JPEG 2000 codec Slicer
;; builds into DCMTK (SuperBuild/External_DCMTKcs.cmake).
(define %dcmtkcs-for-slicer
  (origin
    (method git-fetch)
    (uri (git-reference
          (url "https://github.com/Slicer/DCMTKcs")
          (commit "da8821c8d163e635ea5a1a5016fb01b86d8c76d8"))) ;main 2026-06-29
    (file-name "dcmtkcs-for-slicer-da8821c")
    (sha256
     (base32 "0qr0zicap0wz4w17m80icd55im9ddys7zzy954ai90mryw3yfr5g"))))

;; DCMTK of Slicer 5.12 (SuperBuild/External_DCMTK.cmake), configured with
;; the options of the superbuild: built-in data dictionary, private tags,
;; OpenSSL, no PNG, TIFF, XML or iconv support, and the DCMTKcs JPEG 2000
;; codec.
(define-public dcmtk-for-slicer
  (let ((commit "2dd54ca1c28100b820ccf1383a0948e889246f96") ;3.7.0++ 2026-05-08
        (revision "0"))
    (package
      (inherit dcmtk)
      (name "dcmtk-for-slicer")
      (version (git-version "3.7.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/DCMTK/DCMTK")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1q62415pmk1amd4m31ff80srf7l2mq44719bibivs6b2d1lanv0w"))))
      (arguments
       (list
        #:configure-flags
        #~(list "-DBUILD_SHARED_LIBS:BOOL=ON"
                "-DDCMTK_WITH_DOXYGEN:BOOL=OFF"
                "-DDCMTK_USE_FIND_PACKAGE:BOOL=ON"
                "-DDCMTK_WITH_ZLIB:BOOL=ON"
                "-DDCMTK_WITH_OPENSSL:BOOL=ON"
                "-DDCMTK_WITH_PNG:BOOL=OFF"
                "-DDCMTK_WITH_TIFF:BOOL=OFF"
                "-DDCMTK_WITH_XML:BOOL=OFF"
                "-DDCMTK_WITH_ICONV:BOOL=OFF"
                "-DDCMTK_WITH_SNDFILE:BOOL=OFF"
                "-DDCMTK_DEFAULT_DICT:STRING=builtin"
                "-DDCMTK_ENABLE_PRIVATE_TAGS:BOOL=ON"
                "-DDCMTK_FORCE_FPIC_ON_UNIX:BOOL=ON"
                "-DDCMTK_WITH_WRAP:BOOL=OFF"
                (string-append "-DDCMTK_EXTERNAL_MODULES:STRING="
                               #$%dcmtkcs-for-slicer "/dcmjp2kcs")
                "-DDCMTK_WITH_OPENJPEG:BOOL=ON")))
      (inputs (list icu4c openjpeg openssl zlib))
      (native-inputs '())
      (home-page "https://github.com/DCMTK/DCMTK"))))

;; The CTKAppLauncher library of Slicer 5.12
;; (SuperBuild/External_CTKAppLauncherLib.cmake).  Slicer reads its
;; environment settings with it even without the launcher.  The superbuild
;; uses it from its build tree; here it is installed.
(define-public ctkapplauncherlib-for-slicer
  (let ((commit "a37ad37c06e6fb4fc203434787f8bbffb52749bb") ;2025-11-11
        (revision "0"))
    (package
      (name "ctkapplauncherlib-for-slicer")
      (version (git-version "0.1.34" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/commontk/AppLauncher")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "18fbvcbjpdk69vi872njn8vwqilr0r0ipfajz1dbwgcn5ql6i83g"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:tests? #f
        #:configure-flags
        #~(list "-DBUILD_TESTING:BOOL=OFF"
                "-DCTKAppLauncher_QT_VERSION:STRING=5"
                "-DCTKAppLauncher_VISIBILITY_HIDDEN:BOOL=OFF"
                "-DCTKAppLauncher_INSTALL_LauncherLibrary:BOOL=ON")
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'set-version-source
              ;; The version is computed from the git checkout, which the
              ;; source is not.
              (lambda _
                (substitute* "CMakeLists.txt"
                  (("include\\(\\$\\{CMAKE_SOURCE_DIR\\}/CMake/ctkVersionSource.cmake\\)")
                   "set(CTKAppLauncher_VERSION_SOURCE \"ga37ad37\")")))))))
      (inputs (list qtbase-5))
      (home-page "https://github.com/commontk/AppLauncher")
      (synopsis "Library of CTKAppLauncher reading launcher settings")
      (description
       "This package provides the library of CTKAppLauncher, the program
setting up the environment of CTK-based applications such as 3D Slicer, as
used by Slicer 5.12 to read its environment settings.")
      (license license:asl2.0))))

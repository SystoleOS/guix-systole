;;
;; Copyright @ 2025 Oslo University Hospital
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

(define-module (systole packages plustoolkit)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (guix git-download)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system copy)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (guix gexp)
  #:use-module (gnu packages base)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages geo)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages image)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages mpi)
  #:use-module (gnu packages pdf)
  #:use-module (gnu packages python)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages tbb)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xiph)
  #:use-module ((systole licenses) #:select (plus-license jensen-noncommercial))
  #:use-module (systole packages itk)
  #:use-module (systole packages igsio)
  #:use-module (systole packages maths)
  #:use-module (systole packages openigtlink)
  #:use-module (systole packages vtk)
  #:use-module (systole packages))

;;;
;;; PlusLibData — data files for PlusLib (config files, test images, CAD models)
;;;

(define %pluslibdata-commit "51dcbb76d9f29fad94cf80788a7a0b7c704fb5dc")
;; Base version matches the PlusLib 2.9 series this data set accompanies.
(define %pluslibdata-version (git-version "2.9.0" "0" %pluslibdata-commit))

;; Recordings removed from the source: only those that are clearly of a
;; phantom, a water tank or a calibration, or simulated or synthetic, are kept.
;; Regular expressions on file names under TestImages/; the reference results
;; made from a removed recording go with it.
(define %pluslibdata-removed-images
  '(;; People, or what looks like living tissue.
    "^BoneUltrasound_L14\\."
    "^NrrdSample"
    "^SpineUltrasound-Lumbar-C5\\."
    "TransverseProcessEnhancerTest"
    "^UltrasonixFrame5Baseline\\."
    "^UltrasonixVolume\\."
    ;; Nothing states what was recorded.
    "^BkCurvilinear"
    "^ColorNrrdSample"
    "^FacetInPlaneInsertion\\."
    "^ImportanceMask"
    "^Prostate10_"
    "^ShortTrackedUltrasoundCapture\\."
    "^Ultrasonix(Curvil|L)inear"
    "^ie33_biplane_"
    "^vtkVolumeReconstructorTestIM"
    ;; Phantoms, but recorded from the screen of the scanner with its text.
    "^SegmentationTest_"
    "^USTC_FrameGrabber_"
    "^UsTemplateCalibration_FrameGrabber\\."))

;; Configuration files that need one of these recordings.
(define %pluslibdata-removed-configs
  '("^BoneUltrasound_L14_config\\.xml$"
    "^PlusDeviceSet_DataCollectionOnly_SavedDatasetRf\\.xml$"
    "^PlusDeviceSet_Server_SavedBiPlane\\.xml$"
    "^PlusDeviceSet_Server_Sim_LiveUltrasoundDemo\\.xml$"
    "^PlusDeviceSet_Server_TrackedFrame\\.xml$"
    "^PlusDeviceSet_VolumeReconstructionOnly_ImportanceMask"
    "^PlusDeviceSet_(Server_)?VirtualTextRecognizer(Test)?\\.xml$"
    "^SpineUltrasound-Lumbar-C5_config\\.xml$"))

(define-public pluslibdata
  (package
   (name "pluslibdata")
   (version %pluslibdata-version)
   (source
    (origin
     (method git-fetch)
     (uri (git-reference
           (url "https://github.com/PlusToolkit/PlusLibData")
           (commit %pluslibdata-commit)))
     (file-name (git-file-name name version))
     (sha256
      (base32 "0j0ffnqpgm9455qfn8425fa0d5dbyw29kni2zgfh3lx4d0vpjm0w"))
     (modules '((guix build utils)))
     (snippet
      #~(let ((remove
               (lambda (directory patterns)
                 (for-each
                  (lambda (pattern)
                    (let ((files (find-files directory pattern)))
                      (when (null? files)
                        (error "no file matches" directory pattern))
                      (for-each delete-file files)))
                  patterns))))
          (remove "TestImages" '#$%pluslibdata-removed-images)
          (remove "ConfigFiles" '#$%pluslibdata-removed-configs)))))
   (build-system copy-build-system)
   (arguments
    ;; Install the checkout so ConfigFiles/, TestImages/, and CADModels/
    ;; land directly under share/PlusLib-2.9/ — the path PlusLib's
    ;; PlusConfig.xml expects.  "PlusLib-2.9" is the upstream
    ;; PLUSLIB_SHARE_INSTALL layout, independent of the package version.
    (list #:install-plan #~'(("." "share/PlusLib-2.9"))))
   (home-page "https://plustoolkit.github.io/")
   (synopsis "Data files for the PlusLib medical imaging toolkit")
   (description
    "PlusLibData provides configuration files, test images, and CAD models
used by PlusLib (Platform for Ultrasound-guided Intervention Software).
The data is organized as follows under @file{share/PlusLib-2.9/}:

@table @file
@item ConfigFiles/
Device configuration XML files and scene files for a wide range of supported
ultrasound imagers and tracking systems.
@item TestImages/
Ultrasound image sequences (@file{.mha} format) of phantoms, water tanks and
calibrations, and simulated ones.
@item CADModels/
3-D model files for visualization of phantoms and calibration tools.
@end table

Recordings that may show a person, or whose origin is not stated, are removed
from the source, with the configuration files that need them.")
   (license license:bsd-3)))

;;;
;;; PlusLib — Platform for Ultrasound-guided Intervention Software core library
;;;

(define %pluslib-commit "0c75fc06b030540ff304cefe584e58cc4c0e5c2d")
(define %pluslib-version (git-version "2.9.0" "0" %pluslib-commit))
(define %pluslib-patches
  (list (search-patch
         "plustoolkit/0001-COMP-Find-vtkAddon-for-transitively-required-headers.patch")
        (search-patch
         "plustoolkit/0002-COMP-Read-write-PlusConfig.xml-from-XDG_CONFIG_HOME-.patch")
        (search-patch
         "plustoolkit/0003-COMP-Add-missing-iostream-includes-for-VTK-9.6.patch")))

(define-public pluslib
  (package
   (name "pluslib")
   (version %pluslib-version)
   (source
    (origin
     (method git-fetch)
     (uri (git-reference
           (url "https://github.com/PlusToolkit/PlusLib")
           (commit %pluslib-commit)))
     (file-name (git-file-name name version))
     (sha256
      (base32 "0y55dmdkbl9m8cs3jnr1wr4d347wxcz43b5w0jnxn2p82jzpdds9"))
     (patches %pluslib-patches)
     (modules '((guix build utils)))
     (snippet
      #~(begin
          ;; Files of device vendors, most without a licence that allows
          ;; passing them on.  They serve drivers this package leaves out.
          (for-each delete-file-recursively
                    '("Tools"           ;SDKs of Ascension, NVIDIA, ...
                      "src/PlusDataCollection/Telemed/x64"
                      "src/PlusDataCollection/Telemed/x86"
                      "src/SEIDrv/x64"  ;USDigital.dll, USDSEI.dll
                      "src/SEIDrv/x86"
                      "src/Utilities/MicronTrackerInterface")) ;Claron
          ;; Pictures made from recordings that pluslibdata leaves out.
          (for-each
           (lambda (directory)
             (for-each delete-file
                       (find-files directory "^SpineUs.*\\.png$"))
             (for-each delete-file
                       (find-files directory "^Application(DrawClipRegion|\
DrawScanLines|EditSequenceFile).*\\.png$")))
           '("docs/images" "src/Documentation/UserManual"))))))
   (build-system cmake-build-system)
   (arguments
    (list #:tests? #f
          ;; libvtkPlusImageProcessing holds code allowed on non-commercial
          ;; terms only; see `jensen-noncommercial' in (systole licenses).
          #:substitutable? #f
          #:configure-flags
          #~(list
             "-DBUILD_TESTING:BOOL=OFF"
             "-DBUILD_SHARED_LIBS:BOOL=ON"
             ;; Enable OpenIGTLink protocol support (we have it packaged)
             "-DPLUS_USE_OpenIGTLink:BOOL=ON"
             ;; Build and install the command-line tools, PlusServer among
             ;; them; only the PlusBuild superbuild sets this otherwise.
             "-DPLUSBUILD_BUILD_PlusLib_TOOLS:BOOL=ON"
             ;; libvtkAddon links VTK's Python wrapping libraries, which
             ;; leave the Python C API to the embedding program (Slicer).
             ;; The tools embed no Python, so link them to libpython.
             ;; ITK's I/O factory registration in the calibration tools also
             ;; names the Scanco reader of itk-for-slicer-5.12, which their link line
             ;; lacks.
             (string-append "-DCMAKE_EXE_LINKER_FLAGS="
                            #$python "/lib/libpython"
                            #$(version-major+minor (package-version python))
                            ".so "
                            #$(required-package-input "itk-for-slicer-5.12")
                            "/lib/libitkIOScanco-5.4.so")
             ;; Enable Qt widget library (required by fCal and PlusServerLauncher
             ;; in PlusApp, which include QPlusConfigFileSaverDialog.h etc.)
             "-DPLUS_BUILD_WIDGETS:BOOL=ON"
             ;; Python3 hints — VTK's cmake config calls find_package(Python3)
             ;; unconditionally; provide explicit paths so it finds Guix Python.
             (string-append "-DPython3_EXECUTABLE="
                            #$python "/bin/python3")
             (string-append "-DPython3_INCLUDE_DIR="
                            #$python
                            "/include/python"
                            #$(version-major+minor (package-version python)))
             (string-append "-DPython3_LIBRARY="
                            #$python
                            "/lib/libpython"
                            #$(version-major+minor (package-version python)) ".so")
             ;; Use Guix's system zlib instead of VTK's bundled zlib target
             "-DPLUS_USE_SYSTEM_ZLIB:BOOL=ON"
             (string-append "-DZLIB_LIBRARY="
                            #$(this-package-input "zlib") "/lib/libz.so")
             (string-append "-DZLIB_INCLUDE_DIR="
                            #$(this-package-input "zlib") "/include")
             ;; Dependency cmake config paths
             (string-append "-DVTK_DIR="
                            #$(required-package-input "vtk-for-slicer-5.12")
                            "/lib/cmake/vtk-9.6")
             (string-append "-DITK_DIR="
                            #$(required-package-input "itk-for-slicer-5.12")
                            "/lib/cmake/ITK-5.4")
             (string-append "-DIGSIO_DIR="
                            #$(this-package-input "igsio")
                            "/lib/cmake/IGSIO")
             (string-append "-DvtkAddon_DIR="
                            #$(required-package-input "vtkaddon-for-slicer-5.12")
                            "/lib/cmake")
             (string-append "-DOpenIGTLink_DIR="
                            #$(this-package-input "openigtlink")
                            "/lib/igtl/cmake/igtl-3.1")
             (string-append "-DOpenIGTLinkIO_DIR="
                            #$(this-package-input "openigtlinkio")
                            "/lib/cmake/igtlio")
             ;; Set the data directory to the pluslibdata store path so that
             ;; the installed PlusConfig.xml has correct absolute paths for
             ;; DeviceSetConfigurationDirectory, ImageDirectory, and
             ;; ModelDirectory.  PlusLib's CMake re-sets PLUSLIB_DATA_DIR to
             ;; an install-relative ${PLUSLIB_INSTALL_PATH}/share/PlusLib-2.9
             ;; after configuring PlusConfig.xml, so this flag only affects the
             ;; XML stamping step and not the installed cmake config.
             (string-append "-DPLUSLIB_DATA_DIR="
                            #$(this-package-input "pluslibdata")
                            "/share/PlusLib-2.9"))))
   (inputs
    (list vtk-for-slicer-5.12
          itk-for-slicer-5.12
          vtkaddon-for-slicer-5.12
          igsio
          openigtlink
          openigtlinkio
          python
          ;; VTK external deps — VTK's cmake config requires all packages it
          ;; was built with to be findable at configure time (same rationale
          ;; as in igsio.scm).
          double-conversion
          eigen
          expat
          freetype
          gl2ps
          glew
          hdf5-1.10
          jsoncpp
          libharu
          libjpeg-turbo
          libogg
          libtheora
          libxml2
          lz4
          netcdf-for-slicer
          openmpi
          proj
          qtbase-5
          tbb
          zlib))
   (propagated-inputs
    ;; PlusLibConfig.cmake unconditionally calls find_package(VTK), find_package(ITK),
    ;; find_package(IGSIO), and find_package(OpenIGTLinkIO), so all four must be
    ;; in the closure of any downstream consumer.
    ;; pluslibdata is propagated so that the store path baked into PlusConfig.xml
    ;; (DeviceSetConfigurationDirectory, ImageDirectory, ModelDirectory) remains
    ;; valid as long as pluslib is in the profile — GC will not collect pluslibdata
    ;; independently.
    (list igsio itk-for-slicer-5.12 openigtlink openigtlinkio pluslibdata vtk-for-slicer-5.12))
   (home-page "https://plustoolkit.github.io/")
   (synopsis "Platform for Ultrasound-guided Intervention Software — core library")
   (description
    "PlusLib is the core C++ library of the PlusToolkit (PLUS — Platform for
Ultrasound-guided Intervention Software).  It provides:
@itemize
@item A device abstraction layer for ultrasound imagers and tracking systems,
including virtual sources (saved data replay, synthetic ultrasound simulator).
@item 3-D volume reconstruction from tracked 2-D ultrasound images.
@item Pivot and landmark calibration algorithms.
@item Image processing filters (temporal and spatial calibration, compounding).
@item A network server and client using the OpenIGTLink protocol.
@end itemize

This build enables OpenIGTLink support and disables all device drivers that
require proprietary vendor SDKs.  The virtual and network data sources
(SavedDataSource, UltraSoundSimulator, OpenIGTLinkTracker) are always included.

This package is non-free: its scan conversion for curved probes derives from
code that may be used on non-commercial terms only.  It is therefore built on
your machine, never downloaded prebuilt.")
   (license (list plus-license
                  license:bsd-3         ;src/Utilities/Ransac
                  jensen-noncommercial)))) ;vtkPlusUsScanConvertCurvilinear.cxx

;;;
;;; PlusApp — Platform for Ultrasound-guided Intervention Software applications
;;;

(define %plusapp-commit "17011e5df15ca2cfdd6ba3f285ab7a8568d942a1")
(define %plusapp-version (git-version "2.9.0" "0" %plusapp-commit))
(define %plusapp-patches
  (list (search-patch
         "plusapp/0001-COMP-Guard-CPack-inclusion-behind-PLUSAPP_BUILD_PACK.patch")
        (search-patch
         "plusapp/0002-COMP-Add-missing-iostream-includes-for-VTK-9.6.patch")))

(define-public plusapp
  (package
   (name "plusapp")
   (version %plusapp-version)
   (source
    (origin
     (method git-fetch)
     (uri (git-reference
           (url "https://github.com/PlusToolkit/PlusApp")
           (commit %plusapp-commit)))
     (file-name (git-file-name name version))
     (sha256
      (base32 "1c4yic8izscgjcmhmix2jq79j71ads4m28smfqiab1igds8w11zg"))
     (patches %plusapp-patches)))
   (build-system cmake-build-system)
   (arguments
    (list #:tests? #f
          #:substitutable? #f           ;links pluslib, which is non-free
          #:configure-flags
          #~(list
             "-DBUILD_TESTING:BOOL=OFF"
             "-DBUILD_SHARED_LIBS:BOOL=ON"
             ;; Skip git revision lookup (no .git in the extracted source)
             "-DPLUSAPP_OFFLINE_BUILD:BOOL=ON"
             "-DPLUSAPP_BUILD_DiagnosticTools:BOOL=ON"
             "-DPLUSAPP_BUILD_fCal:BOOL=ON"
             (string-append "-DPlusLib_DIR="
                            #$(this-package-input "pluslib")
                            "/lib/cmake/PlusLib-2.9")
             ;; PlusLibConfig.cmake tries to locate ITK via PLUSLIB_INSTALL_PREFIX
             ;; which is a build-time variable and is not defined in the install tree.
             ;; Provide the path explicitly so find_package(ITK) succeeds.
             (string-append "-DITK_DIR="
                            #$(required-package-input "itk-for-slicer-5.12")
                            "/lib/cmake/ITK-5.4")
             ;; Our patch calls find_package(vtkAddon) to add vtkAddon include
             ;; dirs (needed transitively via igsioVideoFrame.h). vtkAddon uses
             ;; a flat cmake directory, so we must provide the path explicitly.
             (string-append "-DvtkAddon_DIR="
                            #$(required-package-input "vtkaddon-for-slicer-5.12")
                            "/lib/cmake")
             ;; PlusLibConfig.cmake calls find_package(VTK) which in turn
             ;; calls find_package(Python3); provide explicit paths.
             (string-append "-DPython3_EXECUTABLE="
                            #$python "/bin/python3")
             (string-append "-DPython3_INCLUDE_DIR="
                            #$python
                            "/include/python"
                            #$(version-major+minor (package-version python)))
             (string-append "-DPython3_LIBRARY="
                            #$python
                            "/lib/libpython"
                            #$(version-major+minor (package-version python)) ".so")
             ;; Override PlusApp's hardcoded relative config paths (../config,
             ;; ../data) so PlusConfig.xml points to the pluslibdata store
             ;; path rather than non-existent siblings of the bin/ directory.
             (string-append "-DPLUSCONFIG_DEVICESET_CONFIG_DIR="
                            #$(this-package-input "pluslibdata")
                            "/share/PlusLib-2.9/ConfigFiles")
             (string-append "-DPLUSCONFIG_IMAGE_DIR="
                            #$(this-package-input "pluslibdata")
                            "/share/PlusLib-2.9/TestImages")
             (string-append "-DPLUSCONFIG_MODEL_DIR="
                            #$(this-package-input "pluslibdata")
                            "/share/PlusLib-2.9/CADModels"))))
   (inputs
    (list pluslib
          pluslibdata
          itk-for-slicer-5.12
          vtkaddon-for-slicer-5.12
          python
          ;; Qt5 components used by fCal and PlusServerLauncher
          qtbase-5
          qtxmlpatterns-5
          ;; VTK external deps — PlusLibConfig.cmake calls find_package(VTK)
          ;; which requires all packages VTK was built with to be findable.
          double-conversion
          eigen
          expat
          freetype
          gl2ps
          glew
          hdf5-1.10
          jsoncpp
          libharu
          libjpeg-turbo
          libogg
          libtheora
          libxml2
          lz4
          netcdf-for-slicer
          openmpi
          proj
          tbb
          zlib))
   (home-page "https://plustoolkit.github.io/")
   (synopsis "Platform for Ultrasound-guided Intervention Software — applications")
   (description
    "PlusApp provides a collection of end-user applications built on top of
PlusLib (the core library of the PlusToolkit):
@itemize
@item @command{fCal} — a Qt/VTK GUI for spatial and temporal calibration,
including pivot calibration, phantom registration, and volume reconstruction.
@item @command{PlusServerLauncher} — a Qt GUI for starting and monitoring a
PlusServer instance (available when OpenIGTLink support is enabled).
@item @command{DiagDataCollection} — a command-line tool for collecting
diagnostic data from connected devices.
@item @command{TrackingDataServer} — a command-line OpenIGTLink tracking
data server.
@item @command{PointSetExtractor} and @command{SpatialSensorFusion} —
command-line utilities for post-processing.
@end itemize

This build enables OpenIGTLink support and the fCal calibration GUI.
All device drivers that require proprietary vendor SDKs are disabled.

It depends on @code{pluslib}, which is non-free, so it is built on your
machine, never downloaded prebuilt.")
   ;; The repository holds no licence file.  Its source files say "See
   ;; License.txt for details", and CPackConfig.cmake takes that file from
   ;; PlusLib.
   (license plus-license)))

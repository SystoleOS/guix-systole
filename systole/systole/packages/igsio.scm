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

(define-module (systole packages igsio)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages)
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
  #:use-module (guix build-system cmake)
  #:use-module (guix git-download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (srfi srfi-1)
  #:use-module (systole packages itk)
  #:use-module (systole packages maths)
  #:use-module (systole packages pythonqt)
  #:use-module (systole packages slicer)
  #:use-module (systole packages slicer-5-12)
  #:use-module (systole packages slicer-project)
  #:use-module (systole packages vtk)
  #:use-module (systole packages))

;;;
;;; IGSIO — Image Guided Surgery InterOperability library
;;;

(define %igsio-commit "4f3605eb1928c9926be4e476c8608c0754f35873")
(define %igsio-version (git-version "0.0.0" "0" %igsio-commit))

(define-public igsio
  (package
   (name "igsio")
   (version %igsio-version)
   (source
    (origin
     (method git-fetch)
     (uri (git-reference
           (url "https://github.com/IGSIO/IGSIO")
           (commit %igsio-commit)))
     (file-name (git-file-name name version))
     (sha256
      (base32 "0ppwidr5srbizin3nim9nw22x6jv8cmpmisn3k3pwj74ycg51idi"))
     (patches (search-patches
               "0001-ENH-Add-install-tree-CMake-configuration-to-IGSIO.patch"
               "0002-ENH-Restrict-find_package-VTK-to-required-components.patch"
               "0003-COMP-Fall-back-to-find_library-when-vtkAddonTargets..patch"
               "0004-COMP-Install-vtkigsiocalibration_export.h-generated-header.patch"
               "0005-COMP-Always-install-VolumeReconstruction-headers-on-all-platforms.patch"
               "0006-COMP-Add-missing-iostream-includes-for-VTK-9.6.patch"
               "0007-COMP-Install-the-include-directory-of-every-library-.patch"))))
   (build-system cmake-build-system)
   (arguments
    (list #:tests? #f
          #:configure-flags
          #~(list "-DIGSIO_SUPERBUILD:BOOL=OFF"
                  "-DBUILD_TESTING:BOOL=OFF"
                  "-DIGSIO_BUILD_SEQUENCEIO:BOOL=ON"
                  "-DIGSIO_BUILD_VOLUMERECONSTRUCTION:BOOL=ON"
                  "-DIGSIO_BUILD_CODECS:BOOL=OFF"
                  "-DIGSIO_SEQUENCEIO_ENABLE_MKV:BOOL=OFF"
                  "-DIGSIO_USE_SYSTEM_ZLIB:BOOL=ON"
                  "-DIGSIO_USE_3DSlicer:BOOL=OFF"
                  (string-append "-DVTK_DIR="
                                 #$(required-package-input "vtk-for-slicer-5.12")
                                 "/lib/cmake/vtk-9.6")
                  (string-append "-DITK_DIR="
                                 #$(required-package-input "itk-for-slicer-5.12")
                                 "/lib/cmake/ITK-5.4")
                  (string-append "-DvtkAddon_DIR="
                                 #$(required-package-input "vtkaddon-for-slicer-5.12")
                                 "/lib/cmake")
                  (string-append "-DQt5_DIR="
                                 #$(this-package-input "qtbase")
                                 "/lib/cmake/Qt5")
                  ;; TODO check whether these could not be picked up from Slicer
                  ;; cmake configuration files instead
                  (string-append "-DPython3_EXECUTABLE="
                                 #$python "/bin/python3")
                  (string-append "-DPython3_INCLUDE_DIR="
                                 #$python "/include/python" #$(version-major+minor (package-version python)))
                  (string-append "-DPython3_LIBRARY="
                                 #$python "/lib/libpython" #$(version-major+minor (package-version python)) ".so")
                  (string-append "-DGLEW_INCLUDE_DIR="
                                 #$(this-package-input "glew") "/include/GL")
                  (string-append "-DGLEW_LIBRARY="
                                 #$(this-package-input "glew") "/lib/libGLEW.so"))))
   (inputs (list
            vtk-for-slicer-5.12
            itk-for-slicer-5.12
            vtkaddon-for-slicer-5.12
            zlib
            ;; VTK external deps — VTK's cmake config (and ITK's UseITK.cmake, which
            ;; calls find_package(VTK) internally) requires all packages that
            ;; vtk-for-slicer-5.12
            ;; was built with to be findable at configure time.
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
            libtheora
            libogg
            libxml2
            lz4
            netcdf-for-slicer
            openmpi
            proj
            qtbase-5
            tbb
            python))

   ;; IGSIOCommon's public headers include VTK and vtkAddon headers.
   (propagated-inputs (list vtk-for-slicer-5.12 vtkaddon-for-slicer-5.12))

   (home-page "https://github.com/IGSIO/IGSIO")
   (synopsis "Image Guided Surgery InterOperability library")
   (description
    "IGSIO (Image Guided Surgery InterOperability) is a C++ library providing
algorithms and tools for image-guided interventions, including volume
reconstruction from tracked 2-D ultrasound images, sequence I/O (reading and
writing tracked image sequences), and pivot and landmark calibration
algorithms.  It is used as the algorithmic back-end for the SlicerIGT and
SlicerIGSIO 3D Slicer extensions.")
   (license license:bsd-3)))

;;;
;;; SlicerIGSIO — the 3D Slicer extension bridging IGSIO to Slicer
;;;

(define-public slicer-igsio-5.12
  (let ((commit "1a89776c9f1c8bbbad62000561aa892afe1e7077")
        (revision "0"))
    (make-slicer-extension
     #:name "slicer-igsio-5.12"
     #:version (git-version "0.0.0" revision commit)
     #:source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/IGSIO/SlicerIGSIO")
             (commit commit)))
       (file-name (git-file-name "slicer-igsio" commit))
       (sha256
        (base32 "0wwb6irfygx4jnmksni3kl9wzm7awvq3xdvzlb5pissj3bzy27g8"))
       (patches
        (search-patches
         "0001-COMP-Remove-unused-vtkIGSIOMkvSequenceIO.h-include.patch"
         "0002-COMP-Include-iostream-for-the-std-streams-of-vtkSlic.patch"
         "0003-ENH-Build-SlicerIGSIOCommon-with-SlicerMacroBuildMod.patch")))
     #:slicer slicer-5.12
     #:slicer-version "5.12"
     ;; IGSIO is a package of its own (built without its MKV, VP9 and GPU
     ;; parts), so no superbuild.
     #:configure-flags
     #~(list "-DSlicerIGSIO_SUPERBUILD=OFF"
             "-DSlicerIGSIO_USE_VP9=OFF"
             "-DSlicerIGSIO_USE_GPU=OFF"
             (string-append "-DIGSIO_DIR=" #$igsio "/lib/cmake/IGSIO"))
     #:propagated-inputs (list igsio
                               slicer-sequences-5.12
                               slicer-volumes-5.12)
     #:synopsis "3D Slicer extension giving access to the IGSIO library"
     #:description
     "SlicerIGSIO is a 3D Slicer utility extension of the Image Guided Surgery
InterOperability (IGSIO) organization.  It bridges IGSIO algorithms (volume
reconstruction, sequence I/O) to the Slicer MRML scene with the
SlicerIGSIOCommon library, and provides the SequenceIO, VideoUtil and
MetafileImporter modules.  Extensions such as SlicerIGT depend on it.  Built
without the VP9 codec and GPU support."
     #:home-page "https://github.com/IGSIO/SlicerIGSIO"
     #:license license:bsd-3)))

(define-public slicer-igsio-common
  (deprecated-package "slicer-igsio-common" slicer-igsio-5.12))

;; Deprecated names; see doc/adr/0002-package-names.md.
(define-public slicer-igsio
  (deprecated-package "slicer-igsio" slicer-igsio-5.12))

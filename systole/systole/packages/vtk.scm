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

(define-module (systole packages vtk)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix build-system)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages)
  #:use-module (gnu packages base)
  #:use-module (gnu packages python)
  #:use-module (gnu packages xml)
  #:use-module (guix git-download)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system copy)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages mpi)
  #:use-module (gnu packages tbb)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (gnu packages image)
  #:use-module ((gnu packages image-processing)
                #:prefix imgproc:)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages geo)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages mpi)
  #:use-module (gnu packages pdf)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages tbb)
  #:use-module (gnu packages xiph)
  #:use-module ((systole licenses) #:select (slicer-license))
  #:use-module (systole packages maths)
  #:use-module (systole packages))

;; Private non-Python base of the Slicer VTK variants (vtk-for-slicer-5.12).
(define %vtk-for-slicer
  (package
    (inherit imgproc:vtk)
    (name "vtk-for-slicer")
    (version "9.2")
    (source
     (origin
       (method git-fetch)
       ;; Commit from VTK version: slicer-v9.2.20230607-1ff325c54-2
       (uri (git-reference
             (url "https://github.com/Slicer/VTK")
             (commit "59ec450206012e86d4855bc669800499254bfc77")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1hszz2kzy9z8fwx0h0xl4qfhij49z8sk2vlcrx7n9pi0dah0h3gb"))
       (patches
        (search-patches
         "0001-COMP-Install-vtkOpenGLResourceFreeCallback-header.patch"))))
    (arguments
     (list
      #:tests? #f
      #:build-type "Release"
      #:configure-flags
      #~(list "-DBUILD_TESTING:BOOL=OFF"
              "-DVTK_USE_EXTERNAL:BOOL=OFF"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_doubleconversion:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_eigen:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_expat:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_freetype:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_gl2ps:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_glew:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_hdf5:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_jpeg:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_jsoncpp:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_libharu:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_libproj:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_libxml2:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_lz4:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_netcdf:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_ogg:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_png:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_sqlite:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_theora:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_tiff:BOOL=ON"
              "-DVTK_MODULE_USE_EXTERNAL_VTK_zlib:BOOL=ON"
              "-DVTK_MODULE_ENABLE_VTK_RenderingExternal:STRING=YES" ;for F3D
              "-DVTK_WRAP_PYTHON:BOOL=OFF"
              "-DVTK_SMP_ENABLE_TBB:BOOL=ON"
              "-DVTK_USE_MPI:BOOL=ON"
              "-DVTK_USE_TK:BOOL=OFF"
              "-DVTK_INSTALL_NO_DEVELOPMENT:BOOL=OFF"

              ;; Enable VTK modules
              "-DVTK_MODULE_ENABLE_VTK_ChartsCore:STRING=YES"
              "-DVTK_MODULE_ENABLE_VTK_ViewsContext2D:STRING=YES"
              "-DVTK_MODULE_ENABLE_VTK_RenderingContext2D:STRING=YES"
              "-DVTK_MODULE_ENABLE_VTK_RenderingContextOpenGL2:STRING=YES"
              "-DVTK_MODULE_ENABLE_VTK_GUISupportQt:STRING=YES"
              "-DVTK_MODULE_ENABLE_VTK_IOExportGL2PS:STRING=YES"

              "-DVTK_GROUP_ENABLE_Qt:STRING=YES"
              "-DVTK_QT_VERSION:STRING=5"
              "-DVTK_Group_Qt:BOOL=ON"
              "-DVTK_BUILD_TESTING:BOOL=OFF"
              ;; Force value to prevent lib64 from being used on Linux
              "-DCMAKE_INSTALL_LIBDIR:STRING=lib"
              "-DVTK_MODULE_ENABLE_VTK_GUISupportQtQuick:STRING=NO"
              "-DVTK_LEGACY_REMOVE:BOOL=ON"
              "-DVTK_Group_Qt:BOOL=ON"
              "-DVTK_ENABLE_KITS:BOOL=ON")))
    (inputs (modify-inputs (package-inputs imgproc:vtk)
              (replace "hdf5" hdf5-1.10)
              ;; Upstream VTK uses Qt 6; the Slicer stack is Qt 5
              ;; (VTK_QT_VERSION=5).  Replace rather than append, so that
              ;; only one input is labelled "qtbase" and Qt 6 stays out of
              ;; the build environment.
              (replace "qtbase" qtbase-5)
              (delete "netcdf")
              (append netcdf-for-slicer python-pyqt tbb openmpi)))))

;; Private non-Python base — used only for (inherit) in vtkaddon (Python).
(define %vtkaddon
  (let ((commit "b5aa0615a6486b6bdceeb13bd59c2fb9f89cce42")
        (revision "0"))
  (package
    (name "vtkaddon")
    (version (git-version "0.0.0" revision commit))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Slicer/vtkAddon")
             (commit commit)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "149bmya3sz1y7xp8j16z7rhp64xjvvd6avh2mnn8izwpds4nm8dh"))
       (patches (search-patches
                 "0007-ENH-packages-vtk-use-CMAKE-GNUInstallDirs.patch"
                 "0001-COMP-Fix-Python-detection-in-vtkMacroKitPythonWrap-f.patch"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f
      #:configure-flags
      #~(list "-DBUILD_SHARED_LIBS:BOOL=ON"
              "-DBUILD_TESTING:BOOL=OFF"
              "-DvtkAddon_INSTALL_NO_DEVELOPMENT:BOOL=OFF" ;Required to install header files
              ;; "-DvtkAddon_USE_UTF8:BOOL=ON"
              "-DvtkAddon_WRAP_PYTHON:BOOL=OFF" ;Enable whenever Python support is enabled
              ;; "-DvtkAddon_LAUNCH_COMMAND:STRING=" ;; Needs testing
              "-DCMAKE_BUILD_WITH_INSTALL_RPATH:BOOL=ON")))
    (inputs (list %vtk-for-slicer
                  eigen
                  expat
                  double-conversion
                  freetype
                  gl2ps
                  glew
                  hdf5-1.10
                  libjpeg-turbo
                  libxml2
                  jsoncpp
                  libharu
                  libtheora
                  libxml++
                  lz4
                  mpich
                  netcdf-for-slicer
                  proj
                  qtbase-5
                  tbb))
    (home-page "https://github.com/Slicer/vtkAddon/")
    (synopsis "General-purpose extensions to the VTK library")
    (description
     "vtkAddon provides general-purpose classes developed by the 3D Slicer
project that extend VTK and may be integrated into the VTK library in the
future.")
    (license slicer-license))))

;;
;; Slicer 5.12 variants — VTK 9.6.2 + matching vtkAddon
;;

;; Private non-Python base for VTK 9.6 — used only for (inherit) in vtk-for-slicer-5.12.
;;
;; Note: Slicer's SuperBuild (External_VTK.cmake at v5.12.2) additionally passes
;; a linker version script (vtk-hide-stdcxx-regex.ver) hiding libstdc++ regex
;; internals.  That workaround exists only because upstream Slicer bundles a
;; prebuilt Qt WebEngine built with a different toolchain; on Guix everything
;; is built with one toolchain and WebEngine support is OFF, so it is not
;; carried over.  All other flags are inherited unchanged from the 9.5 variant.
(define %vtk-for-slicer-5.12
  (package
    (inherit %vtk-for-slicer)
    (version "9.6.2")
    (source
     (origin
       (method git-fetch)
       ;; Commit from VTK version: slicer-v9.6.2-2026-05-15-f49a1dbaf
       (uri (git-reference
             (url "https://github.com/Slicer/VTK")
             (commit "c9cd17a377cbc7e488329e882a35b70c7f37fe76")))
       (file-name (git-file-name "vtk-slicer" version))
       (sha256
        (base32 "0scyzwcr0fr1a6s46hv783bbzf869zvxdja5zj9ms3kgg4mcx9n3"))))))

;; Python-enabled VTK 9.6 for use by the Slicer 5.12 stack.
(define-public vtk-for-slicer-5.12
  (package
    (inherit %vtk-for-slicer-5.12)
    (name "vtk-for-slicer-5.12")
    (arguments
     (substitute-keyword-arguments (package-arguments %vtk-for-slicer-5.12)
       ((#:configure-flags flags)
        #~(cons "-DVTK_WRAP_PYTHON:BOOL=ON"
                (delete "-DVTK_WRAP_PYTHON:BOOL=OFF" #$flags)))))
    (inputs
     (modify-inputs (package-inputs %vtk-for-slicer-5.12)
       (prepend python-3.12)))))

;; Private non-Python base for vtkAddon (Slicer 5.12).
;;
;; The 0001-COMP-Fix-Python-detection patch used by the 9.5-era vtkAddon is
;; dropped here: upstream vtkAddon 2ed3e222 migrated vtkMacroKitPythonWrap to
;; the VTK_Python3_LIBRARIES machinery, so the legacy find_package(PythonLibs)
;; path that the patch worked around is gone.
(define %vtkaddon-for-slicer-5.12
  (let ((commit "2ed3e2226cf25958b4dbf8bf917b2f7793ecd6a2")
        (revision "0"))
  (package
    (inherit %vtkaddon)
    (version (git-version "0.0.0" revision commit))
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Slicer/vtkAddon")
             (commit commit)))
       (file-name (git-file-name "vtkaddon" (git-version "0.0.0" revision commit)))
       (sha256
        (base32 "13pjpk1m6gcgp84wfzmbf0zza4jqrvikf79w3mgyw1n21faz17h6"))
       (patches (search-patches
                 "0007-ENH-packages-vtk-use-CMAKE-GNUInstallDirs.patch"))))
    (inputs (modify-inputs (package-inputs %vtkaddon)
              (replace "vtk-for-slicer" %vtk-for-slicer-5.12)
              ;; Match VTK's MPI (Open MPI); see itk-for-slicer-5.12.
              (delete "mpich")
              (prepend openmpi))))))

;; Python-enabled vtkAddon for Slicer 5.12.
(define-public vtkaddon-for-slicer-5.12
  (package
    (inherit %vtkaddon-for-slicer-5.12)
    (name "vtkaddon-for-slicer-5.12")
    (arguments
     (substitute-keyword-arguments (package-arguments %vtkaddon-for-slicer-5.12)
       ((#:configure-flags flags)
        #~(cons "-DvtkAddon_WRAP_PYTHON:BOOL=ON"
                (delete "-DvtkAddon_WRAP_PYTHON:BOOL=OFF" #$flags)))))
    (inputs
     (modify-inputs (package-inputs %vtkaddon-for-slicer-5.12)
       (delete "vtk-for-slicer")
       (prepend vtk-for-slicer-5.12 python-3.12)))))

;; Deprecated name: the suffix named the VTK it links against, not a vtkAddon
;; release (vtkAddon has none).  Renamed to match ctk-for-slicer-*.
(define-public vtkaddon-9.6
  (deprecated-package "vtkaddon-9.6" vtkaddon-for-slicer-5.12))

;; Deprecated names; see doc/adr/0002-package-names.md.
(define-public vtk-slicer-9.6
  (deprecated-package "vtk-slicer-9.6" vtk-for-slicer-5.12))

;; Packages of the retired Slicer 5.8 and 5.10 stacks.
(define-public vtk-slicer
  (deprecated-package "vtk-slicer" vtk-for-slicer-5.12))

(define-public vtkaddon
  (deprecated-package "vtkaddon" vtkaddon-for-slicer-5.12))

(define-public vtk-slicer-9.5
  (deprecated-package "vtk-slicer-9.5" vtk-for-slicer-5.12))

(define-public vtkaddon-for-slicer-5.10
  (deprecated-package "vtkaddon-for-slicer-5.10" vtkaddon-for-slicer-5.12))

(define-public vtkaddon-9.5
  (deprecated-package "vtkaddon-9.5" vtkaddon-for-slicer-5.12))

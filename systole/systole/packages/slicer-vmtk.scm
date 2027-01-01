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
;;; The Vascular Modeling Toolkit (VMTK) and SlicerVMTK, the 3D Slicer
;;; extension built on it, for slicer-5.12.
;;;
;;; SlicerVMTK's superbuild downloads VMTK at configure time; here VMTK is a
;;; package of its own, built as that superbuild builds it (against Slicer's
;;; VTK and ITK, installed into the extension's module directories), and
;;; SlicerVMTK is built with the superbuild off.  TetGen, which VMTK bundles,
;;; is removed: its license (TetGen 1.4.3) forbids commercial use.
;;;
;;; Code:

(define-module (systole packages slicer-vmtk)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system cmake)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (gnu packages version-control)
  #:use-module (systole packages)
  #:use-module (systole packages itk)
  #:use-module (systole packages slicer-5-12)
  #:use-module (systole packages slicer-extensions)
  #:use-module (systole packages slicer-project)
  #:use-module (systole packages vtk))

;; The directories of a Slicer 5.12 extension's loadable modules, where
;; SlicerVMTK's superbuild installs VMTK.
(define %slicer-5.12-qt-loadable-modules
  "lib/Slicer-5.12/qt-loadable-modules")

(define-public vmtk-for-slicer-5.12
  (let ((commit "7efa98cc8e6253dd2c566beffff81f36056edf64")
        (revision "0"))
    (package
      (name "vmtk-for-slicer-5.12")
      ;; The commit SlicerVMTK's superbuild pins for Slicer 5.1 and later.
      (version (git-version "1.5.2" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/vmtk/vmtk")
               (commit commit)))
         (file-name (git-file-name "vmtk" commit))
         (sha256
          (base32 "0l3w40l4hqfpsb8rb60jix2jzzci07f319pn6dqh28lbykhy00ds"))
         (modules '((guix build utils)))
         ;; TetGen 1.4.3 is not free software.
         (snippet '(delete-file-recursively
                    "vtkVmtk/Utilities/tetgen1.4.3"))))
      (build-system cmake-build-system)
      (arguments
       (list
        #:tests? #f
        #:build-type "Release"
        #:configure-flags
        #~(let ((modules (string-append #$output "/"
                                        #$%slicer-5.12-qt-loadable-modules))
                (python-modules #$(string-append
                                   %slicer-5.12-qt-loadable-modules
                                   "/Python")))
            (list "-DVMTK_USE_SUPERBUILD=OFF"
                  "-DUSE_SYSTEM_VTK=ON"
                  "-DUSE_SYSTEM_ITK=ON"
                  "-DVMTK_USE_VTK9=ON"
                  ;; Not the vmtk-test-data git submodule: no tests.
                  "-DVMTK_TEST_DATA_SOURCE=in-place"
                  "-DBUILD_SHARED_LIBS=ON"
                  "-DBUILD_DOCUMENTATION=OFF"
                  "-DVMTK_WITH_LIBRARY_VERSION=OFF"
                  "-DVMTK_ENABLE_DISTRIBUTION=OFF"
                  "-DVTK_VMTK_USE_COCOA=OFF"
                  "-DVTK_VMTK_WRAP_PYTHON=ON"
                  "-DVTK_VMTK_CONTRIB=ON"
                  "-DVMTK_BUILD_TETGEN=OFF"
                  "-DVTK_VMTK_BUILD_TETGEN=OFF"
                  ;; The vmtk scripts and PypeS, which also install VMTK's
                  ;; CMake package.
                  "-DVMTK_SCRIPTS_ENABLED=ON"
                  "-DVMTK_CONTRIB_SCRIPTS=ON"
                  "-DVMTK_MINIMAL_INSTALL=OFF"
                  (string-append "-DPython3_EXECUTABLE="
                                 #$(this-package-input "python") "/bin/python3")
                  (string-append "-DvtkAddon_CMAKE_DIR="
                                 #$(required-package-input "vtkaddon-for-slicer-5.12")
                                 "/lib/cmake")
                  ;; The libraries and their Python modules in the
                  ;; extension's module directories, as SlicerVMTK's
                  ;; superbuild installs them.
                  (string-append "-DVTK_VMTK_INSTALL_LIB_DIR="
                                 #$%slicer-5.12-qt-loadable-modules)
                  (string-append "-DVTK_VMTK_INSTALL_BIN_DIR="
                                 #$%slicer-5.12-qt-loadable-modules)
                  (string-append "-DVTK_VMTK_WRAPPED_MODULE_INSTALL_LIB_DIR="
                                 #$%slicer-5.12-qt-loadable-modules)
                  (string-append "-DVTK_VMTK_MODULE_INSTALL_LIB_DIR="
                                 python-modules)
                  ;; The scripts and PypeS in Python/pypes, as there too.
                  #$@(map (lambda (variable)
                            #~(string-append "-D" #$variable "="
                                             python-modules "/pypes"))
                          '("VMTK_INSTALL_BIN_DIR"
                            "VMTK_MODULE_INSTALL_LIB_DIR"
                            "VMTK_SCRIPTS_INSTALL_BIN_DIR"
                            "VMTK_SCRIPTS_INSTALL_LIB_DIR"
                            "PYPES_INSTALL_BIN_DIR"
                            "PYPES_MODULE_INSTALL_LIB_DIR"
                            "VMTK_CONTRIB_SCRIPTS_INSTALL_LIB_DIR"
                            "VMTK_CONTRIB_SCRIPTS_INSTALL_BIN_DIR"))
                  (string-append "-DCMAKE_INSTALL_RPATH=" modules)))
        #:phases
        #~(modify-phases %standard-phases
            (add-after 'unpack 'install-relocatable-cmake-package
              (lambda _
                ;; The exported targets go with the installed package rather
                ;; than into the build tree.
                (substitute* "CMakeLists.txt"
                  (("EXPORT VMTK-Targets DESTINATION \\$\\{VMTK_BINARY_DIR\\}")
                   "EXPORT VMTK-Targets DESTINATION lib/cmake/vmtk"))
                ;; CMake/CMakeLists.txt downloads vtkAddon's Python wrapping
                ;; macros; they come from the vtkAddon package instead
                ;; (vtkAddon_CMAKE_DIR).
                (call-with-output-file "CMake/CMakeLists.txt"
                  (lambda (port)
                    (display "# vtkAddon_CMAKE_DIR is set by the package.\n"
                             port)))))
            (add-after 'install 'install-vmtk-config
              (lambda _
                ;; VMTKConfig.cmake and VMTKUse.cmake of the build refer to
                ;; the source and build trees; replace them with a
                ;; configuration of the installed package.
                (for-each delete-file
                          (list (string-append #$output "/lib/VMTKConfig.cmake")
                                (string-append #$output "/lib/VMTKUse.cmake")))
                (call-with-output-file
                    (string-append #$output "/lib/cmake/vmtk/VMTKConfig.cmake")
                  (lambda (port)
                    (format port "include(CMakeFindDependencyMacro)
if(NOT ITK_DIR)
  set(ITK_DIR \"~a\")
endif()
if(NOT VTK_DIR)
  set(VTK_DIR \"~a\")
endif()
find_dependency(ITK)
find_dependency(VTK)

get_filename_component(_vmtk_prefix \"${CMAKE_CURRENT_LIST_DIR}/../../..\" ABSOLUTE)
set(VMTK_INCLUDE_DIRS \"${_vmtk_prefix}/include/vmtk\")
set(VMTK_LIBRARY_DIRS \"${_vmtk_prefix}/~a\")
include(\"${CMAKE_CURRENT_LIST_DIR}/VMTK-Targets.cmake\")
unset(_vmtk_prefix)
"
                            (car (find-files #$(required-package-input "itk-for-slicer-5.12")
                                             "^ITKConfig\\.cmake$"))
                            (car (find-files #$(required-package-input "vtk-for-slicer-5.12")
                                             "^vtk-config\\.cmake$"))
                            #$%slicer-5.12-qt-loadable-modules))))))))
      ;; VTK's CMake package finds the dependencies of all its modules
      ;; (Qt, HDF5, Python...): VMTK needs VTK's inputs to find VTK.
      (inputs (modify-inputs (package-inputs vtk-for-slicer-5.12)
                (prepend vtk-for-slicer-5.12 itk-for-slicer-5.12
                         vtkaddon-for-slicer-5.12)))
      (home-page "http://www.vmtk.org")
      (synopsis "Vascular Modeling Toolkit, for 3D Slicer 5.12")
      (description
       "The Vascular Modeling Toolkit (VMTK) is a collection of libraries for
the segmentation of vascular segments from medical images, the geometric
analysis and surface data processing of vessels, and mesh generation.  This
package is built against the VTK and ITK of Slicer 5.12, with the Python
modules of its wrapped classes, the vmtk scripts and PypeS installed for
Slicer, as the SlicerVMTK extension uses it.  It does not include TetGen.")
      (license (list license:bsd-3
                     license:expat))))) ;code from SimVascular

(define-public slicer-vmtk-5.12
  (let ((commit "6623382de41ff3b04025c5764995c594298259f7")
        (revision "0"))
    (make-slicer-extension
     #:name "slicer-vmtk-5.12"
     #:version (git-version "0" revision commit)
     #:source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/vmtk/SlicerExtension-VMTK")
             (commit commit)))
       (file-name (git-file-name "slicer-vmtk" commit))
       (sha256
        (base32 "1m1nqnca6bawyixfgklp2vxidj28dwdaffv08lmwny6z1ppslb4p"))
       ;; Two modules install SegmentEditorExtraEffects when opened, which this
       ;; Slicer cannot do; it is an input instead.
       (patches
        (search-patches
         "0001-BUG-Open-the-artery-modules-without-the-extensions-m.patch")))
     #:slicer slicer-5.12
     #:slicer-version "5.12"
     #:configure-flags
     #~(list "-DSlicerVMTK_SUPERBUILD=OFF"
             "-DSlicerVMTK_USE_TetGen=OFF"
             "-DSlicerVMTK_USE_ExtraMarkups=ON")
     #:native-inputs (list git-minimal)
     ;; Used at run time without being linked to: VolumeRendering at startup,
     ;; Segment Editor and its extra effects by the artery modules.
     #:propagated-inputs (list vmtk-for-slicer-5.12
                               slicer-extramarkups-5.12
                               slicer-markups-5.12
                               slicer-segmentations-5.12
                               slicer-segmenteditor-5.12
                               slicer-segmenteditorextraeffects-5.12
                               slicer-volumerendering-5.12)
     #:synopsis "Vascular Modeling Toolkit extension for 3D Slicer"
     #:description
     "SlicerVMTK is a 3D Slicer extension for vessel tree segmentation,
centerline extraction and vessel analysis, built on the Vascular Modeling
Toolkit: vesselness filtering, level-set segmentation, centerline extraction,
stenosis measurement, cross-section analysis, branch clipping and more.  The
CFD Mesh Generator module is limited to fTetWild, as TetGen is not included."
     #:home-page "https://github.com/vmtk/SlicerExtension-VMTK"
     #:license license:asl2.0)))

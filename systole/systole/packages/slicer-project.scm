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
;;; Packages of projects built against an installed Slicer: the modules of
;;; Slicer itself, each as a package of its own, and Slicer extensions.
;;;
;;; The Slicer packages built from the systole Slicer patch series install a
;;; complete development tree: a relocatable SlicerConfig.cmake, the Slicer
;;; libraries as imported targets, and the CMake infrastructure to build
;;; modules.  A project built against it is installed as a CMake package
;;; (lib/Slicer-<version>/cmake/<name>/) that other projects find through
;;; CMAKE_PREFIX_PATH, and with a runtime search path to the libraries it links
;;; to.  So a module or extension needs no patching and no hand-written
;;; include or library directories: its inputs are Slicer and the packages of
;;; the modules and extensions it uses, and the very same packages make up a
;;; development environment (guix shell <packages>) and a runtime one.
;;;
;;; This is how the Slicer 5.12 stack and slicer-preview are packaged.
;;;
;;; Code:

(define-module (systole packages slicer-project)
  #:use-module (guix build-system cmake)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:export (make-slicer-extension
            make-slicer-module))

(define* (slicer-project #:key name version source slicer slicer-version
                              (subdirectory #f)
                              (project-name #f)
                              (slicer-source-dir? #f)
                              (inputs '())
                              (native-inputs '())
                              (propagated-inputs '())
                              (configure-flags #~'())
                              (phases #~%standard-phases)
                              synopsis description home-page license)
  "Return a package building the project in SOURCE against SLICER, whose
version string is SLICER-VERSION (e.g. \"5.12\").  With SUBDIRECTORY, build
that directory of SOURCE as a project of its own named PROJECT-NAME, with
Slicer_SOURCE_DIR set to SOURCE for that directory if SLICER-SOURCE-DIR?.  See
make-slicer-extension and make-slicer-module.

PROPAGATED-INPUTS are the packages of the modules and extensions the project
uses: they are found through CMAKE_PREFIX_PATH when building, and must be in
the same profile at run time.  SLICER is propagated too."
  (package
    (name name)
    (version version)
    (source source)
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f
      #:build-type "Release"
      #:configure-flags
      #~(append
         (list (string-append "-DSlicer_DIR=" #$slicer
                              "/lib/Slicer-" #$slicer-version)
               "-DSlicer_INSTALL_DEVELOPMENT=ON"
               "-DBUILD_TESTING=OFF")
         #$configure-flags)
      #:phases
      (if subdirectory
          #~(modify-phases #$phases
              (add-after 'unpack 'generate-project
                (lambda _
                  ;; A top-level project building SUBDIRECTORY against the
                  ;; installed Slicer, as an extension would.
                  (let ((source (getcwd))
                        (project "slicer-project"))
                    (mkdir project)
                    (call-with-output-file (string-append project "/CMakeLists.txt")
                      (lambda (port)
                        (format port "cmake_minimum_required(VERSION 3.28)
project(~a)
find_package(Slicer REQUIRED)
include(${Slicer_USE_FILE})
~aadd_subdirectory(\"~a/~a\" \"~a\")
"
                                #$project-name
                                (if #$slicer-source-dir?
                                    (format #f "set(Slicer_SOURCE_DIR \"~a\")~%"
                                            source)
                                    "")
                                source #$subdirectory
                                #$project-name)))
                    (chdir project)))))
          phases)))
    (inputs inputs)
    (native-inputs native-inputs)
    (propagated-inputs (cons slicer propagated-inputs))
    (synopsis synopsis)
    (description description)
    (home-page home-page)
    (license license)))

(define* (make-slicer-extension #:key name version source slicer slicer-version
                                (inputs '())
                                (native-inputs '())
                                (propagated-inputs '())
                                (configure-flags #~'())
                                (phases #~%standard-phases)
                                synopsis description home-page license)
  "Return the package NAME of the Slicer extension in SOURCE, a top-level
CMake project that finds Slicer, built against SLICER, whose version string
is SLICER-VERSION (e.g. \"5.12\").  PROPAGATED-INPUTS are the packages of the
modules and extensions it uses: they are found through CMAKE_PREFIX_PATH when
building, and must be in the same profile at run time.  SLICER is propagated
too."
  (slicer-project #:name name #:version version #:source source
                  #:slicer slicer #:slicer-version slicer-version
                  #:inputs inputs
                  #:native-inputs native-inputs
                  #:propagated-inputs propagated-inputs
                  #:configure-flags configure-flags
                  #:phases phases
                  #:synopsis synopsis #:description description
                  #:home-page home-page #:license license))

(define* (make-slicer-module #:key slicer slicer-version name module kind
                             (propagated-inputs '())
                             synopsis description)
  "Return the package NAME of the module MODULE of the Slicer source of SLICER,
of KIND \"Loadable\", \"Scripted\" or \"CLI\", installed as the CMake package
SlicerModule<MODULE>: a generated top-level project building the module
directory, as a one-module extension would.  PROPAGATED-INPUTS are the
packages of the modules it uses."
  (slicer-project
   #:name name
   #:version (package-version slicer)
   #:source (package-source slicer)
   #:slicer slicer
   #:slicer-version slicer-version
   #:subdirectory (string-append "Modules/" kind "/" module)
   #:project-name (string-append "SlicerModule" module)
   ;; The command-line modules of Slicer take their logos from the Slicer
   ;; source tree (${Slicer_SOURCE_DIR}/Resources), which an installed Slicer
   ;; does not define; this source is that tree.  Set only for the module
   ;; directory, after Slicer is found, as it otherwise means building
   ;; Slicer itself.
   #:slicer-source-dir? (string=? kind "CLI")
   ;; The Qt designer plugins of the module widgets, as in the Slicer build
   ;; tree.  The application needs them too: the .ui files of scripted
   ;; modules (e.g. DICOM, LineProfile) are loaded with QUiLoader, which
   ;; creates module widgets such as qMRMLSubjectHierarchyTreeView through
   ;; them and otherwise falls back to their base class, so that the
   ;; module fails in setup.  CTK installs them in lib/designer; they are
   ;; moved to lib/qt5/plugins/designer, which is on QT_PLUGIN_PATH (the
   ;; search path of Qt) in the profile, with the module libraries in their
   ;; runtime search path (the default one, relative to lib/designer, does
   ;; not reach them).  Command-line modules have no widgets.
   #:configure-flags
   (if (string=? kind "CLI")
       #~'()
       #~(list "-DSlicer_BUILD_QT_DESIGNER_PLUGINS:BOOL=ON"
               (string-append "-DCMAKE_INSTALL_RPATH=" #$output "/lib;"
                              #$output "/lib/Slicer-" #$slicer-version
                              "/qt-loadable-modules")))
   #:phases
   (if (string=? kind "CLI")
       #~%standard-phases
       #~(modify-phases %standard-phases
           (add-after 'install 'move-designer-plugins
             (lambda _
               (let ((designer (string-append #$output "/lib/designer"))
                     (plugins (string-append #$output "/lib/qt5/plugins")))
                 (when (file-exists? designer)
                   (mkdir-p plugins)
                   (rename-file designer
                                (string-append plugins "/designer"))))))))
   #:propagated-inputs propagated-inputs
   #:synopsis synopsis
   #:description description
   #:home-page (package-home-page slicer)
   #:license (package-license slicer)))

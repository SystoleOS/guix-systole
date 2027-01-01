;;
;; Copyright @ 2025, 2026 Oslo University Hospital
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
;;; SlicerIGT, the 3D Slicer extension for image-guided therapy, built
;;; as one extension against the installed slicer-5.12 (see
;;; (systole packages slicer-project)).  The slicer-igt-<module> packages of
;;; the earlier per-module packaging are deprecated aliases of slicer-igt-5.12.
;;;
;;; Code:

(define-module (systole packages slicerexecutionmodel)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages xml)
  #:use-module (guix build-system cmake)
  #:use-module (guix git-download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module ((systole licenses) #:select (slicer-license))
  #:use-module (systole packages itk)
  #:use-module (systole packages)
  #:use-module (srfi srfi-1))

(define %slicerexecutionmodel
  ;; SlicerExecutionModel provides the SEMMacroBuildCLI macro and the
  ;; GenerateCLP code-generator used to build Slicer CLI modules.
  ;; tclap and ModuleDescriptionParser are bundled as subdirectories;
  ;; the only external dependency is ITK (for ModuleDescriptionParser).
  (package
   (name "slicerexecutionmodel")
   (version "2.0.0")
   (source
    (origin
     (method git-fetch)
     (uri (git-reference
           (url "https://github.com/Slicer/SlicerExecutionModel")
           (commit "91b921bd5977c3384916ba4b03705d87b26067f7")))
     (file-name (git-file-name name version))
     (sha256
      (base32 "1ppff74lsncf7wgz15k4r735mbgsl3r2c6yw9jskihs3b9m460qr"))
     (patches (search-patches
               "0001-comp-use-generateclp-directly-instead-of-launcher-in.patch"
               "0002-comp-add-install-tree-cmake-config-infrastructure-fo.patch"
               "0003-comp-re-enable-itk-io-factory-registration-for-stand.patch"))))
   (build-system cmake-build-system)
   (arguments
    (list
     #:tests? #f
     #:configure-flags
     #~(list
        "-DBUILD_TESTING:BOOL=OFF"
        "-DSlicerExecutionModel_USE_UTF8:BOOL=ON"
        ;; Install development files (GenerateCLP binary, cmake config,
        ;; headers) so downstream packages can use GenerateCLP.
        "-DSlicerExecutionModel_INSTALL_NO_DEVELOPMENT:BOOL=OFF"
        ;; tclap/CMakeLists.txt checks ${PROJECT_NAME}_INSTALL_NO_DEVELOPMENT
        ;; where PROJECT_NAME=TCLAP (uppercase), but the root CMakeLists only
        ;; propagates tclap_INSTALL_NO_DEVELOPMENT (lowercase).  Set the
        ;; uppercase variant explicitly so tclap headers and TCLAPConfig.cmake
        ;; are actually installed.
        "-DTCLAP_INSTALL_NO_DEVELOPMENT:BOOL=OFF"
        (string-append "-DITK_DIR="
                       #$(required-package-input "itk-for-slicer-5.12")
                       "/lib/cmake/ITK-5.4"))
     #:phases
     #~(modify-phases %standard-phases
         (add-after 'install 'fix-rpath
           ;; libModuleDescriptionParser.so is installed to lib/ModuleDescriptionParser/
           ;; but GenerateCLP's RPATH only includes lib/.  Append the subdirectory to
           ;; the existing RPATH (read via --print-rpath) so we don't lose the GCC
           ;; libstdc++/libgcc_s paths that CMake's linker already recorded.
           (lambda _
             (use-modules (ice-9 popen) (ice-9 textual-ports))
             (let ((mdp (string-append #$output "/lib/ModuleDescriptionParser")))
               (for-each
                (lambda (bin)
                  (when (file-exists? bin)
                    (let* ((pipe (open-pipe* OPEN_READ "patchelf" "--print-rpath" bin))
                           (cur  (string-trim-right (get-string-all pipe) #\newline)))
                      (close-pipe pipe)
                      (invoke "patchelf" "--set-rpath"
                              (string-append cur ":" mdp)
                              bin))))
                (list (string-append #$output "/bin/GenerateCLP")
                      (string-append #$output "/bin/GenerateCLPLauncher")))))))))
   (inputs (list itk-for-slicer-5.12
                 expat       ; ITKExpat / ITKIOXML dependency
                 hdf5-1.10)) ; ITKHDF5 pulled in transitively via ITKConfig
   (native-inputs (list pkg-config patchelf))
   (home-page "https://github.com/Slicer/SlicerExecutionModel")
   (synopsis "Slicer Execution Model — CLI module build infrastructure")
   (description
    "SlicerExecutionModel provides the @code{SEMMacroBuildCLI} CMake macro and
the @code{GenerateCLP} code generator used to build 3D Slicer CLI (Command
Line Interface) modules.  It bundles @code{tclap} and
@code{ModuleDescriptionParser}; the only external dependency is ITK.")
   (license (list slicer-license
                  license:expat         ;tclap
                  license:asl2.0))))    ;itkSEM* of ModuleDescriptionParser

;; SlicerExecutionModel built against the 5.12 stack's ITK.  The base
;; package above is built against the ITK 5.4.0 of the retired Slicer 5.8
;; stack (and through it VTK 9.2); using it put a second ITK and a second
;; VTK, with identical sonames, into the same Slicer process.  Only ITK is
;; swapped: SEM has no other stack input.
(define-public slicerexecutionmodel-for-slicer-5.12
  (package
    (inherit %slicerexecutionmodel)
    (name "slicerexecutionmodel-for-slicer-5.12")
    ;; Without patch 0003: its include() override in UseSlicerExecutionModel.cmake
    ;; breaks when the file is included twice, as projects built against an
    ;; installed Slicer do; command-line modules built against Slicer link its
    ;; ITKFactoryRegistration library for IO factory registration instead.
    (source
     (origin
       (inherit (package-source %slicerexecutionmodel))
       (patches
        (append
         (remove (lambda (patch)
                   (string-contains (if (string? patch)
                                        patch
                                        (local-file-name patch))
                                    "0003-comp-re-enable-itk-io-factory"))
                 (origin-patches (package-source %slicerexecutionmodel)))
         ;; Command-line modules of projects built against the installed
         ;; SlicerExecutionModel need the SEMMacroBuildCLI defaults.
         (search-patches
          "0004-COMP-Set-the-SEMMacroBuildCLI-defaults-in-the-instal.patch")))))
    (arguments
     ;; ARGUMENTS is the inherited value, evaluated for this package, so that
     ;; its (required-package-input "itk-for-slicer-5.12") is the ITK of this package;
     ;; (package-arguments %slicerexecutionmodel) would capture the ITK of
     ;; %slicerexecutionmodel.
     (substitute-keyword-arguments arguments
       ((#:configure-flags flags)
        ;; Install command-line modules where Slicer looks for them, as
        ;; SuperBuild/External_SlicerExecutionModel.cmake does.
        #~(append #$flags
                  (list (string-append
                         "-DSlicerExecutionModel_DEFAULT_CLI_INSTALL_"
                         "RUNTIME_DESTINATION:STRING=lib/Slicer-5.12/cli-modules")
                        (string-append
                         "-DSlicerExecutionModel_DEFAULT_CLI_INSTALL_"
                         "LIBRARY_DESTINATION:STRING=lib/Slicer-5.12/cli-modules")
                        (string-append
                         "-DSlicerExecutionModel_DEFAULT_CLI_INSTALL_"
                         "ARCHIVE_DESTINATION:STRING=lib/Slicer-5.12/cli-modules"))))))
    (inputs (modify-inputs (package-inputs %slicerexecutionmodel)
              (replace "itk-for-slicer-5.12" itk-for-slicer-5.12)))))

;; The package of the retired Slicer 5.8 and 5.10 stacks.
(define-public slicerexecutionmodel
  (deprecated-package "slicerexecutionmodel" slicerexecutionmodel-for-slicer-5.12))

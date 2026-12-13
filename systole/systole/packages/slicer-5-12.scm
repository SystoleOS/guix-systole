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
(define-module (systole packages slicer-5-12)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages backup)
  #:use-module (gnu packages base)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages geo)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages image)
  #:use-module (gnu packages image-processing)  ; for dcmtk
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages mpi)
  #:use-module (gnu packages ninja)
  #:use-module (gnu packages pdf)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-science)
  #:use-module (gnu packages python-web)
  #:use-module (gnu packages python-xyz)
  #:use-module (systole packages python-xyz)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages tbb)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages version-control)
  #:use-module (gnu packages web)
  #:use-module (gnu packages xiph)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg)
  #:use-module (gnu packages)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system qt)
  #:use-module (guix build-system trivial)
  #:use-module (guix git-download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (systole packages ctk)
  #:use-module (systole packages itk)
  #:use-module (systole packages libarchive)
  #:use-module (systole packages maths)
  #:use-module (systole packages pythonqt)
  #:use-module (systole packages qrestapi)
  #:use-module (systole packages slicer-dependencies)
  #:use-module (systole packages teem)
  #:use-module (systole packages vtk)
  #:use-module (systole packages)
  #:use-module ((systole packages slicer-factory)
                #:select (slicerexecutionmodel))
  #:use-module (systole packages slicer-project)
  #:use-module (srfi srfi-1)
  )

;; The legacy patch series, used by slicer-preview only (which substitutes a
;; rebased 0007 from the preview/ subdirectory, see below).  slicer-5.12 moved
;; to the series below; slicer-preview moves once it is rebased onto main.
(define %slicer-5.12-legacy-patch-names
  (list
   "0001-COMP-Add-vtk-CommonSystem-component-as-requirement.patch"
   "0002-COMP-Find-Eigen-required.patch"
   "0003-COMP-Adapt-to-new-qRestAPI-cmake.patch"
   "0004-COMP-Document-teem-imported-target-linkage.patch"
   "0005-COMP-Add-vtk-dependency-to-MRMLWidgets.patch"
   "0006-COMP-Find-itk-on-non-superbuild.patch"
   "0007-COMP-Scope-CPack-blocks.patch"
   "0008-COMP-Remove-LastConfigureStep.patch"
   "0009-COMP-Fix-path-for-SlicerConfig.cmake-and-SlicerConfi.patch"
   "0010-ENH-Fix-installation-of-development-files.patch"
   "0011-ENH-Add-installation-of-Slicer-base-development-file.patch"
   "0012-ENH-Add-link-directories.patch"
   "0013-ENH-Add-link-libraries-to-SlicerMacroBuildModuleLogi.patch"
   "0014-ENH-add-Qt5-and-loadable-modules-includes-for-non-su.patch"
   "0015-ENH-improve-CMake-support-for-system-installed-Slice.patch"
   "0016-ENH-Fix-file-glob-pattern-for-header-installation.patch"
   "0017-ENH-Install-CMake-template-files-.h.in-.cxx.in-along.patch"
   "0018-ENH-Add-LINK_DIRECTORIES-support-to-SlicerMacroBuild.patch"
   "0019-ENH-Add-Slicer_Libs_INCLUDE_DIRS-to-SlicerMacroBuild.patch"
   "0020-COMP-Add-Qt5-Xml-to-SlicerMacroBuildModuleQtLibrary-.patch"
   "0021-COMP-Add-CTKVisualizationVTKWidgets-to-SlicerMacroBu.patch"
   "0022-COMP-Add-VTK-CommonCore-to-SlicerMacroBuildModuleLog.patch"
   "0023-COMP-Add-Qt5-Widgets-Xml-CTK-to-SlicerMacroBuildLoad.patch"
   "0024-COMP-Fix-empty-Slicer_INSTALL_QTLOADABLEMODULES_INCL.patch"
   "0025-COMP-Add-qSlicerBaseQTCore-to-standalone-module-widg.patch"
   "0026-COMP-Add-EXTRA_MODULE_LIB_DIRS-to-module-build-macro.patch"
   "0027-COMP-Add-qMRMLWidgets-to-standalone-module-widgets-l.patch"
   "0028-COMP-Add-Slicer_GUI_LIBRARY-fallback-to-SlicerMacroB.patch"
   "0029-COMP-Add-Slicer-root-include-dir-to-SlicerMacroBuild.patch"
   "0030-COMP-Add-qSlicerBaseQTCore-to-standalone-loadable-mo.patch"
   "0031-ENH-Install-generated-UI-headers-from-qMRMLWidgets-f.patch"
   "0032-COMP-Add-Slicer_INSTALL_LIB_DIR-to-QtLibrary-link-se.patch"
   "0033-COMP-Fix-install-path-for-qSlicerModuleGenericTest.p.patch"
   "0034-COMP-Guard-MRMLCLIPython-import-when-CLI-support-is-.patch"
   "0035-COMP-Install-qrcc.py-and-fix-Slicer_QRCC_SCRIPT-for-.patch"
   "0036-COMP-Ensure-PYTHON_EXECUTABLE-is-set-in-slicerFuncti.patch"
   "0037-COMP-Fix-module-install-dir-variables-for-install-tr.patch"
   "0038-COMP-Bridge-Python3-target-to-legacy-PYTHON_LIBRARIE.patch"
   "0039-COMP-Fix-Slicer_BINARY_DIR-usage-and-expose-QTSCRIPT.patch"
   "0040-COMP-Add-PythonQt-include-dir-to-global-include-path.patch"
   "0041-COMP-Use-abspath-instead-of-realpath-in-SubjectHiera.patch"
   "0042-COMP-Skip-launcher-settings-read-when-file-is-absent.patch"
   "0043-COMP-Bake-SlicerExecutionModel_DIR-into-install-tree.patch"
   "0044-COMP-Expose-MRMLCLI_INCLUDE_DIRS-in-install-tree-Sli.patch"
   "0045-ENH-Read-SLICER_ADDITIONAL_MODULE_PATHS-env-var-in-a.patch"
   "0046-ENH-Extend-LD_LIBRARY_PATH-and-PYTHONPATH-from-SLICE.patch"
   "0047-ENH-Register-CTK-plugin-path-and-disable-QtWebEngine.patch"
   "0048-ENH-Prepend-CTK-and-vtkAddon-lib-dirs-to-PYTHONPATH-.patch"
   "0049-COMP-Guard-Windows-11-numpy-scipy-preload-workaround.patch"
   "0050-COMP-Fall-back-to-no-module-when-saved-home-module-i.patch"
   "0051-ENH-Load-custom-splash-screen-and-QSS-stylesheet-fro.patch"
   "0052-ENH-Execute-SLICER_INIT_DIR-init.py-after-slicerqt.p.patch"
   "0053-COMP-Expose-extension-build-vars-in-install-tree-Sli.patch"
   "0054-ENH-Auto-discover-Guix-installed-modules-via-GUIX_EN.patch"
   "0055-ENH-Bake-GLEW-store-paths-into-install-tree-SlicerIn.patch"
   "0056-COMP-Install-CXX-test-templates-and-expose-Slicer_CX.patch"
   "0057-ENH-Add-slicer-launch-wrapper-and-set-Slicer_LAUNCH_.patch"
   "0058-COMP-Expose-Slicer_PYTHON_MODULE_TEST_TEMPLATES_DIR-.patch"
   "0059-COMP-Install-CMake-.cmake.in-templates-to-developmen.patch"
   "0060-COMP-Add-Qt5-component-include-dirs-globally-in-UseS.patch"
   "0061-COMP-Fix-vtkAddon_LIB_DIR-in-install-tree-Slicer_Lib.patch"
   "0062-COMP-Set-CMP0177-policy-in-SlicerMacroBuildModuleVTK.patch"
   "0063-COMP-Fix-Slicer_Base_INCLUDE_DIRS-in-install-tree-Sl.patch"
   "0064-COMP-Install-.txx-template-files-alongside-.h-in-Bas.patch"
   "0065-COMP-Bake-PYTHONQT_INSTALL_DIR-into-install-tree-Sli.patch"
   "0066-COMP-Link-qSlicerBaseQTApp-and-CTKScriptingPythonCor.patch"
   "0067-COMP-Guard-vtkWin32OutputWindow.h-include-behind-WIN.patch"
   "0068-COMP-Link-qSlicerBaseQTApp-and-CTKScriptingPythonCor.patch"
   "0069-COMP-Install-.txx-template-files-in-MRMLCore-develop.patch"
   "0070-COMP-Expose-Slicer_QTLOADABLEMODULES_-SUBDIR-BIN-LIB.patch"
   "0071-COMP-Register-Slicer-qMRML-designer-plugins-dir-so-Q.patch"
   "0072-COMP-Export-Slicer_BUILD_QT_DESIGNER_PLUGINS-in-inst.patch"
   "0073-COMP-Fix-designer-plugin-build-dir-and-install-path-.patch"
   "0074-COMP-Install-Slicer-VTK-hierarchy-files-and-expose-p.patch"
   "0075-COMP-Use-lowercase-rapidjson-target-in-MRMLCore.patch"
   "0076-COMP-Move-Q_OBJECT-headers-to-MOC_SRCS-in-qMRMLWidge.patch"
   "0077-COMP-Move-qSlicerStylePlugin-Q_OBJECT-header-to-MOC_.patch"
   "0078-COMP-Move-Q_OBJECT-headers-to-MOC_SRCS-in-QTGUI-QTCL.patch"
   "0079-COMP-Install-AUTOUIC-generated-ui_-.h-from-qMRMLWidg.patch"
   "0080-COMP-Install-AUTOUIC-generated-ui_-.h-from-qSlicerBa.patch"
   "0081-COMP-Guard-ui_qSlicerWebWidget.h-install-on-WEBENGIN.patch"
   "0082-COMP-Install-AUTOUIC-generated-ui_-.h-from-qSlicerBa.patch"
   "0083-COMP-Add-qMRMLWidgets-to-standalone-loadable-module-.patch"
   "0084-COMP-Fix-missing-endif-for-Slicer_BUILD_CLI_SUPPORT-.patch"
   "0085-COMP-Fix-MOC-processing-for-qSlicerIconEnginePlugin.patch"
   "0086-ENH-Install-SlicerWizard-regardless-of-extension-man.patch"
   "0087-ENH-Also-descend-into-SlicerWizard-subdir-without-ex.patch"
   ;; 0088: upstream 5.12 switched seven libraries to GenerateExportHeader
   ;; but left ${configure_header_file} (never set) in their development
   ;; install lines; install the generated *Export.h explicitly instead.
   "0088-COMP-Install-the-generated-export-headers-in-develop.patch"))

;; The systole Slicer 5.12 series (branches Systole-patches-5.12.4 and
;; Systole-patches-5.12.4-runtime of the Slicer-Systole repository, on v5.12.4):
;; upstreamable fixes and enhancements making an installed Slicer a complete
;; development tree (relocatable SlicerConfig.cmake, exported targets, CMake
;; packages of separately installed modules and extensions) and letting it run
;; without a launcher (runtime search paths, in-process environment settings,
;; SLICER_ADDITIONAL_MODULE_PATHS, per-user Python packages).
(define %slicer-5.12-patch-names
  (list
   "0001-BUG-Install-the-generated-export-headers-of-the-libr.patch"
   "0002-BUG-Fix-the-header-glob-patterns-of-vtkITK-vtkSegmen.patch"
   "0003-BUG-Install-the-CMake-template-files-used-by-the-ins.patch"
   "0004-COMP-Require-the-VTK-IOExportGL2PS-module-used-by-qM.patch"
   "0005-COMP-Install-the-.hxx-template-implementations-of-in.patch"
   "0006-BUG-Install-qSlicerModuleGenericTest.py.in-from-the-.patch"
   "0007-BUG-Fall-back-to-no-module-when-the-saved-home-modul.patch"
   "0008-BUG-List-SubjectHierarchy-plugins-of-all-installed-m.patch"
   "0009-BUG-Honor-Slicer_INSTALL_DEVELOPMENT-in-module-libra.patch"
   "0010-BUG-Do-not-install-the-designer-launcher-without-CTK.patch"
   "0011-BUG-Install-development-files-of-SlicerBaseLogic-and.patch"
   "0012-ENH-Install-an-export-set-of-the-Slicer-libraries.patch"
   "0013-ENH-Link-to-vtkAddon-through-an-imported-target.patch"
   "0014-BUG-Record-external-projects-found-without-the-super.patch"
   "0015-ENH-Configure-a-relocatable-SlicerConfig.cmake-for-t.patch"
   "0016-BUG-Do-not-link-SubjectHierarchy-widgets-to-the-Volu.patch"
   "0017-ENH-Add-module-libraries-to-the-install-export-set.patch"
   "0018-ENH-Install-projects-built-against-Slicer-as-CMake-p.patch"
   "0019-ENH-Find-installed-modules-and-extensions-from-an-in.patch"
   "0020-BUG-Write-designer-plugins-of-extensions-into-the-bu.patch"
   "0021-ENH-Install-the-ui_-.h-headers-generated-for-install.patch"
   "0022-BUG-Do-not-require-CTKAppLauncher-for-extensions-wit.patch"
   "0023-BUG-Build-Sequences-designer-plugins-only-with-Slice.patch"
   "0024-COMP-Include-vtkWin32OutputWindow.h-in-test-drivers-.patch"
   "0025-BUG-Install-designer-plugins-in-the-Qt-plugins-direc.patch"
   "0026-ENH-Build-the-Extension-Wizard-also-without-the-exte.patch"
   "0027-COMP-Build-ResampleScalarVectorDWIVolume-without-con.patch"
   "0028-BUG-Install-itkTestMain.h-used-by-the-tests-of-comma.patch"
   "0029-ENH-Run-the-application-directly-when-built-without-.patch"
   "0030-ENH-Install-binaries-with-a-runtime-search-path-with.patch"
   "0031-BUG-Add-runtime-paths-of-CTK-VTK-and-vtkAddon-instal.patch"
   "0032-ENH-Write-the-environment-settings-of-the-applicatio.patch"
   "0033-ENH-Read-additional-module-paths-from-SLICER_ADDITIO.patch"
   "0034-ENH-Add-Python-paths-of-modules-listed-in-SLICER_ADD.patch"
   "0035-BUG-Disable-user-site-packages-only-when-PYTHONNOUSE.patch"
   "0036-ENH-Install-Python-packages-per-user-when-Slicer-is-.patch"
   "0037-BUG-Leave-no-extensions-manager-traces-when-it-is-no.patch"
   "0038-BUG-Run-tests-directly-when-Slicer-is-built-without-.patch"
   "0039-BUG-Load-Qt-plugins-from-the-paths-of-the-environmen.patch"
   "0040-BUG-Run-the-installed-Extension-Wizard-script-withou.patch"))

;; the Slicer-Systole repository); see patches/slicer-5.12/.
(define %slicer-5.12-commit "4e21c19d8360242d88d6ca2490bf52400441b8e1")
(define %slicer-5.12-hash (base32 "0696mlgfb8lp1igs22mi5aaaq9gb0z3am04ykh51i7ggrd6xa87c"))

;; SlicerExecutionModel built against the 5.12 stack's ITK.  The shared
;; `slicerexecutionmodel' in (systole packages slicer-factory) is built
;; against itk-slicer 5.4.0 (and through it vtk-slicer 9.2), so using it
;; here put a second ITK and a second VTK, with identical sonames, into the
;; same Slicer process.  Only ITK is swapped: SEM has no other stack input.
(define-public slicerexecutionmodel-for-slicer-5.12
  (package
    (inherit slicerexecutionmodel)
    (name "slicerexecutionmodel-for-slicer-5.12")
    ;; Without patch 0003: its include() override in UseSlicerExecutionModel.cmake
    ;; breaks when the file is included twice, as projects built against an
    ;; installed Slicer do; command-line modules built against Slicer link its
    ;; ITKFactoryRegistration library for IO factory registration instead.
    (source
     (origin
       (inherit (package-source slicerexecutionmodel))
       (patches
        (append
         (remove (lambda (patch)
                   (string-contains (if (string? patch)
                                        patch
                                        (local-file-name patch))
                                    "0003-comp-re-enable-itk-io-factory"))
                 (origin-patches (package-source slicerexecutionmodel)))
         ;; Command-line modules of projects built against the installed
         ;; SlicerExecutionModel need the SEMMacroBuildCLI defaults.
         (search-patches
          "0004-COMP-Set-the-SEMMacroBuildCLI-defaults-in-the-instal.patch")))))
    (arguments
     ;; ARGUMENTS is the inherited value, evaluated for this package, so that
     ;; its (this-package-input "itk-slicer") is the ITK of this package;
     ;; (package-arguments slicerexecutionmodel) would capture the ITK of
     ;; slicerexecutionmodel.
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
    (inputs (modify-inputs (package-inputs slicerexecutionmodel)
              (replace "itk-slicer" itk-slicer-5.4.6)))))

;;;
;;; Slicer 5.12
;;;

(define %slicer-5.12
  (package
    (name "slicer-5.12")
    (version "5.12.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Slicer/Slicer")
             (commit %slicer-5.12-commit)))
       (file-name (git-file-name name version))
       (sha256 %slicer-5.12-hash)
       (patches (map (lambda (p) (slicer-patch "5.12" p))
              %slicer-5.12-patch-names))))

    (build-system cmake-build-system)
    (arguments
     (list #:tests? #f
           #:configure-flags
           #~(list
              ;; Compiler info
              "-DCMAKE_BUILD_TYPE:STRING=Release"
              "-DCMAKE_CXX_COMPILER:STRING=g++"
              "-DCMAKE_C_COMPILER:STRING=gcc"
              "-DCMAKE_CXX_STANDARD:STRING=17"

              ;; Compiler flags
              "-DCMAKE_EXE_LINKER_FLAGS=-pthread"
              "-DSlicer_SUPERBUILD:BOOL=OFF"
              "-DBUILD_TESTING:BOOL=OFF"
              "-DBUILD_SHARED_LIBS:BOOL=ON"
              "-DSlicer_BUILD_EXTENSIONMANAGER_SUPPORT:BOOL=OFF"
              "-DSlicer_DONT_USE_EXTENSION:BOOL=ON"
              "-DSlicer_REQUIRED_QT_VERSION:STRING=5"
              "-DSlicer_BUILD_ITKPython:BOOL=OFF"

              ;; CLI — support library only
              "-DSlicer_BUILD_CLI:BOOL=OFF"
              "-DSlicer_BUILD_CLI_SUPPORT:BOOL=ON"
              (string-append "-DSlicerExecutionModel_DIR="
                             #$(this-package-input "slicerexecutionmodel-for-slicer-5.12")
                             "/lib")
              (string-append "-DGenerateCLP_DIR="
                             #$(this-package-input "slicerexecutionmodel-for-slicer-5.12")
                             "/lib/GenerateCLP")

              ;; QT
              "-DSlicer_BUILD_QTLOADABLEMODULES:BOOL=OFF"
              "-DSlicer_BUILD_QTSCRIPTEDMODULES:BOOL=OFF"
              "-DSlicer_BUILD_QT_DESIGNER_PLUGINS:BOOL=ON"
              "-DSlicer_USE_QtTesting:BOOL=OFF"
              "-DSlicer_USE_SlicerITK:BOOL=ON"
              "-DSlicer_USE_CTKAPPLAUNCHER:BOOL=OFF"
              "-DSlicer_BUILD_WEBENGINE_SUPPORT:BOOL=OFF"
              (string-append "-DQt5_DIR:PATH="
                             #$(this-package-input "qtbase"))
              "-DSlicer_VTK_VERSION_MAJOR:STRING=9"
              "-DSlicer_VTK_VERSION_MINOR:STRING=6"
              "-DSlicer_BUILD_vtkAddon:BOOL=OFF"

              "-DSlicer_INSTALL_DEVELOPMENT:BOOL=ON"
              "-DSlicer_USE_TBB:BOOL=ON"
              "-DSlicer_BUILD_DICOM_SUPPORT:BOOL=ON"
              ;; Updates come with the package, not from slicer.org.
              "-DSlicer_BUILD_APPLICATIONUPDATE_SUPPORT:BOOL=OFF"
              ;; The installation is read-only: settings, and Python packages
              ;; installed by the user, go to the user profile.
              "-DSlicer_STORE_SETTINGS_IN_APPLICATION_HOME_DIR:BOOL=OFF"

              ;; Python (disabled in base variant; enabled in slicer-5.12)
              "-DVTK_WRAP_PYTHON:BOOL=OFF"
              "-DSlicer_USE_PYTHONQT:BOOL=OFF"
              "-DSlicer_USE_SYSTEM_python:BOOL=OFF"

              ;; External dependencies
              "-DSlicer_USE_SYSTEM_bzip2:BOOL=ON"
              "-DSlicer_USE_SYSTEM_CTK:BOOL=ON"
              "-DSlicer_USE_SYSTEM_TBB:BOOL=ON"
              "-DSlicer_USE_SYSTEM_teem:BOOL=ON"
              "-DSlicer_USE_SYSTEM_QT:BOOL=ON"
              "-DSlicer_USE_SYSTEM_curl:BOOL=ON"
              "-DSlicer_USE_SYSTEM_DCMTK:BOOL=ON"
              "-DSlicer_USE_SYSTEM_ITK:BOOL=ON"
              "-DSlicer_USE_SYSTEM_LibArchive:BOOL=ON"
              "-DSlicer_USE_SYSTEM_LibFFI:BOOL=ON"
              "-DSlicer_USE_SYSTEM_LZMA:BOOL=ON"
              "-DSlicer_USE_SYSTEM_OpenJPEG:BOOL=ON"
              "-DSlicer_USE_SYSTEM_OpenSSL:BOOL=ON"
              "-DSlicer_USE_SYSTEM_RapidJSON:BOOL=ON"
              "-DSlicer_USE_SYSTEM_sqlite:BOOL=ON"
              "-DSlicer_USE_SYSTEM_VTK:BOOL=ON"
              "-DSlicer_USE_SYSTEM_zlib:BOOL=ON"

              ;; Hack to fix "Variable Slicer_WC_LAST_CHANGED_DATE is expected to be defined."
              "-DSlicer_WC_LAST_CHANGED_DATE:STRING=2026-6-1 00:00:00 -0500")
           #:out-of-source? #t
           #:phases
           #~(modify-phases %standard-phases
                            (add-before 'configure 'set-cmake-paths
                                        (lambda _
                                          (setenv "CMAKE_PREFIX_PATH"
                                                  (string-append #$(this-package-input "vtkaddon-for-slicer-5.12")
                                                                 "/lib/cmake:"
                                                                 (or (getenv "CMAKE_PREFIX_PATH")
                                                                     "")))))
                            )))
    (inputs
     (list libxt
           ;; Built like the Slicer superbuild builds them.
           dcmtk-for-slicer
           rapidjson-for-slicer
           eigen
           expat
           ;; The OpenSSL dcmtk links to.
           openssl
           git
           hdf5-1.10
           libffi
           libjpeg-turbo
           libxinerama
           mesa
           tbb

           ;; QT5
           qtbase-5
           qtmultimedia-5
           qtxmlpatterns-5
           qtdeclarative-5
           qtsvg-5
           qtx11extras
           qtwebchannel-5
           qttools-5

           ;; VTK 9.6
           vtk-slicer-9.6
           double-conversion
           freetype
           gl2ps
           glew
           jsoncpp
           libharu
           libtheora
           libxml++
           lz4
           ;; The MPI vtk-slicer-9.6 links (and that slicer-5.12 propagates).
           openmpi
           netcdf
           proj

           ;; Other Slicer modules
           ctk-for-slicer-5.12
           ctkapplauncherlib-for-slicer
           itk-slicer-5.4.6
           libarchive-slicer
           teem-slicer
           vtkaddon-for-slicer-5.12
           slicerexecutionmodel-for-slicer-5.12))
    (native-inputs (list pkg-config))
    (native-search-paths
     (list (search-path-specification
            (variable "SLICER_ADDITIONAL_MODULE_PATHS")
            (files '("lib/Slicer-5.12/qt-loadable-modules"
                     "lib/Slicer-5.12/qt-scripted-modules"
                     "lib/Slicer-5.12/cli-modules")))))
    (synopsis "3D Slicer - Medical visualization and computing environment")
    (description
     "3D Slicer is a multi-platform, free and open source software package for
visualization and medical image computing.")
    (home-page "https://slicer.org/")
    (license license:bsd-3)))

;; slicer-5.12 is the canonical public Slicer 5.12 package.  Python support is
;; enabled via python-3.12.  VTK 9.6, ITK 5.4.6, and vtkAddon (2ed3e222) are used.
(define-public slicer-5.12
  (package
    (inherit %slicer-5.12)
    (name "slicer-5.12")
    (arguments
     (substitute-keyword-arguments (package-arguments %slicer-5.12)
       ((#:configure-flags flags)
        #~(append
           (list
            ;; Python 3.12.  Capture the package binding directly -- input
            ;; labels follow upstream package NAMES, and python-3.12's name
            ;; changed from "python-next" to "python" when it became the
            ;; default, silently turning label lookups into #f.
            (string-append "-DPython3_EXECUTABLE="
                           #$python-3.12 "/bin/python3")
            (string-append "-DPython3_INCLUDE_DIR="
                           #$python-3.12 "/include/python"
                           #$(version-major+minor (package-version python-3.12)))
            (string-append "-DPython3_LIBRARY="
                           #$python-3.12 "/lib/libpython"
                           #$(version-major+minor (package-version python-3.12)) ".so")
            "-DVTK_WRAP_PYTHON:BOOL=ON"
            "-DSlicer_USE_PYTHONQT:BOOL=ON"
            "-DSlicer_USE_SYSTEM_python:BOOL=ON"
            "-DSlicer_BUILD_QTSCRIPTEDMODULES:BOOL=OFF"
            (string-append "-DPYTHONQT_INSTALL_DIR="
                           #$(this-package-input "pythonqt-commontk-for-slicer-5.12"))
            (string-append "-DvtkAddon_CMAKE_DIR="
                           #$(this-package-input "vtkaddon-for-slicer-5.12")
                           "/lib/cmake"))
           (filter (lambda (f)
                     (not (member f '("-DVTK_WRAP_PYTHON:BOOL=OFF"
                                      "-DSlicer_USE_PYTHONQT:BOOL=OFF"
                                      "-DSlicer_USE_SYSTEM_python:BOOL=OFF"
                                      "-DSlicer_BUILD_QTSCRIPTEDMODULES:BOOL=OFF"))))
                   #$flags)))
       ((#:phases phases)
        #~(modify-phases #$phases
            (replace 'set-cmake-paths
              (lambda _
                (setenv "CMAKE_PREFIX_PATH"
                        (string-append
                         #$(this-package-input "pythonqt-commontk-for-slicer-5.12")
                         "/lib/cmake:"
                         #$(this-package-input "vtkaddon-for-slicer-5.12") "/lib/cmake:"
                         (or (getenv "CMAKE_PREFIX_PATH") "")))))))))
    (inputs
     (modify-inputs (package-inputs %slicer-5.12)
       (prepend python-3.12 pythonqt-commontk-for-slicer-5.12)))
    ;; The CMake configurations of VTK and ITK, which projects built against
    ;; Slicer load through SlicerConfig.cmake, find again the libraries VTK
    ;; and ITK were built with (VTK-vtk-module-find-packages.cmake): they must
    ;; be in the environment of every such project.
    (propagated-inputs (list vtk-slicer-9.6 ctk-for-slicer-5.12 vtkaddon-for-slicer-5.12
                             hdf5-1.10 libtheora libogg
                             netcdf-slicer proj jsoncpp libharu gl2ps eigen
                             openmpi double-conversion lz4 libxml2
                             expat freetype libjpeg-turbo libpng libtiff
                             sqlite tbb libx11 zlib
                             qtbase-5 qttools-5 qtxmlpatterns-5 qtsvg-5
                             qtmultimedia-5 qtx11extras qtdeclarative-5
                             ;; slicer.util.pip_install runs pip and
                             ;; slicer.packaging imports packaging.
                             python-pip python-packaging))
    (native-search-paths
     (list (search-path-specification
            (variable "CMAKE_PREFIX_PATH")
            (files '("")))
           ;; Python packages of the profile, read by the Guix Python that
           ;; Slicer embeds, as by any Guix Python.
           (search-path-specification
            (variable "GUIX_PYTHONPATH")
            (files '("lib/python3.12/site-packages")))
           (search-path-specification
            (variable "SLICER_ADDITIONAL_MODULE_PATHS")
            (files '("lib/Slicer-5.12/qt-loadable-modules"
                     "lib/Slicer-5.12/qt-scripted-modules"
                     "lib/Slicer-5.12/cli-modules")))))))

;;;
;;; Slicer 5.12 — modules
;;;

;; Each module of the Slicer source is a package of its own, built unmodified
;; against the installed slicer-5.12 like an extension (see
;; (systole packages slicer-project)).  Its dependencies are the modules whose
;; libraries it links to or that it requires at run time.

(define* (make-slicer-module-5.12 module kind #:key (dependencies '()))
  (make-slicer-module
   #:slicer slicer-5.12
   #:slicer-version "5.12"
   #:name (string-append "slicer-" (string-downcase module) "-5.12")
   #:module module
   #:kind kind
   #:propagated-inputs dependencies
   #:synopsis (string-append "3D Slicer " module " module (5.12)")
   #:description
   (string-append "The " module " " (string-downcase kind)
                  " module of 3D Slicer 5.12, built from the Modules/" kind "/"
                  module " directory of the Slicer source tree.")))

(define-public slicer-cameras-5.12
  (make-slicer-module-5.12 "Cameras" "Loadable"))

(define-public slicer-units-5.12
  (make-slicer-module-5.12 "Units" "Loadable"))

(define-public slicer-terminologies-5.12
  (make-slicer-module-5.12 "Terminologies" "Loadable"))

(define-public slicer-subjecthierarchy-5.12
  (make-slicer-module-5.12 "SubjectHierarchy" "Loadable"
   #:dependencies (list slicer-terminologies-5.12)))

(define-public slicer-colors-5.12
  (make-slicer-module-5.12 "Colors" "Loadable"
   #:dependencies (list slicer-terminologies-5.12 slicer-subjecthierarchy-5.12)))

(define-public slicer-annotations-5.12
  (make-slicer-module-5.12 "Annotations" "Loadable"
   #:dependencies (list slicer-subjecthierarchy-5.12)))

(define-public slicer-markups-5.12
  (make-slicer-module-5.12 "Markups" "Loadable"
   #:dependencies (list slicer-annotations-5.12 slicer-subjecthierarchy-5.12 slicer-terminologies-5.12 slicer-colors-5.12)))

(define-public slicer-sequences-5.12
  (make-slicer-module-5.12 "Sequences" "Loadable"))

(define-public slicer-sceneviews-5.12
  (make-slicer-module-5.12 "SceneViews" "Loadable"
   #:dependencies (list slicer-sequences-5.12)))

(define-public slicer-transforms-5.12
  (make-slicer-module-5.12 "Transforms" "Loadable"
   #:dependencies (list slicer-markups-5.12 slicer-subjecthierarchy-5.12 slicer-units-5.12)))

(define-public slicer-generalizedreformat-5.12
  (make-slicer-module-5.12 "GeneralizedReformat" "Loadable"))

(define-public slicer-data-5.12
  (make-slicer-module-5.12 "Data" "Loadable"
   #:dependencies (list slicer-cameras-5.12 slicer-subjecthierarchy-5.12)))

(define-public slicer-models-5.12
  (make-slicer-module-5.12 "Models" "Loadable"
   #:dependencies (list slicer-subjecthierarchy-5.12 slicer-terminologies-5.12 slicer-colors-5.12)))

(define-public slicer-plots-5.12
  (make-slicer-module-5.12 "Plots" "Loadable"
   #:dependencies (list slicer-subjecthierarchy-5.12)))

(define-public slicer-segmentations-5.12
  (make-slicer-module-5.12 "Segmentations" "Loadable"
   #:dependencies (list slicer-subjecthierarchy-5.12 slicer-terminologies-5.12 slicer-markups-5.12)))

(define-public slicer-slicerwelcome-5.12
  (make-slicer-module-5.12 "SlicerWelcome" "Loadable"))

(define-public slicer-tables-5.12
  (make-slicer-module-5.12 "Tables" "Loadable"
   #:dependencies (list slicer-subjecthierarchy-5.12)))

(define-public slicer-texts-5.12
  (make-slicer-module-5.12 "Texts" "Loadable"
   #:dependencies (list slicer-markups-5.12 slicer-subjecthierarchy-5.12)))

(define-public slicer-reformat-5.12
  (make-slicer-module-5.12 "Reformat" "Loadable"))

(define-public slicer-viewcontrollers-5.12
  (make-slicer-module-5.12 "ViewControllers" "Loadable"))

(define-public slicer-volumes-5.12
  (make-slicer-module-5.12 "Volumes" "Loadable"
   #:dependencies (list slicer-subjecthierarchy-5.12 slicer-colors-5.12 slicer-units-5.12)))

(define-public slicer-volumerendering-5.12
  (make-slicer-module-5.12 "VolumeRendering" "Loadable"
   #:dependencies (list slicer-markups-5.12 slicer-subjecthierarchy-5.12 slicer-volumes-5.12)))

;;;
;;; Command-line (CLI) modules: those Slicer builds by default
;;; (Modules/CLI/CMakeLists.txt), with DICOM support and the legacy ones
;;; (Slicer_BUILD_LEGACY_CLI is ON by default), without the test-only ones.
;;;

(define-public slicer-addscalarvolumes-5.12
  (make-slicer-module-5.12 "AddScalarVolumes" "CLI"))

(define-public slicer-castscalarvolume-5.12
  (make-slicer-module-5.12 "CastScalarVolume" "CLI"))

(define-public slicer-checkerboardfilter-5.12
  (make-slicer-module-5.12 "CheckerBoardFilter" "CLI"))

(define-public slicer-curvatureanisotropicdiffusion-5.12
  (make-slicer-module-5.12 "CurvatureAnisotropicDiffusion" "CLI"))

(define-public slicer-extractskeleton-5.12
  (make-slicer-module-5.12 "ExtractSkeleton" "CLI"
   #:dependencies (list slicer-markups-5.12)))

(define-public slicer-gaussianblurimagefilter-5.12
  (make-slicer-module-5.12 "GaussianBlurImageFilter" "CLI"))

(define-public slicer-gradientanisotropicdiffusion-5.12
  (make-slicer-module-5.12 "GradientAnisotropicDiffusion" "CLI"))

(define-public slicer-grayscalefillholeimagefilter-5.12
  (make-slicer-module-5.12 "GrayscaleFillHoleImageFilter" "CLI"))

(define-public slicer-grayscalegrindpeakimagefilter-5.12
  (make-slicer-module-5.12 "GrayscaleGrindPeakImageFilter" "CLI"))

(define-public slicer-grayscalemodelmaker-5.12
  (make-slicer-module-5.12 "GrayscaleModelMaker" "CLI"))

(define-public slicer-histogrammatching-5.12
  (make-slicer-module-5.12 "HistogramMatching" "CLI"))

(define-public slicer-imagelabelcombine-5.12
  (make-slicer-module-5.12 "ImageLabelCombine" "CLI"))

(define-public slicer-labelmapsmoothing-5.12
  (make-slicer-module-5.12 "LabelMapSmoothing" "CLI"))

(define-public slicer-maskscalarvolume-5.12
  (make-slicer-module-5.12 "MaskScalarVolume" "CLI"))

(define-public slicer-medianimagefilter-5.12
  (make-slicer-module-5.12 "MedianImageFilter" "CLI"))

(define-public slicer-mergemodels-5.12
  (make-slicer-module-5.12 "MergeModels" "CLI"))

(define-public slicer-modelmaker-5.12
  (make-slicer-module-5.12 "ModelMaker" "CLI"))

(define-public slicer-modeltolabelmap-5.12
  (make-slicer-module-5.12 "ModelToLabelMap" "CLI"))

(define-public slicer-multiplyscalarvolumes-5.12
  (make-slicer-module-5.12 "MultiplyScalarVolumes" "CLI"))

(define-public slicer-n4itkbiasfieldcorrection-5.12
  (make-slicer-module-5.12 "N4ITKBiasFieldCorrection" "CLI"))

(define-public slicer-orientscalarvolume-5.12
  (make-slicer-module-5.12 "OrientScalarVolume" "CLI"))

(define-public slicer-probevolumewithmodel-5.12
  (make-slicer-module-5.12 "ProbeVolumeWithModel" "CLI"))

(define-public slicer-resampledtivolume-5.12
  (make-slicer-module-5.12 "ResampleDTIVolume" "CLI"))

(define-public slicer-resamplescalarvectordwivolume-5.12
  (make-slicer-module-5.12 "ResampleScalarVectorDWIVolume" "CLI"))

(define-public slicer-robuststatisticssegmenter-5.12
  (make-slicer-module-5.12 "RobustStatisticsSegmenter" "CLI"))

(define-public slicer-simpleregiongrowingsegmentation-5.12
  (make-slicer-module-5.12 "SimpleRegionGrowingSegmentation" "CLI"))

(define-public slicer-subtractscalarvolumes-5.12
  (make-slicer-module-5.12 "SubtractScalarVolumes" "CLI"))

(define-public slicer-thresholdscalarvolume-5.12
  (make-slicer-module-5.12 "ThresholdScalarVolume" "CLI"))

(define-public slicer-votingbinaryholefillingimagefilter-5.12
  (make-slicer-module-5.12 "VotingBinaryHoleFillingImageFilter" "CLI"))

(define-public slicer-createdicomseries-5.12
  (make-slicer-module-5.12 "CreateDICOMSeries" "CLI"))

(define-public slicer-petstandarduptakevaluecomputation-5.12
  (make-slicer-module-5.12 "PETStandardUptakeValueComputation" "CLI"))

(define-public slicer-fiducialregistration-5.12
  (make-slicer-module-5.12 "FiducialRegistration" "CLI"))

(define-public slicer-resamplescalarvolume-5.12
  (make-slicer-module-5.12 "ResampleScalarVolume" "CLI"))

(define-public slicer-cropvolume-5.12
  (make-slicer-module-5.12 "CropVolume" "Loadable"
   ;; Crops with interpolation through the ResampleScalarVectorDWIVolume CLI.
   #:dependencies (list slicer-markups-5.12 slicer-volumes-5.12
                        slicer-resamplescalarvectordwivolume-5.12)))

(define-public slicer-cropvolumesequence-5.12
  (make-slicer-module-5.12 "CropVolumeSequence" "Scripted"))

(define-public slicer-dataprobe-5.12
  (make-slicer-module-5.12 "DataProbe" "Scripted"))

(define-public slicer-importitksnaplabel-5.12
  (make-slicer-module-5.12 "ImportItkSnapLabel" "Scripted"))

(define-public slicer-performancetests-5.12
  (make-slicer-module-5.12 "PerformanceTests" "Scripted"))

(define-public slicer-sampledata-5.12
  (make-slicer-module-5.12 "SampleData" "Scripted"))

(define-public slicer-screencapture-5.12
  (make-slicer-module-5.12 "ScreenCapture" "Scripted"))

(define-public slicer-selftests-5.12
  (make-slicer-module-5.12 "SelfTests" "Scripted"))

(define-public slicer-vectortoscalarvolume-5.12
  (make-slicer-module-5.12 "VectorToScalarVolume" "Scripted"))

(define-public slicer-webserver-5.12
  (make-slicer-module-5.12 "WebServer" "Scripted"))

(define-public slicer-extensionwizard-5.12
  (make-slicer-module-5.12 "ExtensionWizard" "Scripted"
   ;; GitPython, which the Slicer superbuild installs for the wizard, to make
   ;; new extensions git repositories.
   #:dependencies (list python-gitpython)))

(define-public slicer-lineprofile-5.12
  (make-slicer-module-5.12 "LineProfile" "Scripted"))

(define-public slicer-segmenteditor-5.12
  (make-slicer-module-5.12 "SegmentEditor" "Scripted"
   #:dependencies (list slicer-segmentations-5.12 slicer-subjecthierarchy-5.12)))

(define-public slicer-segmentstatistics-5.12
  (make-slicer-module-5.12 "SegmentStatistics" "Scripted"
   #:dependencies (list slicer-subjecthierarchy-5.12)))

(define-public slicer-endoscopy-5.12
  (make-slicer-module-5.12 "Endoscopy" "Scripted"
   #:dependencies (list slicer-markups-5.12)))

(define-public slicer-dicomlib-5.12
  (make-slicer-module-5.12 "DICOMLib" "Scripted"
   ;; DICOMLib imports pydicom and dicomweb_client, which Slicer bundles.
   #:dependencies (list slicer-subjecthierarchy-5.12
                        python-pydicom-3 python-dicomweb-client-for-slicer)))

(define-public slicer-dicom-5.12
  (make-slicer-module-5.12 "DICOM" "Scripted"
   #:dependencies (list slicer-subjecthierarchy-5.12 slicer-dicomlib-5.12)))

(define-public slicer-dicomplugins-5.12
  (make-slicer-module-5.12 "DICOMPlugins" "Scripted"
   ;; DICOMTID1500Plugin imports highdicom, which Slicer bundles.
   #:dependencies (list slicer-dicomlib-5.12 python-highdicom)))

(define-public slicer-dicompatcher-5.12
  (make-slicer-module-5.12 "DICOMPatcher" "Scripted"
   #:dependencies (list slicer-dicom-5.12)))

(define %slicer-5.12-loadable-modules
  (list slicer-cameras-5.12
        slicer-units-5.12
        slicer-terminologies-5.12
        slicer-subjecthierarchy-5.12
        slicer-colors-5.12
        slicer-annotations-5.12
        slicer-markups-5.12
        slicer-sequences-5.12
        slicer-sceneviews-5.12
        slicer-transforms-5.12
        slicer-generalizedreformat-5.12
        slicer-data-5.12
        slicer-models-5.12
        slicer-plots-5.12
        slicer-segmentations-5.12
        slicer-slicerwelcome-5.12
        slicer-tables-5.12
        slicer-texts-5.12
        slicer-reformat-5.12
        slicer-viewcontrollers-5.12
        slicer-volumes-5.12
        slicer-volumerendering-5.12
        slicer-cropvolume-5.12))

(define %slicer-5.12-cli-modules
  (list slicer-addscalarvolumes-5.12
        slicer-castscalarvolume-5.12
        slicer-checkerboardfilter-5.12
        slicer-curvatureanisotropicdiffusion-5.12
        slicer-extractskeleton-5.12
        slicer-gaussianblurimagefilter-5.12
        slicer-gradientanisotropicdiffusion-5.12
        slicer-grayscalefillholeimagefilter-5.12
        slicer-grayscalegrindpeakimagefilter-5.12
        slicer-grayscalemodelmaker-5.12
        slicer-histogrammatching-5.12
        slicer-imagelabelcombine-5.12
        slicer-labelmapsmoothing-5.12
        slicer-maskscalarvolume-5.12
        slicer-medianimagefilter-5.12
        slicer-mergemodels-5.12
        slicer-modelmaker-5.12
        slicer-modeltolabelmap-5.12
        slicer-multiplyscalarvolumes-5.12
        slicer-n4itkbiasfieldcorrection-5.12
        slicer-orientscalarvolume-5.12
        slicer-probevolumewithmodel-5.12
        slicer-resampledtivolume-5.12
        slicer-resamplescalarvectordwivolume-5.12
        slicer-robuststatisticssegmenter-5.12
        slicer-simpleregiongrowingsegmentation-5.12
        slicer-subtractscalarvolumes-5.12
        slicer-thresholdscalarvolume-5.12
        slicer-votingbinaryholefillingimagefilter-5.12
        slicer-createdicomseries-5.12
        slicer-petstandarduptakevaluecomputation-5.12
        slicer-fiducialregistration-5.12
        slicer-resamplescalarvolume-5.12))

(define %slicer-5.12-scripted-modules
  (list slicer-cropvolumesequence-5.12
        slicer-dataprobe-5.12
        slicer-importitksnaplabel-5.12
        slicer-performancetests-5.12
        slicer-sampledata-5.12
        slicer-screencapture-5.12
        slicer-selftests-5.12
        slicer-vectortoscalarvolume-5.12
        slicer-webserver-5.12
        slicer-lineprofile-5.12
        slicer-segmenteditor-5.12
        slicer-segmentstatistics-5.12
        slicer-endoscopy-5.12
        slicer-dicomlib-5.12
        slicer-dicom-5.12
        slicer-dicomplugins-5.12
        slicer-dicompatcher-5.12
        slicer-extensionwizard-5.12))

;; Slicer 5.12 with all its modules and the Python packages Slicer bundles.
(define-public slicer-all-5.12
  (package
    (name "slicer-all-5.12")
    (version (package-version slicer-5.12))
    (source #f)
    (build-system trivial-build-system)
    (arguments (list #:builder #~(mkdir #$output)))
    (propagated-inputs
     (append (list slicer-5.12
                   python-numpy-3.12
                   python-simpleitk-bin
                   python-requests python-pydicom-3 python-pip
                   python-scipy)
             %slicer-5.12-loadable-modules
             %slicer-5.12-scripted-modules
             %slicer-5.12-cli-modules))
    (synopsis "3D Slicer 5.12 with all loadable, scripted and CLI modules")
    (description
     "Meta-package that installs 3D Slicer 5.12 together with all its
loadable, scripted and CLI module packages and the Python packages Slicer
bundles.")
    (home-page (package-home-page slicer-5.12))
    (license (package-license slicer-5.12))))

;;;
;;; Legacy definitions, used by slicer-preview only
;;;

(define %slicer-5.12-legacy
  (package
    (name "slicer-5.12")
    (version "5.12.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Slicer/Slicer")
             (commit %slicer-5.12-commit)))
       (file-name (git-file-name name version))
       (sha256 %slicer-5.12-hash)
       (patches (map (lambda (p) (slicer-patch "5.12" (string-append "legacy/" p)))
              %slicer-5.12-legacy-patch-names))))

    (build-system cmake-build-system)
    (arguments
     (list #:tests? #f
           #:validate-runpath? #f
           #:configure-flags
           #~(list
              ;; Compiler info
              "-DCMAKE_BUILD_TYPE:STRING=Release"
              "-DCMAKE_CXX_COMPILER:STRING=g++"
              "-DCMAKE_C_COMPILER:STRING=gcc"
              "-DCMAKE_CXX_STANDARD:STRING=17"

              ;; Compiler flags
              "-DCMAKE_EXE_LINKER_FLAGS=-pthread"
              "-DSlicer_SUPERBUILD:BOOL=OFF"
              "-DBUILD_TESTING:BOOL=OFF"
              "-DBUILD_SHARED_LIBS:BOOL=ON"
              "-DSlicer_BUILD_EXTENSIONMANAGER_SUPPORT:BOOL=OFF"
              "-DSlicer_DONT_USE_EXTENSION:BOOL=ON"
              "-DSlicer_REQUIRED_QT_VERSION:STRING=5"
              "-DSlicer_BUILD_ITKPython:BOOL=OFF"

              ;; CLI — support library only
              "-DSlicer_BUILD_CLI:BOOL=OFF"
              "-DSlicer_BUILD_CLI_SUPPORT:BOOL=ON"
              (string-append "-DSlicerExecutionModel_DIR="
                             #$(this-package-input "slicerexecutionmodel-for-slicer-5.12")
                             "/lib")
              (string-append "-DGenerateCLP_DIR="
                             #$(this-package-input "slicerexecutionmodel-for-slicer-5.12")
                             "/lib/GenerateCLP")

              ;; QT
              "-DSlicer_BUILD_QTLOADABLEMODULES:BOOL=OFF"
              "-DSlicer_BUILD_QTSCRIPTEDMODULES:BOOL=OFF"
              "-DSlicer_BUILD_QT_DESIGNER_PLUGINS:BOOL=ON"
              "-DSlicer_USE_QtTesting:BOOL=OFF"
              "-DSlicer_USE_SlicerITK:BOOL=ON"
              "-DSlicer_USE_CTKAPPLAUNCHER:BOOL=OFF"
              "-DSlicer_BUILD_WEBENGINE_SUPPORT:BOOL=OFF"
              (string-append "-DQt5_DIR:PATH="
                             #$(this-package-input "qtbase"))
              "-DSlicer_VTK_VERSION_MAJOR:STRING=9"
              "-DSlicer_VTK_VERSION_MINOR:STRING=6"
              "-DSlicer_BUILD_vtkAddon:BOOL=OFF"

              "-DSlicer_INSTALL_DEVELOPMENT:BOOL=ON"
              "-DSlicer_USE_TBB:BOOL=ON"
              "-DSlicer_BUILD_DICOM_SUPPORT:BOOL=ON"

              ;; Python (disabled in base variant; enabled in slicer-5.12)
              "-DVTK_WRAP_PYTHON:BOOL=OFF"
              "-DSlicer_USE_PYTHONQT:BOOL=OFF"
              "-DSlicer_USE_SYSTEM_python:BOOL=OFF"

              ;; External dependencies
              "-DSlicer_USE_SYSTEM_bzip2:BOOL=ON"
              "-DSlicer_USE_SYSTEM_CTK:BOOL=ON"
              "-DSlicer_USE_SYSTEM_TBB:BOOL=ON"
              "-DSlicer_USE_SYSTEM_teem:BOOL=ON"
              "-DSlicer_USE_SYSTEM_QT:BOOL=ON"
              "-DSlicer_USE_SYSTEM_curl:BOOL=ON"
              "-DSlicer_USE_SYSTEM_DCMTK:BOOL=ON"
              "-DSlicer_USE_SYSTEM_ITK:BOOL=ON"
              "-DSlicer_USE_SYSTEM_LibArchive:BOOL=ON"
              "-DSlicer_USE_SYSTEM_LibFFI:BOOL=ON"
              "-DSlicer_USE_SYSTEM_LZMA:BOOL=ON"
              "-DSlicer_USE_SYSTEM_RapidJSON:BOOL=ON"
              "-DSlicer_USE_SYSTEM_sqlite:BOOL=ON"
              "-DSlicer_USE_SYSTEM_VTK:BOOL=ON"
              "-DSlicer_USE_SYSTEM_zlib:BOOL=ON"

              ;; Hack to fix "Variable Slicer_WC_LAST_CHANGED_DATE is expected to be defined."
              "-DSlicer_WC_LAST_CHANGED_DATE:STRING=2026-6-1 00:00:00 -0500")
           #:out-of-source? #t
           #:phases
           #~(modify-phases %standard-phases
                            (add-before 'configure 'set-cmake-paths
                                        (lambda _
                                          (setenv "CMAKE_PREFIX_PATH"
                                                  (string-append #$(this-package-input "vtkaddon-for-slicer-5.12")
                                                                 "/lib/cmake:"
                                                                 (or (getenv "CMAKE_PREFIX_PATH")
                                                                     "")))))

                            (add-after 'install 'patch-runpath
                              (lambda _
                                (invoke "patchelf" "--add-rpath"
                                        (string-append "$ORIGIN/../lib/Slicer-5.12"
                                                       ":"
                                                       "$ORIGIN/../lib/Slicer-5.12/qt-loadable-modules")
                                        (string-append #$output "/bin/SlicerApp-real"))))
                            (add-after 'patch-runpath 'install-slicer-symlink
                              (lambda _
                                (let ((wrapper (string-append #$output "/bin/Slicer")))
                                  (when (file-exists? wrapper)
                                    (delete-file wrapper))
                                  (call-with-output-file wrapper
                                    (lambda (port)
                                      (display "#!/bin/sh\n" port)
                                      (display "# Slicer launcher: set LD_LIBRARY_PATH from\n" port)
                                      (display "# SLICER_ADDITIONAL_MODULE_PATHS then exec SlicerApp-real.\n" port)
                                      (display "IFS=:\n" port)
                                      (display "for _d in $SLICER_ADDITIONAL_MODULE_PATHS; do\n" port)
                                      (display "  LD_LIBRARY_PATH=\"$_d${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"\n" port)
                                      (display "done\n" port)
                                      (display "unset IFS\n" port)
                                      (display "if [ -n \"$GUIX_ENVIRONMENT\" ]; then\n" port)
                                      (display "  _guix_mods=\"$GUIX_ENVIRONMENT/lib/Slicer-5.12/qt-loadable-modules\"\n" port)
                                      (display "  if [ -d \"$_guix_mods\" ]; then\n" port)
                                      (display "    LD_LIBRARY_PATH=\"$_guix_mods${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"\n" port)
                                      (display "  fi\n" port)
                                      (display "fi\n" port)
                                      (display "export LD_LIBRARY_PATH\n" port)
                                      (display "export PIP_USER=1\n" port)
                                      (display "_dir=\"$(dirname \"$(readlink -f \"$0\")\")\"\n" port)
                                      (display "exec \"$_dir/SlicerApp-real\" \"$@\"\n" port)))
                                  (chmod wrapper #o755))))
                            (add-after 'install-slicer-symlink 'install-slicer-launch
                              (lambda _
                                (let ((script (string-append #$output "/bin/slicer-launch")))
                                  (call-with-output-file script
                                    (lambda (port)
                                      (display "#!/bin/sh\n" port)
                                      (display "# slicer-launch: extend LD_LIBRARY_PATH from\n" port)
                                      (display "# SLICER_ADDITIONAL_MODULE_PATHS then exec args.\n" port)
                                      (display "IFS=:\n" port)
                                      (display "for _d in $SLICER_ADDITIONAL_MODULE_PATHS; do\n" port)
                                      (display "  LD_LIBRARY_PATH=\"$_d${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"\n" port)
                                      (display "done\n" port)
                                      (display "unset IFS\n" port)
                                      (display "export LD_LIBRARY_PATH\n" port)
                                      (display "export PIP_USER=1\n" port)
                                      (display "exec \"$@\"\n" port)))
                                  (chmod script #o755))))
                            )))
    (inputs
     (list libxt
           dcmtk
           eigen
           expat
           openssl-3.0
           git
           hdf5-1.10
           libffi
           libjpeg-turbo
           libxinerama
           mesa
           rapidjson
           tbb

           ;; QT5
           qtbase-5
           qtmultimedia-5
           qtxmlpatterns-5
           qtdeclarative-5
           qtsvg-5
           qtx11extras
           qtwebchannel-5
           qttools-5

           ;; VTK 9.6
           vtk-slicer-9.6
           double-conversion
           freetype
           gl2ps
           glew
           jsoncpp
           libharu
           libtheora
           libxml++
           lz4
           ;; The MPI vtk-slicer-9.6 links (and that slicer-5.12 propagates).
           openmpi
           netcdf
           proj

           ;; Other Slicer modules
           ctk-for-slicer-5.12
           ctkapplauncher
           itk-slicer-5.4.6
           libarchive-slicer
           teem-slicer
           vtkaddon-for-slicer-5.12
           slicerexecutionmodel-for-slicer-5.12
           qrestapi))
    (native-inputs (list patchelf pkg-config))
    (native-search-paths
     (list (search-path-specification
            (variable "SLICER_ADDITIONAL_MODULE_PATHS")
            (files '("lib/Slicer-5.12/qt-loadable-modules"
                     "lib/Slicer-5.12/cli-modules")))
           (search-path-specification
            (variable "SLICER_INIT_DIR")
            (files '("share/slicer-init"))
            (separator #f))))
    (synopsis "3D Slicer - Medical visualization and computing environment")
    (description
     "3D Slicer is a multi-platform, free and open source software package for
visualization and medical image computing.")
    (home-page "https://slicer.org/")
    (license license:bsd-3)))

;; slicer-5.12 is the canonical public Slicer 5.12 package.  Python support is
;; enabled via python-3.12.  VTK 9.6, ITK 5.4.6, and vtkAddon (2ed3e222) are used.
(define %slicer-5.12-python-legacy
  (package
    (inherit %slicer-5.12-legacy)
    (name "slicer-5.12")
    (arguments
     (substitute-keyword-arguments (package-arguments %slicer-5.12-legacy)
       ((#:configure-flags flags)
        #~(append
           (list
            ;; Python 3.12.  Capture the package binding directly -- input
            ;; labels follow upstream package NAMES, and python-3.12's name
            ;; changed from "python-next" to "python" when it became the
            ;; default, silently turning label lookups into #f.
            (string-append "-DPython3_EXECUTABLE="
                           #$python-3.12 "/bin/python3")
            (string-append "-DPython3_INCLUDE_DIR="
                           #$python-3.12 "/include/python"
                           #$(version-major+minor (package-version python-3.12)))
            (string-append "-DPython3_LIBRARY="
                           #$python-3.12 "/lib/libpython"
                           #$(version-major+minor (package-version python-3.12)) ".so")
            "-DVTK_WRAP_PYTHON:BOOL=ON"
            "-DSlicer_USE_PYTHONQT:BOOL=ON"
            "-DSlicer_USE_SYSTEM_python:BOOL=ON"
            "-DSlicer_BUILD_QTSCRIPTEDMODULES:BOOL=OFF"
            (string-append "-DPYTHONQT_INSTALL_DIR="
                           #$(this-package-input "pythonqt-commontk-for-slicer-5.12"))
            (string-append "-DvtkAddon_CMAKE_DIR="
                           #$(this-package-input "vtkaddon-for-slicer-5.12")
                           "/lib/cmake"))
           (filter (lambda (f)
                     (not (member f '("-DVTK_WRAP_PYTHON:BOOL=OFF"
                                      "-DSlicer_USE_PYTHONQT:BOOL=OFF"
                                      "-DSlicer_USE_SYSTEM_python:BOOL=OFF"
                                      "-DSlicer_BUILD_QTSCRIPTEDMODULES:BOOL=OFF"))))
                   #$flags)))
       ((#:phases phases)
        #~(modify-phases #$phases
            (replace 'set-cmake-paths
              (lambda _
                (setenv "CMAKE_PREFIX_PATH"
                        (string-append
                         #$(this-package-input "pythonqt-commontk-for-slicer-5.12")
                         "/lib/cmake:"
                         #$(this-package-input "vtkaddon-for-slicer-5.12") "/lib/cmake:"
                         (or (getenv "CMAKE_PREFIX_PATH") "")))))
            (add-after 'install-slicer-symlink 'patch-python-extension-runpath
              (lambda _
                (let ((dir (string-append #$output "/lib/Slicer-5.12")))
                  (for-each
                   (lambda (lib) (invoke "patchelf" "--add-rpath" "$ORIGIN" lib))
                   (find-files dir
                     (lambda (f stat)
                       (let ((rel (string-drop f (1+ (string-length dir)))))
                         (and (string-suffix? ".so" rel)
                              (not (string-contains rel "/"))))))))))
            (add-after 'patch-python-extension-runpath 'link-vtkaddon-python
              (lambda _
                (symlink
                 (string-append #$(this-package-input "vtkaddon-for-slicer-5.12")
                                "/lib/vtkAddonPython.so")
                 (string-append #$output
                                "/lib/Slicer-5.12/vtkAddonPython.so"))))
            (add-after 'link-vtkaddon-python 'create-logic-shim
              (lambda _
                (call-with-output-file
                    (string-append #$output "/bin/Python/logic.py")
                  (lambda (port)
                    (display "from slicer.logic import *\n" port)))))))))
    (inputs
     (modify-inputs (package-inputs %slicer-5.12-legacy)
       (prepend python-3.12 pythonqt-commontk-for-slicer-5.12)))
    (propagated-inputs (list vtk-slicer-9.6 ctk-for-slicer-5.12 vtkaddon-for-slicer-5.12
                             hdf5-1.10 libtheora
                             netcdf-slicer proj jsoncpp libharu gl2ps eigen
                             openmpi double-conversion lz4 libxml2
                             qtbase-5 qttools-5 qtxmlpatterns-5 qtsvg-5
                             qtmultimedia-5 qtx11extras qtdeclarative-5))
    (native-search-paths
     (list (search-path-specification
            (variable "CMAKE_PREFIX_PATH")
            (files '("")))
           (search-path-specification
            (variable "SLICER_ADDITIONAL_MODULE_PATHS")
            (files '("lib/Slicer-5.12/qt-loadable-modules"
                     "lib/Slicer-5.12/qt-scripted-modules"
                     "lib/Slicer-5.12/cli-modules")))
           (search-path-specification
            (variable "SLICER_PYTHONPATH")
            (files '("bin/Python"
                     "lib/Slicer-5.12"
                     "lib/python3.12/site-packages"
                     ;; Pure-Python packages (requests, pydicom, dicomweb-client)
                     ;; install to lib/python3.11/site-packages in the Guix default
                     ;; Python builds.  Their .py files are version-independent and
                     ;; importable from Python 3.12.  Compiled extensions (numpy,
                     ;; scipy) will still fail to import because the .so files have
                     ;; cpython-311 in their names, but pure Python packages work.
                     "lib/python3.11/site-packages")))))))

;;;
;;; Slicer preview (slicer-preview)
;;;

;; slicer-preview tracks the Slicer main branch (5.13.0 development).
;; Upstream main currently uses the SAME dependency pins as v5.12.2 (VTK
;; 9.6.2, ITK 5.4.6, CTK 5056664a, PythonQt 74dcd675, vtkAddon 2ed3e222, teem,
;; libarchive, Python 3.12, Qt5), so slicer-preview shares the whole 5.12
;; dependency stack and differs only in the Slicer source pin.
;;
;; The 87 base patches are shared with slicer-5.12, except 0007 (Scope CPack
;; blocks), which needed a rebase against main (upstream main reworked the
;; macOS qt_root_dir detection in CMake/SlicerCPack.cmake); the rebased
;; variant lives at patches/slicer-5.12/preview/ and is generated from the
;; Systole-patches-preview branch in the Slicer-Systole repository.
;;
;; slicer-preview is the base application package ONLY: no per-module
;; (slicer-<mod>-preview) packages and no slicer-all-preview meta-package are
;; provided.  Preview users build standalone modules on demand against
;; slicer-preview using the factories in (systole packages slicer-factory).
(define %slicer-preview-commit "394cc5296300bf205c10d00937b2ee2b0126a226")
;; Version: the Slicer_VERSION of the pinned main commit, then "+" and that
;; commit's date, so the version orders by date and stays reproducible.
(define %slicer-preview-version "5.13.0+2026-07-13")
(define %slicer-preview-hash (base32 "0sysvn25857lrhp6hzg7wmsv3rc8wvrvsvvxxbyyh0q8bvlfmq2r"))

(define-public slicer-preview
  (package
    (inherit %slicer-5.12-python-legacy)
    (name "slicer-preview")
    (version %slicer-preview-version)
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Slicer/Slicer")
             (commit %slicer-preview-commit)))
       (file-name (git-file-name "slicer-preview" %slicer-preview-version))
       (sha256 %slicer-preview-hash)
       (patches (map (lambda (p)
                       (slicer-patch "5.12"
                                     (if (string=? p "0007-COMP-Scope-CPack-blocks.patch")
                                         "preview/0007-COMP-Scope-CPack-blocks.patch"
                                         (string-append "legacy/" p))))
                     %slicer-5.12-legacy-patch-names))))
    ;; A main-branch build installs into lib/Slicer-5.13 (Slicer_VERSION is
    ;; 5.13 on main), so every inherited phase and search path that hard-codes
    ;; the lib/Slicer-5.12 directory is overridden with its 5.13 equivalent.
    (arguments
     (substitute-keyword-arguments (package-arguments %slicer-5.12-python-legacy)
       ((#:phases phases)
        #~(modify-phases #$phases
            (replace 'patch-runpath
              (lambda _
                (invoke "patchelf" "--add-rpath"
                        (string-append "$ORIGIN/../lib/Slicer-5.13"
                                       ":"
                                       "$ORIGIN/../lib/Slicer-5.13/qt-loadable-modules")
                        (string-append #$output "/bin/SlicerApp-real"))))
            (replace 'install-slicer-symlink
              (lambda _
                (let ((wrapper (string-append #$output "/bin/Slicer")))
                  (when (file-exists? wrapper)
                    (delete-file wrapper))
                  (call-with-output-file wrapper
                    (lambda (port)
                      (display "#!/bin/sh\n" port)
                      (display "# Slicer launcher: set LD_LIBRARY_PATH from\n" port)
                      (display "# SLICER_ADDITIONAL_MODULE_PATHS then exec SlicerApp-real.\n" port)
                      (display "IFS=:\n" port)
                      (display "for _d in $SLICER_ADDITIONAL_MODULE_PATHS; do\n" port)
                      (display "  LD_LIBRARY_PATH=\"$_d${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"\n" port)
                      (display "done\n" port)
                      (display "unset IFS\n" port)
                      (display "if [ -n \"$GUIX_ENVIRONMENT\" ]; then\n" port)
                      (display "  _guix_mods=\"$GUIX_ENVIRONMENT/lib/Slicer-5.13/qt-loadable-modules\"\n" port)
                      (display "  if [ -d \"$_guix_mods\" ]; then\n" port)
                      (display "    LD_LIBRARY_PATH=\"$_guix_mods${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}\"\n" port)
                      (display "  fi\n" port)
                      (display "fi\n" port)
                      (display "export LD_LIBRARY_PATH\n" port)
                      (display "export PIP_USER=1\n" port)
                      (display "_dir=\"$(dirname \"$(readlink -f \"$0\")\")\"\n" port)
                      (display "exec \"$_dir/SlicerApp-real\" \"$@\"\n" port)))
                  (chmod wrapper #o755))))
            (replace 'patch-python-extension-runpath
              (lambda _
                (let ((dir (string-append #$output "/lib/Slicer-5.13")))
                  (for-each
                   (lambda (lib) (invoke "patchelf" "--add-rpath" "$ORIGIN" lib))
                   (find-files dir
                     (lambda (f stat)
                       (let ((rel (string-drop f (1+ (string-length dir)))))
                         (and (string-suffix? ".so" rel)
                              (not (string-contains rel "/"))))))))))
            (replace 'link-vtkaddon-python
              (lambda _
                (symlink
                 (string-append #$(this-package-input "vtkaddon-for-slicer-5.12")
                                "/lib/vtkAddonPython.so")
                 (string-append #$output
                                "/lib/Slicer-5.13/vtkAddonPython.so"))))))))
    (native-search-paths
     (list (search-path-specification
            (variable "CMAKE_PREFIX_PATH")
            (files '("")))
           (search-path-specification
            (variable "SLICER_ADDITIONAL_MODULE_PATHS")
            (files '("lib/Slicer-5.13/qt-loadable-modules"
                     "lib/Slicer-5.13/qt-scripted-modules"
                     "lib/Slicer-5.13/cli-modules")))
           (search-path-specification
            (variable "SLICER_PYTHONPATH")
            (files '("bin/Python"
                     "lib/Slicer-5.13"
                     "lib/python3.12/site-packages"
                     "lib/python3.11/site-packages")))))
    (synopsis "3D Slicer preview (main branch) - Medical visualization and computing environment")
    (description
     "3D Slicer preview build tracking the upstream main branch (5.13.0
development).  Base application only; standalone loadable/scripted module
packages are not provided for the preview - build modules on demand against
this package instead.")))

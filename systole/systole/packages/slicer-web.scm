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

(define-module (systole packages slicer-web)
  #:use-module ((systole licenses) #:select (slicer-license))
  #:use-module (gnu packages python)
  #:use-module (gnu packages version-control)
  #:use-module (guix build-system cmake)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (systole packages)
  #:use-module (systole packages emscripten)
  #:use-module (systole packages itk-web)
  #:use-module (systole packages pyodide)
  #:use-module (systole packages slicer-dependencies)
  #:use-module (systole packages slicer-web-deps)
  #:use-module (systole packages vtk-web))

;;; Commentary:
;;;
;;; Slicer for Pyodide, that is, for Python in the web browser: the libraries
;;; of Slicer that do not need Qt, and SlicerWeb's views for them.  The build
;;; is that of SlicerWeb, see its files CMakeLists.txt and
;;; scripts/stages/50-slicer.sh, and ADR-0003.
;;;
;;; The wheels for a page are not made here: to change how they are packed
;;; must not take a build of Slicer.
;;;
;;; Code:

;; Main branch of Slicer, at the revision that SlicerWeb pins.
(define %slicer-web-commit "9d1ad76f8ab1eb6e1c4324549a5f837f19620b74")
(define %slicer-web-version "5.13.0")
;; Slicer reads these from its git history, which the source does not have.
;; The revision is the number of commits, "git rev-list --count COMMIT"; it
;; has to be a number, as the C++ code uses it as one.
(define %slicer-web-revision "31260")
(define %slicer-web-date "2026-12-03")

(define slicer-web-slicer-source
  (origin
    (method git-fetch)
    (uri (git-reference
          (url "https://github.com/Slicer/Slicer")
          (commit %slicer-web-commit)))
    (file-name (git-file-name "slicer-web-slicer"
                              (string-take %slicer-web-commit 7)))
    (sha256
     (base32 "1jrwv80l4wwqq2yr9kqsfwbpiirmfq4ldr2vhp13a1x5756lq2si"))
    (patches
     (map (lambda (name)
            (file-append slicerweb-source "/patches/Slicer/" name))
          '("0001-BUG-Fix-translucent-labelmap-segments-in-3D-disappea.patch"
            "0002-BUG-Fix-crash-of-Intel-GPU-driver-with-binary-labelm\
.patch")))))

;; Built once more as a part of Slicer: the wrapped libraries of Slicer refer
;; to the files that this makes in the build directory.
(define slicer-web-vtkaddon-source
  (origin
    (inherit (package-source vtkaddon-web))
    (patches
     (list (file-append slicerweb-source "/patches/vtkAddon"
                        "/0001-COMP-Install-CMake-files-from-the-vtkAddon-\
source-di.patch")))))

(define-public slicer-web
  (package
    (name "slicer-web")
    (version (git-version %slicer-web-version "0" %slicer-web-commit))
    (source slicerweb-source)
    (build-system cmake-build-system)
    (arguments
     (web-arguments
      #~(let* ((tool (lambda (name)
                       (string-append
                        #$(this-package-native-input "vtk-web-compile-tools")
                        "/bin/" name "-9.6")))
               (python #$(file-append (this-package-native-input
                                       "pyodide-xbuildenv-prebuilt")
                                      "/lib/pyodide-xbuildenv/pyodide-root"
                                      "/cpython/installs/python-3.14.2"))
               ;; Where a library finds others once the wheels are unpacked:
               ;; next to it, for a module in the directory above, and in the
               ;; wheels of VTK and ITK.  From slicer_home/lib/Slicer-5.13,
               ;; and from qt-loadable-modules in it.
               (link (string-append
                      "-fwasm-exceptions -sSUPPORT_LONGJMP=wasm"
                      " -sSIDE_MODULE=1"
                      " '-Wl,-rpath,$ORIGIN'"
                      " '-Wl,-rpath,$ORIGIN/..'"
                      " '-Wl,-rpath,$ORIGIN/../../../vtk_libs'"
                      " '-Wl,-rpath,$ORIGIN/../../../itk_libs'"
                      " '-Wl,-rpath,$ORIGIN/../../../../vtk_libs'"
                      " '-Wl,-rpath,$ORIGIN/../../../../itk_libs'")))
          (list
           (string-append "-DCMAKE_SHARED_LINKER_FLAGS=" link)
           (string-append "-DCMAKE_MODULE_LINKER_FLAGS=" link)
           ;; Links take the most memory.
           "-DCMAKE_JOB_POOLS=link=4"
           "-DCMAKE_JOB_POOL_LINK=link"
           (string-append "-DSlicer_SOURCE_DIR=" #$slicer-web-slicer-source)
           (string-append "-DSlicer_FORCED_REVISION="
                          #$%slicer-web-revision)
           (string-append "-DSlicer_MAIN_PROJECT_FORCED_REVISION="
                          #$%slicer-web-revision)
           (string-append "-DSlicer_FORCED_WC_LAST_CHANGED_DATE="
                          #$%slicer-web-date)
           (string-append "-DSlicer_MAIN_PROJECT_FORCED_WC_LAST_CHANGED_DATE="
                          #$%slicer-web-date)
           (string-append "-DvtkAddon_SOURCE_DIR="
                          #$slicer-web-vtkaddon-source)
           ;; For the headers that connect ITK with VTK.
           (string-append "-DSlicerWeb_ITK_SOURCE_DIR="
                          #$(package-source itk-web))
           (string-append "-DVTK_DIR=" #$(this-package-input "vtk-web")
                          "/lib/cmake/vtk")
           (string-append "-DITK_DIR=" #$(this-package-input "itk-web")
                          "/lib/cmake/ITK-5.4")
           (string-append "-DTeem_DIR=" #$(this-package-input "teem-web")
                          "/lib/cmake/teem")
           (string-append "-DSlicerExecutionModel_DIR="
                          #$(this-package-input "slicerexecutionmodel-web")
                          "/lib")
           (string-append "-DSlicerWeb_GENERATECLP_EXECUTABLE="
                          #$(this-package-input "slicerexecutionmodel-web")
                          "/bin/GenerateCLP")
           (string-append "-DRapidJSON_DIR="
                          #$(this-package-input "rapidjson-for-slicer")
                          "/lib/cmake/RapidJSON")
           (string-append "-DJsonCpp_DIR="
                          #$(this-package-input "jsoncpp-web")
                          "/lib/cmake/jsoncpp")
           (string-append "-DJsonCpp_INCLUDE_DIR="
                          #$(this-package-input "jsoncpp-web") "/include")
           (string-append "-DJsonCpp_LIBRARY="
                          #$(this-package-input "jsoncpp-web")
                          "/lib/libjsoncpp.a")
           (string-append "-DLibArchive_INCLUDE_DIR="
                          #$(this-package-input "libarchive-web") "/include")
           (string-append "-DLibArchive_LIBRARY="
                          #$(this-package-input "libarchive-web")
                          "/lib/libarchive.so")
           (string-append "-DVTK_WRAP_HIERARCHY_EXE="
                          (tool "vtkWrapHierarchy"))
           (string-append "-DVTK_WRAP_PYTHON_EXE=" (tool "vtkWrapPython"))
           (string-append "-DVTK_WRAP_PYTHON_INIT_EXE="
                          (tool "vtkWrapPythonInit"))
           "-DCMAKE_CROSSCOMPILING_EMULATOR="
           (string-append "-DPython3_EXECUTABLE="
                          #$(this-package-native-input "python")
                          "/bin/python3")
           (string-append "-DPython3_INCLUDE_DIR=" python
                          "/include/python3.14")
           "-DPython3_SOABI=cpython-314-wasm32-emscripten"))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key parallel-build? #:allow-other-keys)
              ;; Go on after an error, to see all errors of a long build.
              (invoke "cmake" "--build" "." "-j"
                      (if parallel-build?
                          (number->string (parallel-job-count))
                          "1")
                      "--" "-k" "0"))))))
    (native-inputs
     (list emscripten git-minimal pyodide-xbuildenv-prebuilt python
           vtk-web-compile-tools))
    (inputs
     (list itk-web jsoncpp-web libarchive-web rapidjson-for-slicer
           slicerexecutionmodel-web teem-web vtk-web))
    (home-page "https://github.com/Slicer/SlicerWeb")
    (synopsis "Libraries of 3D Slicer for Python in the web browser")
    (description
     "The libraries of 3D Slicer that do not need Qt, compiled to WebAssembly
for Pyodide, with their Python modules: the MRML scene, its logic and
displayable managers, and the libraries of the loadable modules, such as
Volumes, Segmentations and Markups.  With them are the slice and 3D views of
SlicerWeb, which draw on a web page.  There is no user interface.")
    (license slicer-license)))

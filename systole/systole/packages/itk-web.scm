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

(define-module (systole packages itk-web)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module ((systole licenses) #:select (slicer-license))
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages node)
  #:use-module (gnu packages python)
  #:use-module (guix build-system cmake)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (systole packages emscripten)
  #:use-module (systole packages pyodide)
  #:use-module (systole packages vtk-web))

;;; Commentary:
;;;
;;; ITK for Pyodide, that is, for Python in the web browser: the C++ libraries,
;;; for Python extensions that use them.  There is no Python interface.
;;;
;;; The revision and the choice of modules are those of SlicerWeb, see
;;; vtk-web.scm and ADR-0003.
;;;
;;; Code:

(define %itk-version "5.4.8")

;; Modules that ITK would download while it is configured, at the commits that
;; its files Modules/Remote/*.remote.cmake name.
(define (remote-module name url commit hash)
  (list name
        (origin
          (method git-fetch)
          (uri (git-reference
                (url url)
                (commit commit)))
          (file-name (git-file-name (string-append "itk-" name)
                                    (string-take commit 7)))
          (sha256 (base32 hash)))))

(define %remote-modules
  (list
   (remote-module
    "MGHIO"
    "https://github.com/InsightSoftwareConsortium/itkMGHImageIO"
    "af74507c1ddc82722637c37d1f5d169e3000553a"
    "040m6qgxd4ydd98wf2ls3hmjpal9kvhsr9vx3prxg8fvhngc6i0i")
   (remote-module
    "GrowCut"
    "https://github.com/InsightSoftwareConsortium/ITKGrowCut"
    "56e4eae7d92496ec7d0bd023d033b8ddf22cbc0e"
    "0l6yh9dcidgdbcf2s4h5lib45a0xwcf06138bp6lgsyah8g45zzi")
   (remote-module
    "MorphologicalContourInterpolation"
    "https://github.com/KitwareMedical/ITKMorphologicalContourInterpolation"
    "c438c41e52dbc1f5b80b32de17aaec8fa48f6f5d"
    "0hx0ycj1sx6izjy4n62jdq28zb5s833j4jkf2chf7p9j1d8lwrcp")
   (remote-module
    "GenericLabelInterpolator"
    "https://github.com/InsightSoftwareConsortium/ITKGenericLabelInterpolator"
    "081575cdcc26b1a542d4c90feaf9250df5e104d9"
    "198pmgmihq8sy730y4cmgmay72hjfmb5cbmq6lliavrwhvj49k07")
   (remote-module
    "AdaptiveDenoising"
    "https://github.com/ntustison/ITKAdaptiveDenoising"
    "1d8aa47ca9e023d4f0c4c2930628e1da22a90c9d"
    "0ppbc0ws4gnh2zv7v515148vc6cl6hvpcjkh14zvs5vhl3rqn1za")))

;; web-assets' toolchain file with EMSCRIPTEN_ROOT_PATH.  ITK configures a
;; project of its own to test the linker, to which CMake passes the toolchain
;; file but not that variable.
(define-public web-toolchain-file
  (mixed-text-file "itk-web-toolchain.cmake"
                   "set(EMSCRIPTEN_ROOT_PATH \"" emscripten
                   "/lib/emscripten\")\n"
                   "include(\"" web-assets
                   "/cmake/Platform/Emscripten.cmake\")\n"))

(define-public itk-web
  (package
    (name "itk-web")
    (version %itk-version)
    ;; Slicer's branch slicer-v5.4.8-2026-10-28.
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Slicer/ITK")
             (commit "1788875b1e3d4bcdb3db369e99ea206937890335")))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1pc3dxxi45hwjwh502dj5x4hjvvg380a1kh8wiq5pxklc0akdr69"))))
    (outputs '("out" "wheel"))
    (build-system cmake-build-system)
    (arguments
     (list
      #:cmake cmake-minimal-4
      #:generator "Ninja"
      #:build-type "Release"
      #:strip-binaries? #f              ;the libraries are WebAssembly
      #:validate-runpath? #f
      #:configure-flags
      #~(let* ((zlib (string-append #$output "/lib/pyodide-zlib"))
               ;; The flags of the ABI of Pyodide.
               (abi "-fwasm-exceptions -sSUPPORT_LONGJMP=wasm")
               ;; The libraries find each other next to them.
               (link (string-append abi " -sSIDE_MODULE=1"
                                    " '-Wl,-rpath,$ORIGIN'")))
          (list
           "-C" #$(file-append slicerweb-source "/cmake/itk/wasm.cmake")
           ;; Guix sets this to ON, which would win over wasm.cmake.
           "-DBUILD_TESTING=OFF"
           "-DITK_FORBID_DOWNLOADS=ON"
           (string-append "-DCMAKE_TOOLCHAIN_FILE=" #$web-toolchain-file)
           (string-append "-DCMAKE_MODULE_PATH=" #$web-assets "/cmake")
           (string-append "-DCMAKE_C_FLAGS=-fPIC " abi)
           (string-append "-DCMAKE_CXX_FLAGS=-fPIC " abi)
           "-DCMAKE_C_FLAGS_RELEASE=-O2 -g0 -DNDEBUG"
           "-DCMAKE_CXX_FLAGS_RELEASE=-O2 -g0 -DNDEBUG"
           (string-append "-DCMAKE_SHARED_LINKER_FLAGS=" link)
           (string-append "-DCMAKE_MODULE_LINKER_FLAGS=" link)
           (string-append "-DCMAKE_EXE_LINKER_FLAGS=" abi)
           "-DCMAKE_POSITION_INDEPENDENT_CODE=ON"
           "-DCMAKE_SKIP_RPATH=ON"
           (string-append "-DZLIB_ROOT=" zlib)
           (string-append "-DZLIB_INCLUDE_DIR=" zlib "/include")
           (string-append "-DZLIB_LIBRARY=" zlib
                          "/lib/libz_from_main_module.a")))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'add-remote-modules
            (lambda _
              (for-each (lambda (name source)
                          (copy-recursively source
                                            (string-append "Modules/Remote/"
                                                           name)))
                        '#$(map car %remote-modules)
                        (list #$@(map cadr %remote-modules)))))
          (add-before 'configure 'provide-zlib
            (lambda _
              ;; Pyodide itself has zlib, so the libraries only need its
              ;; headers.  CMake wants a library too: an empty one.
              (let ((zlib (string-append #$output "/lib/pyodide-zlib")))
                (for-each (lambda (header)
                            (install-file header
                                          (string-append zlib "/include")))
                          (list #$(file-append zlib "/include/zlib.h")
                                #$(file-append zlib "/include/zconf.h")))
                (mkdir-p (string-append zlib "/lib"))
                (call-with-output-file "empty.c"
                  (lambda (port)
                    (display "/* empty */\n" port)))
                (invoke "emcc" "-fPIC" "-c" "empty.c" "-o" "empty.o")
                (invoke "emar" "rcs"
                        (string-append zlib "/lib/libz_from_main_module.a")
                        "empty.o"))))
          (delete 'check)               ;see `check-wheel'
          (add-after 'install 'pack-wheel
            (lambda _
              (apply
               invoke "python3" (string-append #$web-assets "/make-wheel.py")
                      "--name" "itk-libs"
                      "--version" #$version
                      "--license" "Apache-2.0"
                      "--summary" "C++ libraries of ITK for Pyodide"
                      "--platform" "pyemscripten_2026_0_wasm32"
                      "--output" (string-append #$output:wheel
                                                "/share/pyodide-wheels")
                      "../source/LICENSE=licenses/ITK"
                      "../source/NOTICE=licenses/ITK"
                      (map (lambda (library)
                             (string-append library "=itk_libs"))
                           (find-files (string-append #$output "/lib")
                                       "\\.so$")))))
          (add-after 'pack-wheel 'check-wheel
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (call-with-output-file "check.mjs"
                  (lambda (port)
                    (display "
import { loadPyodide } from 'file://@PYODIDE@/pyodide.mjs';
// Without this, Node.js prints a line of Pyodide of 700 kB before the error.
process.on('uncaughtException', (error) => {
  console.error(String(error?.stack ?? error));
  process.exit(1);
});
const pyodide = await loadPyodide({ indexURL: '@PYODIDE@' });
await pyodide.loadPackage('file://' + process.argv[2],
                          { checkIntegrity: false });
const version = pyodide.runPython(`
import ctypes, pathlib, site
directory = pathlib.Path(site.getsitepackages()[0], 'itk_libs')
libraries = {path.name: ctypes.CDLL(str(path)) for path in directory.glob('*.so')}
print(len(libraries), 'libraries load')
get = libraries['libITKCommon-5.4.so']._ZN10slicer_itk7Version13GetITKVersionEv
get.restype = ctypes.c_char_p
get().decode()`);
console.log('ITK version:', version);
process.exit(version === '@VERSION@' ? 0 : 1);
" port)))
                (substitute* "check.mjs"
                  (("@PYODIDE@")
                   #$(file-append (this-package-native-input
                                   "pyodide-prebuilt")
                                  "/lib/pyodide"))
                  (("@VERSION@") #$version))
                (apply invoke "node" "check.mjs"
                       (find-files #$output:wheel "\\.whl$"))))))))
    (native-inputs (list emscripten node pyodide-prebuilt python))
    (home-page "https://github.com/Slicer/SlicerWeb")
    (synopsis "Image processing library ITK for Python in the web browser")
    (description
     "The C++ libraries of the Insight Toolkit (ITK) compiled to WebAssembly
for Pyodide, with the revision and the modules that SlicerWeb uses to run
Slicer in the browser.  There is no Python interface: they are for Python
extensions that are written in C++.

The output @code{out} has the headers, libraries and CMake files to compile
such an extension.  The output @code{wheel} has a Python wheel in
@file{share/pyodide-wheels} with the libraries, which an extension needs at run
time and finds in @file{itk_libs} next to it.")
    ;; ITK, and its remote modules, are under the Apache licence.  The other
    ;; licences are of libraries that ITK bundles.
    (license (list license:asl2.0 slicer-license license:bsd-3 license:bsd-2
                   license:expat license:ijg license:mpl2.0 license:zlib
                   (license:non-copyleft
                    "https://libtiff.gitlab.io/libtiff/project/license.html")
                   license:public-domain))))

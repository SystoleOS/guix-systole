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

(define-module (systole packages vtk-web)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module ((systole licenses) #:select (slicer-license))
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages node)
  #:use-module (gnu packages python)
  #:use-module (guix build-system cmake)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (systole packages emscripten)
  #:use-module (systole packages pyodide))

;;; Commentary:
;;;
;;; VTK for Pyodide, that is, for Python in the web browser.
;;;
;;; The revision of VTK, the patches and the choice of modules are those of
;;; SlicerWeb, which compiles Slicer to WebAssembly.  They are taken from its
;;; source at one commit, so that updating means changing that commit and, if
;;; its file sources.env says so, the one of VTK.  See ADR-0003.
;;;
;;; Pyodide has the OpenGL ES functions, so VTK does not link a library for
;;; them; SlicerWeb's FindOpenGL.cmake sees to that.
;;;
;;; Code:

;; There are no numbered releases.
(define-public slicerweb-source
  (let ((commit "3cc6f724f399ae65a37dbe306e4a8b5765c5861d"))
    (origin
      (method git-fetch)
      (uri (git-reference
            (url "https://github.com/Slicer/SlicerWeb")
            (commit commit)))
      (file-name (git-file-name "slicerweb" (string-take commit 7)))
      (sha256
       (base32 "0x2vc3grdk3mgmx20pkdciws7l5mb082c6xx6ywxi0ql0afyz1vh")))))

(define %vtk-patch-names
  '("0001-ENH-Allow-using-the-WebAssembly-interactor-from-Emsc.patch"
    "0002-COMP-Do-not-build-vtkpython-executable-for-Emscripte.patch"
    "0003-BUG-Compare-floats-with-float-literals-in-volume-sha.patch"
    "0004-COMP-Allow-finding-VTK-more-than-once-in-a-directory.patch"
    "0005-ENH-Deliver-double-click-events-in-the-WebAssembly-i.patch"
    "0006-BUG-Do-not-ask-for-a-geometry-shader-for-wide-lines-.patch"
    "0007-BUG-Upload-16-bit-textures-in-a-format-OpenGL-ES-acc.patch"
    "0008-BUG-Refresh-the-cached-draw-buffer-when-a-framebuffe.patch"
    "0009-BUG-Reset-the-coincident-topology-offset-uniforms-of-.patch"
    "0010-BUG-Divide-by-a-float-vector-in-the-ambient-occlusio.patch"
    "0011-BUG-Write-all-fragment-outputs-that-WebGL-2-needs-fo.patch"
    "0012-BUG-Use-no-more-ambient-occlusion-samples-than-fit-i.patch"
    "0013-BUG-Cache-all-the-draw-buffers-of-a-framebuffer-not-.patch"
    "0014-BUG-Draw-positions-and-normals-for-ambient-occlusion.patch"
    "0015-BUG-Render-volumes-at-an-image-sample-distance-with-.patch"
    "0016-BUG-Copy-the-depth-of-a-volume-s-scene-into-a-buffer.patch"
    "0017-BUG-Ambient-occlusion-of-volumes-rendered-at-an-imag.patch"
    "0018-BUG-Write-float-literals-in-float-expressions-of-the.patch"
    "0019-BUG-Do-not-initialize-a-global-of-the-volume-shader-.patch"
    "0020-BUG-Write-all-faces-of-a-mesh-that-has-material-name.patch"))

;; Our own, for browsers with protection against fingerprinting.
(define %own-vtk-patches
  (list
   (local-file
    "patches/vtk-web/0001-BUG-Pass-fewer-values-to-the-fragment-shader-of-poly.patch")
   (local-file
    "patches/vtk-web/0002-BUG-Start-anew-after-a-shader-program-did-not-link.patch")))

(define %vtk-version "9.6.2")

;; Slicer's branch slicer-v9.6.2-2026-05-15-f49a1dbaf.
(define vtk-web-source
  (let ((commit "167845c5b6057c5be27ab200c82eca87d2e44c1c"))
    (origin
      (method git-fetch)
      (uri (git-reference
            (url "https://github.com/Slicer/VTK")
            (commit commit)))
      (file-name (git-file-name "vtk-web" %vtk-version))
      (sha256
       (base32 "127jd7nmyaqs1m53q7jzgb6ywsq8qhixswr0ar2gfmb6ayxmsrxb"))
      (patches
       (append (map (lambda (name)
                      (file-append slicerweb-source "/patches/VTK/" name))
                    %vtk-patch-names)
               %own-vtk-patches)))))

;; CMake files for Pyodide, and the script that packs a wheel.
(define-public web-assets
  (local-file "assets/web" "web-assets" #:recursive? #t))

(define-public vtk-web-compile-tools
  (package
    (name "vtk-web-compile-tools")
    (version %vtk-version)
    (source vtk-web-source)
    (build-system cmake-build-system)
    (arguments
     (list
      #:tests? #f                       ;there are none for this part
      #:configure-flags
      #~(list "-DVTK_BUILD_COMPILE_TOOLS_ONLY=ON")))
    (home-page "https://vtk.org")
    (synopsis "Python wrapping tools of VTK, for the build of vtk-web")
    (description
     "This package has the programs of VTK that read C++ headers and write the
code of Python modules.  They run on the build machine while VTK itself, or a
library that uses it, is compiled to WebAssembly.  Their revision is that of
@code{vtk-web}.")
    (license license:bsd-3)))

(define-public vtk-web
  (package
    (name "vtk-web")
    (version %vtk-version)
    (source vtk-web-source)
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
      #~(let ((emscripten #$(file-append (this-package-native-input
                                          "emscripten")
                                         "/lib/emscripten"))
              (python #$(file-append (this-package-native-input
                                      "pyodide-xbuildenv-prebuilt")
                                     "/lib/pyodide-xbuildenv/pyodide-root"
                                     "/cpython/installs/python-3.14.2"))
              ;; The flags of the ABI of Pyodide.
              (abi "-fwasm-exceptions -sSUPPORT_LONGJMP=wasm")
              ;; Where a library finds the others: next to it; for a Python
              ;; module in the wheel; and for one in the output "out".  One
              ;; option each, as only the first $ORIGIN of an option counts.
              (rpath (string-append " '-Wl,-rpath,$ORIGIN'"
                                    " '-Wl,-rpath,$ORIGIN/../vtk_libs'"
                                    " '-Wl,-rpath,$ORIGIN/../../..'")))
          (list
           "-C" #$(file-append slicerweb-source "/cmake/vtk/wasm.cmake")
           (string-append "-DCMAKE_PROJECT_VTK_INCLUDE="
                          #$slicerweb-source
                          "/cmake/vtk/project-include.cmake")
           (string-append "-DSW_VTK_COMPILETOOLS_DIR="
                          #$(this-package-native-input "vtk-web-compile-tools")
                          "/lib/cmake/vtkcompiletools-"
                          #$(version-major+minor %vtk-version))
           (string-append "-DCMAKE_TOOLCHAIN_FILE=" #$web-assets
                          "/cmake/Platform/Emscripten.cmake")
           (string-append "-DCMAKE_MODULE_PATH=" #$web-assets "/cmake")
           (string-append "-DEMSCRIPTEN_ROOT_PATH=" emscripten)
           (string-append "-DCMAKE_C_FLAGS=-fPIC " abi)
           (string-append "-DCMAKE_CXX_FLAGS=-fPIC " abi)
           "-DCMAKE_C_FLAGS_RELEASE=-O2 -g0 -DNDEBUG"
           "-DCMAKE_CXX_FLAGS_RELEASE=-O2 -g0 -DNDEBUG"
           (string-append "-DCMAKE_SHARED_LINKER_FLAGS=" abi
                          " -sSIDE_MODULE=1" rpath)
           (string-append "-DCMAKE_MODULE_LINKER_FLAGS=" abi
                          " -sSIDE_MODULE=1" rpath)
           (string-append "-DCMAKE_EXE_LINKER_FLAGS=" abi " -sMAIN_MODULE=2")
           "-DCMAKE_POSITION_INDEPENDENT_CODE=ON"
           "-DCMAKE_SKIP_RPATH=ON"
           ;; The programs to run are those of vtk-web-compile-tools, which
           ;; are not WebAssembly; by default CMake would start them in Node.
           "-DCMAKE_CROSSCOMPILING_EMULATOR="
           ;; Found by running a program, hence given.  File offsets always
           ;; have 64 bits in Emscripten.
           "-DVTK_REQUIRE_LARGE_FILE_SUPPORT="
           (string-append "-DPython3_EXECUTABLE="
                          #$(this-package-native-input "python")
                          "/bin/python3")
           (string-append "-DPython3_INCLUDE_DIR=" python
                          "/include/python3.14")
           "-DPython3_SOABI=cpython-314-wasm32-emscripten"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'do-not-use-threads
            (lambda _
              ;; The wrapping tools are also built for WebAssembly, with
              ;; threads, which neither Pyodide nor `emscripten' has.
              (substitute* "Wrapping/Tools/CMakeLists.txt"
                (("\"-pthread\"") ""))))
          (delete 'check)               ;see `check-wheel'
          (add-after 'install 'pack-wheel
            (lambda _
              ;; As SlicerWeb lays it out: the modules, and the libraries that
              ;; they link to in vtk_libs/.
              (apply
               invoke "python3" (string-append #$web-assets "/make-wheel.py")
                      "--name" "vtk"
                      "--version" #$version
                      "--license" "BSD-3-Clause"
                      "--summary" "VTK for Pyodide, as SlicerWeb uses it"
                      "--platform" "pyemscripten_2026_0_wasm32"
                      "--output" (string-append #$output:wheel
                                                "/share/pyodide-wheels")
                      (string-append #$output
                                     "/lib/python3.14/site-packages=")
                      (string-append #$output "/share/licenses/VTK=licenses")
                      (string-append #$slicerweb-source
                                     "/LICENSE=licenses/SlicerWeb")
                      (map (lambda (library)
                             (string-append library "=vtk_libs"))
                           (find-files (string-append #$output "/lib")
                                       "^libvtk.*\\.so$")))))
          (add-after 'pack-wheel 'check-wheel
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (call-with-output-file "check.mjs"
                  (lambda (port)
                    (display "
import { loadPyodide } from 'file://@PYODIDE@/pyodide.mjs';
const pyodide = await loadPyodide({ indexURL: '@PYODIDE@' });
await pyodide.loadPackage('file://' + process.argv[2],
                          { checkIntegrity: false });
const volume = pyodide.runPython(`
from vtkmodules.vtkFiltersCore import vtkMassProperties, vtkTriangleFilter
from vtkmodules.vtkFiltersSources import vtkCubeSource
cube, triangles, mass = vtkCubeSource(), vtkTriangleFilter(), vtkMassProperties()
cube.SetXLength(2); cube.SetYLength(3); cube.SetZLength(4)
triangles.SetInputConnection(cube.GetOutputPort())
mass.SetInputConnection(triangles.GetOutputPort())
mass.Update()
mass.GetVolume()`);
console.log('volume of a box of 2 x 3 x 4:', volume);
process.exit(Math.abs(volume - 24) < 1e-6 ? 0 : 1);
" port)))
                (substitute* "check.mjs"
                  (("@PYODIDE@")
                   #$(file-append (this-package-native-input
                                   "pyodide-prebuilt")
                                  "/lib/pyodide")))
                (apply invoke "node" "check.mjs"
                       (find-files #$output:wheel "\\.whl$"))))))))
    (native-inputs
     (list emscripten node pyodide-prebuilt pyodide-xbuildenv-prebuilt
           python vtk-web-compile-tools))
    (home-page "https://github.com/Slicer/SlicerWeb")
    (synopsis "Visualization Toolkit for Python in the web browser")
    (description
     "The Visualization Toolkit (VTK) compiled to WebAssembly for Pyodide, with
the revision, the patches and the modules that SlicerWeb uses to run Slicer in
the browser.

The output @code{wheel} has a Python wheel in @file{share/pyodide-wheels},
which @code{loadPackage} of Pyodide 314.0 installs.  The output @code{out} has
the headers, libraries and CMake files to compile other libraries against.  VTK
draws with WebGL@tie{}2, so rendering needs a browser; everything else works in
Node.js too.")
    ;; VTK is under BSD-3; the patches are from SlicerWeb, under the licence of
    ;; Slicer.  The other licences are of libraries that VTK bundles.
    (license (list license:bsd-3 slicer-license license:expat license:asl2.0
                   license:boost1.0 license:bsd-2 license:freetype license:ijg
                   license:zlib license:public-domain))))

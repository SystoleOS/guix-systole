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

(define-module (systole packages slicer-web-deps)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module ((systole licenses) #:select (slicer-license))
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages image-processing)
  #:use-module (gnu packages node)
  #:use-module (gnu packages python)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system copy)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (systole packages)
  #:use-module (systole packages emscripten)
  #:use-module (systole packages itk-web)
  #:use-module (systole packages libarchive)
  #:use-module (systole packages pyodide)
  #:use-module (systole packages slicerexecutionmodel)
  #:use-module (systole packages teem)
  #:use-module (systole packages vtk-web)
  #:export (web-arguments))

;;; Commentary:
;;;
;;; The smaller libraries that Slicer needs, for Pyodide: with vtk-web.scm and
;;; itk-web.scm, all that comes before Slicer itself.  The revisions and the
;;; options are those of SlicerWeb, see its files sources.env and
;;; scripts/stages/40-deps.sh and 45-sem.sh, and ADR-0003.
;;;
;;; RapidJSON only has headers, so rapidjson-for-slicer, which is at the same
;;; revision, serves for the web too.
;;;
;;; Code:

(define* (web-arguments flags #:key (phases #~%standard-phases))
  "Return the arguments of a package that CMake compiles for Pyodide, with the
configure flags FLAGS, a gexp, in addition to the common ones."
  (list
   #:cmake cmake-minimal-4
   #:generator "Ninja"
   #:build-type "Release"
   #:tests? #f                          ;see tests/web/test-slicer-deps.sh
   #:strip-binaries? #f                 ;the libraries are WebAssembly
   #:validate-runpath? #f
   #:configure-flags
   #~(let* (;; The flags of the ABI of Pyodide.
            (abi "-fwasm-exceptions -sSUPPORT_LONGJMP=wasm")
            ;; Libraries find each other next to them, and those of VTK and
            ;; ITK where their wheels put them.  One option each, as only the
            ;; first $ORIGIN of an option counts.
            (link (string-append abi " -sSIDE_MODULE=1"
                                 " '-Wl,-rpath,$ORIGIN'"
                                 " '-Wl,-rpath,$ORIGIN/../vtk_libs'"
                                 " '-Wl,-rpath,$ORIGIN/../itk_libs'")))
       (append
        (list
         (string-append "-DCMAKE_TOOLCHAIN_FILE=" #$web-toolchain-file)
         (string-append "-DCMAKE_MODULE_PATH=" #$web-assets "/cmake;"
                        #$slicerweb-source "/cmake")
         (string-append "-DCMAKE_C_FLAGS=-fPIC " abi)
         (string-append "-DCMAKE_CXX_FLAGS=-fPIC " abi)
         "-DCMAKE_C_FLAGS_RELEASE=-O2 -g0 -DNDEBUG"
         "-DCMAKE_CXX_FLAGS_RELEASE=-O2 -g0 -DNDEBUG"
         (string-append "-DCMAKE_SHARED_LINKER_FLAGS=" link)
         (string-append "-DCMAKE_MODULE_LINKER_FLAGS=" link)
         (string-append "-DCMAKE_EXE_LINKER_FLAGS=" abi " -sMAIN_MODULE=2")
         "-DCMAKE_POSITION_INDEPENDENT_CODE=ON"
         "-DCMAKE_SKIP_RPATH=ON"
         "-DBUILD_TESTING=OFF"
         (string-append "-DZLIB_ROOT=" #$zlib-web)
         (string-append "-DZLIB_INCLUDE_DIR=" #$zlib-web "/include")
         (string-append "-DZLIB_LIBRARY=" #$zlib-web
                        "/lib/libz_from_main_module.a"))
        #$flags))
   #:phases phases))

(define-public zlib-web
  (package
    (name "zlib-web")
    (version (package-version zlib))
    (source (package-source zlib))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("zlib.h" "include/") ("zconf.h" "include/")
          ("libz_from_main_module.a" "lib/"))
      #:strip-binaries? #f
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'make-empty-library
            (lambda _
              (call-with-output-file "empty.c"
                (lambda (port)
                  (display "/* empty */\n" port)))
              (invoke "emcc" "-fPIC" "-c" "empty.c" "-o" "empty.o")
              (invoke "emar" "rcs" "libz_from_main_module.a" "empty.o"))))))
    (native-inputs (list emscripten))
    (home-page "https://zlib.net")
    (synopsis "Headers of zlib to compile libraries for Pyodide")
    (description
     "Pyodide itself contains zlib, and the libraries that it loads use that
one.  To compile such a library takes the headers and, for CMake, a library:
this package has the headers and an empty library.")
    (license license:zlib)))

(define-public teem-web
  (package
    (inherit teem-for-slicer)
    (name "teem-web")
    (arguments
     (web-arguments
      #~(list "-DBUILD_SHARED_LIBS=ON"
              ;; It runs two programs to see how WebAssembly stores NaN.
              (string-append "-DCMAKE_CROSSCOMPILING_EMULATOR="
                             #$(this-package-native-input "node")
                             "/bin/node")
              "-DTeem_PTHREAD=OFF"
              "-DTeem_BZIP2=OFF"
              "-DTeem_ZLIB=ON"
              "-DTeem_PNG=OFF"
              "-DTeem_VTK_MANGLE=OFF"
              "-DTeem_LEVMAR=OFF"
              "-DTeem_FFTW3=OFF"
              "-DBUILD_EXPERIMENTAL_LIBS=OFF"
              "-DBUILD_EXPERIMENTAL_APPS=OFF")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'no-programs
            (lambda _
              ;; The programs would need a zlib to link to.
              (substitute* "CMakeLists.txt"
                (("^add_subdirectory\\(src/bin\\)") "")
                ;; As in teem-for-slicer: where the file is installed.
                (("lib\\$\\{EXTRA_INSTALL_PATH\\}/TeemUse\\.cmake")
                 "lib${EXTRA_INSTALL_PATH}/cmake/teem/TeemUse.cmake")))))))
    (native-inputs (list emscripten node python))
    (synopsis "Library for scientific raster data, for Pyodide")
    (description
     "The library of Teem, which represents and processes scientific raster
data and reads NRRD files, compiled to WebAssembly for Pyodide.  It is Slicer's
fork, without the command-line programs.")))

(define-public libarchive-web
  (package
    (inherit libarchive-for-slicer)
    (name "libarchive-web")
    (arguments
     (web-arguments
      #~(append
         (list "-DBUILD_SHARED_LIBS=ON"
               "-DENABLE_ZLIB=ON"
               "-DARCHIVE_CRYPTO_MD5_LIBSYSTEM=OFF")
         (map (lambda (feature)
                (string-append "-DENABLE_" feature "=OFF"))
              '("ACL" "BZip2" "CAT" "CNG" "CPIO" "EXPAT" "ICONV" "LIBB2"
                "LibGCC" "LIBXML2" "LZ4" "LZMA" "LZO" "MBEDTLS" "NETTLE"
                "OPENSSL" "PCREPOSIX" "PCRE2POSIX" "TAR" "TEST" "XATTR"
                "ZSTD" "UNZIP" "WERROR")))))
    (native-inputs (list emscripten python))
    (synopsis "Library for archives in many formats, for Pyodide")
    (description
     "Libarchive reads and writes archives such as zip and tar.  This is
Slicer's fork, compiled to WebAssembly for Pyodide, with zlib as its only
compression library, for the scene files of Slicer.")
    ;; Some files are under the older BSD licence, in the public domain, or
    ;; under a choice of licences that has CC0.
    (license (list license:bsd-2 license:bsd-3 license:public-domain
                   license:cc0))))

(define-public jsoncpp-web
  (let ((commit "9000f7710f3d2b6817a2d35cf5feaabd47cb2c81")
        (revision "0"))
    (package
      (name "jsoncpp-web")
      (version (git-version "1.9.6" revision commit))
      ;; Slicer's branch slicer-v1.9.6-2024-09-09.
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/Slicer/jsoncpp")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1nlksngdb86l3h6791g4b0hv78s9sxzg4zvcnxhjl6h70dgqg9nj"))))
      (build-system cmake-build-system)
      (arguments
       (web-arguments
        #~(list "-DBUILD_SHARED_LIBS=OFF"
                "-DBUILD_STATIC_LIBS=ON"
                "-DBUILD_OBJECT_LIBS=OFF"
                "-DJSONCPP_WITH_TESTS=OFF"
                "-DJSONCPP_WITH_POST_BUILD_UNITTEST=OFF"
                "-DJSONCPP_WITH_WARNING_AS_ERROR=OFF"
                "-DJSONCPP_WITH_PKGCONFIG_SUPPORT=OFF"
                "-DJSONCPP_WITH_CMAKE_PACKAGE=ON")))
      (native-inputs (list emscripten python))
      (home-page "https://github.com/Slicer/jsoncpp")
      (synopsis "C++ library for JSON, for Pyodide")
      (description
       "JsonCpp reads and writes JSON.  This is Slicer's fork as a static
library, compiled to WebAssembly for libraries that Pyodide loads.")
      ;; "Public Domain/MIT".
      (license (list license:expat license:public-domain)))))

(define slicerexecutionmodel-web-source
  (let ((desktop (package-source slicerexecutionmodel-for-slicer-5.12)))
    (origin
      (inherit desktop)
      (patches
       (append
        (origin-patches desktop)
        (list (file-append slicerweb-source "/patches/SlicerExecutionModel"
                           "/0001-COMP-Mark-the-out-of-line-CmdLine-methods-\
inline.patch")))))))

;; Not slicerexecutionmodel-for-slicer-5.12, which needs the ITK, and through
;; it the VTK, of the desktop.
(define-public slicerexecutionmodel-web-compile-tools
  (package
    (inherit slicerexecutionmodel-for-slicer-5.12)
    (name "slicerexecutionmodel-web-compile-tools")
    (source slicerexecutionmodel-web-source)
    (arguments
     (list
      #:tests? #f                       ;there are none for the generator
      #:configure-flags
      #~(list "-DBUILD_SHARED_LIBS=OFF"
              "-DBUILD_TESTING=OFF"
              "-DSlicerExecutionModel_INSTALL_NO_DEVELOPMENT=OFF")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'keep-the-generator
            (lambda _
              (delete-file (string-append #$output "/bin/GenerateCLPLauncher"))
              (for-each (lambda (directory)
                          (delete-file-recursively
                           (string-append #$output directory)))
                        '("/lib" "/include")))))))
    (native-inputs '())
    (inputs (list insight-toolkit))
    (synopsis "Generator for Slicer's command-line modules, for web builds")
    (description
     "The program @code{GenerateCLP} writes the C++ code that reads the
command line of a module of Slicer, from the XML description of the module.  It
runs on the build machine while modules are compiled to WebAssembly.")))

(define-public slicerexecutionmodel-web
  (package
    (inherit slicerexecutionmodel-for-slicer-5.12)
    (name "slicerexecutionmodel-web")
    (source slicerexecutionmodel-web-source)
    (arguments
     (web-arguments
      #~(list "-DBUILD_SHARED_LIBS=ON"
              (string-append "-DITK_DIR="
                             #$(this-package-input "itk-web")
                             "/lib/cmake/ITK-5.4")
              ;; For the generator, which is replaced below.
              (string-append "-DCMAKE_EXE_LINKER_FLAGS="
                             "-fwasm-exceptions -sSUPPORT_LONGJMP=wasm"
                             " -sMAIN_MODULE=2 -L"
                             #$(this-package-input "itk-web") "/lib")
              "-DSlicerExecutionModel_USE_JSONCPP=OFF"
              "-DSlicerExecutionModel_USE_SERIALIZER=OFF"
              "-DSlicerExecutionModel_USE_UTF8=OFF"
              "-DSlicerExecutionModel_INSTALL_NO_DEVELOPMENT=OFF"
              ;; See slicerexecutionmodel.scm.
              "-DTCLAP_INSTALL_NO_DEVELOPMENT=OFF")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'add-include-directory
            (lambda _
              ;; The code that GenerateCLP writes includes <tclap/CmdLine.h>.
              ;; Emscripten does not read CPLUS_INCLUDE_PATH, which has this
              ;; directory in a build for the desktop.
              (substitute* (string-append
                            #$output "/lib/SlicerExecutionModelConfig.cmake")
                (("^set\\(SlicerExecutionModel_INCLUDE_DIRS" all)
                 (string-append all "\n  \"${_sem_dir}/../include\"")))))
          (add-after 'install 'use-native-generator
            (lambda _
              ;; The generator runs while a module is compiled, so on the
              ;; build machine.
              (let ((bin (string-append #$output "/bin")))
                (delete-file-recursively bin)
                (mkdir-p bin)
                (symlink #$(file-append slicerexecutionmodel-web-compile-tools
                                        "/bin/GenerateCLP")
                         (string-append bin "/GenerateCLP"))))))))
    (native-inputs (list emscripten python))
    (inputs (list itk-web))
    (synopsis "Description of Slicer's command-line modules, for Pyodide")
    (description
     "SlicerExecutionModel with its library ModuleDescriptionParser, which
reads the description of a command-line module of Slicer, compiled to
WebAssembly for Pyodide, and the headers of @code{tclap}.  Its program
@code{GenerateCLP} is the one for the build machine.")))

(define-public vtkaddon-web
  (let ((commit "deed420b1da46711d7aade175e065b05f25ac7ae")
        (revision "0"))
    (package
      (name "vtkaddon-web")
      (version (git-version "0.0.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/Slicer/vtkAddon")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "1bca1yp0v6kf8hq9cf8sskvhfqi9v9rqbm5x2n9mdddnm10my7wx"))))
      (build-system cmake-build-system)
      (arguments
       (web-arguments
        #~(let ((tool (lambda (name)
                        (string-append
                         #$(this-package-native-input "vtk-web-compile-tools")
                         "/bin/" name "-9.6")))
                (python #$(file-append (this-package-native-input
                                        "pyodide-xbuildenv-prebuilt")
                                       "/lib/pyodide-xbuildenv/pyodide-root"
                                       "/cpython/installs/python-3.14.2")))
            (list
              "-DBUILD_SHARED_LIBS=ON"
              (string-append "-DVTK_DIR=" #$(this-package-input "vtk-web")
                             "/lib/cmake/vtk")
              "-DvtkAddon_WRAP_PYTHON=ON"
              "-DvtkAddon_INSTALL_DEVELOPMENT=ON"
              "-DvtkAddon_INSTALL_LIB_DIR=lib"
              "-DvtkAddon_INSTALL_CMAKE_DIR=lib/cmake/vtkAddon"
              ;; The symbols of Python are in Pyodide itself.
              "-DVTK_UNDEFINED_SYMBOLS_ALLOWED=ON"
              "-DPYTHON_LIBRARY="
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
              "-DPython3_SOABI=cpython-314-wasm32-emscripten"))))
      (native-inputs
       (list emscripten pyodide-xbuildenv-prebuilt python
             vtk-web-compile-tools))
      (inputs (list vtk-web))
      (home-page "https://github.com/Slicer/vtkAddon")
      (synopsis "Additions to VTK by Slicer, for Pyodide")
      (description
       "Classes that Slicer adds to VTK, such as splines, transforms and
computations in shaders, compiled to WebAssembly for Pyodide, with their Python
module and the CMake files that wrap other libraries for Python.")
      (license slicer-license))))

(define-public pyodide-for-slicer-prebuilt
  (package
    (inherit pyodide-prebuilt)
    (name "pyodide-for-slicer-prebuilt")
    (arguments
     (substitute-keyword-arguments (package-arguments pyodide-prebuilt)
       ((#:phases phases #~%standard-phases)
        #~(modify-phases #$phases
            (add-after 'install 'patch-loader
              (lambda _
                ;; It stops unless it finds each place to change once.
                (let ((pyodide (string-append #$output "/lib/pyodide")))
                  (invoke "node" #$(file-append slicerweb-source
                                                "/web/scripts/\
prepare-pyodide.mjs")
                          pyodide "patched")
                  (install-file "patched/pyodide.asm.mjs" pyodide))))))))
    (native-inputs (list node))
    (synopsis "Pyodide that loads many shared libraries faster (prebuilt)")
    (description
     "This is @code{pyodide-prebuilt} with the four changes that SlicerWeb
makes to its loader of shared libraries.  Slicer has about 300 of them, for
which the loader of the release is slow: it looks at all symbols again after
each library, and copies the symbols of each library for all that need it.
Libraries whose name starts with @file{lib} are loaded for all here.")
    (license (cons slicer-license (package-license pyodide-prebuilt)))))

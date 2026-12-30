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

(define-module (systole packages emscripten)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages llvm)
  #:use-module (gnu packages node)
  #:use-module (gnu packages python)
  #:use-module (gnu packages web)
  #:use-module (guix build-system gnu)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages))

;;; Commentary:
;;;
;;; Emscripten, the C and C++ compiler for WebAssembly, on the LLVM of Guix.
;;;
;;; The version is that of Pyodide: extension modules must be built with the
;;; Emscripten that Pyodide names in its ABI (pyemscripten_2026_0 is 5.0.3).
;;; Do not update one without the other; see (systole packages pyodide).
;;;
;;; Emscripten's own builds use a snapshot of LLVM 23 from March 2026; this one
;;; uses the release, LLVM 23.1.1.  It needs a Guix that has llvm-23: with an
;;; older one this module loads but the package has no derivation.
;;;
;;; The package of Nixpkgs (MIT licence) showed that a patched Clang needs the
;;; include directories of the sysroot spelled out, and that an installation
;;; should be tested with -fwasm-exceptions.  The code here is our own.
;;;
;;; Code:

;; Emscripten 5.0.3 accepts Binaryen 127 and 128; Guix has 125.  Not public,
;; so that `guix install binaryen' keeps installing the one of Guix.
(define binaryen-127
  (package
    (inherit binaryen)
    (version "127")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/WebAssembly/binaryen")
             (commit (string-append "version_" version))))
       (file-name (git-file-name "binaryen" version))
       (sha256
        (base32 "1qws582sqp7z845j6vq6b02b4ib9klz7bd1kzx9qlf5r3lj12wyr"))))))

;; The JavaScript parser of Emscripten's optimizer, at the version of its lock
;; file.  Guix has 8.7.1.
(define acorn-source
  (origin
    (method git-fetch)
    (uri (git-reference
          (url "https://github.com/acornjs/acorn")
          (commit "8.15.0")))
    (file-name (git-file-name "acorn" "8.15.0"))
    (sha256
     (base32 "1qbx3alyf5wkp0gipl3q7zv1xghflxlwg1q7qsrq5q46dxv498fs"))))

(define-public emscripten
  (package
    (name "emscripten")
    (version "5.0.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/emscripten-core/emscripten")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "03irmkw0hfp7yv6qbb6khq8lmvz6d3dxn1yfrw9yjxlgp2by7g9f"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:strip-binaries? #f              ;the libraries are WebAssembly
      #:phases
      #~(modify-phases %standard-phases
          (delete 'bootstrap)            ;it runs npm
          (delete 'configure)
          (add-after 'unpack 'use-sysroot-headers
            (lambda _
              ;; Clang of Guix is built with C_INCLUDE_DIRS, so for any target
              ;; it looks for C headers in glibc and not in the sysroot.  Leave
              ;; that out and add the directories of the sysroot, in the order
              ;; an unmodified Clang uses: C++ library, Clang, C library.
              (substitute* "tools/compile.py"
                (("^( *)cflags\\.append\\('--sysroot='.*" line indent)
                 (string-append
                  line
                  indent "if not {'-nostdinc', '-nostdlibinc'}"
                  ".intersection(user_args):\n"
                  indent "  cflags.append('-nostdlibinc')\n"
                  indent "  if '-nostdinc++' not in user_args:\n"
                  indent "    cflags += ['-cxx-isystem', "
                  "cache.get_include_dir('c++', 'v1')]\n"
                  indent "  cflags += ['-idirafter', "
                  "cache.get_include_dir()]\n")))))
          (add-after 'unpack 'allow-warnings
            (lambda _
              ;; Clang 23.1.1 has warnings that the snapshot did not have.
              (substitute* "tools/system_libs.py"
                (("'-sSTRICT', '-Werror'") "'-sSTRICT'"))))
          (add-after 'unpack 'do-not-minify-html
            (lambda _
              ;; It takes html-minifier-terser, which is not packaged.
              (substitute* "src/settings.js"
                (("^var MINIFY_HTML = true") "var MINIFY_HTML = false"))))
          (add-after 'unpack 'set-version
            (lambda _
              ;; As the official releases do.
              (substitute* "emscripten-version.txt"
                (("-git") ""))))
          (add-before 'build 'create-entry-points
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* '("tools/maint/run_python.sh"
                             "tools/maint/run_python_compiler.sh")
                (("^_EM_PY=\\$EMSDK_PYTHON")
                 (string-append
                  "_EM_PY=" (search-input-file inputs "/bin/python3")))
                ;; A profile with a compiler for the host sets these, to
                ;; headers that are wrong here.
                (("^unset _PYTHON_SYSCONFIGDATA_NAME" line)
                 (string-append line "\nunset C_INCLUDE_PATH"
                                " CPLUS_INCLUDE_PATH OBJC_INCLUDE_PATH")))
              (invoke "python3" "tools/maint/create_entry_points.py")))
          (replace 'build
            (lambda* (#:key inputs #:allow-other-keys)
              ;; Only `acorn' of Emscripten's npm dependencies is needed to
              ;; link; the others serve options such as --closure.
              (mkdir-p "node_modules/acorn/dist")
              (for-each
               (lambda (file)
                 (copy-file (string-append #$acorn-source "/acorn/" file)
                            (string-append "node_modules/acorn/" file)))
               '("package.json" "LICENSE"))
              (invoke "esbuild"
                      (string-append #$acorn-source "/acorn/src/index.js")
                      "--bundle" "--format=esm" "--platform=node"
                      "--outfile=node_modules/acorn/dist/acorn.mjs")))
          (delete 'check)               ;see `check-installation'
          (replace 'install
            (lambda* (#:key inputs #:allow-other-keys)
              (let* ((root (string-append #$output "/lib/emscripten"))
                     (llvm (string-append #$output "/libexec/llvm/bin")))
                (mkdir-p root)
                (for-each
                 (lambda (file)
                   (if (file-is-directory? file)
                       (copy-recursively file (string-append root "/" file))
                       (copy-file file (string-append root "/" file))))
                 (scandir "."
                          (lambda (file)
                            (not (or (string-prefix? "." file)
                                     (string-prefix? "bootstrap" file)
                                     (string-suffix? ".bat" file)
                                     (member file '("test" "site"
                                                    "Makefile")))))))
                (for-each (lambda (directory)
                            (delete-file-recursively
                             (string-append root directory)))
                          '("/tools/maint"
                            "/third_party/ply/example"
                            "/third_party/ply/test"))

                ;; Emscripten wants its LLVM tools in one directory.
                (mkdir-p llvm)
                (for-each
                 (lambda (package)
                   (for-each
                    (lambda (tool)
                      (let ((link (string-append llvm "/" (basename tool))))
                        (unless (file-exists? link)
                          (symlink tool link))))
                    (find-files (string-append package "/bin")
                                "^(clang|llvm-|wasm-ld|lld)")))
                 (list #$(this-package-input "clang")
                       #$(this-package-input "lld")
                       #$(this-package-input "llvm")))

                (call-with-output-file (string-append root "/.emscripten")
                  (lambda (port)
                    (format port "\
LLVM_ROOT = '~a'
BINARYEN_ROOT = '~a'
NODE_JS = '~a'
# The system libraries are in the package; nothing is added to them.
FROZEN_CACHE = True
"
                            llvm
                            #$(this-package-input "binaryen")
                            (search-input-file inputs "/bin/node"))))

                (mkdir-p (string-append #$output "/bin"))
                (for-each
                 (lambda (tool)
                   (let ((script (string-append #$output "/bin/"
                                                (basename tool))))
                     (call-with-output-file script
                       (lambda (port)
                         (format port "#!~a~%exec ~a/~a \"$@\"~%"
                                 (search-input-file inputs "/bin/sh")
                                 root tool)))
                     (chmod script #o755)))
                 '("emcc" "em++" "emar" "emranlib" "emnm" "emstrip" "emsize"
                   "emcmake" "emconfigure" "emmake" "em-config" "emrun"
                   "emscan-deps" "emsymbolizer" "tools/file_packager")))))
          (add-after 'install 'build-system-libraries
            (lambda _
              (let ((root (string-append #$output "/lib/emscripten")))
                (setenv "HOME" (getcwd))
                (setenv "EMCC_CORES"
                        (number->string (parallel-job-count)))
                (with-directory-excursion root
                  (call-with-output-file "/tmp/build-libraries.py"
                    (lambda (port)
                      (display "
import re, subprocess, sys
sys.path.insert(0, '.')
from tools import system_libs
# Libraries for one thread: not those for threads (mt) and Wasm workers (ww),
# nor those of the sanitizers, for debugging malloc, and of experiments.
skip = re.compile(r'(-|^lib)(mt|ww|asan|lsan|ubsan|sanitizer|llvmlibc|wasmfs'
                  r'|wasm_workers|tracing|memvalidate|verbose)(-|_|$)')
names = [n for n in sorted(system_libs.Library.get_all_variations())
         if not skip.search(n)]
print(len(names), 'libraries:', *names, flush=True)
for options in [], ['--pic']:
    subprocess.check_call(['./embuilder', *options, 'build', *names])
" port)))
                  (setenv "EM_FROZEN_CACHE" "0")
                  (invoke "python3" "/tmp/build-libraries.py")
                  (unsetenv "EM_FROZEN_CACHE")
                  (for-each delete-file-recursively
                            (filter file-exists? '("cache/build")))
                  (for-each delete-file
                            (find-files "cache" "\\.lock$"))))))
          (add-after 'build-system-libraries 'check-installation
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (with-directory-excursion "/tmp"
                  (call-with-output-file "throw.cpp"
                    (lambda (port)
                      (display "#include <stdexcept>
int main() {
  try { throw std::runtime_error(\"\"); }
  catch (const std::exception &) { return 0; }
  return 1;
}\n" port)))
                  (for-each
                   (lambda (option)
                     (invoke (string-append #$output "/bin/em++") "-O2"
                             "-fwasm-exceptions" "-sSUPPORT_LONGJMP=wasm"
                             option "throw.cpp" "-o" "throw.js")
                     (invoke "node" "throw.js"))
                   '("-sASSERTIONS=0" "-sMAIN_MODULE=2"))))))
          (add-after 'check-installation 'compile-bytecode
            (lambda _
              ;; Python cannot write bytecode in the store later.  Remove what
              ;; it wrote until now, which holds the time of the build.
              (with-directory-excursion
                  (string-append #$output "/lib/emscripten")
                (for-each delete-file-recursively
                          (find-files "." "^__pycache__$" #:directories? #t))
                (invoke "python3" "-m" "compileall" "-q" "-l"
                        "--invalidation-mode=unchecked-hash"
                        "." "tools" "tools/ports" "tools/ports/contrib"
                        "third_party" "third_party/ply/ply")))))
      #:modules '((guix build gnu-build-system)
                  (guix build utils)
                  (ice-9 ftw)
                  (srfi srfi-1))))
    (native-inputs (list esbuild))
    (inputs (list binaryen-127 clang-23 lld-23 llvm-23 node python))
    (home-page "https://emscripten.org")
    (synopsis "Compiler from C and C++ to WebAssembly")
    (description
     "Emscripten compiles C and C++ to WebAssembly, with a C library, a C++
library and JavaScript code that connect the program to a web browser or to
Node.js.

This package has the system libraries for programs with one thread, built from
source, also as position-independent code for dynamic linking.  It does not
write to a cache and does not download anything.  Therefore it lacks what
Emscripten builds or fetches on demand: threads (@option{-pthread}), Wasm
workers, sanitizers, 64-bit memory, link-time optimization of the system
libraries, and the ports (@option{-sUSE_ZLIB} and others).  To build these in a
directory of your own, set the environment variables
@env{EM_CACHE} to that directory and @env{EM_FROZEN_CACHE} to 0.  The options
@option{--closure} and @option{-sMINIFY_HTML} need JavaScript programs that
this package does not have.")
    ;; Emscripten: Expat or NCSA.  In system/: LLVM's libraries (Apache 2.0
    ;; with exceptions), musl and others (Expat).  Acorn: Expat.
    (license (list license:expat license:ncsa license:asl2.0 license:bsd-2))))

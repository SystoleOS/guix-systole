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

(define-module (systole packages slicer-preview)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix memoization)
  #:use-module (guix packages)
  #:use-module (guix search-paths)
  #:use-module (guix utils)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-26)
  #:use-module (systole packages)
  #:use-module (systole packages slicer-project)
  #:use-module (systole packages slicer-5-12))

;;; Commentary:
;;;
;;; slicer-preview: 3D Slicer built from its main branch, with the Slicer 5.12
;;; patch series rebased onto it, against the Slicer 5.12 dependency stack.
;;;
;;; It is updated daily by scripts/slicer-preview-update, run on the build
;;; hub: the script rebases the Systole-patches-preview branch of the
;;; SystoleOS Slicer fork onto the newest main, regenerates
;;; patches/slicer-preview/ from it, rewrites the pin below, builds and tests
;;; the package, and commits the result to the `preview' branch of this
;;; channel.  Keep the three pin definitions below in their current form: the
;;; script rewrites them.
;;;
;;; The dependency stack is that of slicer-5.12.  When Slicer main moves a
;;; dependency (its SuperBuild pins), the preview keeps building against the
;;; 5.12 stack as long as it can; the update report lists the differences.
;;;
;;; Code:

;;; Pin (rewritten by scripts/slicer-preview-update).
(define %slicer-preview-commit "4537a84484b9fa0379484e204ea7e1302ecbaa06")
;; The Slicer_VERSION of the pinned commit, "+", and the commit date: the
;; version orders by date and identifies the commit.
(define %slicer-preview-version "5.13.0+2026-12-30")
(define %slicer-preview-hash
  (base32 "0ss1h4n1nkvj647zw8qx11qh7z8hj175i6pgp45vbvphsdm356wl"))
;;; End of pin.

;;; Dependency stack.
;;;
;;; The 5.12 stack, except the dependencies whose SuperBuild pin (in
;;; SuperBuild/External_*.cmake, or CTK's CMakeExternals for PythonQt) Slicer
;;; main has moved and that the preview needs at run time.  Each is the 5.12
;;; package built from main's pin; the patches of the 5.12 package are kept
;;; unless upstream has merged them.  scripts/slicer-preview-update reports
;;; the pins of main that differ from v5.12.4; update these when it lists a
;;; new one.

(define* (preview-dependency name url commit hash #:key version (patches #f))
  "Return a procedure turning a package of the 5.12 stack into NAME built from
COMMIT of URL, whose source has HASH.  Keep the package's patches unless
PATCHES is a list.  The variant's own inputs are rewritten too: the
rewriting does not descend into a replacement."
  (lambda (base)
    (with-preview-dependencies
     (package
      (inherit base)
      (name name)
      (version (or version (package-version base)))
      (source
       (origin
         (inherit (package-source base))
         (uri (git-reference (url url) (commit commit)))
         (file-name (git-file-name name (string-take commit 7)))
         (sha256 (base32 hash))
         (patches (or patches (origin-patches (package-source base))))))))))

;; Rewrite the 5.12 stack into the preview's.  The input labels stay those
;; of the 5.12 packages, which the inherited arguments look up.
(define with-preview-dependencies
  (package-input-rewriting/spec
   `(;; Python wrapping imports the module of a class before falling back
     ;; to a base class (Slicer main calls vtkRenderWindow methods).
     ("vtk-for-slicer-5.12"
      . ,(preview-dependency
          "vtk-for-slicer-preview" "https://github.com/Slicer/VTK"
          "167845c5b6057c5be27ab200c82eca87d2e44c1c" ; slicer-v9.6.2-2026-05-15-f49a1dbaf
          "127jd7nmyaqs1m53q7jzgb6ywsq8qhixswr0ar2gfmb6ayxmsrxb"))
     ("itk-for-slicer-5.12"
      . ,(preview-dependency
          "itk-for-slicer-preview" "https://github.com/Slicer/ITK"
          "1788875b1e3d4bcdb3db369e99ea206937890335" ; slicer-v5.4.8-2026-10-28-f347184
          "1pc3dxxi45hwjwh502dj5x4hjvvg380a1kh8wiq5pxklc0akdr69"
          #:version "5.4.8"))
     ;; Parallel DICOM indexing (ctkDICOMDatabase.indexingThreadCount).
     ("ctk-for-slicer-5.12"
      . ,(preview-dependency
          "ctk-for-slicer-preview" "https://github.com/commontk/CTK"
          "76faf9b0555b8dbed9892b929b61e432ded6659b"
          "1hn41jh3wpkmqhjwpd1pgh201vhkbh0yfzwq99ijc5ab7a9mqdvw"))
     ;; CTK's pin: patched-v4.2.0-2026-09-14-d14659672.
     ("pythonqt-commontk-for-slicer-5.12"
      . ,(preview-dependency
          "pythonqt-commontk-for-slicer-preview"
          "https://github.com/commontk/PythonQt"
          "44396424143136403cbd5ec9bbf97c19a256c4bb"
          "00mxz2d4yckj8y7cs60hpqpi7bh8fglmfmxshrh5m53fk2gqghba"))
     ;; The 5.12 patch is the CMake refactor upstream has since merged.
     ("qrestapi"
      . ,(preview-dependency
          "qrestapi-for-slicer-preview" "https://github.com/commontk/qRestAPI"
          "f933aadb440a8660fe02460142f82cc3cfd9db11"
          "11vcy3nx1xw77afmbiy3n0mw13xvqc1a73vf1pmfvpr5d87zxyvw"
          #:patches '())))))

;; The patch series: every file of patches/slicer-preview/, in order.
(define %slicer-preview-patches
  (map (lambda (name) (slicer-patch "preview" name))
       (scandir (string-append systole-patches "/slicer-preview")
                (cut string-suffix? ".patch" <>))))

;; lib/Slicer-<major>.<minor> of the preview, e.g. lib/Slicer-5.13.
(define %slicer-preview-lib
  (string-append "lib/Slicer-" (version-major+minor %slicer-preview-version)))

;; SlicerExecutionModel installing command-line modules into the preview's
;; module directory rather than lib/Slicer-5.12.
(define slicerexecutionmodel-for-slicer-preview
  (package
    (inherit slicerexecutionmodel-for-slicer-5.12)
    (name "slicerexecutionmodel-for-slicer-preview")
    (arguments
     (substitute-keyword-arguments arguments
       ((#:configure-flags flags)
        #~(map (lambda (flag)
                 (if (string-prefix? "-DSlicerExecutionModel_DEFAULT_CLI_INSTALL_"
                                     flag)
                     (string-append (string-take flag (string-index flag #\=))
                                    "=" #$%slicer-preview-lib "/cli-modules")
                     flag))
               #$flags))))))

(define %slicer-preview
  (package
    (inherit slicer-5.12)
    (name "slicer-preview")
    (version %slicer-preview-version)
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Slicer/Slicer")
             (commit %slicer-preview-commit)))
       (file-name (git-file-name name version))
       (sha256 %slicer-preview-hash)
       (patches %slicer-preview-patches)))
    (inputs
     ;; The label stays "slicerexecutionmodel-for-slicer-5.12", which the
     ;; inherited arguments look up.
     (modify-inputs (package-inputs slicer-5.12)
       (replace "slicerexecutionmodel-for-slicer-5.12"
         slicerexecutionmodel-for-slicer-preview)))
    (native-search-paths
     (map (lambda (spec)
            (search-path-specification
             (inherit spec)
             (files (map (lambda (file)
                           (if (string-prefix? "lib/Slicer-5.12" file)
                               (string-append %slicer-preview-lib
                                              (string-drop file
                                                           (string-length "lib/Slicer-5.12")))
                               file))
                         (search-path-specification-files spec)))))
          (package-native-search-paths slicer-5.12)))
    (synopsis "3D Slicer preview, built from the main branch")
    (description
     "3D Slicer built from its main branch (the next release in development),
with the patches of the Slicer 5.12 package, against the Slicer 5.12
dependency stack, with the dependencies Slicer main has moved (VTK, ITK, CTK,
PythonQt, qRestAPI) at main's versions.  It is updated daily.  Only the
application is provided: @code{slicer-bundle-preview} adds its modules.")))

(define-public slicer-preview
  (with-preview-dependencies %slicer-preview))

;;;
;;; Modules
;;;

;; Each module package of slicer-bundle-5.12, built from the preview's source
;; against slicer-preview: (systole packages slicer-5-12) marks them with the
;; slicer-module property.  Other inputs (Python packages) are kept.
(define slicer-module->preview
  (mlambdaq (p)
    (match (assq-ref (package-properties p) 'slicer-module)
      ((module . kind)
       (with-preview-dependencies
        (make-slicer-module
        #:slicer slicer-preview
        #:slicer-version (version-major+minor %slicer-preview-version)
        #:name (string-append "slicer-" (string-downcase module) "-preview")
        #:module module
        #:kind kind
        ;; Its dependencies; make-slicer-module adds the Slicer itself.
        #:propagated-inputs (filter-map
                             (lambda (input)
                               (and (not (eq? input slicer-5.12))
                                    (slicer-module->preview input)))
                             (map cadr (package-propagated-inputs p)))
        #:synopsis (string-append "3D Slicer " module " module (preview)")
        #:description
        (string-append "The " module " " (string-downcase kind)
                       " module of the 3D Slicer preview."))))
      (#f p))))

(define-public slicer-bundle-preview
  (package
    (inherit slicer-bundle-5.12)
    (name "slicer-bundle-preview")
    (version (package-version slicer-preview))
    (propagated-inputs
     (map (lambda (p)
            (if (eq? p slicer-5.12) slicer-preview (slicer-module->preview p)))
          (map cadr (package-propagated-inputs slicer-bundle-5.12))))
    (synopsis "3D Slicer preview with all loadable, scripted and CLI modules")
    (description
     "Meta-package that installs the 3D Slicer preview (built daily from the
main branch) together with all its loadable, scripted and CLI module
packages.")))

(define-public slicer-all-preview
  (deprecated-package "slicer-all-preview" slicer-bundle-preview))

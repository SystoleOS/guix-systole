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
(define %slicer-preview-commit "68c53a076dd5e7c30555b45ec7a344290510be2c")
;; The Slicer_VERSION of the pinned commit, "+", and the commit date: the
;; version orders by date and identifies the commit.
(define %slicer-preview-version "5.13.0+2026-12-13")
(define %slicer-preview-hash
  (base32 "12k15ha1251ix8hjbp6jx1zs89lzg7xmjf1n2a2g6mlf6hcz5kxb"))
;;; End of pin.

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

(define-public slicer-preview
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
dependency stack.  It is updated daily.  Only the application is provided:
@code{slicer-all-preview} adds its modules.")))

;;;
;;; Modules
;;;

;; Each module package of slicer-all-5.12, built from the preview's source
;; against slicer-preview: (systole packages slicer-5-12) marks them with the
;; slicer-module property.  Other inputs (Python packages) are kept.
(define slicer-module->preview
  (mlambdaq (p)
    (match (assq-ref (package-properties p) 'slicer-module)
      ((module . kind)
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
                       " module of the 3D Slicer preview.")))
      (#f p))))

(define-public slicer-all-preview
  (package
    (inherit slicer-all-5.12)
    (name "slicer-all-preview")
    (version (package-version slicer-preview))
    (propagated-inputs
     (map (lambda (p)
            (if (eq? p slicer-5.12) slicer-preview (slicer-module->preview p)))
          (map cadr (package-propagated-inputs slicer-all-5.12))))
    (synopsis "3D Slicer preview with all loadable, scripted and CLI modules")
    (description
     "Meta-package that installs the 3D Slicer preview (built daily from the
main branch) together with all its loadable, scripted and CLI module packages
and the Python packages Slicer bundles.")))

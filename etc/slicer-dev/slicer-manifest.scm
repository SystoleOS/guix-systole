;; Development profile for building Slicer itself (a checkout or worktree of
;; the Slicer-Systole fork) the way a Slicer package builds it: the package's
;; inputs and build tools, with ccache and Ninja.  Use it as the manifest.scm
;; of etc/slicer-dev/envrc and configure with scripts/slicer-dev-configure;
;; see doc/slicer-development.md.
;;
;; The package is $SLICER_SDK_PACKAGE (default slicer-5.12): the one whose
;; source the checkout follows, e.g. slicer-preview for Slicer's main branch.
(use-modules (guix profiles)
             (gnu packages))

(define slicer
  (specification->package
   (let ((name (getenv "SLICER_SDK_PACKAGE")))
     (if (and name (not (string-null? name))) name "slicer-5.12"))))

(concatenate-manifests
 (list (package->development-manifest slicer)
       (specifications->manifest (list "ccache" "ninja"))))

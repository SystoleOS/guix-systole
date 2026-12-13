;; Development profile for building Slicer itself (a checkout or worktree of
;; the Slicer-Systole fork) the way the slicer-5.12 package builds it: the
;; package's inputs and build tools, with ccache and Ninja.  Use it as the
;; manifest.scm of etc/slicer-dev/envrc and configure with
;; scripts/slicer-dev-configure; see doc/slicer-development.md.
(use-modules (guix profiles)
             (gnu packages)
             (systole packages slicer-5-12))

(concatenate-manifests
 (list (package->development-manifest slicer-5.12)
       (specifications->manifest (list "ccache" "ninja"))))

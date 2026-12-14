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

;;; Commentary:
;;;
;;; 3D Slicer extensions of the Slicer extensions catalog, built unmodified
;;; against the installed slicer-5.12 (see (systole packages slicer-project)),
;;; at the commits the catalog's 5.12 branch tracks (its master or main).
;;;
;;; Code:

(define-module (systole packages slicer-extensions)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (systole packages slicer-5-12)
  #:use-module (systole packages slicer-project))

(define-public slicer-extramarkups-5.12
  (let ((commit "f5c833befbd67d8e58f0103c1efffa594c66dc93")
        (revision "0"))
    (make-slicer-extension
     #:name "slicer-extramarkups-5.12"
     #:version (git-version "0" revision commit)
     #:source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/chir-set/SlicerExtraMarkups")
             (commit commit)))
       (file-name (git-file-name "slicer-extramarkups" commit))
       (sha256
        (base32 "0grnmxxd240rfkx8nmfs459g9h9c1m2099c1wi90im9x1rz6i3r9")))
     #:slicer slicer-5.12
     #:slicer-version "5.12"
     #:propagated-inputs (list slicer-markups-5.12)
     #:synopsis "Additional markups types for 3D Slicer"
     #:description
     "ExtraMarkups is a 3D Slicer extension adding markups types to those of
Slicer: Label, a text label pointing at a location, and Shape, parametric
shapes (disk, ring, sphere, tube, cone, cylinder, arc...) defined by control
points.  The SlicerVMTK extension uses it."
     #:home-page "https://github.com/chir-set/SlicerExtraMarkups"
     #:license license:cecill-b)))

(define-public slicer-markupstomodel-5.12
  (let ((commit "0be642172cbf23f2da81a2fa30f0a7fd7e0022a9")
        (revision "0"))
    (make-slicer-extension
     #:name "slicer-markupstomodel-5.12"
     #:version (git-version "0" revision commit)
     #:source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/SlicerIGT/SlicerMarkupsToModel")
             (commit commit)))
       (file-name (git-file-name "slicer-markupstomodel" commit))
       (sha256
        (base32 "1sfxncpxmh8da6v681psgi4rv0dqwanyng9q9fwrh9jxpp98ccq7")))
     #:slicer slicer-5.12
     #:slicer-version "5.12"
     #:propagated-inputs (list slicer-markups-5.12)
     #:synopsis "3D Slicer extension creating models from markups"
     #:description
     "MarkupsToModel is a 3D Slicer extension creating a model, a closed
surface or a tube along a curve, from markups control points.  The
SegmentEditorExtraEffects extension uses it."
     #:home-page "https://github.com/SlicerIGT/SlicerMarkupsToModel"
     #:license license:bsd-3)))

(define-public slicer-segmenteditorextraeffects-5.12
  (let ((commit "36a5f2987a96578ffc25d8916d015ec48eb6a073")
        (revision "0"))
    (make-slicer-extension
     #:name "slicer-segmenteditorextraeffects-5.12"
     #:version (git-version "0" revision commit)
     #:source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/lassoan/SlicerSegmentEditorExtraEffects")
             (commit commit)))
       (file-name (git-file-name "slicer-segmenteditorextraeffects" commit))
       (sha256
        (base32 "17zplahi1115f2k8x5c3rfjiivvfl26d6xc09xj6wfvmbcd81z3i")))
     #:slicer slicer-5.12
     #:slicer-version "5.12"
     #:propagated-inputs (list slicer-segmentations-5.12
                               slicer-markupstomodel-5.12)
     #:synopsis "Additional Segment Editor effects for 3D Slicer"
     #:description
     "SegmentEditorExtraEffects is a 3D Slicer extension adding effects to the
Segment Editor: Fast Marching, Flood Filling, Surface Cut, Watershed, Draw
Tube, Split Volume, Local Threshold and Engrave."
     #:home-page "https://github.com/lassoan/SlicerSegmentEditorExtraEffects"
     #:license license:bsd-3)))

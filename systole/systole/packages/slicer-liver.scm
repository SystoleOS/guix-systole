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
;;; Slicer-Liver, the 3D Slicer extension for liver analysis and therapy
;;; planning (its other extension dependencies are in (systole packages
;;; slicer-extensions) and (systole packages slicer-vmtk)), and the
;;; LayerDisplayableManager extension it builds on with
;;; Slicer 5.12 (which, unlike Slicer 5.13, does not have it as a core module).
;;; Both are built unmodified, except for one upstreamable LayerDM fix, against
;;; the installed slicer-5.12 (see (systole packages slicer-project)).
;;;
;;; Code:

(define-module (systole packages slicer-liver)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (systole packages)
  #:use-module (systole packages slicer-5-12)
  #:use-module (systole packages slicer-extensions)
  #:use-module (systole packages slicer-project)
  #:use-module (systole packages slicer-vmtk))

(define-public slicer-layerdm-5.12
  (let ((commit "1689cc55d2deef1f1edd96f6dfa301683e47a469")
        (revision "0"))
    (make-slicer-extension
     #:name "slicer-layerdm-5.12"
     #:version (git-version "1.2.5" revision commit)
     #:source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/KitwareMedical/SlicerLayerDisplayableManager")
             (commit commit)))
       (file-name (git-file-name "slicer-layerdm" commit))
       (sha256
        (base32 "07ii585z4919xdy4yxkx1h04n8drhma5z6b4hymsy6xyd7yvdjxy"))
       (patches
        (search-patches
         "0001-fix-cmake-use-build-interface-include-directories.patch")))
     #:slicer slicer-5.12
     #:slicer-version "5.12"
     #:synopsis "Layered displayable manager architecture for 3D Slicer"
     #:description
     "LayerDisplayableManager (LayerDM) is a 3D Slicer extension introducing a
displayable manager architecture for layered rendering and interaction handling.
Slicer 5.13 provides it as a core module; this package provides it for Slicer
5.12."
     #:home-page "https://github.com/KitwareMedical/SlicerLayerDisplayableManager"
     #:license license:bsd-3)))

(define-public slicer-liver-5.12
  (let ((commit "6b1049ded134062834014d8e445245cb0fd89f42")
        (revision "0"))
    (make-slicer-extension
     #:name "slicer-liver-5.12"
     #:version (git-version "0" revision commit)
     #:source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ALive-research/Slicer-Liver")
             (commit commit)))
       (file-name (git-file-name "slicer-liver" commit))
       (sha256
        (base32 "03y3fci497lvbzzshp8s016yaasrhp9ampjicbvapgg5fj4qg0ji")))
     #:slicer slicer-5.12
     #:slicer-version "5.12"
     #:propagated-inputs (list slicer-markups-5.12
                               slicer-sampledata-5.12 ;registered at startup
                               slicer-segmentations-5.12
                               slicer-layerdm-5.12
                               slicer-vmtk-5.12
                               slicer-segmenteditorextraeffects-5.12
                               slicer-extramarkups-5.12)
     #:synopsis "3D Slicer extension for liver analysis and therapy planning"
     #:description
     "Slicer-Liver is a 3D Slicer extension for liver analysis and liver
therapy planning: liver and vessel segmentation, vascular territories,
resection planning with deformable resection surfaces, and volumetry.  Built
from the preview branch, with the extensions it depends on: SlicerVMTK,
SegmentEditorExtraEffects and ExtraMarkups."
     #:home-page "https://github.com/ALive-research/Slicer-Liver"
     #:license (list license:bsd-3
                     license:expat))))  ;bundled PoissonRecon

;; Deprecated names; see doc/adr/0002-package-names.md.
(define-public slicer-liver
  (deprecated-package "slicer-liver" slicer-liver-5.12))

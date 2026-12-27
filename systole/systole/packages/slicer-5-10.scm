;;
;; Copyright @ 2025, 2026 Oslo University Hospital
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
;;; SlicerIGT, the 3D Slicer extension for image-guided therapy, built
;;; as one extension against the installed slicer-5.12 (see
;;; (systole packages slicer-project)).  The slicer-igt-<module> packages of
;;; the earlier per-module packaging are deprecated aliases of slicer-igt-5.12.
;;;
;;; Code:

(define-module (systole packages slicer-5-10)
  #:use-module (guix packages)
  #:use-module (systole packages slicer-5-12))

;;; Commentary:
;;;
;;; Slicer 5.10 is retired: its packages are deprecated aliases of their
;;; Slicer 5.12 counterparts, removed in a later release.  The Slicer 5.12
;;; packages are built as an SDK and a runtime with the patch series of the
;;; Systole-patches-5.12.4 branches of the Slicer fork.
;;;
;;; Code:

(define-syntax-rule (define-deprecated-slicer-5.10 (name replacement) ...)
  (begin
    (define-public name
      (deprecated-package (symbol->string 'name) replacement))
    ...))

(define-deprecated-slicer-5.10
  (slicer-5.10                      slicer-5.12)
  (slicer-terminologies-5.10        slicer-terminologies-5.12)
  (slicer-subjecthierarchy-5.10     slicer-subjecthierarchy-5.12)
  (slicer-tables-5.10               slicer-tables-5.12)
  (slicer-cameras-5.10              slicer-cameras-5.12)
  (slicer-data-5.10                 slicer-data-5.12)
  (slicer-units-5.10                slicer-units-5.12)
  (slicer-colors-5.10               slicer-colors-5.12)
  (slicer-annotations-5.10          slicer-annotations-5.12)
  (slicer-markups-5.10              slicer-markups-5.12)
  (slicer-reformat-5.10             slicer-reformat-5.12)
  (slicer-plots-5.10                slicer-plots-5.12)
  (slicer-viewcontrollers-5.10      slicer-viewcontrollers-5.12)
  (slicer-sequences-5.10            slicer-sequences-5.12)
  (slicer-sceneviews-5.10           slicer-sceneviews-5.12)
  (slicer-texts-5.10                slicer-texts-5.12)
  (slicer-transforms-5.10           slicer-transforms-5.12)
  (slicer-models-5.10               slicer-models-5.12)
  (slicer-volumes-5.10              slicer-volumes-5.12)
  (slicer-volumerendering-5.10      slicer-volumerendering-5.12)
  (slicer-segmentations-5.10        slicer-segmentations-5.12)
  (slicer-slicerwelcome-5.10        slicer-slicerwelcome-5.12)
  (slicer-sampledata-5.10           slicer-sampledata-5.12)
  (slicer-endoscopy-5.10            slicer-endoscopy-5.12)
  (slicer-importitksnaplabel-5.10   slicer-importitksnaplabel-5.12)
  (slicer-performancetests-5.10     slicer-performancetests-5.12)
  (slicer-selftests-5.10            slicer-selftests-5.12)
  (slicer-screencapture-5.10        slicer-screencapture-5.12)
  (slicer-vectortoscalarvolume-5.10 slicer-vectortoscalarvolume-5.12)
  (slicer-dataprobe-5.10            slicer-dataprobe-5.12)
  (slicer-cropvolumesequence-5.10   slicer-cropvolumesequence-5.12)
  (slicer-webserver-5.10            slicer-webserver-5.12)
  (slicer-dicompatcher-5.10         slicer-dicompatcher-5.12)
  (slicer-dicomplugins-5.10         slicer-dicomplugins-5.12)
  (slicer-segmenteditor-5.10        slicer-segmenteditor-5.12)
  (slicer-segmentstatistics-5.10    slicer-segmentstatistics-5.12)
  (slicer-dicom-5.10                slicer-dicom-5.12)
  (slicer-extensionwizard-5.10      slicer-extensionwizard-5.12)
  (slicer-dicomlib-5.10             slicer-dicomlib-5.12)
  (slicer-lineprofile-5.10          slicer-lineprofile-5.12)
  (slicer-all-5.10                  slicer-bundle-5.12))

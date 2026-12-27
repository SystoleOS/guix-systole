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

(define-module (systole packages slicer-5-8)
  #:use-module (guix packages)
  #:use-module (systole packages slicer-5-12))

;;; Commentary:
;;;
;;; Slicer 5.8 is retired: its packages are deprecated aliases of their
;;; Slicer 5.12 counterparts, removed in a later release.  The Slicer 5.12
;;; packages are built as an SDK and a runtime with the patch series of the
;;; Systole-patches-5.12.4 branches of the Slicer fork.
;;;
;;; Code:

(define-syntax-rule (define-deprecated-slicer-5.8 (name replacement) ...)
  (begin
    (define-public name
      (deprecated-package (symbol->string 'name) replacement))
    ...))

(define-deprecated-slicer-5.8
  (slicer-5.8                                         slicer-5.12)
  (slicer-terminologies-5.8                           slicer-terminologies-5.12)
  (slicer-subjecthierarchy-5.8                        slicer-subjecthierarchy-5.12)
  (slicer-colors-5.8                                  slicer-colors-5.12)
  (slicer-annotations-5.8                             slicer-annotations-5.12)
  (slicer-markups-5.8                                 slicer-markups-5.12)
  (slicer-units-5.8                                   slicer-units-5.12)
  (slicer-volumes-5.8                                 slicer-volumes-5.12)
  (slicer-cropvolume-5.8                              slicer-cropvolume-5.12)
  (slicer-tables-5.8                                  slicer-tables-5.12)
  (slicer-cameras-5.8                                 slicer-cameras-5.12)
  (slicer-data-5.8                                    slicer-data-5.12)
  (slicer-models-5.8                                  slicer-models-5.12)
  (slicer-sequences-5.8                               slicer-sequences-5.12)
  (slicer-viewcontrollers-5.8                         slicer-viewcontrollers-5.12)
  (slicer-reformat-5.8                                slicer-reformat-5.12)
  (slicer-plots-5.8                                   slicer-plots-5.12)
  (slicer-sceneviews-5.8                              slicer-sceneviews-5.12)
  (slicer-segmentations-5.8                           slicer-segmentations-5.12)
  (slicer-volumerendering-5.8                         slicer-volumerendering-5.12)
  (slicer-transforms-5.8                              slicer-transforms-5.12)
  (slicer-texts-5.8                                   slicer-texts-5.12)
  (slicer-slicerwelcome-5.8                           slicer-slicerwelcome-5.12)
  (slicer-sampledata-5.8                              slicer-sampledata-5.12)
  (slicer-endoscopy-5.8                               slicer-endoscopy-5.12)
  (slicer-importitksnaplabel-5.8                      slicer-importitksnaplabel-5.12)
  (slicer-performancetests-5.8                        slicer-performancetests-5.12)
  (slicer-selftests-5.8                               slicer-selftests-5.12)
  (slicer-screencapture-5.8                           slicer-screencapture-5.12)
  (slicer-vectortoscalarvolume-5.8                    slicer-vectortoscalarvolume-5.12)
  (slicer-dataprobe-5.8                               slicer-dataprobe-5.12)
  (slicer-cropvolumesequence-5.8                      slicer-cropvolumesequence-5.12)
  (slicer-webserver-5.8                               slicer-webserver-5.12)
  (slicer-dicompatcher-5.8                            slicer-dicompatcher-5.12)
  (slicer-dicomplugins-5.8                            slicer-dicomplugins-5.12)
  (slicer-segmenteditor-5.8                           slicer-segmenteditor-5.12)
  (slicer-segmentstatistics-5.8                       slicer-segmentstatistics-5.12)
  (slicer-dicom-5.8                                   slicer-dicom-5.12)
  (slicer-extensionwizard-5.8                         slicer-extensionwizard-5.12)
  (slicer-dicomlib-5.8                                slicer-dicomlib-5.12)
  (slicer-add-scalar-volumes-5.8                      slicer-addscalarvolumes-5.12)
  (slicer-cast-scalar-volume-5.8                      slicer-castscalarvolume-5.12)
  (slicer-checker-board-filter-5.8                    slicer-checkerboardfilter-5.12)
  (slicer-curvature-anisotropic-diffusion-5.8         slicer-curvatureanisotropicdiffusion-5.12)
  (slicer-gaussian-blur-image-filter-5.8              slicer-gaussianblurimagefilter-5.12)
  (slicer-gradient-anisotropic-diffusion-5.8          slicer-gradientanisotropicdiffusion-5.12)
  (slicer-grayscale-fill-hole-image-filter-5.8        slicer-grayscalefillholeimagefilter-5.12)
  (slicer-grayscale-grind-peak-image-filter-5.8       slicer-grayscalegrindpeakimagefilter-5.12)
  (slicer-histogram-matching-5.8                      slicer-histogrammatching-5.12)
  (slicer-image-label-combine-5.8                     slicer-imagelabelcombine-5.12)
  (slicer-label-map-smoothing-5.8                     slicer-labelmapsmoothing-5.12)
  (slicer-mask-scalar-volume-5.8                      slicer-maskscalarvolume-5.12)
  (slicer-median-image-filter-5.8                     slicer-medianimagefilter-5.12)
  (slicer-multiply-scalar-volumes-5.8                 slicer-multiplyscalarvolumes-5.12)
  (slicer-orient-scalar-volume-5.8                    slicer-orientscalarvolume-5.12)
  (slicer-resample-scalar-volume-5.8                  slicer-resamplescalarvolume-5.12)
  (slicer-subtract-scalar-volumes-5.8                 slicer-subtractscalarvolumes-5.12)
  (slicer-threshold-scalar-volume-5.8                 slicer-thresholdscalarvolume-5.12)
  (slicer-voting-binary-hole-filling-image-filter-5.8 slicer-votingbinaryholefillingimagefilter-5.12)
  (slicer-fiducial-registration-5.8                   slicer-fiducialregistration-5.12)
  (slicer-create-dicom-series-5.8                     slicer-createdicomseries-5.12)
  (slicer-n4-itk-bias-field-correction-5.8            slicer-n4itkbiasfieldcorrection-5.12)
  (slicer-simple-region-growing-segmentation-5.8      slicer-simpleregiongrowingsegmentation-5.12)
  (slicer-all-5.8                                     slicer-bundle-5.12))

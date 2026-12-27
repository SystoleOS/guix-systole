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

(define-module (systole packages slicer-igt)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (systole packages)
  #:use-module (systole packages igsio)
  #:use-module (systole packages openigtlink)
  #:use-module (systole packages slicer-5-12)
  #:use-module (systole packages slicer-project))

(define-public slicer-igt-5.12
  (let ((commit "42091cddf620d760cdb0e22564edb8c55338edd9")
        (revision "0"))
    (make-slicer-extension
     #:name "slicer-igt-5.12"
     #:version (git-version "0.0.0" revision commit)
     #:source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/SlicerIGT/SlicerIGT")
             (commit commit)))
       (file-name (git-file-name "slicer-igt" commit))
       (sha256
        (base32 "1laslq1vw4j4sx65m84mg09hig3ga5rglb6blc70g4hv3bsbcnlq"))
       (patches
        (search-patches
         "0001-COMP-Build-the-VolumeResliceDriver-designer-plugin-i.patch")))
     #:slicer slicer-5.12
     #:slicer-version "5.12"
     ;; The Slicer modules and extensions its modules link to or use at run
     ;; time; SlicerOpenIGTLink connects the tracking and imaging devices.
     #:propagated-inputs (list slicer-igsio-5.12
                               slicer-openigtlink-5.12
                               slicer-annotations-5.12
                               slicer-cameras-5.12
                               slicer-markups-5.12
                               slicer-models-5.12
                               slicer-plots-5.12
                               slicer-sequences-5.12
                               slicer-subjecthierarchy-5.12)
     #:synopsis "3D Slicer extension for image-guided therapy"
     #:description
     "SlicerIGT is a 3D Slicer extension for rapid prototyping of applications
for image-guided interventions, with real-time imaging and tracking hardware
connected through OpenIGTLink.  Its modules cover patient registration
(FiducialRegistrationWizard, FiducialsToModelRegistration, ModelRegistration,
LandmarkDetection), tool calibration (PivotCalibration), tracked ultrasound
(VolumeReconstruction, UltrasoundSnapshots, VolumeResliceDriver), navigation
(BreachWarning, PathExplorer, Viewpoint, Watchdog) and more."
     #:home-page "https://www.slicerigt.org"
     #:license license:bsd-3)))

;; The packages of the earlier per-module packaging.
(define-syntax-rule (define-deprecated-slicer-igt-module name ...)
  (begin
    (define-public name
      (deprecated-package (symbol->string 'name) slicer-igt-5.12))
    ...))

(define-deprecated-slicer-igt-module
  slicer-igt-breachwarning
  slicer-igt-collectpoints
  slicer-igt-createmodels
  slicer-igt-fiducialregistrationwizard
  slicer-igt-landmarkdetection
  slicer-igt-pathexplorer
  slicer-igt-pivotcalibration
  slicer-igt-transformprocessor
  slicer-igt-ultrasoundsnapshots
  slicer-igt-volumereslicedriver
  slicer-igt-watchdog
  slicer-igt-volumereconstruction
  slicer-igt-fiducialstomodelregistration
  slicer-igt-guidelet
  slicer-igt-modelregistration
  slicer-igt-sequencereplay
  slicer-igt-texturemodel
  slicer-igt-viewpoint)

;; Deprecated names; see doc/adr/0002-package-names.md.
(define-public slicer-igt
  (deprecated-package "slicer-igt" slicer-igt-5.12))

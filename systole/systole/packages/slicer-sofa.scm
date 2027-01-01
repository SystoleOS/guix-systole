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
;;; SlicerSOFA — a 3D Slicer extension that integrates the SOFA Framework
;;; for biomechanical simulation.  Built from the preview branch of
;;; https://github.com/Slicer/SlicerSOFA (identical to main once
;;; Slicer/SlicerSOFA#83 is merged; the ExtensionsIndex builds Slicer 5.12
;;; and Preview from it) against slicer-5.12 and sofa-framework v26.06
;;; (from (systole packages sofa)).
;;;
;;; All four modules are scripted (Python):
;;;   SlicerSofa, SoftTissueSimulation, SparseGridSimulation, SOFASceneLoader
;;;
;;; Code:

(define-module (systole packages slicer-sofa)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system cmake)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (gnu packages python)
  #:use-module (systole packages)
  #:use-module (systole packages slicer-5-12)
  #:use-module (systole packages slicer-project)
  #:use-module (systole packages sofa))

(define-public slicer-sofa-5.12
  (let ((commit "7f086b160704a62298f731f11a3ebcce8a023f19")
        (revision "0"))
    (make-slicer-extension
     #:name "slicer-sofa-5.12"
     #:version (git-version "26.06.00" revision commit)
     #:source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Slicer/SlicerSOFA")
             (commit commit)))
       (file-name (git-file-name "slicer-sofa" commit))
       (sha256
        (base32 "10mppsvg72hwfs4j05zvhnal6rcfh6nc4hrs8fkrk80yxh08h13n"))
       ;; Use the SOFA located by SOFA_ROOT (set by sofa-framework's search
       ;; path) rather than one inside the extension.
       (patches
        (search-patches
         "0001-ENH-Use-the-SOFA-located-by-SOFA_ROOT-when-set.patch")))
     #:slicer slicer-5.12
     #:slicer-version "5.12"
     ;; SOFA is the sofa-framework package, not built by the extension.
     #:configure-flags #~(list "-DSlicerSOFA_SUPERBUILD=OFF")
     ;; Its modules do not load without Sequences, and take their sample data
     ;; from SampleData.
     #:propagated-inputs (list sofa-framework
                               slicer-sampledata-5.12
                               slicer-sequences-5.12)
     #:synopsis "3D Slicer extension for SOFA biomechanical simulation"
     #:description
     "SlicerSOFA integrates the SOFA Framework (Simulation Open Framework
Architecture) into 3D Slicer, enabling real-time biomechanical simulation
for surgical planning, medical training, and biomedical research.

This package builds four scripted modules from the preview branch:
@code{SlicerSofa} (core bridge), @code{SoftTissueSimulation},
@code{SparseGridSimulation}, and @code{SOFASceneLoader}."
     #:home-page "https://github.com/Slicer/SlicerSOFA"
     #:license license:expat)))

;; Deprecated names; see doc/adr/0002-package-names.md.
(define-public slicer-sofa
  (deprecated-package "slicer-sofa" slicer-sofa-5.12))

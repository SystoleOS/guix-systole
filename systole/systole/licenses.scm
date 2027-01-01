;;
;; Copyright @ 2025 Oslo University Hospital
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

(define-module (systole licenses)
  #:export (slul
            cisst-license
            slicer-license
            plus-license
            jensen-noncommercial
            openhaptics-eula
            3ds-touch-driver-eula))

;; Guix does not export the license record constructor.
(define license (@@ (guix licenses) license))

(define slul
  (license "Simple Library Usage License"
           "https://svn.code.sf.net/p/teem/code/teem/trunk/LICENSE.txt"
           "A simple permissive license for library usage."))

;; The CISST Software License 1.0 (JHU): BSD-like, but with its own
;; attribution and endorsement clauses, so it is declared as such rather
;; than approximated by bsd-3.  The URL is pinned to the commit that added
;; the v1.0 text (the file has not changed since), not to a moving branch.
(define cisst-license
  (license "CISST Software License 1.0"
           "https://github.com/jhu-cisst/cisst/blob/26e85b883ac489c868f4ab01c200f29f7eb3682b/license.txt"
           "BSD-like licence of the JHU cisst libraries."))

;; The licence of 3D Slicer (Brigham and Women's Hospital), also used by
;; SlicerExecutionModel, vtkAddon and SlicerOpenIGTLink.  It is BSD-like, but
;; its Part B must accompany every copy, binaries included, and it has terms
;; of its own, so it is not declared as bsd-3.  The URL is pinned to the
;; commit of Slicer 5.12.4.
(define slicer-license
  (license "3D Slicer Contribution and Software License Agreement 1.0"
           "https://github.com/Slicer/Slicer/blob/4e21c19d8360242d88d6ca2490bf52400441b8e1/License.txt"
           "BSD-like licence of 3D Slicer, with terms of its own."))

;; The licence of PlusLib (Queen's University), modelled on that of Slicer.
(define plus-license
  (license "Plus Contribution and Software License Agreement 1.0"
           "https://github.com/PlusToolkit/PlusLib/blob/0c75fc06b030540ff304cefe584e58cc4c0e5c2d/License.txt"
           "BSD-like licence of the Plus toolkit, with terms of its own."))

;; The terms of one file of PlusLib, vtkPlusUsScanConvertCurvilinear.cxx: it
;; derives from fast_int_uint32.c by Joergen Arendt Jensen, who allowed its
;; inclusion and distribution "on non-commercial terms" only (the permission is
;; quoted at the top of the file).  tests/packages/check-nonfree.scm recognizes
;; the "Nonfree" at the start of the name: a package with this licence, and
;; every package that depends on one, must be non-substitutable.
(define jensen-noncommercial
  (license "Nonfree: ultrasound scan conversion by J. A. Jensen, non-commercial terms"
           "https://github.com/PlusToolkit/PlusLib/blob/0c75fc06b030540ff304cefe584e58cc4c0e5c2d/src/PlusImageProcessing/vtkPlusUsScanConvertCurvilinear.cxx"
           "May be included and distributed on non-commercial terms only."))

;; 3D Systems proprietary EULA that ships with OpenHaptics 3.4 Developer
;; Edition and the Touch device driver.  The SDK and driver are freely
;; downloadable from 3D Systems' public S3 bucket but may only be used
;; under the terms printed in their respective README_INSTALL files.
;; These packages are non-free; they are provided in this channel to
;; make the JHU sawSensablePhantom stack buildable against the 3D
;; Systems Touch haptic device.
;;
;; "Freely downloadable" is not "redistributable": both EULAs forbid
;; copying and distribution.  Every package carrying either licence, or
;; holding the SDK or driver in its output, must be non-substitutable
;; (#:substitutable? #f, or nonsubstitutable-trivial-build-system from
;; (systole build-system nonfree)).
(define openhaptics-eula
  (license "OpenHaptics Developer Edition EULA"
           "https://www.3dsystems.com/software/openhaptics-developer-license"
           "3D Systems proprietary license for the OpenHaptics SDK."))

(define 3ds-touch-driver-eula
  (license "3D Systems Touch Device Driver EULA"
           "https://www.3dsystems.com/haptics-devices/touch"
           "3D Systems proprietary license for the Touch USB driver."))

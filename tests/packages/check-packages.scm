;;; GNU Systole
;;; Copyright © 2026 Rafael Palomar <rafael.palomar@ous-research.no>
;;;
;;; This file is part of GNU Systole.
;;;
;;; GNU Systole is free software; you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 3 of the License, or (at
;;; your option) any later version.
;;;
;;; GNU Systole is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with GNU Systole.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;;;
;;; Channel sanity check, run in script mode so that failures propagate
;;; as a non-zero exit status (heredoc REPL sessions swallow errors):
;;;
;;;   guix repl -L systole -- tests/packages/check-packages.scm
;;;
;;; Three passes:
;;;   1. Discover every module under systole/ and load it.
;;;   2. Walk each module's public interface and touch every exported
;;;      package (name + version) so malformed definitions surface.
;;;   3. Verify a curated list of load-bearing public names still
;;;      exists -- the channel's API contract with its users.
;;;
;;; Code:

(use-modules (guix packages)
             (guix diagnostics)
             (guix gexp)
             (ice-9 ftw)
             (ice-9 format)
             (srfi srfi-1))

(define failures 0)

(define (fail! fmt . args)
  (set! failures (+ failures 1))
  (format #t "  ✗ ~a~%" (apply format #f fmt args)))

(define script-dir
  (dirname (canonicalize-path (car (command-line)))))

(define channel-root
  ;; tests/packages/ -> repo root -> systole/ (the channel load-path root).
  (canonicalize-path (string-append script-dir "/../../systole")))

(define (file->module-name relative)
  ;; "systole/packages/vtk.scm" -> (systole packages vtk)
  (map string->symbol
       (string-split (string-drop-right relative 4) #\/)))

(define modules
  (let ((names '()))
    (ftw channel-root
         (lambda (filename statinfo flag)
           (when (and (eq? flag 'regular)
                      (string-suffix? ".scm" filename))
             (set! names
                   (cons (file->module-name
                          (string-drop filename
                                       (+ 1 (string-length channel-root))))
                         names)))
           #t))
    (sort names (lambda (a b)
                  (string<? (object->string a) (object->string b))))))

(format #t "Loading ~a modules from ~a...~%" (length modules) channel-root)

(define interfaces
  (filter-map
   (lambda (mod)
     (catch #t
       (lambda ()
         (let ((iface (resolve-interface mod)))
           (format #t "  ✓ ~s~%" mod)
           (cons mod iface)))
       (lambda (key . args)
         (fail! "module ~s failed to load: ~s ~s" mod key args)
         #f)))
   modules))

(format #t "~%Checking exported packages...~%")

(define package-count 0)

(for-each
 (lambda (mod+iface)
   (module-for-each
    (lambda (sym var)
      (let ((val (and (variable-bound? var) (variable-ref var))))
        (when (package? val)
          (set! package-count (+ package-count 1))
          (catch #t
            (lambda ()
              (package-name val)
              (package-version val)
              ;; local-file patches resolve lazily, so a missing file
              ;; only explodes at derivation time -- stat them here.
              ;; (Caught for real once: a 5.12 patch reference whose
              ;; file kept its 5.10 name.)
              (let ((source (package-source val)))
                (when (origin? source)
                  (for-each
                   (lambda (patch)
                     (when (local-file? patch)
                       (let ((path (local-file-absolute-file-name patch)))
                         (unless (file-exists? path)
                           (fail! "package ~a in ~s references missing patch ~a"
                                  sym (car mod+iface) path)))))
                   (origin-patches source)))))
            (lambda (key . args)
              (fail! "package ~a in ~s is malformed: ~s ~s"
                     sym (car mod+iface) key args))))))
    (cdr mod+iface)))
 interfaces)

(format #t "  ~a exported packages OK~%" package-count)

(format #t "~%Checking API contract (load-bearing public names)...~%")

;; Renaming or unexporting any of these breaks channel users; the
;; discovery sweep above cannot catch that, so pin them explicitly.
(define %required-exports
  '(((systole packages slicer)
     slicer-5.8 slicer-all-5.8 slicer-5.10 slicer-all-5.10
     slicer-5.12 slicer-all-5.12 slicer-bundle-5.12 slicer-preview)
    ((systole packages vtk) vtk-for-slicer-5.12 vtk-slicer-9.6 vtk-slicer vtkaddon)
    ((systole packages itk) itk-for-slicer-5.12 itk-slicer-5.4.6 itk-slicer)
    ((systole packages ctk) ctk ctkapplauncher)
    ((systole packages teem) teem-for-slicer teem-slicer)
    ((systole packages maths) netcdf-for-slicer netcdf-slicer)
    ((systole packages libarchive) libarchive-for-slicer libarchive-slicer)
    ((systole packages qrestapi) qrestapi)
    ((systole packages openigtlink) openigtlink openigtlinkio
     slicer-openigtlink-5.12 slicer-openigtlink)
    ((systole packages igsio) igsio slicer-igsio-5.12 slicer-igsio)
    ((systole packages plustoolkit) pluslib plusapp)
    ((systole packages slicer-igt) slicer-igt-5.12 slicer-igt)
    ((systole packages slicer-liver) slicer-liver-5.12 slicer-liver)
    ((systole packages slicer-sofa) slicer-sofa-5.12 slicer-sofa)
    ((systole packages slicer-ros2) slicer-ros2-jazzy-5.12 slicer-ros2-module-jazzy)
    ((systole packages sofa) sofa-framework)
    ((systole packages grub-themes) systole-grub-theme)
    ((systole packages ros2-helpers)
     python-catkin-pkg python-osrf-pycommon eclipse-cyclonedds
     console-bridge urdfdom-headers urdfdom)
    ((systole packages ros2 jazzy) ros-jazzy)
    ((systole packages openbridge)
     openbridge-webcomponents-2.0 openbridge-webcomponents-vue-2.0
     openbridge-webcomponents-2.1 openbridge-webcomponents-vue-2.1)
    ((systole packages emscripten) emscripten)
    ((systole packages pyodide) pyodide-prebuilt pyodide-xbuildenv-prebuilt)))

(for-each
 (lambda (spec)
   (let* ((mod (car spec))
          (syms (cdr spec))
          (entry (assoc mod interfaces)))
     (if entry
         (for-each
          (lambda (sym)
            (if (module-variable (cdr entry) sym)
                (format #t "  ✓ ~a (~s)~%" sym mod)
                (fail! "~a is no longer exported from ~s" sym mod)))
          syms)
         (fail! "required module ~s did not load" mod))))
 %required-exports)

(format #t "~%Checking deprecated names...~%")

;; A deprecated name points directly to the current package: users get one
;; warning, and removing an old name cannot break another one.
(for-each
 (lambda (mod+iface)
   (module-for-each
    (lambda (sym var)
      (let* ((val (and (variable-bound? var) (variable-ref var)))
             (new (and (package? val) (package-superseded val))))
        (when (and new (package-superseded new))
          (fail! "deprecated name ~a points to the deprecated name ~a"
                 sym (package-name new)))
        ;; A package that inherits from a deprecated name is itself deprecated,
        ;; and Guix installs the package it points to instead.  deprecated-package
        ;; makes the real ones, so these have their location in Guix.
        (when (and new
                   (package-location val)
                   (string-contains (location-file (package-location val))
                                    "systole/packages/"))
          (fail! "package ~a inherits from a deprecated name; use ~a"
                 sym (package-name new)))))
    (cdr mod+iface)))
 interfaces)

(format #t "~%Checking the dependencies of slicer-preview...~%")

;; with-preview-dependencies replaces packages by name; a name that matches
;; nothing would leave the preview on the library of Slicer 5.12.
(let* ((iface (assoc-ref interfaces '(systole packages slicer-preview)))
       (names (map package-name
                   (package-closure
                    (list (module-ref iface 'slicer-preview))))))
  (for-each
   (lambda (library)
     (when (member (string-append library "-5.12") names)
       (fail! "slicer-preview depends on ~a-5.12" library))
     (unless (member (string-append library "-preview") names)
       (fail! "slicer-preview does not depend on ~a-preview" library)))
   '("vtk-for-slicer" "itk-for-slicer" "ctk-for-slicer"
     "pythonqt-commontk-for-slicer")))

(format #t "~%~a~%"
        (if (zero? failures)
            "All checks passed."
            (format #f "~a check(s) FAILED." failures)))

(exit (if (zero? failures) 0 1))

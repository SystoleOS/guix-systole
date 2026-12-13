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

(define-module (systole packages slicer-applications)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix build-system trivial)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (systole packages python-xyz)
  #:use-module (systole packages slicer-5-12)
  #:export (make-slicer-application))

;;; Commentary:
;;;
;;; A Slicer application is a package that composes a profile around an
;;; installed Slicer, without rebuilding it:
;;;
;;;   1. it propagates a chosen set of Slicer modules, and numpy, which the
;;;      Python startup of Slicer needs;
;;;   2. it installs bin/<name>, which starts Slicer with only those modules
;;;      (SLICER_ADDITIONAL_MODULE_PATHS) and with the application's startup
;;;      file (SLICERRC);
;;;   3. the startup file, share/slicer-applications/<name>/slicerrc.py,
;;;      applies the application's Qt stylesheet and runs its init script.
;;;
;;; SLICERRC is Slicer's own way to name the startup file (see
;;; getSlicerRCFileName in slicerqt.py); the launcher sets it unless the
;;; environment already does.
;;;
;;; Code:

(define (module-transitive-packages modules)
  "Return MODULES and every package they propagate, transitively."
  (let loop ((frontier modules) (visited '()))
    (if (null? frontier)
        (reverse visited)
        (let* ((pkg (car frontier))
               (rest (cdr frontier))
               (new (filter (lambda (p)
                              (and (package? p)
                                   (not (memq p visited))
                                   (not (memq p rest))))
                            (map (match-lambda
                                   ((? package? p) p)
                                   ((_ p . _) p)
                                   (_ #f))
                                 (package-propagated-inputs pkg)))))
          (loop (append rest new) (cons pkg visited))))))

(define* (make-slicer-application
          #:key
          name
          version
          synopsis
          description
          (slicer slicer-5.12)
          (modules '())
          (extra-inputs '())
          (stylesheet #f)
          (init-script #f))
  "Return a package for the Slicer application NAME: it propagates SLICER,
numpy, MODULES and EXTRA-INPUTS and installs bin/NAME, which starts SLICER
with only MODULES (and what they propagate) and with a startup file that
applies STYLESHEET (a Qt stylesheet, file-like) and runs INIT-SCRIPT (a Python
script, file-like) when given."
  (let* ((layout (string-append "/lib/Slicer-"
                                (version-major+minor (package-version slicer))))
         (module-dirs
          (append-map (lambda (pkg)
                        (map (lambda (dir)
                               (file-append pkg layout "/" dir))
                             '("qt-loadable-modules" "qt-scripted-modules"
                               "cli-modules")))
                      (module-transitive-packages modules)))
         (app-dir (string-append "/share/slicer-applications/" name)))
    (package
      (name name)
      (version version)
      (source #f)
      (build-system trivial-build-system)
      (arguments
       (list
        #:modules '((guix build utils))
        #:builder
        #~(begin
            (use-modules (guix build utils))
            (let ((bin (string-append #$output "/bin"))
                  (app (string-append #$output #$app-dir)))
              (mkdir-p bin)
              (mkdir-p app)
              #$@(if stylesheet
                     (list #~(copy-file #$stylesheet
                                        (string-append app "/style.qss")))
                     '())
              #$@(if init-script
                     (list #~(copy-file #$init-script
                                        (string-append app "/init.py")))
                     '())
              ;; The startup file.
              (call-with-output-file (string-append app "/slicerrc.py")
                (lambda (port)
                  (format port "# Startup file of ~a, run by Slicer.~%" #$name)
                  (display "import os, runpy\nimport slicer\n" port)
                  (format port "app_dir = ~s~%" app)
                  #$@(if stylesheet
                         (list #~(display "\
with open(os.path.join(app_dir, \"style.qss\")) as f:
    slicer.app.setStyleSheet(f.read())
" port))
                         '())
                  #$@(if init-script
                         (list #~(display "\
runpy.run_path(os.path.join(app_dir, \"init.py\"), run_name=\"__main__\")
" port))
                         '())))
              ;; The launcher.
              (let ((launcher (string-append bin "/" #$name))
                    (dirs (filter file-exists? (list #$@module-dirs))))
                (call-with-output-file launcher
                  (lambda (port)
                    (format port "#!/bin/sh~%# ~a: Slicer application launcher~%"
                            #$name)
                    (unless (null? dirs)
                      (format port "SLICER_ADDITIONAL_MODULE_PATHS=~a~%\
export SLICER_ADDITIONAL_MODULE_PATHS~%"
                              (string-join dirs ":")))
                    (format port ": \"${SLICERRC:=~a/slicerrc.py}\"~%\
export SLICERRC~%" app)
                    (format port "exec ~a/bin/Slicer \"$@\"~%" #$slicer)))
                (chmod launcher #o755))))))
      (propagated-inputs
       (append (list slicer python-numpy-3.12) modules extra-inputs))
      (synopsis synopsis)
      (description description)
      (home-page (package-home-page slicer))
      (license (package-license slicer)))))

;;;
;;; Example Slicer application: demonstrates the factory and serves as an
;;; integration test.
;;;

(define-public slicer-example-application
  (make-slicer-application
   #:name "slicer-example-application"
   #:version "0.2"
   #:synopsis "Example SystoleOS Slicer application with a clinical dark theme"
   #:description
   "Demonstration of the @code{make-slicer-application} factory: 3D Slicer
5.12 with the Volumes and Markups modules only, a clinical dark-blue Qt
stylesheet and an application-specific Python init script run at startup.
Use it as a starting template for SystoleOS Slicer applications."
   #:modules (list slicer-volumes-5.12 slicer-markups-5.12)
   #:stylesheet (local-file "slicer-applications/example/style.qss")
   #:init-script (local-file "slicer-applications/example/init.py")))

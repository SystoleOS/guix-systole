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
;;; The 'guix slicer-import' command.  Guix looks for commands it does not
;;; have in the guix/extensions directory of the channels, so 'guix pull' with
;;; this channel is all it takes to have it.
;;;
;;; Code:

(define-module (guix extensions slicer-import)
  ;; First, as it puts $GUIX_PACKAGE_PATH on the load path.
  #:use-module (gnu packages)
  #:use-module (guix scripts)
  #:use-module (guix ui)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-37)
  #:use-module (systole import slicer)
  #:export (guix-slicer-import))

(define (show-help)
  (display (G_ "Usage: guix slicer-import [OPTION]... NAME
Print a draft package definition for the 3D Slicer extension NAME, as it is
named in the Slicer ExtensionsIndex, with a report of what to check.\n"))
  (display (G_ "
      --series=SERIES    package it for SERIES of Slicer: 5.12 (default) or
                         preview"))
  (newline)
  (display (G_ "
  -h, --help             display this help and exit"))
  (display (G_ "
  -V, --version          display version information and exit"))
  (newline))

(define %options
  (list (option '(#\h "help") #f #f
                (lambda args
                  (show-help)
                  (exit 0)))
        (option '(#\V "version") #f #f
                (lambda args
                  (show-version-and-exit "guix slicer-import")))
        (option '("series") #t #f
                (lambda (opt name arg result)
                  (alist-cons 'series arg
                              (alist-delete 'series result))))))

(define-command (guix-slicer-import . args)
  (category extension)
  (synopsis "draft a package definition for a 3D Slicer extension")

  (with-error-handling
    (let ((opts (parse-command-line args %options '(((series . "5.12")))
                                    #:build-options? #f)))
      (match (filter-map (match-lambda
                           (('argument . name) name)
                           (_ #f))
                         opts)
        ((name)
         (leave-on-EPIPE
          (display (import-slicer-extension
                    name #:series (assoc-ref opts 'series)))))
        (()
         (leave (G_ "missing extension name~%")))
        (_
         (leave (G_ "too many arguments~%")))))))

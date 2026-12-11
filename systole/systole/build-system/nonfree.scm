;;; GNU Guix --- Functional package management for GNU
;;; Copyright © 2026 Rafael Palomar <rafael.palomar@ous-research.no>
;;;
;;; This file is NOT part of GNU Guix.
;;;
;;; This program is free software: you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by the Free
;;; Software Foundation, either version 3 of the License, or (at your option)
;;; any later version.
;;;
;;; This program is distributed in the hope that it will be useful, but WITHOUT
;;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
;;; more details.
;;;
;;; You should have received a copy of the GNU General Public License along
;;; with this program.  If not, see <https://www.gnu.org/licenses/>.

(define-module (systole build-system nonfree)
  #:use-module (guix base32)
  #:use-module (guix build-system)
  #:use-module (guix build-system trivial)
  #:use-module (guix gexp)
  #:use-module (guix monads)
  #:use-module (guix packages)
  #:use-module (guix store)
  #:export (nonsubstitutable-trivial-build-system
            manual-download))

;;; Commentary:
;;;
;;; Packages whose licence forbids redistribution (the OpenHaptics SDK and
;;; the Touch driver EULAs, and anything whose output contains them) must be
;;; marked non-substitutable, so that no build farm or `guix publish' instance
;;; offers them as substitutes.  The usual way is `#:substitutable? #f' in the
;;; package arguments, but `trivial-build-system' does not accept that keyword
;;; (its lowering procedure rejects unknown keys).
;;;
;;; `nonsubstitutable-trivial-build-system' is `trivial-build-system' with the
;;; resulting derivation marked non-substitutable.  Its arguments are exactly
;;; those of `trivial-build-system'.  Cross-compilation is not supported: the
;;; packages that use it repackage prebuilt x86_64 binaries.
;;;
;;; `manual-download' is an origin method for sources behind a click-through
;;; licence or registration, which Guix cannot fetch.  The origin's URI names
;;; the page to download from; its file name and hash pin the file.  A file
;;; added with `guix download file:///path/to/FILE' (same name, same hash)
;;; lands at the very store path the origin expects, so it is used as is.
;;; Only when it is missing does the derivation build, and then it fails at
;;; once with instructions instead of fetching an HTML page and reporting a
;;; hash mismatch.
;;;
;;; Code:

(define* (manual-download url hash-algo hash
                          #:optional name
                          #:key (system (%current-system))
                          (guile (default-guile)))
  "Return a fixed-output derivation for the licence-gated file NAME with
HASH; it is never fetched: building it reports where to download the file
(URL) and how to add it to the store."
  (let ((name (or name (basename url))))
    (mlet %store-monad ((guile (package->derivation guile system)))
      (gexp->derivation
       name
       #~(begin
           ;; Never produced, but naming it gives the derivation its
           ;; fixed output (gexp->derivation infers outputs from uses).
           #$output
           (format (current-error-port) "
~a cannot be downloaded automatically: it sits behind a licence agreement.
Download it from
  ~a
accept the licence, and add the file to the store:
  guix download file:///path/to/~a
then build again.  The file must be unmodified (hash ~a).~%~%"
                   #$name #$url #$name
                   #$(bytevector->nix-base32-string hash))
           (exit 1))
       #:system system
       #:hash-algo hash-algo
       #:hash hash
       #:recursive? #f
       #:local-build? #t
       ;; Never ask a substitute server for it.
       #:substitutable? #f
       #:guile-for-build guile))))

(define* (nonsubstitutable-trivial-build name inputs
                                         #:key
                                         outputs guile
                                         system builder (modules '())
                                         search-paths allowed-references)
  "Like the trivial build system's build procedure, but return a derivation
that is never substituted."
  (mlet %store-monad ((guile (package->derivation (or guile (default-guile))
                                                  system #:graft? #f))
                      (builder -> (if (pair? builder)
                                      (sexp->gexp builder)
                                      builder)))
    (gexp->derivation name (with-build-variables inputs outputs builder)
                      #:system system
                      #:target #f
                      #:graft? #f
                      #:modules modules
                      #:allowed-references allowed-references
                      #:guile-for-build guile
                      #:substitutable? #f)))

(define (lower* name . args)
  (let ((base (apply (build-system-lower trivial-build-system) name args)))
    (when (bag-target base)
      (error "nonsubstitutable-trivial-build-system: cross-compilation is \
not supported" name))
    (bag
      (inherit base)
      (build nonsubstitutable-trivial-build))))

(define nonsubstitutable-trivial-build-system
  (build-system
    (name 'nonsubstitutable-trivial)
    (description
     "Trivial build system whose derivations are never substituted, for
packages whose licence forbids redistribution")
    (lower lower*)))

;;; nonfree.scm ends here

;;; GNU Systole
;;; Copyright © 2026 Rafael Palomar <rafael.palomar@ous-research.no>
;;;
;;; This program is free software: you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;;
;;; The Systole live ISO, the boot medium for scripts/systole-anywhere.
;;; This is the stock Guix installation-os with four changes:
;;;
;;;   - the nonguix kernel and firmware, so that real hardware has a
;;;     network;
;;;   - sshd starts at boot, root logs in with key only, and only the
;;;     AUTHORIZED-KEYS can log in;
;;;   - the Guix daemon trusts ARCHIVE-KEYS (the deployers' guix archive
;;;     public keys), so a deployer can push a prebuilt system closure;
;;;   - when CHANNELS-FILE is given, the ISO's guix is built from exactly
;;;     those channels, so `guix system init' on the target computes the
;;;     same derivations as the deployer (no time-machine on the target).
;;;
;;; The ISO holds public keys only.  It deliberately does NOT use the
;;; vendored Systole installer: tty1 runs the upstream Guix installer
;;; unchanged, for anyone who wants an interactive install.
;;;
;;; Code:

(define-module (os live)
  #:use-module (gnu)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services ssh)
  #:use-module (gnu system install)
  #:use-module (gnu system linux-initrd)
  #:use-module (gnu packages disk)
  #:use-module (gnu packages linux)
  #:use-module (guix gexp)
  #:use-module (guix channels)
  #:use-module (guix ui)
  #:use-module (systole transformations)
  #:use-module (srfi srfi-1)
  #:export (systole-live-os))

(define %motd   ; /etc/systole-live
  "\
Systole live system (for systole-anywhere).

  Address of this machine:   ip -4 -brief addr
  SSH host key fingerprint:  ssh-keygen -lf /etc/ssh/ssh_host_ed25519_key.pub

Install from the deployer with:
  scripts/systole-anywhere --target root@<address> --machine ... --disk ...

tty1 runs the upstream Guix installer for interactive installs.
")

(define (key-file name content)
  (plain-file name (string-append (string-trim-right content) "\n")))

(define* (systole-live-os #:key
                          (authorized-keys '())
                          (archive-keys '())
                          (channels-file #f))
  "Return the Systole live operating-system.  AUTHORIZED-KEYS is a list of
SSH public key strings allowed to log in as root.  ARCHIVE-KEYS is a list of
guix archive public keys, as (public-key ...) strings, that the daemon
trusts.  CHANNELS-FILE, when given, pins the guix shipped in the image."
  (when (null? authorized-keys)
    (leave (G_ "systole-live-os: no authorized SSH keys; nobody could log in~%")))
  (let* ((channels (and channels-file
                        (load* channels-file
                               (make-user-module '((guix channels))))))
         (ssh-keys (plain-file "systole-live-authorized-keys"
                               (string-join (map string-trim-right
                                                 authorized-keys)
                                            "\n" 'suffix)))
         (archive-key-files
          (map (lambda (key n)
                 (key-file (string-append "deployer-" (number->string n)
                                          ".pub")
                           key))
               archive-keys
               (iota (length archive-keys))))
         (base
          (operating-system
            (inherit installation-os)
            (label "Systole live")
            (packages
             (append (list gptfdisk dosfstools e2fsprogs)
                     (operating-system-packages installation-os)))
            (services
             (append
              (list (simple-service 'systole-live-files etc-service-type
                                    ;; Marker checked by systole-anywhere
                                    ;; before it touches any disk; also the
                                    ;; operator's cheat sheet (cat it on tty2).
                                    `(("systole-live" ,(plain-file "systole-live"
                                                                   %motd)))))
              (modify-services (operating-system-user-services installation-os)
                (openssh-service-type
                 config => (openssh-configuration
                            (inherit config)
                            (permit-root-login 'prohibit-password)
                            (password-authentication? #f)
                            (authorized-keys `(("root" ,ssh-keys)))
                            (%auto-start? #t)))
                (guix-service-type
                 config => (guix-configuration
                            (inherit config)
                            (authorized-keys
                             (append archive-key-files
                                     (guix-configuration-authorized-keys
                                      config)))))))))))
    ((compose (systole-transformation-guix #:guix-source? (and channels #t)
                                           #:community-substitutes? #t
                                           #:channels channels)
              ;; FIXME: 'microcode-initrd' results in an unbootable live
              ;; system (same as in (os install)).
              (systole-transformation-linux #:initrd base-initrd))
     base)))

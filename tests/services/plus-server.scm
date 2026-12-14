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
;;; VM test of plus-server-service-type with a simulated device set: a
;;; recorded ultrasound and tracker sequence replayed by PlusServer and
;;; broadcast over OpenIGTLink.
;;;
;;; Code:

(define-module (tests services plus-server)
  #:use-module (gnu tests)
  #:use-module (gnu system)
  #:use-module (gnu system vm)
  #:use-module (gnu services)
  #:use-module (gnu services base)      ; static networking
  #:use-module (guix gexp)
  #:use-module (guix monads)
  #:use-module (guix store)
  #:use-module (systole packages plustoolkit)
  #:use-module (systole services plus-server-service)
  #:export (%test-plus-server))

(define %sim-config-directory
  (file-append pluslibdata "/share/PlusLib-2.9/ConfigFiles/"))

(define %plus-server-os
  (simple-operating-system
   (service static-networking-service-type
            (list %qemu-static-networking))
   (service plus-server-service-type
            (list (plus-server-configuration
                   (name "sim")
                   (device-set
                    (file-append %sim-config-directory
                                 "PlusDeviceSet_Server_Sim_NwirePhantom.xml")))))))

(define (run-plus-server-test)
  (define vm
    (virtual-machine
     (operating-system
      (marionette-operating-system
       %plus-server-os
       #:imported-modules '((gnu services herd)
                            (guix combinators))))
     (memory-size 2048)))

  (define test
    (with-imported-modules '((gnu build marionette))
      #~(begin
          (use-modules (gnu build marionette)
                       (srfi srfi-64))

          (define marionette
            (make-marionette (list #$vm)))

          (define sim-3d
            #$(file-append %sim-config-directory
                           "PlusDeviceSet_Server_Sim_3d.xml"))

          (define (herd . args)
            ;; Run herd in the VM; return its exit status and output.
            (marionette-eval
             `(begin
                (use-modules (ice-9 popen) (ice-9 textual-ports))
                (let* ((pipe (open-pipe
                              ,(string-append
                                "/run/current-system/profile/bin/timeout 120 "
                                (string-join
                                 (cons "/run/current-system/profile/bin/herd"
                                       args))
                                " 2>&1")
                              OPEN_READ))
                       (output (get-string-all pipe)))
                  (cons (status:exit-val (close-pipe pipe)) output)))
             marionette))

          (define (show-file file)
            ;; Copy FILE from the VM to the build log, for diagnosis.
            (format #t "--- ~a:~%~a~%---~%" file
                    (marionette-eval
                     `(begin
                        (use-modules (ice-9 textual-ports))
                        (if (file-exists? ,file)
                            (call-with-input-file ,file get-string-all)
                            "(missing)"))
                     marionette)))

          (define (show-state)
            (format #t "~a~%" (cdr (herd "status" "plus-server-sim")))
            (show-file "/var/log/plus-server-sim.log"))

          (test-runner-current (system-test-runner #$output))
          (test-begin "plus-server")

          (test-assert "service running"
            (zero? (car (herd "start" "plus-server-sim"))))

          (show-state)

          (test-assert "settings installed for the service account"
            (marionette-eval
             '(let ((file "/var/lib/plus-server/sim/config/PlusToolkit/PlusConfig.xml"))
                (and (file-exists? file)
                     (= (stat:uid (stat file))
                        (passwd:uid (getpw "plus")))))
             marionette))

          (test-assert "OpenIGTLink port open"
            (wait-for-tcp-port 18944 marionette #:timeout 120))

          (show-state)

          ;; An OpenIGTLink message starts with a 58-byte header: a 2-byte
          ;; version, then the 12-byte message type.
          (test-assert "sends OpenIGTLink messages"
            (let ((type
             (marionette-eval
              '(begin
                 (use-modules (rnrs bytevectors) (rnrs io ports) (srfi srfi-1))
                 (let ((sock (socket AF_INET SOCK_STREAM 0)))
                   (connect sock AF_INET INADDR_LOOPBACK 18944)
                   (if (null? (car (select (list sock) '() '() 60)))
                       (begin (close sock) 'timeout)
                       (let ((header (get-bytevector-n sock 58)))
                         (close sock)
                         (list->string
                          (map integer->char
                               (take-while (negate zero?)
                                           (take (drop (bytevector->u8-list
                                                        header)
                                                       2)
                                                 12))))))))
              marionette)))
              (format #t "received OpenIGTLink message type: ~s~%" type)
              (member type '("IMAGE" "TRANSFORM" "STATUS"))))

          (test-assert "restarts with another device set"
            (let ((result (herd "restart" "plus-server-sim" sim-3d)))
              (and (zero? (car result))
                   (wait-for-tcp-port 18944 marionette #:timeout 120))))

          (test-assert "configuration action reports the running device set"
            (let ((output (cdr (herd "configuration" "plus-server-sim"))))
              (and (string-contains output
                                    (string-append "Device set: " sim-3d))
                   (string-contains output "Configured device set:"))))

          ;; 'restart' reports success whatever 'start' returns, so check
          ;; the refusal with 'start'.
          (test-assert "refuses a missing device set"
            (and (zero? (car (herd "stop" "plus-server-sim")))
                 (not (zero? (car (herd "start" "plus-server-sim"
                                        "/nonexistent.xml"))))))

          (test-assert "starts with the configured device set again"
            (and (zero? (car (herd "start" "plus-server-sim")))
                 (wait-for-tcp-port 18944 marionette #:timeout 120)
                 (not (string-contains
                       (cdr (herd "configuration" "plus-server-sim"))
                       "Configured device set:"))))

          (test-assert "stops cleanly on SIGINT"
            (marionette-eval
             '(begin
                (use-modules (ice-9 textual-ports))
                (system* "/run/current-system/profile/bin/timeout" "60"
                         "/run/current-system/profile/bin/herd"
                         "stop" "plus-server-sim")
                (string-contains
                 (call-with-input-file "/var/log/plus-server-sim.log"
                   get-string-all)
                 "Shutdown successful."))
             marionette))

          (show-state)
          (test-end))))

  (gexp->derivation "plus-server-test" test))

(define %test-plus-server
  (system-test
   (name "plus-server")
   (description "Run PlusServer with a simulated device set and receive
OpenIGTLink messages from it.")
   (value (run-plus-server-test))))

;;; plus-server.scm ends here

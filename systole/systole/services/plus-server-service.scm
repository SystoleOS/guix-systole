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
;;; Run PlusServer (PlusToolkit) as Shepherd services: each instance reads
;;; one device-set configuration, acquires from its devices and broadcasts
;;; the data over OpenIGTLink.
;;;
;;; Code:

(define-module (systole services plus-server-service)
  #:use-module (gnu packages admin)       ; shadow
  #:use-module (gnu services)
  #:use-module (gnu services shepherd)
  #:use-module (gnu system shadow)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:use-module (srfi srfi-1)
  #:use-module (systole packages plustoolkit)
  #:export (plus-server-configuration
            plus-server-configuration?
            plus-server-configuration-name
            plus-server-configuration-device-set
            plus-server-service-type))

(define-record-type* <plus-server-configuration>
  plus-server-configuration make-plus-server-configuration
  plus-server-configuration?
  ;; Names the Shepherd service (plus-server-NAME) and the state directory.
  (name         plus-server-configuration-name
                (default "default"))
  ;; The device-set configuration file: a file-like object or a file name.
  (device-set   plus-server-configuration-device-set)
  (package      plus-server-configuration-package
                (default pluslib))
  ;; Directory where relative SequenceFile names of SavedDataSource devices
  ;; are looked up.
  (image-directory plus-server-configuration-image-directory
                   (default (file-append pluslibdata
                                         "/share/PlusLib-2.9/TestImages")))
  (model-directory plus-server-configuration-model-directory
                   (default (file-append pluslibdata
                                         "/share/PlusLib-2.9/CADModels")))
  ;; 1 = errors, 2 = warnings, 3 = info, 4 = debug, 5 = trace.
  (log-level    plus-server-configuration-log-level
                (default 3))
  (auto-start?  plus-server-configuration-auto-start?
                (default #t)))

(define %plus-server-state-directory "/var/lib/plus-server")

(define (plus-server-directory config)
  (string-append %plus-server-state-directory "/"
                 (plus-server-configuration-name config)))

(define %plus-server-accounts
  ;; video: frame grabbers; dialout: serial trackers.
  (list (user-group (name "plus") (system? #t))
        (user-account
         (name "plus")
         (group "plus")
         (system? #t)
         (supplementary-groups '("video" "dialout"))
         (comment "PlusServer daemon user")
         (home-directory %plus-server-state-directory)
         (shell (file-append shadow "/sbin/nologin")))))

(define (plus-config-file config)
  "Return PlusConfig.xml for CONFIG: the application settings PlusServer
reads from $XDG_CONFIG_HOME/PlusToolkit/."
  (let ((directory (plus-server-directory config)))
    (mixed-text-file
     "PlusConfig.xml"
     "<PlusConfig\n"
     "  LogLevel=\""
     (number->string (plus-server-configuration-log-level config)) "\"\n"
     "  DeviceSetConfigurationDirectory=\"" directory "\"\n"
     "  OutputDirectory=\"" directory "/output\"\n"
     "  ImageDirectory=\""
     (plus-server-configuration-image-directory config) "\"\n"
     "  ModelDirectory=\""
     (plus-server-configuration-model-directory config) "\"\n"
     "  />\n")))

(define (plus-server-shepherd-service config)
  (let* ((name (plus-server-configuration-name config))
         (directory (plus-server-directory config))
         (configured (plus-server-configuration-device-set config))
         ;; Records the device set of the running (or last started) instance.
         (active-file (string-append directory "/active-device-set")))
    (shepherd-service
     (provision (list (string->symbol (string-append "plus-server-" name))))
     (requirement '(user-processes networking))
     (documentation
      (string-append "Run PlusServer with the '" name "' device set.  \
Pass a device-set file name to 'start' or 'restart' to run another one until \
the next restart without it."))
     (auto-start? (plus-server-configuration-auto-start? config))
     (modules `((ice-9 rdelim)
                (shepherd support)
                ,@%default-modules))
     (start
      #~(lambda* (#:optional (device-set #$configured))
          (cond
           ((not (and (string-prefix? "/" device-set)
                      (file-exists? device-set)))
            (local-output "plus-server-~a: ~s is not an absolute file name \
of an existing device set" #$name device-set)
            #f)
           (else
            (call-with-output-file #$active-file
              (lambda (port)
                (display device-set port)
                (newline port)))
            ((make-forkexec-constructor
              (list #$(file-append (plus-server-configuration-package config)
                                   "/bin/PlusServer")
                    (string-append "--config-file=" device-set)
                    #$(string-append
                       "--verbose="
                       (number->string
                        (plus-server-configuration-log-level config))))
              #:user "plus"
              #:group "plus"
              #:supplementary-groups '("video" "dialout")
              #:directory #$directory
              #:environment-variables
              (list #$(string-append "HOME=" directory)
                    #$(string-append "XDG_CONFIG_HOME=" directory "/config"))
              #:log-file #$(string-append "/var/log/plus-server-"
                                          name ".log")))))))
     ;; PlusServer handles SIGINT only: its handler stops the devices and
     ;; closes the OpenIGTLink connections.  SIGTERM would kill it
     ;; mid-acquisition.
     (stop #~(make-kill-destructor SIGINT #:grace-period 10))
     (actions
      (list
       (shepherd-action
        (name 'configuration)
        (documentation "Display the device set this instance runs, or last
ran, and the configured one when they differ.  Return the former.")
        (procedure
         #~(lambda (running . args)
             (let ((active (if (file-exists? #$active-file)
                               (call-with-input-file #$active-file read-line)
                               #$configured)))
               (local-output "Device set: ~a" active)
               (unless (string=? active #$configured)
                 (local-output "Configured device set: ~a" #$configured))
               active)))))))))

(define (plus-server-activation configs)
  (with-imported-modules '((guix build utils))
    #~(begin
        (use-modules (guix build utils))
        (let ((user (getpw "plus")))
          (for-each
           (lambda (directory config-file)
             (let ((config-directory
                    (string-append directory "/config/PlusToolkit")))
               (for-each (lambda (dir)
                           (mkdir-p dir)
                           (chown dir (passwd:uid user) (passwd:gid user)))
                         (list directory
                               (string-append directory "/output")
                               (string-append directory "/config")
                               config-directory))
               ;; PlusServer rewrites this file (date, last device set), so
               ;; install a writable copy of the declared settings at each
               ;; activation.
               (let ((target (string-append config-directory
                                            "/PlusConfig.xml")))
                 (when (file-exists? target)
                   (delete-file target))
                 (copy-file config-file target)
                 (chmod target #o644)
                 (chown target (passwd:uid user) (passwd:gid user)))))
           '#$(map plus-server-directory configs)
           (list #$@(map plus-config-file configs)))))))

(define plus-server-service-type
  (service-type
   (name 'plus-server)
   (description
    "Run PlusServer from PlusToolkit, one Shepherd service per device-set
configuration.  Each instance acquires from the devices of its device set
and broadcasts tracking and imaging data over OpenIGTLink.")
   (extensions
    (list (service-extension account-service-type
                             (const %plus-server-accounts))
          (service-extension activation-service-type
                             plus-server-activation)
          (service-extension shepherd-root-service-type
                             (lambda (configs)
                               (map plus-server-shepherd-service configs)))))
   (compose concatenate)
   (extend append)
   (default-value '())))

;;; plus-server-service.scm ends here

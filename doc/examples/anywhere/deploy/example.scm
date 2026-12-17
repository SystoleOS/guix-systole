;;; guix deploy file for the example machine:
;;;   guix time-machine -C channels-lock.scm -- deploy doc/examples/anywhere/deploy/example.scm

(use-modules (gnu machine)
             (gnu machine ssh))

(list (machine
       (operating-system
        (load (string-append (dirname (current-filename))
                             "/../machines/example.scm")))
       (environment managed-host-environment-type)
       (configuration
        (machine-ssh-configuration
         (host-name "192.0.2.10")          ; the machine's address
         (system "x86_64-linux")
         (user "root")
         ;; Printed by systole-anywhere at the end of the install.
         (host-key "ssh-ed25519 AAAA...REPLACE")
         (build-locally? #t)))))

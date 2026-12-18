;;; systole-anywhere example machine.  Copy this directory, rename, edit.
;;; Everything referenced with local-file must live inside the directory
;;; passed as --config-dir (systole-anywhere copies it to /mnt/etc/systole).
;;;
;;; Disks are mounted by LABEL (see scripts/anywhere/layouts/), so this
;;; file does not depend on the target's device names or UUIDs.

(use-modules (gnu)
             (gnu services ssh)
             (gnu services networking)
             (systole transformations))

(define %deployer-ssh-key
  (local-file "../keys/deployer-ssh.pub"))
(define %deployer-archive-key
  (local-file "../keys/deployer-archive.pub"))

(define %example-os
  (operating-system
    (host-name "systole-example")
    (timezone "Europe/Oslo")
    (locale "en_US.utf8")
    (keyboard-layout (keyboard-layout "us"))

    (bootloader (bootloader-configuration
                 (bootloader grub-efi-bootloader)
                 (targets '("/boot/efi"))))

    (file-systems (cons* (file-system
                           (mount-point "/")
                           (device (file-system-label "systole-root"))
                           (type "ext4"))
                         (file-system
                           (mount-point "/boot/efi")
                           (device (file-system-label "SYSTOLE-ESP"))
                           (type "vfat"))
                         %base-file-systems))

    (users (cons (user-account
                  (name "systole")
                  (group "users")
                  (supplementary-groups '("wheel" "netdev")))
                 %base-user-accounts))

    (services
     (cons* (service dhcpcd-service-type)
            (service openssh-service-type
                     (openssh-configuration
                      (permit-root-login 'prohibit-password)
                      (password-authentication? #f)
                      (authorized-keys `(("root" ,%deployer-ssh-key)))))
            (modify-services %base-services
              (guix-service-type
               config => (guix-configuration
                          (inherit config)
                          ;; guix deploy pushes closures signed by this key.
                          (authorized-keys
                           (cons %deployer-archive-key
                                 (guix-configuration-authorized-keys
                                  config))))))))))

;; The kernel choice lives here, per machine: drop systole-transformation-linux
;; to install linux-libre instead of the nonguix kernel.
((compose (systole-transformation-guix)
          (systole-transformation-linux))
 %example-os)

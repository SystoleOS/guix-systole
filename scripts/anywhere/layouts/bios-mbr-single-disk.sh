# shellcheck shell=bash
# systole-anywhere disk layout: legacy BIOS, MBR, one disk, ext4 root.
# Copyright © 2026 Rafael Palomar <rafael.palomar@ous-research.no>
# SPDX-License-Identifier: GPL-3.0-or-later
#
# For machines without UEFI.  MBR, not GPT: some older BIOSes refuse to
# boot GPT disks.  Runs ON THE TARGET under `bash -s', with DISK set to
# the whole disk; leaves the root mounted at /mnt.  The machine config
# mounts by label and points GRUB at the disk's stable by-id name:
#
#   (bootloader (bootloader-configuration
#                (bootloader grub-bootloader)
#                (targets '("/dev/disk/by-id/ata-MODEL_SERIAL"))))
#   (file-system (mount-point "/") (type "ext4")
#                (device (file-system-label "systole-root")))
#
# Pass DISK as that same /dev/disk/by-id/... path, so the disk that is
# erased is the disk GRUB is installed to (sda/sdb can swap with the
# USB stick plugged in).

set -euo pipefail
: "${DISK:?DISK must be set}"
DISK="$(readlink -f "$DISK")"

part() {  # /dev/sda -> /dev/sda1, /dev/nvme0n1 -> /dev/nvme0n1p1
    case $DISK in *[0-9]) echo "${DISK}p$1" ;; *) echo "${DISK}$1" ;; esac
}

umount -R /mnt 2>/dev/null || true
wipefs -a "$DISK"
sfdisk --wipe always --wipe-partitions always "$DISK" <<SFDISK
label: dos
start=1MiB, type=linux, bootable
SFDISK
udevadm settle

mkfs.ext4 -F -L systole-root "$(part 1)"
udevadm settle
mount "$(part 1)" /mnt

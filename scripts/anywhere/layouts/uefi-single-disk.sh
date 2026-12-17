# shellcheck shell=bash
# systole-anywhere disk layout: UEFI, one disk, ext4 root.
# Copyright © 2026 Rafael Palomar <rafael.palomar@ous-research.no>
# SPDX-License-Identifier: GPL-3.0-or-later
#
# Runs ON THE TARGET (the live ISO) under `bash -s', with DISK set to the
# whole-disk device.  It must leave the system mounted at /mnt, with the
# ESP at /mnt/boot/efi.  Machine configs mount by LABEL, never by device
# or UUID, so the same config works on any disk:
#
#   (file-system (mount-point "/")         (type "ext4")
#                (device (file-system-label "systole-root")))
#   (file-system (mount-point "/boot/efi") (type "vfat")
#                (device (file-system-label "SYSTOLE-ESP")))
#
# Layout: 1 GiB EFI system partition, the rest root.  No swap partition
# (use a swap file in the machine config if needed).

set -euo pipefail
: "${DISK:?DISK must be set}"
DISK="$(readlink -f "$DISK")"   # accept /dev/disk/by-id/... names

part() {  # /dev/sda -> /dev/sda1, /dev/nvme0n1 -> /dev/nvme0n1p1
    case $DISK in *[0-9]) echo "${DISK}p$1" ;; *) echo "${DISK}$1" ;; esac
}

umount -R /mnt 2>/dev/null || true
wipefs -a "$DISK"
sfdisk --wipe always --wipe-partitions always "$DISK" <<EOF
label: gpt
size=1GiB, type=uefi, name=SYSTOLE-ESP
type=linux, name=systole-root
EOF
udevadm settle

mkfs.fat -F 32 -n SYSTOLE-ESP "$(part 1)"
mkfs.ext4 -F -L systole-root "$(part 2)"
udevadm settle

mount "$(part 2)" /mnt
mkdir -p /mnt/boot/efi
mount "$(part 1)" /mnt/boot/efi

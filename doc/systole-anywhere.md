# Installing machines with systole-anywhere

`scripts/systole-anywhere` installs a Systole machine over SSH from a
deployer.  The boot medium is a live ISO that holds public keys only.
The machine's own config (the same one `guix deploy` uses later) holds
the kernel choice, the authorized keys and the trusted archive keys.
Rationale: [ADR-0001](adr/0001-install-machines-with-systole-anywhere.md).

## Once per fleet: the live ISO

```sh
scripts/build-live-iso.sh \
    --authorized-key ~/.ssh/systole-deploy.pub \
    --archive-key /etc/guix/signing-key.pub
# -> artifacts/systole-live-<commit>.iso
#    artifacts/systole-live-<commit>.channels.scm
#    artifacts/SHA256SUMS
```

- *Release mode* (the default) requires a clean tree whose `HEAD` is
  already on `origin/main`.  It pins guix-systole to `HEAD`.
- `--dev` builds unpublished work from the working tree, with
  `channels-lock.scm` unchanged.
- `--archive-key` lets the deployer push its prebuilt closure to the
  target.  Without it, use `systole-anywhere --no-copy`; the target then
  substitutes or builds everything itself.

Verify the ISO and write it to a USB stick:

```sh
cd artifacts && sha256sum -c --ignore-missing SHA256SUMS
sudo dd if=systole-live-<id>.iso of=/dev/sdX bs=4M status=progress oflag=sync
```

## Once per machine: the config

Copy `doc/examples/anywhere/` and edit it:

- `machines/<name>.scm`: host name, users, services, kernel.  File
  systems are mounted **by label** (`systole-root`, `SYSTOLE-ESP`), so
  the config never names a device.
- `keys/`: the deployer's SSH and archive **public** keys.
- `deploy/<name>.scm`: the `guix deploy` file (address and host key).

Optionally, pre-generate the host key and keep it encrypted with sops,
which you need when secrets are encrypted to the host:

```sh
ssh-keygen -t ed25519 -N "" -C <name> -f /tmp/hk
sops -e /tmp/hk > secrets/<name>/ssh_host_ed25519_key.enc
shred -u /tmp/hk /tmp/hk.pub
```

## Install

1. Boot the target from the stick.  On tty2 (Alt+F2):
   `ip -4 -brief addr`.  `cat /etc/systole-live` shows a cheat sheet.
2. From the deployer:

   ```sh
   scripts/systole-anywhere \
       --target root@<address> \
       --machine path/to/machines/<name>.scm \
       --config-dir path/to \
       --disk /dev/nvme0n1 \
       [--host-key secrets/<name>/ssh_host_ed25519_key.enc]
   ```

   The script refuses any target without `/etc/systole-live`.  It shows
   the target's disks and asks you to type the device name before it
   erases anything.  It builds the system locally, partitions the disk,
   pushes the closure, places the host key and runs
   `guix system init`.  At the end it prints the `(host-key "…")` line
   for the deploy file, then reboots.

3. Remove the stick.  From then on:

   ```sh
   guix time-machine -C channels-lock.scm -- deploy path/to/deploy/<name>.scm
   ```

## Security notes

- The ISO holds public keys only.  Anyone who holds the stick learns
  which keys may log in, and nothing more.
- The live ISO's own host key is ephemeral.  systole-anywhere trusts it
  on first use in a throw-away `known_hosts`, and prints its
  fingerprint so you can compare it with
  `ssh-keygen -lf /etc/ssh/ssh_host_ed25519_key.pub` on the target
  console.  On an untrusted network, do that comparison.
- The installed host key is either generated on the target, or
  decrypted from sops on the deployer and piped over SSH.  It is never
  written to the ISO or to any store.
- `--archive-key` means the live ISO accepts store items signed by that
  deployer, the same trust the installed machine gives it for
  `guix deploy`.

## Limits (first version)

- One disk.  Layouts: `uefi-single-disk.sh` (GPT, ESP + ext4) and
  `bios-mbr-single-disk.sh` (legacy BIOS, MBR, one ext4 partition).  A
  layout is a script that leaves the system mounted at `/mnt`.
- Pass `--disk` as `/dev/disk/by-id/...` and use the same path as
  the GRUB target on BIOS machines, because `sdX` names can swap with
  the USB stick plugged in.
- Wired network.  The live ISO uses connman, so Wi-Fi works through
  `connmanctl` on the console, but systole-anywhere does not set it up.
- Everything the machine file references with `local-file` must sit
  inside `--config-dir`.

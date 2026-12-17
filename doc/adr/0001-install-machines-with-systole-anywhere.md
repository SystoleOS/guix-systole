# ADR-0001: Install machines with systole-anywhere from a public-key-only live ISO

- Status: Proposed (2026-12-08; working draft). Must be Accepted in the
  merge commit; never published as Proposed.
- Deciders: Rafael Palomar

## Context

Until now, an installable image was built per deployment with
`scripts/build-installer-with-deploy.sh` on top of a vendored fork of
the Guix installer.  That image baked in the deployer's SSH and archive
public keys, the channels file, and optionally an SSH host **private**
key, which ends up in `/gnu/store` and on every USB stick.

Facts that shaped the decision:

- Building an image needs no private key.  Channel authentication only
  *verifies*; signed commits are a property of `main`.
- `channels-lock.scm` pins guix-systole itself.  The ISO was built from
  the working tree (`-L systole`), but the guix inside it and the
  installed system used the pinned commit, which lagged behind.
- For a machine that will be managed with `guix deploy`, the
  authorized keys, the trusted archive keys, the channels and the
  kernel are all fields of the machine's own `operating-system`.  None
  of them is installer state.
- Upstream Guix has `guix deploy` and `guix system image`, but has no
  remote first install and no declarative partitioning.

## Decision

1. A **live ISO** (`system/os/live.scm`): stock `installation-os` with
   the nonguix kernel, sshd restricted to the fleet's SSH public keys,
   the deployers' guix archive public keys trusted, and its guix pinned
   to a channels file.  It holds **public keys only**.
2. `scripts/build-live-iso.sh` builds the ISO, by default from a clean
   `HEAD` that is already on `origin/main`, with guix-systole pinned to
   that `HEAD`.  It publishes the ISO, its channels file and
   `SHA256SUMS`.  Building it needs no signature.
3. `scripts/systole-anywhere` installs a machine from the deployer.  It
   uses a disk layout script, labelled file systems and the machine's
   own config, and runs `guix system init` on the target after pushing
   the locally built closure.  The host key is generated on the target,
   or decrypted from sops and piped over SSH.  It is never put on the
   medium or in a store.
4. After the install, machines are managed with `guix deploy` only.

## Consequences

- No per-deployment ISO, and no host private key on any medium.
- An image build needs no signed lock bump and no self-pin generation.
  Signed commits are still required for `main`.
- The ISO can be built by CI on the build hub, since it contains no
  secrets.
- First version: UEFI, one disk, wired network.
- `scripts/build-installer-with-deploy.sh`, `build-auto-installer.sh`,
  `(os auto-install)` and the vendored installer are to be retired for
  fleet use.  Whether a thin interactive installer is kept for external
  users is a separate decision.

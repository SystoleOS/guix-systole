# Manual tests

Tests that need resources CI does not have (QEMU VMs, long builds) or
operator interaction.  They are NOT picked up by scripts/run-tests.sh;
run them explicitly:

- `test-config-generation-offline.sh` — offline check that the
  installer's config generation injects the SSH deploy key correctly.
- `test-deployment-workflow.sh` — end-to-end deploy workflow against a
  local QEMU VM (builds an ISO, boots it, runs guix deploy).
- `test-clean-machine-substitutes.sh` — acceptance test on a fresh Ubuntu
  VM, as root: installs Guix, authorizes substitutes.systoleos.io, and
  checks that `guix shell` of slicer-bundle-5.12 at a commit the hub built
  only downloads (a dry run first, then the timed real run), then launches
  Slicer under Xvfb with tests/slicer/smoke-test.py and bundle-test.py.
  Never run it on a workstation.

For the automated equivalents see tests/installer/ (module checks) and
tests/installer/installer.scm (Marionette VM system tests, run via
scripts/run-vm-tests.sh).

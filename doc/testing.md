# Testing Guide

## Quick Reference

```bash
./scripts/run-tests.sh                 # packages + installer + lint (default: "all")
./scripts/run-tests.sh packages        # module discovery + package sweep + API contract
./scripts/run-tests.sh installer       # installer/OS module checks
./scripts/run-tests.sh lint            # guix lint gated by the allowlist
./scripts/run-tests.sh web             # try the web packages in Node.js
./scripts/run-tests.sh build           # actually compile key packages (very slow)
./scripts/run-vm-tests.sh              # VM integration tests (slow, needs KVM)
```

## The GUIX override

All test wrappers honor the `GUIX` environment variable, which replaces
the plain `guix` invocation. CI uses it to run every check against the
pinned channel set instead of whatever Guix happens to be installed:

```bash
GUIX="guix time-machine -C channels-lock.scm --" ./scripts/run-tests.sh
```

## Test Categories

### Package tests (`packages`)

`tests/packages/test-modules-load.sh` runs
`tests/packages/check-packages.scm` via `guix repl -L systole` in
*script mode* (so failures propagate as a non-zero exit status, unlike
heredoc REPL sessions which always exit 0). The check makes three
passes:

1. **Module discovery**: find every module under `systole/` and load it.
2. **Package sweep**: walk each module's public interface and touch
   every exported package (name + version) — currently ~340 packages —
   so malformed definitions surface.
3. **API contract**: verify a curated list of load-bearing public names
   (e.g. `slicer-5.12`, `slicer-bundle-5.12`, `slicer-preview`) still
   exists.

Run it directly:

```bash
tests/packages/test-modules-load.sh
# or, equivalently:
guix repl -L systole -- tests/packages/check-packages.scm
```

Smoke-test a single module:

```bash
guix repl -L systole <<< ',m (systole packages slicer)'
```

(Always `-L systole` — the channel root is the `systole/` subdirectory;
`-L .` silently resolves modules from the *pulled* channel instead of
the checkout.)

### Installer tests (`installer`)

`tests/installer/test-dry-run.sh` runs
`tests/installer/check-installer.scm`, which loads every installer/OS
module and verifies the ISO-build entry points. Because
`(gnu installer newt ...)` imports the `(newt)`, `(parted)`, and
`(webutils multipart)` Guile bindings at load time, the wrapper runs
inside `guix shell guile guile-newt guile-parted guile-webutils`.
`(os install)` also imports nonguix modules, so the invoking Guix must
have the channels from `channels-lock.scm` available (in CI this comes
from the `GUIX` time-machine override).

### Lint (`lint`)

`run-tests.sh` lints a fixed package list (the `LINT_PACKAGES` array in
the script — single source of truth, shared with CI) using
`guix lint -L systole --no-network`: only the deterministic, offline
checkers gate.  The network checkers (refresh, archival, home-page,
source, cve, ...) report facts about the outside world, such as new
upstream releases or redirects, so they are no pass/fail criterion; a
weekly workflow reports them instead (`lint-network`).  A non-zero
exit of `guix lint` fails the check, and so does any diagnostic
located in this channel's own files (`systole/...scm:L:C:`) that does
not match `tests/lint-allowlist.regex` (the allowlist of documented
technical debt).  Output from time-machine itself (channel
authentication notes, substitute progress) is ignored.  To accept a
new warning, add a pattern to the allowlist in the same commit that introduces it.

### Web tests (`web`, manual)

The scripts `tests/web/test-*.sh` build the web packages and use them in
Node.js, in containers without network or browser.
`test-openbridge.sh` bundles a small page with each version of the
OpenBridge components, checks that they register and render, and that the
bundle has one copy of each library.
`test-emscripten.sh` compiles for WebAssembly, step by step: a C program,
C++ exceptions, a side module, and a Python extension that Pyodide loads
from a wheel.
`test-vtk.sh` installs the wheel of `vtk-web` in Pyodide and checks volumes
and areas that VTK computes, and that the demo page below says what is wrong
when WebGL fails.  A stand-in for WebGL checks that the shaders of many kinds of
drawing fit in the limits of Firefox with protection against fingerprinting;
nothing is drawn.
`test-itk.sh` compiles a Python extension against `itk-web` that reads an
artificial image and filters it, runs it in Pyodide, and compares its numbers
with those of the same code and the `insight-toolkit` of Guix.
`test-slicer-deps.sh` compiles a Python extension that uses the smaller
libraries of Slicer (teem, LibArchive, JsonCpp, RapidJSON, SlicerExecutionModel
and vtkAddon), and runs it in Pyodide with and without the faster loader.
`test-slicer.sh` starts Slicer in Pyodide and uses its modules: it writes and
reads a volume, a model, a line and a whole scene, segments the volume and makes
a surface of the result.
Not part of `all` and not run in CI, which builds nothing.

What VTK draws takes a browser with WebGL 2.
`tests/web/vtk-demo/start.sh` serves a page for that on
<http://localhost:8765/>: a hollow ball with one corner cut out, coloured from
bottom to top, that turns when dragged.  The page lists its steps and shows
every error.  `tests/web/itk-demo/start.sh` serves the same page with an image
that ITK filters in the browser and VTK shows as a surface.
`tests/web/slicer-demo/start.sh` serves it with Slicer: an artificial image in
three slice views and a 3D view, its segmentation, and a point to drag, which the
slices follow.

`slicer-web` takes a quarter of an hour with six cores, and 877 of its 1495 steps
compile C++.  After a change of its inputs or options, build a variant first whose
compile commands only copy an empty object file: links, code generators and the
installation still run, and that takes two minutes.

### Build tests (`build`, manual)

Actually compiles `vtk-for-slicer-5.12`, `itk-for-slicer-5.12`, and `ctk` (2h timeout
each). Not part of `all` and not run in CI. For broader coverage,
`manifest.scm` enumerates every public package:

```bash
guix build -m manifest.scm
```

### VM tests (slow)

`tests/installer/installer.scm` defines Marionette-based system tests
in the module `(tests installer installer)` (namespaced so it cannot
collide with `system/installer/installer.scm`). They boot full QEMU
VMs and verify installer boot, the SSH deploy-key feature, and that SSH
is absent without a key. Run via:

```bash
./scripts/run-vm-tests.sh              # all
./scripts/run-vm-tests.sh basic        # installer boots
./scripts/run-vm-tests.sh deploy-key   # SSH deploy-key feature
./scripts/run-vm-tests.sh no-ssh       # no key => no sshd
```

See [VM Testing](vm-testing.md) for details. These need KVM and long
build times; run locally or on a self-hosted runner, not in GitHub CI.

### Manual tests

`tests/manual/` holds interactive end-to-end scripts (config
generation, full deployment workflow) that need real hardware, network,
or human judgment. See `tests/manual/README.md`.

## CI Integration

GitHub Actions runs on PRs and pushes. Each testing workflow bootstraps
the Ubuntu `apt` Guix and then runs the relevant `run-tests.sh`
category through `guix time-machine -C channels-lock.scm`, i.e. against
the exact Guix + channel commits the project ships with:

- **package-tests** — `./scripts/run-tests.sh packages`
- **installer-tests** — `./scripts/run-tests.sh installer`
- **guix-lint-check** — `./scripts/run-tests.sh lint`
- **commit-message-check** — enforces `[Prefix][Component] Title` format

See `.github/workflows/` for configuration.

## Writing New Tests

- New package modules are picked up automatically: the package check
  discovers modules by walking `systole/` — there is no list to update.
  If the new module exports a load-bearing public name, add it to the
  API-contract list in `tests/packages/check-packages.scm`.
- If the package needs patches, put them in a subdirectory of
  `systole/systole/packages/patches/` and register it in `%patch-path`
  in `systole/systole/packages.scm` (Slicer module patches instead go
  under `patches/slicer-<version>/` and are resolved by the
  `slicer-patch` helper).
- New shell tests dropped in `tests/packages/test-*.sh` or
  `tests/installer/test-*.sh` are discovered and run automatically by
  `run-tests.sh`. Honor the `GUIX` variable in new wrappers.
- Run `./scripts/run-tests.sh` before committing.

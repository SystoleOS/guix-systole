# Developing Slicer extensions with the Slicer packages

The Slicer 5.12 packages of this channel are a runtime *and* a development
installation of Slicer: the same packages you run Slicer from are what you
build modules and extensions against.  There is no separate SDK package and
no launcher.

- `slicer-5.12` installs the application and a complete development tree: a
  relocatable `SlicerConfig.cmake`, the Slicer libraries as imported targets,
  their headers, and the CMake infrastructure for modules.
- Each module of Slicer (`slicer-markups-5.12`, `slicer-segmentations-5.12`,
  ...) and each extension (`slicer-sofa-5.12`, `slicer-liver-5.12`, ...) is a package of
  its own, built against the installed Slicer like any extension, and
  installed as a CMake package (`lib/Slicer-5.12/cmake/<name>/`) that other
  projects find through `CMAKE_PREFIX_PATH`.
- `bin/Slicer` sets up its own environment and loads the modules of the
  profile, listed in `SLICER_ADDITIONAL_MODULE_PATHS`.
- Python packages installed from Slicer (`slicer.util.pip_install`) go to a
  per-user directory, `~/.config/slicer.org/Slicer-5.12-python`.

These changes are a patch series on Slicer, meant to go upstream (branches
`Systole-patches-5.12.4` and `Systole-patches-5.12.4-runtime` of the
Slicer-Systole repository).

## A development environment for an extension

Put three files at the root of the extension:

`manifest.scm`, the packages it builds against plus the build tools, e.g. for
SlicerSOFA:

```scheme
(specifications->manifest
 (list "slicer-bundle-5.12" "sofa-framework"
       "cmake" "ninja" "gcc-toolchain@14"))
```

Use the GCC the packages are built with (GCC 14, that of Guix's
`cmake-build-system`), not the latest `gcc-toolchain`.  Besides matching the
C++ ABI of the packages, this avoids a Guix bug: the libstdc++ of Guix's
GCC 16 is configured without C99 support, so even `std::isnan` from `<cmath>`
fails to compile (`'__builtin_isnan' is not a member of 'std'`;
<https://codeberg.org/guix/guix/issues/12637>).  `gcc-toolchain` installs no
`cc`, so CMake would otherwise pick the `cc` of another profile on `PATH`
(a GCC 16, for example); the `.envrc` template therefore sets `CC` and
`CXX` to the profile's `gcc` and `g++`.

`channels.scm`, pinned to a guix-systole commit the build hub has built, so
that Slicer is downloaded instead of built:

```bash
scripts/slicer-dev-channels > channels.scm
```

`.envrc`, copied from [`etc/slicer-dev/envrc`](../etc/slicer-dev/envrc).  On
`direnv allow` it builds the profile into `.guix-sdk/`
(a GC root; rebuilt only when `channels.scm` or `manifest.scm` change) and
loads its environment.  Add `.guix-sdk/` and `build/` to `.gitignore`.

Then build as usual:

```bash
cmake -S . -B build -G Ninja -DCMAKE_BUILD_TYPE=Release
cmake --build build
Slicer          # loads the modules of build/ too
```

`find_package(Slicer)` finds the installed Slicer through `CMAKE_PREFIX_PATH`,
and with it every module and extension package of the profile, so an
extension linking to, e.g., `vtkSlicerMarkupsModuleLogic` builds unchanged.
To load only some modules: `find_package(Slicer COMPONENTS Markups)`.
The Qt designer plugins of the extension's module widgets are built too
(`Slicer_BUILD_QT_DESIGNER_PLUGINS` defaults to on; turn it off with
`-DSlicer_BUILD_QT_DESIGNER_PLUGINS=OFF`), into
`build/lib/Slicer-5.12/qt-loadable-modules/designer`, and installed at the
same place in the package.  Slicer adds every module path to its Qt library
paths, so the `.ui` files of scripted modules find the widgets of the modules
of the profile and of `build/` alike.
`tests/slicer/sdk-test.sh` checks this with the `.envrc` template.
An extension with a superbuild of its own dependencies is configured with it
disabled, its dependencies coming from the profile (e.g.
`-DSlicerSOFA_SUPERBUILD=OFF`).

### Compiler cache

Add `ccache` to `manifest.scm` and the environment compiles through it, with
one cache (`~/.cache/ccache`) for every checkout and worktree using the
template.  Paths under the checkout are made relative before hashing, so an
object compiled in one worktree is a hit in another: a second Slicer checkout
at another path builds in 90 s instead of 15 min, with 98.6% hits.
`SLICER_SDK_CCACHE=0` turns it off; `SLICER_SDK_CCACHE_DIR` moves the cache.

## Working on Slicer itself

The same template builds a checkout of the Slicer-Systole fork the way a
Slicer package builds it.  Use
[`etc/slicer-dev/slicer-manifest.scm`](../etc/slicer-dev/slicer-manifest.scm)
(the inputs of the package plus ccache and Ninja) as `manifest.scm`, and
configure with the package's own flags:

```bash
mapfile -t flags < <(scripts/slicer-dev-configure -C channels.scm)
cmake -S . -B build -G Ninja "${flags[@]}"
cmake --build build
```

`scripts/slicer-dev-configure` reads the flags from the package derivation of
the given channels, so they follow the package definition.

The package is `$SLICER_SDK_PACKAGE`, `slicer-5.12` by default: pick the one
whose source the checkout follows, e.g. `slicer-preview` for a checkout of
Slicer's `main` branch.  Set it in `.envrc.local` (`export
SLICER_SDK_PACKAGE=slicer-preview`); the profile is rebuilt when it changes,
and `slicer-dev-configure` follows it too.

## Substitutes

The hub builds the channel with the guix and nonguix commits of its
`channels-lock.scm` and publishes the results at
`https://substitutes.systoleos.io`.  `scripts/slicer-dev-channels` writes those
pins with the last guix-systole commit the hub built (from
`https://substitutes.systoleos.io/ci-status.txt`).  Any other pin set builds
Slicer locally.

The machine must trust the hub's signing key once:

```bash
sudo guix archive --authorize <<'EOF'
(public-key (ecc (curve Ed25519)
  (q #BDA8A12E3AAC702388C280F5004F01C989B7A8F98513A812EA97703793D99FFA#)))
EOF
```

or, on Guix System, add it to the `authorized-keys` of `guix-service-type`.

## Packaging an extension

`make-slicer-extension` of `(systole packages slicer-project)` packages an
extension from its source, with the packages of the modules and extensions it
uses as `#:propagated-inputs`; see `slicer-liver.scm` and `slicer-sofa.scm`.
The modules of Slicer itself use `make-slicer-module`, which builds a
directory of the Slicer source as a project of its own.
`guix slicer-import NAME` drafts the package of an extension of the Slicer
extensions catalog; see [slicer-import.md](slicer-import.md).

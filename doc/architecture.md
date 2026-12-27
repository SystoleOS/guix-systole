# Architecture: the Slicer Modularization

This channel's centerpiece is a from-scratch packaging of 3D Slicer as
a family of independent Guix packages — the application, every
loadable, scripted, and CLI module, the extensions, and the libraries
underneath — with no SuperBuild and no vendored dependencies. This
document explains why it exists, how the layers fit together, and what
maintaining it involves. [slicer-development.md](slicer-development.md)
covers using the packages to develop extensions.

## Why: no SuperBuild

Upstream Slicer builds through a CMake *SuperBuild* that downloads and
compiles pinned copies of its entire dependency stack (VTK, ITK, CTK,
PythonQt, teem, LibArchive, Python itself, ...) into one monolithic
build tree. That model is incompatible with Guix:

- Guix builds are hermetic — no network access at build time, so the
  SuperBuild's download steps cannot run.
- Guix wants one package per component, so security fixes (e.g. the
  `libarchive-for-slicer` 3.8.1 update) rebuild only what depends on them,
  and substitutes are granular.
- SystoleOS deployments compose the stack per machine: a kiosk image can
  install `slicer-5.12` plus exactly the module packages it needs
  instead of one all-or-nothing bundle.

So the channel builds Slicer with `Slicer_SUPERBUILD=OFF` against
Guix-provided libraries, and carries a patch series that makes an
installed Slicer a complete development tree: a relocatable
`SlicerConfig.cmake`, the Slicer libraries as imported targets, and
CMake packages of separately installed modules and extensions. Every
module and extension then builds unmodified against the installed
Slicer, like an extension does against a Slicer build tree.

## Module layout

`(systole packages slicer)` is a thin facade that re-exports every
public binding of the Slicer modules, all under
`systole/systole/packages/`:

| Module | File | Contents |
|---|---|---|
| `(systole packages slicer-project)` | `slicer-project.scm` | `make-slicer-module` and `make-slicer-extension` |
| `(systole packages slicer-5-12)` | `slicer-5-12.scm` | Slicer 5.12.4: `slicer-5.12`, 23 loadable + 18 scripted + 33 CLI module packages, `slicer-bundle-5.12`, `slicerexecutionmodel-for-slicer-5.12` |
| `(systole packages slicer-preview)` | `slicer-preview.scm` | `slicer-preview` (Slicer `main`), its modules and `slicer-bundle-preview` |
| `(systole packages slicerexecutionmodel)` | `slicerexecutionmodel.scm` | `slicerexecutionmodel`, the base of the 5.12 variant |
| `(systole packages slicer-5-8)`, `(systole packages slicer-5-10)` | `slicer-5-8.scm`, `slicer-5-10.scm` | the retired 5.8 and 5.10 stacks: deprecated aliases of the 5.12 packages |

Extensions have modules of their own (`slicer-liver.scm`,
`slicer-sofa.scm`, `slicer-igt.scm`, `igsio.scm`, ...), and
`slicer-applications.scm` composes branded application profiles
(`make-slicer-application`).

The per-version module names use `-5-12` rather than `-5.12`: Guile's
load-path search treats a dot in the last module-name component as a
file extension and refuses to append `.scm`, so dotted module names can
never be autoloaded.

## The layer diagram

Python support is a hard requirement and always enabled. There is no
`slicer-python-*` package family: the canonical names *are* the
Python-enabled variants. The non-Python base exists only as the
unexported `%slicer-5.12`.

```
pythonqt-commontk-for-slicer-5.12
    └── ctk-for-slicer-5.12        (Python scripting ON)
        ├── vtk-for-slicer-5.12    (VTK_WRAP_PYTHON=ON)
        ├── vtkaddon-for-slicer-5.12
        └── itk-for-slicer-5.12
            └── slicer-5.12        (application + development tree; bin/Slicer;
                                    + numpy/scipy/SimpleITK/pydicom/requests/pip)
                ├── slicer-terminologies-5.12, slicer-markups-5.12, ...   (23 loadable)
                ├── slicer-sampledata-5.12, slicer-dicom-5.12, ...        (18 scripted)
                ├── slicer-addscalarvolumes-5.12, ...                     (33 CLI)
                ├── extensions: slicer-liver-5.12, slicer-sofa-5.12, ...
                └── slicer-bundle-5.12  (meta-package: Slicer and all its modules)
```

`slicer-5.12` propagates the Python packages Slicer comes with (numpy,
scipy, SimpleITK, pydicom, requests, pip): Slicer is not only an
application but also the Python utilities that come with it
(`slicer.util`, `sitkUtils`, ...), which its modules and extensions take
as given.  The price is that a change to any of them (a Guix update, a
`--without-tests=<pkg>` transformation) rebuilds Slicer and every module
and extension package.  A profile with `slicer-5.12` alone has no
modules, not even Data; `slicer-bundle-5.12` adds them all.  The former
name `slicer-all-5.12` is a deprecated name of the bundle.

## Building modules and extensions

`slicer-project.scm` builds a project against an installed Slicer with
`cmake-build-system`, configured with
`-DSlicer_DIR=<slicer>/lib/Slicer-<version>` and
`-DSlicer_INSTALL_DEVELOPMENT=ON`. The project installs itself as a
CMake package in `lib/Slicer-<version>/cmake/<name>/`, which other
projects find through `CMAKE_PREFIX_PATH` (a search path of
`slicer-5.12`); `find_package(Slicer)` loads the module and extension
packages it finds there.

- **`make-slicer-extension`** builds an extension (a top-level CMake
  project that finds Slicer) from its source. Its
  `#:propagated-inputs` are the packages of the modules and extensions
  it uses: found through `CMAKE_PREFIX_PATH` when building, and in the
  same profile at run time. Slicer is propagated too. It also takes
  `#:inputs`, `#:native-inputs`, `#:configure-flags` and `#:phases`.
- **`make-slicer-module`** builds one directory of the Slicer source,
  `Modules/<Kind>/<Module>`, through a generated top-level project, as
  a one-module extension would, and installs it as the CMake package
  `SlicerModule<Module>`. The source is that of the Slicer package,
  patches included, so a fix to a module is a patch of the Slicer
  series.

`slicer-5-12.scm` wraps the latter as `make-slicer-module-5.12 MODULE
KIND #:dependencies`, naming the package
`slicer-<module in lowercase>-5.12`:

```scheme
(define-public slicer-markups-5.12
  (make-slicer-module-5.12 "Markups" "Loadable"
   #:dependencies (list slicer-annotations-5.12 slicer-subjecthierarchy-5.12
                        slicer-terminologies-5.12 slicer-colors-5.12)))
```

The dependencies are the modules whose libraries it links to or that it
requires at run time. No include or link directories are written by
hand: the libraries of the dependencies are imported targets of their
CMake packages. The wrapper records the module in the `slicer-module`
package property, from which `slicer-preview.scm` builds the same module
against `slicer-preview`.

## Runtime module discovery

A Guix profile containing `slicer-5.12` plus module packages is a
symlink farm. Slicer runs without the CTK launcher
(`Slicer_USE_CTKAPPLAUNCHER=OFF`): `bin/Slicer` is the application
itself, its binaries find their libraries through a relative runtime
search path, and it sets up its environment from a settings file
written for the install tree. It finds the profile through the search
paths of `slicer-5.12`:

- `SLICER_ADDITIONAL_MODULE_PATHS`: the
  `lib/Slicer-5.12/qt-loadable-modules`, `qt-scripted-modules`, and
  `cli-modules` directories of the profile. Slicer loads the modules
  there and adds their Python directories to the Python path.
- `GUIX_PYTHONPATH`: `lib/python3.12/site-packages`, read by the Guix
  Python 3.12 that Slicer embeds, as by any Guix Python.
- `CMAKE_PREFIX_PATH` (files `("")`), so projects built against the
  profile find Slicer and the module and extension packages.

Startup patch responsibilities (numbers of `patches/slicer-5.12/`):

| Patch | Responsibility |
|---|---|
| 0029 | name the executable after the application and run it directly when built without a launcher |
| 0030 | install binaries with a runtime search path relative to their location |
| 0031 | add the runtime paths of the separately installed CTK, VTK and vtkAddon to the environment settings |
| 0032 | write the environment settings of the application without a launcher, for the build and install trees |
| 0033 | read additional module paths from `SLICER_ADDITIONAL_MODULE_PATHS` |
| 0034 | add the Python paths of the modules listed there |
| 0035, 0036 | honor `PYTHONNOUSERSITE`; `pip_install` into a per-user directory when Slicer is not writable |
| 0039 | load Qt plugins (Slicer and CTK designer plugins) from the paths of the environment settings |

Patches 0001–0028 make the installed development tree complete
(export set, relocatable `SlicerConfig.cmake`, CMake packages of
projects built against Slicer, installed headers and templates).
Patches carry `BUG`/`COMP`/`ENH` prefixes following the Slicer commit
convention: the series is meant to go upstream.

## Patch workflow

Patches are git commits on branches of the
[SystoleOS Slicer fork](https://github.com/SystoleOS/Slicer)
(conventionally checked out as the `wt` project `~/src/Slicer-Systole`,
one worktree per branch); [forks.md](forks.md) describes the conventions
shared by all the SystoleOS forks:

- `Systole-patches-5.12.4`, on upstream `v5.12.4`
  (`4e21c19d8360242d88d6ca2490bf52400441b8e1`): the development tree
  (patches 0001–0028).
- `Systole-patches-5.12.4-runtime`, on top of it: running without a
  launcher (0029–0040).
- `Systole-patches-preview`: the same series rebased onto Slicer
  `main` for `slicer-preview`.

Change a patch by committing on (or rebasing) the branch, then
regenerate the whole series:

```bash
rm systole/systole/packages/patches/slicer-5.12/0*.patch
git -C <checkout of the Slicer fork> \
  format-patch -q --zero-commit --no-signature \
  -o "$PWD/systole/systole/packages/patches/slicer-5.12" \
  4e21c19..Systole-patches-5.12.4-runtime
```

On the channel side the series is listed in `%slicer-5.12-patch-names`
and resolved by the `slicer-patch` helper in `(systole packages)`:

```scheme
(define (slicer-patch version name)
  (local-file (string-append systole-patches "/slicer-" version "/" name)
              (basename name)))
```

Using `local-file` bypasses the global `%patch-path`, so the 5.12 and
preview series, whose patches share names, resolve independently.

## slicer-preview

`slicer-preview` is Slicer `main` with the 5.12 series rebased onto it,
against the 5.12 dependency stack; `slicer-bundle-preview` adds every
module of that source, built like the 5.12 ones. A daily job on the
build hub rebases the series and moves the pin; see
[slicer-preview.md](slicer-preview.md).

## Retired stacks: 5.8 and 5.10

Slicer 5.8 and 5.10 were packaged module by module with per-module
CMakeLists patches and hand-written include and link directories
(`slicer-factory.scm`). They are retired: their package names
(`slicer-5.8`, `slicer-markups-5.10`, `slicer-all-5.8`, ...) are
deprecated aliases of the 5.12 packages, to be removed in a later
release. [slicer-packaging-notes.md](slicer-packaging-notes.md) records
how they were built.

## Moving to a new Slicer release

1. Rebase `Systole-patches-<x.y.z>` and `-runtime` onto the new
   release tag in the fork (new branches; the old ones move to
   `archive/` when retired) and regenerate them into
   `patches/slicer-<x.y>/`.
2. Create `slicer-<x>-<y>.scm` from `slicer-5-12.scm`: the commit, hash
   and patch names, the search-path directories (`lib/Slicer-<x.y>/...`)
   and the module lists; check the dependency stack (VTK, ITK, CTK,
   PythonQt, Python) against the release.
3. Add the new module to the facade list in `slicer.scm`.
4. Move the extensions to the new Slicer, or give them variants.
5. Run `./scripts/run-tests.sh packages` (the sweep loads every module
   and touches every package) and build `slicer-bundle-<x.y>`.

## Related documents

- [doc/slicer-development.md](slicer-development.md) — developing and
  packaging extensions with the Slicer packages.
- [doc/slicer-preview.md](slicer-preview.md) — the preview and its daily
  update.
- [doc/forks.md](forks.md) — the SystoleOS forks and their branches.
- [doc/slicer-packaging-notes.md](slicer-packaging-notes.md) — design
  notes of the retired 5.8/5.10 packaging.
- [doc/testing.md](testing.md) — the test harness.
- [doc/channel-management.md](channel-management.md) — channel pinning
  and reproducible builds.

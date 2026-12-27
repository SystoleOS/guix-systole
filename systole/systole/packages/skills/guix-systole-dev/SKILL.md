---
name: guix-systole-dev
description: >
  Develop and extend the guix-systole Guix channel. Use for questions about
  adding Slicer module and extension packages, writing patches, using
  make-slicer-module and make-slicer-extension, wiring module dependencies,
  running guix build/lint, and understanding the channel architecture.
version: "5.12.4"
requires: []
---

# guix-systole-dev Skill

This skill provides read-only access to the guix-systole channel source files
(`.scm` package definitions) at a content-addressed Guix store path, plus a
two-layer guide covering GNU Guix channel concepts and the guix-systole Slicer
patch workflow.

## Data Sources

Run `guix-systole-dev-skill status` to print the active store path.

| Variable | Content |
|---|---|
| `$GUIX_SYSTOLE_SOURCE` | guix-systole `.scm` files and skill docs (read-only store path) |
| `$SLICER_SYSTOLE_DIR` | Mutable Slicer-Systole git checkout (set in your CLAUDE.md) |

---

## Layer 1 — GNU Guix Channel Fundamentals

### Channel Structure

The channel directory is `systole/`.  All package definitions live under
`systole/systole/packages/`.  The channel is loaded with `-L $(pwd)/systole`
— never `-L .`, which leaves the checkout's modules off the load path.

```
systole/
  systole/packages.scm          # systole-patches, %patch-path, slicer-patch
  systole/packages/
    slicer.scm                  # facade: re-exports the Slicer modules below
    slicer-project.scm          # make-slicer-module, make-slicer-extension
    slicer-5-12.scm             # Slicer 5.12: slicer-5.12, its modules, slicer-bundle-5.12
    slicer-preview.scm          # slicer-preview, slicer-bundle-preview (Slicer main)
    slicer-5-8.scm, slicer-5-10.scm  # retired: deprecated aliases of the 5.12 packages
    slicerexecutionmodel.scm    # SlicerExecutionModel
    slicer-liver.scm, slicer-sofa.scm, slicer-igt.scm, igsio.scm, ...  # extensions
    slicer-applications.scm     # make-slicer-application
    vtk.scm, itk.scm, ctk.scm, pythonqt.scm  # the dependency stack
    claude-skills.scm           # Claude skill packages (this skill!)
    patches/slicer-5.12/        # the Slicer 5.12 patch series
    patches/slicer-preview/     # the same series rebased onto Slicer main
    skills/                     # SKILL.md files for each skill package
```

Module names use `-5-12` rather than `-5.12` because Guile refuses dots in the
last module-name component.  Python is always enabled: the canonical package is
`slicer-5.12`; the non-Python base is the private `%slicer-5.12`.

### Package Records

Key fields in `(package ...)`:

| Field | Purpose |
|---|---|
| `name` | String package name (e.g., `"slicer-markups-5.12"`) |
| `version` | Version string |
| `source` | `(origin ...)` or `#f` for meta-packages |
| `build-system` | e.g., `cmake-build-system`, `trivial-build-system` |
| `arguments` | `(list #:configure-flags ...)` — build arguments |
| `inputs` | Runtime dependencies (not propagated to dependents) |
| `native-inputs` | Build-time only (not in closure) |
| `propagated-inputs` | Appear in dependents' environments |

**Inheritance**: `(package (inherit base-pkg) (name "new-name") ...)` — override only
the fields you need.  Use `(modify-inputs (package-inputs base) (replace "foo" bar))`
to swap a single dependency.

### Gexps (G-expressions)

Gexps are Guix's build-side expression syntax:

- `#~(...)` — a gexp (evaluated in the build environment)
- `#$pkg` — splice the store path of `pkg` into a gexp
- `#$(file-append pkg "/subdir")` — store path with subpath appended
- `#$@list` — splice a list of values
- `(computed-file "name" gexp)` — build a file from a gexp
- `(local-file "path")` — include a local file in the store
- `(local-file "path" #:recursive? #t)` — include a local directory
- `(with-imported-modules '((guix build utils)) #~(...))` — import modules into builder

### Build Systems

**cmake-build-system**: standard CMake configure/build/install.
Configure flags go in `#:configure-flags`:
```scheme
(arguments
 (list #:configure-flags
       #~(list (string-append "-DFOO_DIR=" #$(file-append foo-pkg "/include"))
               "-DBAR=ON")))
```

**trivial-build-system**: runs arbitrary Scheme code in `#:builder`.

### Patch Infrastructure

Patches are stored in `systole/systole/packages/patches/`.  Non-Slicer
patches are referenced in `(origin ...)` with
`(patches (search-patches "0001-foo.patch"))`; the searched directories are
registered in `%patch-path` in `systole/systole/packages.scm`.

The Slicer series are resolved by the `slicer-patch` helper of
`(systole packages)`, which uses `local-file` so that the 5.12 and preview
series, whose patches share names, resolve independently:

```scheme
(slicer-patch "5.12" "0018-ENH-Install-projects-built-against-Slicer-as-CMake-p.patch")
;; => local-file for patches/slicer-5.12/0018-...
```

`slicer-5-12.scm` lists the series in `%slicer-5.12-patch-names`;
`slicer-preview.scm` takes every file of `patches/slicer-preview/`.

### Key Gotchas

- **Always use absolute `-L` path**: `guix build -L $(pwd)/systole` — `local-file`
  resolves relative to the `.scm` file location, not the working directory.
- **`(inherit ...)` replaces only listed fields** — all others come from the parent.
- **Modules are built from the patched Slicer source**: `make-slicer-module`
  uses `(package-source slicer)`, so a fix to a module is a patch of the Slicer
  series, not a per-module patch.

### Testing Commands

```bash
# Syntax check (fast — just loads the module)
guix repl -L systole <<< ',m (systole packages slicer)'
guix repl -L systole <<< ',m (systole packages claude-skills)'

# Build a specific package
guix build -L $(pwd)/systole slicer-cameras-5.12
guix build -L $(pwd)/systole slicer-bundle-5.12

# Lint (skip archival check which needs network)
guix lint -L systole --exclude=archival slicer-cameras-5.12

# Enter a test shell
guix shell -L $(pwd)/systole slicer-bundle-5.12

# Run all fast tests
./scripts/run-tests.sh
./scripts/run-tests.sh packages   # module discovery + package sweep
```

---

## Layer 2 — guix-systole Slicer Packaging

`doc/slicer-development.md` and `doc/architecture.md` (in
`$GUIX_SYSTOLE_SOURCE`) are the reference; this is the summary.

### The Model

- `slicer-5.12` is the application and a complete development tree (the SDK):
  a relocatable `SlicerConfig.cmake`, the Slicer libraries as imported
  targets, their headers and the CMake infrastructure for modules.  It is
  built without its modules, without the CTK launcher and without the
  superbuild.
- Every module of the Slicer source is a package of its own, built unmodified
  against the installed Slicer as a one-module project and installed as the
  CMake package `SlicerModule<Module>` (`lib/Slicer-5.12/cmake/`).
- Extensions are built the same way against the installed Slicer and the
  packages of the modules and extensions they use, which they find through
  `CMAKE_PREFIX_PATH`.  No CMakeLists preamble patches, no hand-written include
  or link directories.
- At run time `bin/Slicer` loads the modules of the profile, listed by Guix in
  `SLICER_ADDITIONAL_MODULE_PATHS`.
- `slicer-5.12` propagates the Python packages Slicer bundles (numpy, scipy,
  SimpleITK, ...); `slicer-bundle-5.12` is Slicer and all its modules.

### Packaging a Module of Slicer

In `slicer-5-12.scm`, with `make-slicer-module-5.12 MODULE KIND
#:dependencies`, KIND being `"Loadable"`, `"Scripted"` or `"CLI"`:

```scheme
(define-public slicer-markups-5.12
  (make-slicer-module-5.12 "Markups" "Loadable"
   #:dependencies (list slicer-annotations-5.12 slicer-subjecthierarchy-5.12
                        slicer-terminologies-5.12 slicer-colors-5.12)))
```

The dependencies are the module packages whose libraries it links to or that
it needs at run time; they are propagated.  The package is named
`slicer-<module in lowercase>-5.12`.  Add it to the matching module list
(`%slicer-5.12-loadable-modules`, `-scripted-modules`, `-cli-modules`) so
`slicer-bundle-5.12` includes it.  The wrapper records the module in the
`slicer-module` property, from which `slicer-bundle-preview` builds the same
module against `slicer-preview`.

### Packaging an Extension

`make-slicer-extension` of `(systole packages slicer-project)`:

```scheme
(make-slicer-extension
 #:name "slicer-liver-5.12"
 #:version (git-version "0" revision commit)
 #:source (origin ...)
 #:slicer slicer-5.12
 #:slicer-version "5.12"
 #:propagated-inputs (list slicer-markups-5.12 slicer-segmentations-5.12
                           slicer-layerdm-5.12)
 #:synopsis "..." #:description "..." #:home-page "..." #:license ...)
```

It also takes `#:inputs`, `#:native-inputs`, `#:configure-flags` (a gexp) and
`#:phases`.  An extension with a superbuild of its own dependencies is
configured with it disabled (e.g. `-DSlicerSOFA_SUPERBUILD=OFF`), its
dependencies being packages.  Examples: `slicer-liver.scm`, `slicer-sofa.scm`,
`slicer-igt.scm`, `igsio.scm` (`slicer-igsio-5.12`).

### Patches and the Forks

Every patch series is a branch of a SystoleOS fork on GitHub, regenerated into
the channel; `doc/forks.md` has the conventions and the list of forks.  For
Slicer, the branches `Systole-patches-5.12.4` (SDK) and
`Systole-patches-5.12.4-runtime` (on top) of <https://github.com/SystoleOS/Slicer>,
checked out in `$SLICER_SYSTOLE_DIR`.  To change a patch, commit on (or rebase)
the branch, then regenerate the whole series:

```bash
rm systole/systole/packages/patches/slicer-5.12/0*.patch
git -C "$SLICER_SYSTOLE_DIR" format-patch -q --zero-commit --no-signature \
  -o "$PWD/systole/systole/packages/patches/slicer-5.12" \
  4e21c19..Systole-patches-5.12.4-runtime   # 4e21c19 = v5.12.4
```

and update `%slicer-5.12-patch-names` if files were added or renamed.  Commit
messages follow Slicer's conventions (`BUG:`, `ENH:`, `COMP:`), since the
series is meant to go upstream.

### slicer-preview

`slicer-preview` is Slicer `main` with the same series rebased onto it
(fork branch `Systole-patches-preview`, vendored in `patches/slicer-preview/`),
on the 5.12 dependency stack.  `scripts/slicer-preview-update` moves it to the
head of `main` and the build hub runs it daily; see `doc/slicer-preview.md`.

### Searching the .scm Snapshot

```bash
# How the modules of Slicer are packaged
grep -n 'make-slicer-module-5.12' $GUIX_SYSTOLE_SOURCE/systole/systole/packages/slicer-5-12.scm

# The module and extension factories
less $GUIX_SYSTOLE_SOURCE/systole/systole/packages/slicer-project.scm

# Extensions
grep -ln 'make-slicer-extension' $GUIX_SYSTOLE_SOURCE/systole/systole/packages/*.scm

# The Slicer package itself (configure flags, search paths)
grep -n -A40 'define-public slicer-5.12' $GUIX_SYSTOLE_SOURCE/systole/systole/packages/slicer-5-12.scm
```

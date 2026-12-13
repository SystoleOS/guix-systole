# The SystoleOS forks

Most packages of this channel build an upstream project with patches.  The
patches are vendored under `systole/systole/packages/patches/`, and the
channel never fetches from a fork.  Each patched project still has a fork
under the [SystoleOS](https://github.com/SystoleOS) organisation, which keeps
the vendored series as git commits on top of the upstream commit the package
builds.  That is where a series is rebased onto a new upstream version and
where patches are turned into upstream contributions.

## Conventions

Every fork follows the same layout:

- **`welcome` is the default branch.**  It holds only a `README.md`: what
  the fork is, which upstream project it forks, a table of its patch branches
  (upstream commit, guix-systole package, vendored directory), and where to
  contribute.  Upstream's own branches are not the default, so that nobody
  mistakes the fork for upstream.
- **Patch branches are named `Systole-patches`**, for projects whose package
  does not depend on the Slicer version (IGSIO, PlusLib, qRestAPI, ...), or
  **`Systole-patches-<version>`** for projects packaged once per Slicer stack
  (`Systole-patches-5.12` in CTK, vtkAddon and SlicerExecutionModel) and for
  Slicer itself, where the version is the upstream release tag the series
  sits on (`Systole-patches-5.12.4`).
- **A patch branch is exactly the upstream commit of the package plus the
  vendored patches**, in the order the package applies them.  Applying the
  vendored files to that commit with `patch -p1` gives the same tree as the
  branch.
- **One branch per series.**  When packages apply different patches to the
  same upstream commit, each gets its own branch, as
  `guix-systole-<module>-{module,scripted-module,cli}-<version>` for the
  standalone module packages of Slicer 5.8 and 5.10.
- **Superseded branches move to `archive/<name>-<year>`** (a rename, so
  their history stays reachable) instead of being deleted or overwritten.

## Changing a patch

1. Commit on (or rebase) the patch branch of the fork.
2. Regenerate the vendored series from it:

   ```bash
   git format-patch --zero-commit --no-signature \
     -o <guix-systole>/systole/systole/packages/patches/<dir> \
     <upstream-commit>..<branch>
   ```

3. Update the package's `patches` list if files were added, removed or
   renamed, build the package, and commit the channel change.
4. Push the patch branch, so that the fork and the channel agree again.

Keep the vendored files in `git format-patch` form.  Some older ones are
plain diffs with a free-text description (CTK `0004`/`0005`, vtkAddon
`0007`); regenerating them from their branches converts them.

## Forks

| Fork | Upstream | Patch branches |
|---|---|---|
| [Slicer](https://github.com/SystoleOS/Slicer) | Slicer/Slicer | `Systole-patches-5.12.4`, `Systole-patches-5.12.4-runtime`, `Systole-patches-preview` (rebased onto Slicer main daily, see `slicer-preview.md`), `Systole-patches-5.10.0`, `Systole-patches-5.8.1`, module branches of 5.8/5.10 |
| [CTK](https://github.com/SystoleOS/CTK) | commontk/CTK | `Systole-patches-5.8`, `-5.10`, `-5.12` |
| [vtkAddon](https://github.com/SystoleOS/vtkAddon) | Slicer/vtkAddon | `Systole-patches-5.8`, `-5.10`, `-5.12` |
| [SlicerExecutionModel](https://github.com/SystoleOS/SlicerExecutionModel) | Slicer/SlicerExecutionModel | `Systole-patches-5.8`, `-5.10`, `-5.12` |
| [qRestAPI](https://github.com/SystoleOS/qRestAPI) | commontk/qRestAPI | `Systole-patches` |
| [IGSIO](https://github.com/SystoleOS/IGSIO) | IGSIO/IGSIO | `Systole-patches` |
| [SlicerIGSIO](https://github.com/SystoleOS/SlicerIGSIO) | IGSIO/SlicerIGSIO | `Systole-patches` |
| [OpenIGTLinkIO](https://github.com/SystoleOS/OpenIGTLinkIO) | IGSIO/OpenIGTLinkIO | `Systole-patches` |
| [SlicerOpenIGTLink](https://github.com/SystoleOS/SlicerOpenIGTLink) | openigtlink/SlicerOpenIGTLink | `Systole-patches` |
| [PlusLib](https://github.com/SystoleOS/PlusLib) | PlusToolkit/PlusLib | `Systole-patches` |
| [PlusApp](https://github.com/SystoleOS/PlusApp) | PlusToolkit/PlusApp | `Systole-patches` |
| [SlicerIGT](https://github.com/SystoleOS/SlicerIGT) | SlicerIGT/SlicerIGT | `Systole-patches` |
| [PythonQt](https://github.com/SystoleOS/PythonQt), [teem](https://github.com/SystoleOS/teem), [OpenIGTLink](https://github.com/SystoleOS/OpenIGTLink) | commontk/PythonQt, Slicer/teem, openigtlink/OpenIGTLink | none: packaged without patches |

Patched packages without a fork: `vtk-slicer` (one patch on Slicer/VTK),
`slicer-sofa`, `sofa`, `slicer-layerdm`, `slicer-ros2` and `ros2`.  Their
patches are small and live only in this channel; create a fork following
the conventions above when a series grows or is to go upstream.

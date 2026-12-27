# ADR-0002: Names of Slicer packages

## Context

Names had grown by accident: libraries adapted for Slicer were called
`X-slicer` or `X-for-slicer`, some with the version of the library and
some with the Slicer series; extensions sometimes had the series and
sometimes not.  A name did not tell whether a package fits a given Slicer.

## Decision

1. Slicer modules and extensions are named `slicer-X-5.12`: always the
   Slicer series they are built against (`slicer-X-preview` for the
   preview).  With a second axis, the series comes last:
   `slicer-ros2-jazzy-5.12`.
2. Libraries adapted for Slicer are named `X-for-slicer`, and
   `X-for-slicer-5.12` when tied to that series: pinned to it by Slicer's
   superbuild, or linked to such a library.
3. Libraries that are not adapted for Slicer keep their upstream name,
   even when built with Slicer's VTK or ITK (`igsio`, `openigtlink`).
4. The variable and the package name are the same.
5. A renamed package keeps its old name as a `deprecated-package` that
   points directly to the current package, never to another old name.
   `tests/packages/check-packages.scm` checks this.

| Library | Tied to 5.12? |
|---|---|
| `vtk-for-slicer-5.12` | yes: pinned by Slicer 5.12; the preview has its own |
| `itk-for-slicer-5.12` | yes: pinned by Slicer 5.12 and linked to its VTK; the preview has its own |
| `teem-for-slicer` | no: 5.12 and the preview share it |
| `libarchive-for-slicer` | no: 5.12 and the preview share it |
| `netcdf-for-slicer` | no: 5.12 and the preview share it |

## Consequences

Renaming changes every derivation above the package, so all of Slicer is
rebuilt once.  Old names keep working and print a warning.

# ADR-0003: Packages for the web are separate from Slicer's

## Context

SlicerWeb (<https://github.com/Slicer/SlicerWeb>) compiles Slicer's own C++
to WebAssembly and runs it in the browser, in Pyodide, without Qt.  We want to
build this, and web applications around it, from this channel.

Facts that shaped the decision:

- The compiler is another one: Emscripten 5.0.3, which Pyodide 314.0.7
  prescribes for its extension modules (platform `pyemscripten_2026_0_wasm32`,
  CPython 3.14.2).  Nothing built for `slicer-5.12` can be reused.
- SlicerWeb has no Qt, CTK or PythonQt, and it pins its own revisions of
  Slicer, VTK, ITK and other libraries, with its own patches to VTK.
- The files of the SlicerWeb releases were built "with uncommitted changes",
  by their own description, and are replaced under the same name.  They can be
  neither reproduced nor pinned by hash.
- OpenBridge, a component library for user interfaces, changed its licence
  from Apache 2.0 to the AGPL (with Apache 2.0 after 180 days) between
  2.0.0-next.155 and 2.0.0-next.156.

## Decision

1. Web packages have modules and names of their own (`emscripten`,
   `pyodide-*`, `openbridge-*`, `node-*`).  They are not outputs, variants or
   inputs of the `slicer-5.12` packages, and do not follow ADR-0002.
2. Emscripten is built from source on Guix's LLVM, with its system libraries
   in the package.  Emscripten and Pyodide are updated together, only when
   Pyodide changes its ABI.
3. What is not built from source says so.  Pyodide is taken from its official
   release, and is called `pyodide-prebuilt`.  JavaScript libraries are the
   archives of the npm registry, and their descriptions say it.  All have
   fixed hashes.  `pyodide-prebuilt` stays as it was released.  Slicer's many
   libraries need changes to its loader, those of SlicerWeb, and these are in
   a package of their own, `pyodide-for-slicer-prebuilt`.  NumPy is a package
   too, so that a page needs no other server while it runs.
4. The release files of SlicerWeb are not packaged.  VTK, ITK and Slicer for
   the web are built from source, at the revisions that SlicerWeb pins.
   `slicer-web` has the libraries and `slicer-web-wheels` what a page loads, so
   that a change of the wheels takes no build of Slicer.  `micropip` is left
   out: a page installs nothing from other servers.
5. OpenBridge is packaged in both versions, `-2.0` (Apache 2.0) and `-2.1`
   (AGPL).  The licence is in the synopsis and the description, and who builds
   an application chooses.

## Consequences

- Slicer for the desktop and for the web can be at different revisions, and
  VTK and ITK are built once more for the web.
- A change of the web packages rebuilds nothing of Slicer, and the reverse.
- `emscripten` needs a Guix with LLVM 23.
- Pyodide itself is trusted as its authors built it.  A build from source,
  with the `emscripten` package, can replace it under the name `pyodide`.

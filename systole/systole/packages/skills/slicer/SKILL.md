---
name: slicer
description: >
  Search and reason over 3D Slicer source code, dependencies, and community
  discussions. Use for questions about MRML scene graphs, VTK/ITK/CTK pipelines,
  Slicer Python scripting, C++ module development, extension development, Qt-based
  module UI, segmentation, volume rendering, DICOM workflows, the Slicer build
  system, and guix-systole specific runtime behavior.
version: "5.12.4"
requires: []
---

# Slicer Skill

This skill provides read-only access to 3D Slicer and its core dependency sources,
installed as Guix packages at content-addressed store paths.  All data is
reproducible and version-pinned to the exact commits used by guix-systole.

## Data Sources

All paths are baked into the `slicer-skill` package at build time.  Run
`slicer-skill status` to print the active store paths for the current installation.

| Variable | Content |
|---|---|
| `SLICER_SOURCE` | 3D Slicer 5.12.4 source tree, unpatched (source of `slicer-5.12`) |
| `VTK_SOURCE` | VTK 9.6 source tree, unpatched (source of `vtk-slicer-9.6`) |
| `ITK_SOURCE` | ITK 5.4.6 source tree, unpatched (source of `itk-slicer-5.4.6`) |
| `CTK_SOURCE` | CTK source tree, unpatched (source of `ctk-for-slicer-5.12`) |
| `SLICER_PATCHES` | the patch series applied to Slicer 5.12 (`$SKILL_DIR/patches/`, from `patches/slicer-5.12/`) |

---

## Layer 1 — Standard Slicer Development

### Project Structure

Inspect `$SLICER_SOURCE/` for the top-level layout:

- `Base/` — Core application framework
  - `Base/Python/slicer/` — The `slicer` Python package (`util.py`,
    `ScriptedLoadableModule.py`, parameter node wrapper).  Read these to understand
    the Python API surface.
  - `Base/QTCore/` — Non-GUI logic (settings, I/O manager, module factory)
  - `Base/QTGUI/` — Main application GUI (layout manager, module panel)
- `Libs/` — Shared libraries independent of Qt
  - `Libs/MRML/Core/` — MRML scene graph: node classes, events, serialization.
    Header files (`vtkMRML*.h`) document the node hierarchy.
  - `Libs/vtkSegmentationCore/` — Segmentation data structures
  - `Libs/vtkITK/` — VTK/ITK bridge filters
- `Modules/Loadable/` — C++ modules with Qt UI
- `Modules/Scripted/` — Python-only modules
- `Modules/CLI/` — Command-line interface modules (SlicerExecutionModel)

### Module Types

Read these reference implementations:

- **Scripted modules**: `$SLICER_SOURCE/Modules/Scripted/SampleData/` or
  `SegmentStatistics/`.  Base classes in
  `$SLICER_SOURCE/Base/Python/slicer/ScriptedLoadableModule.py`.
- **Loadable modules** (C++ + Qt): `$SLICER_SOURCE/Modules/Loadable/Volumes/` or
  `Markups/`.  Pattern: `qSlicer*Module`, widget, logic, MRML node classes.
- **CLI modules**: `$SLICER_SOURCE/Modules/CLI/AddScalarVolumes/` — XML descriptor
  + C++/Python executable.  In guix-systole each is a package of its own (see Layer 2).

### MRML Scene Graph

- Conceptual overview: `$SLICER_SOURCE/Docs/developer_guide/mrml_overview.md`
- Node hierarchy: headers in `$SLICER_SOURCE/Libs/MRML/Core/vtkMRML*Node.h`
- Python API: `$SLICER_SOURCE/Base/Python/slicer/util.py` — `getNode()`,
  `loadVolume()`, `arrayFromVolume()`, `updateVolumeFromArray()`

### Python API

- `$SLICER_SOURCE/Base/Python/slicer/util.py` — primary utility functions
- `$SLICER_SOURCE/Base/Python/slicer/ScriptedLoadableModule.py` — module base classes
- `$SLICER_SOURCE/Base/Python/slicer/parameterNodeWrapper/` — declarative parameters
- `$SLICER_SOURCE/Base/Python/slicer/__init__.py` — top-level namespace

### Script Repository

The script repository at `$SLICER_SOURCE/Docs/developer_guide/script_repository.md`
and `script_repository/*.md` contains working Python recipes.  **Search here first**
before writing code from scratch.  Key files:

| File | Topics |
|---|---|
| `script_repository/volumes.md` | Loading, NumPy access, scalar/vector data |
| `script_repository/segmentations.md` | Segment Editor, effects, import/export |
| `script_repository/markups.md` | Fiducials, curves, planes, ROIs |
| `script_repository/transforms.md` | Linear and non-linear transforms |
| `script_repository/dicom.md` | DICOM loading, exporting, database |
| `script_repository/gui.md` | Layouts, views, keyboard shortcuts |
| `script_repository/models.md` | Surface meshes, polydata |
| `script_repository/sequences.md` | Time sequences |

### VTK and ITK

- VTK headers and examples: `$VTK_SOURCE/`
- ITK headers and examples: `$ITK_SOURCE/`
- Slicer's VTK/ITK bridge: `$SLICER_SOURCE/Libs/vtkITK/`
- VTK pipeline patterns in Slicer: `.cxx` files in `$SLICER_SOURCE/Modules/Loadable/`

### CTK (Common Toolkit)

CTK provides the Qt-based widget library, plugin framework, and DICOM stack.

- Widget catalog: `$CTK_SOURCE/Libs/Visualization/VTK/Widgets/` and
  `$CTK_SOURCE/Libs/Widgets/`
- Python scripting manager: `$CTK_SOURCE/Libs/Scripting/Python/`
- DICOM: `$CTK_SOURCE/Libs/DICOM/`

### Segment Editor

- Module and widget: `$SLICER_SOURCE/Modules/Scripted/SegmentEditor/`
- Python effects (templates for custom effects):
  `$SLICER_SOURCE/Modules/Loadable/Segmentations/EditorEffects/Python/SegmentEditorEffects/`
- Abstract base classes: `AbstractScriptedSegmentEditorEffect.py` in same dir

### Extension Development

- Developer guide: `$SLICER_SOURCE/Docs/developer_guide/extensions.md`
- Extension Wizard (scaffolding tool): `$SLICER_SOURCE/Modules/Scripted/ExtensionWizard/`
- Real extension examples: well-structured extensions live in the Extensions Index

### Common Pitfalls

- **`arrayFromVolume` returns a view.** After in-place modification call
  `slicer.util.arrayFromVolumeModified(node)` to notify the display pipeline.
- **Node names are not unique.** Use `node.GetID()` for reliable identification.
- **Long operations block the UI.** Use `slicer.app.processEvents()` or a background
  thread.
- **Coordinate systems.** Slicer uses RAS internally; many formats use LPS.  Sign
  flips are a common source of bugs.
- **`arrayFromVolume` axis order is KJI** (slice, row, column), not IJK.

---

## Layer 2 — guix-systole Slicer Differences

This section documents how guix-systole Slicer 5.12 **diverges from upstream**.
Read this when upstream documentation gives conflicting or confusing results.
The changes are a patch series on Slicer v5.12.4, meant to go upstream:
branch `Systole-patches-5.12.4` (patches 0001–0028, the SDK: an installed Slicer
usable as a development tree) and `Systole-patches-5.12.4-runtime` on top of it
(0029–0042: running without the CTK launcher), in
<https://github.com/SystoleOS/Slicer>.  `slicer-preview` carries the same series
rebased onto Slicer `main`.

### Packages

- `slicer-5.12` is the application plus a complete development tree.  It is
  built with `Slicer_BUILD_QTLOADABLEMODULES`, `Slicer_BUILD_QTSCRIPTEDMODULES`
  and `Slicer_BUILD_CLI` off.
- Every module of the Slicer source is a package of its own
  (`slicer-markups-5.12`, `slicer-segmenteditor-5.12`,
  `slicer-resamplescalarvolume-5.12`, ...), built unmodified against the
  installed Slicer as a one-module project, and installed as the CMake package
  `SlicerModule<Module>` in `lib/Slicer-5.12/cmake/`.
- `slicer-5.12` comes with the Python packages Slicer bundles (numpy, scipy,
  SimpleITK, pydicom, requests, pip) but no modules (not even Data);
  `slicer-bundle-5.12` is Slicer with all its modules.
- Extensions (`slicer-liver`, `slicer-sofa`, `slicer-igt`, ...) are built the
  same way, against the installed Slicer and the module packages they use.

### Runtime Differences

**No launcher.**  `bin/Slicer` is the application executable itself
(`Slicer_USE_CTKAPPLAUNCHER=OFF`); there is no `SlicerApp-real` and no
`PythonSlicer`.  Patch `0029`.  Binaries find their libraries through a
runtime search path relative to their location (`0030`), and the application
reads its environment settings (Python paths, library paths) from a settings
file written for the install tree, as upstream does on macOS (`0031`, `0032`).
`gdb bin/Slicer` works directly.

**Module discovery via `SLICER_ADDITIONAL_MODULE_PATHS`.**  Slicer also loads
the modules in the directories listed in this variable, separated as in
`PATH` (`0033`).  The Guix search path of `slicer-5.12` sets it from the
`lib/Slicer-5.12/qt-loadable-modules`, `qt-scripted-modules` and
`cli-modules` directories of the profile.  The Python directories of the listed
modules (wrapping of their libraries, `MarkupsLib`, ...) are added to the
Python path (`0034`).

**Python.**  Slicer embeds Guix's Python 3.12 (`Slicer_USE_SYSTEM_python=ON`).
Python packages of the profile come through `GUIX_PYTHONPATH`
(`lib/python3.12/site-packages`).  `slicer.util.pip_install` installs into a
per-user directory (`PYTHONUSERBASE`, e.g. `~/.config/slicer.org/Slicer-5.12-python`)
because the installation is read-only (`0036`); user site packages are enabled
unless `PYTHONNOUSERSITE` is set (`0035`).

**Qt plugins.**  The Qt plugin paths of the environment settings are added to
the application's library paths, so the designer plugins of Slicer and CTK are
found and `.ui` files of scripted modules load their custom widgets (`0039`);
the designer plugins are installed in Slicer's Qt plugins directory (`0025`).
Modules built separately install theirs next to their libraries, in
`qt-loadable-modules/designer` (`0041`), and the application finds them through
the module paths (`0042`).

**Startup file.**  Upstream's `SLICERRC` mechanism is unchanged: Slicer runs
`.slicerrc.py` from its home, else the file named by `SLICERRC`, else
`~/.slicerrc.py`.  `make-slicer-application` uses it for application profiles.

### Build Configuration Differences

| Option | guix-systole value | Upstream default |
|---|---|---|
| `Slicer_SUPERBUILD` | `OFF` (dependencies are Guix packages) | `ON` |
| `Slicer_USE_CTKAPPLAUNCHER` | `OFF` | `ON` |
| `Slicer_BUILD_CLI` | `OFF` (CLI modules are packages of their own) | `ON` |
| `Slicer_BUILD_CLI_SUPPORT` | `ON` | `ON` |
| `Slicer_BUILD_QTLOADABLEMODULES` | `OFF` (packages of their own) | `ON` |
| `Slicer_BUILD_QTSCRIPTEDMODULES` | `OFF` (packages of their own) | `ON` |
| `Slicer_BUILD_EXTENSIONMANAGER_SUPPORT` | `OFF` | `ON` |
| `Slicer_BUILD_APPLICATIONUPDATE_SUPPORT` | `OFF` | `ON` |
| `Slicer_BUILD_WEBENGINE_SUPPORT` | `OFF` | `ON` |
| `Slicer_BUILD_ITKPython` | `OFF` | varies |
| `Slicer_INSTALL_DEVELOPMENT` | `ON` | `OFF` |
| `Slicer_STORE_SETTINGS_IN_APPLICATION_HOME_DIR` | `OFF` | `ON` |

The Extension Wizard is built although the extensions manager is not (`0026`),
and its installed `slicerExtensionWizard` script runs without a launcher
(`0040`).

### Building Modules and Extensions against the Installed Slicer

No preamble or hand-written include and link directories are needed.  The
installed `SlicerConfig.cmake` is relocatable (`0015`), the Slicer libraries
are imported targets (`SlicerTargets.cmake`, `0012`), and module libraries join
the export set of their project (`0017`).  At the end of its configuration a
project built against Slicer installs itself as a CMake package (`0018`), and
`find_package(Slicer)` loads the installed module and extension packages found
through `CMAKE_PREFIX_PATH` (`0019`); `find_package(Slicer COMPONENTS Markups)`
loads only those.  So an extension linking to `vtkSlicerMarkupsModuleLogic`
builds unchanged:

```bash
cmake -S . -B build -G Ninja -DCMAKE_BUILD_TYPE=Release
cmake --build build
```

in a profile with `slicer-bundle-5.12`, `cmake`, `ninja` and `gcc-toolchain@14`
(see `doc/slicer-development.md` of guix-systole).

### Reading the Patches

`$SLICER_PATCHES` holds the series in order; each patch is a commit of the fork
branches above with an upstream-style message.  Key patches:

| Patch | What it does |
|---|---|
| `0012` | Install an export set of the Slicer libraries (`SlicerTargets.cmake`) |
| `0013` | Link to vtkAddon through an imported target |
| `0014` | Record external projects found without the superbuild |
| `0015` | Configure a relocatable `SlicerConfig.cmake` for the install tree |
| `0017` | Add module libraries to the install export set |
| `0018` | Install projects built against Slicer as CMake packages |
| `0019` | Find installed modules and extensions from an installed Slicer |
| `0021` | Install the `ui_*.h` headers generated for installed Qt libraries |
| `0029` | Run the application directly when built without a launcher |
| `0030`, `0031` | Runtime search path of installed binaries; runtime paths of CTK, VTK and vtkAddon |
| `0032` | Write the environment settings of the application without a launcher |
| `0033` | Read additional module paths from `SLICER_ADDITIONAL_MODULE_PATHS` |
| `0034` | Add Python paths of modules listed in `SLICER_ADDITIONAL_MODULE_PATHS` |
| `0035`, `0036` | User site packages; per-user `pip_install` when Slicer is not writable |
| `0039` | Load Qt plugins from the paths of the environment settings |
| `0041`, `0042` | Designer plugins of separately built modules: build and install them; load them from the module paths |

The rest install files an installed Slicer lacked (export headers, templates,
`.hxx` files, `itkTestMain.h`) or fix module builds outside the Slicer tree.

---

## Searching Effectively

```bash
# Find a class definition
grep -rn "class qSlicerMarkupsModule" $SLICER_SOURCE/

# Find CMake macro usage
grep -rn "slicerMacroBuildLoadableModule" $SLICER_SOURCE/Modules/Loadable/

# Find all MRML node headers
find $SLICER_SOURCE/Libs/MRML/Core -name "vtkMRML*Node.h"

# Find an MRML node class (in Slicer, not in VTK)
grep -rn "class VTK_MRML_EXPORT vtkMRMLVolumeNode" $SLICER_SOURCE/Libs/MRML/Core/

# Find a VTK class
grep -rnE "^class .*_EXPORT .*vtkPolyData " $VTK_SOURCE/Common/

# Search patch for a specific file
grep -rn "UseSlicer.cmake" $SLICER_PATCHES/

# Find scripted module example
ls $SLICER_SOURCE/Modules/Scripted/
```

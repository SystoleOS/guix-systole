# Drafting the package of a Slicer extension

`guix slicer-import` prints a draft package for an extension of the
[Slicer ExtensionsIndex](https://github.com/Slicer/ExtensionsIndex), as
`guix import` does for other catalogs:

```bash
guix slicer-import SlicerElastix                    # for slicer-5.12
guix slicer-import --series=preview SlicerElastix   # for slicer-preview
```

NAME is the name of the entry in the index (`SlicerElastix.json`), in its exact
case.  The entry comes from the branch of the series (`5.12`, or `main` for the
preview).  The source is downloaded to the store and read as text; nothing of
it is run.

## Having the command

After `guix pull` with this channel, the command is there.  Guix looks for
commands it does not have in the `guix/extensions` directory of each channel;
nothing needs to be set.  (`guix import` itself has a fixed list of importers,
so a channel cannot add `guix import slicer`.)

From a checkout of the channel:

```bash
export GUIX_PACKAGE_PATH=$PWD/systole
export GUIX_EXTENSIONS_PATH=$PWD/systole/guix/extensions
guix slicer-import SlicerElastix
```

## What is in the draft, and what is only reported

The definition holds what the source states plainly: the commit the index
tracks today and its hash, the name (`slicer-NAME-SERIES`), home page and
description, the extensions of `build_dependencies`, the Slicer modules the
CMake files link to, `-DNAME_SUPERBUILD=OFF` if there is a superbuild, and
`git-minimal` if CMake asks for Git.

The comments above it are for you to decide on:

- **License**: guessed from the wording of the license file, so it is marked
  `FIXME`.  Read the file, and look for bundled code under other licenses.
- **Missing**: extensions the index or `EXTENSION_DEPENDS` name and the channel
  does not have.
- **Run time**: Slicer modules the source uses without linking to them or
  declaring them.  Some are used only by the self-test of a module, or are not
  needed for other reasons; look at each.  `SampleData` is needed if the module
  registers sample data at startup.
- **Superbuild**: what it would download, and which version.  What is still
  needed must be a package, an adapted one being named `X-for-slicer-5.12`.
- **Pip**: Python packages installed at run time.
- **Paths**: places that look for programs or files by relative path or in
  `PATH`; those that expect the superbuild's layout need a `substitute*`.

It finds what a search in the text can find.  It does not know of patches the
extension needs, of build options worth changing, of a version number, or of
Python imports that work only after another module has run.

## Testing without the bundle

In a profile with `slicer-bundle-5.12` every module of Slicer is present, so an
extension whose package lacks one still works.  Test with the extension's own
dependencies only:

```bash
guix shell -L systole --pure slicer-elastix-5.12 xvfb-run bash coreutils -- \
  sh -c 'HOME=$(mktemp -d) xvfb-run -a Slicer --no-splash \
           --python-script tests/slicer/extension-test.py'
```

It fails if a module is not loaded, if there are errors at startup or when the
GUI of a module is shown, or if a `.ui` file names a widget no module provides.
A module used only once a computation runs does not show up here: go through the
"run time" list of the draft, and run the extension once by hand.

#!/usr/bin/env bash
# Start Slicer in Pyodide, in Node.js, and use its scene, modules and files.
# Nothing is drawn: that needs a browser, see slicer-demo.
#
# Set GUIX to override the guix invocation, as for the other tests.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
GUIX=${GUIX:-guix}

# shellcheck disable=SC2016
$GUIX shell -L "$REPO_ROOT/systole" --container \
    --expose="$REPO_ROOT/tests/web=/src" \
    itk-web:wheel vtk-web:wheel slicer-web-wheels pyodide-numpy-prebuilt \
    pyodide-for-slicer-prebuilt node bash-minimal \
    -- bash -euc '
wheels=$GUIX_ENVIRONMENT/share/pyodide-wheels
node /src/load-wheels.mjs "$GUIX_ENVIRONMENT/lib/pyodide" \
    /src/slicer/use-slicer.py "$wheels"/numpy-*.whl "$wheels"/packaging-*.whl \
    "$wheels"/itk_libs-*.whl "$wheels"/vtk-*.whl "$wheels"/slicer_core-*.whl \
    "$wheels"/slicer_modules_core-*.whl "$wheels"/slicerweb-*.whl'

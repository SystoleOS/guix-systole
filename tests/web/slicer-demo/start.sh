#!/usr/bin/env bash
# Serve a page where Slicer shows an image, on this computer only, until
# Ctrl-C.  It is the page of vtk-demo with another scene.
#
# usage: start.sh [PORT]
#
# Set GUIX to override the guix invocation, as for the tests.

set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$HERE/../../.." && pwd)"
GUIX=${GUIX:-guix}
PORT=${1:-8765}

PAGE=$(mktemp -d)
trap 'rm -r "$PAGE"' EXIT
cp "$HERE/scene.py" "$HERE/../vtk-demo/main.js" "$PAGE"
sed -e 's/VTK in the browser/Slicer in the browser/' \
    -e 's/aria-label="[^"]*"/aria-label="Three slices and a 3D view of three balls"/' \
    -e 's/width: 800px; height: 600px/width: 1000px; height: 800px/' \
    -e 's/width="800" height="600"/width="1000" height="800"/' \
    -e 's/When the ball is there: drag/When the balls are there: drag the yellow point in any view. In the 3D view, drag/' \
    "$HERE/../vtk-demo/index.html" > "$PAGE/index.html"

# shellcheck disable=SC2016
$GUIX shell -L "$REPO_ROOT/systole" \
    itk-web:wheel vtk-web:wheel slicer-web-wheels pyodide-numpy-prebuilt \
    pyodide-for-slicer-prebuilt python bash-minimal coreutils \
    -- bash -euc '
cd "$1"
ln -s "$GUIX_ENVIRONMENT/lib/pyodide" pyodide
ln -s "$GUIX_ENVIRONMENT"/share/pyodide-wheels/*.whl .
# In this order: a wheel may need libraries of those before it.
printf "%s\n" numpy-*.whl packaging-*.whl itk_libs-*.whl vtk-*.whl \
    slicer_core-*.whl slicer_modules_core-*.whl slicerweb-*.whl > wheel.txt
echo "Open http://localhost:$2/ in a browser; Ctrl-C here stops the server."
exec python3 -m http.server --bind 127.0.0.1 "$2"' serve "$PAGE" "$PORT"

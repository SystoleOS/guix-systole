#!/usr/bin/env bash
# Serve a page where ITK filters an image and VTK shows it, on this computer
# only, until Ctrl-C.  It is the page of vtk-demo with another scene.
#
# usage: start.sh [PORT]
#
# Set GUIX to override the guix invocation, as for the tests.

set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$HERE/../../.." && pwd)"
GUIX=${GUIX:-guix}
export GUIX
PORT=${1:-8765}

PAGE=$(mktemp -d)
trap 'rm -r "$PAGE"' EXIT
"$HERE/../itk/make-wheel.sh" "$PAGE"
cp "$HERE/scene.py" "$HERE/../vtk-demo/main.js" "$PAGE"
sed -e 's/VTK in the browser/ITK and VTK in the browser/' \
    -e 's/aria-label="[^"]*"/aria-label="Three balls in a box"/' \
    -e 's/When the ball is there/When the balls are there/' \
    "$HERE/../vtk-demo/index.html" > "$PAGE/index.html"

# shellcheck disable=SC2016
$GUIX shell -L "$REPO_ROOT/systole" \
    itk-web:wheel vtk-web:wheel pyodide-prebuilt python bash-minimal coreutils \
    -- bash -euc '
cd "$1"
ln -s "$GUIX_ENVIRONMENT/lib/pyodide" pyodide
ln -s "$GUIX_ENVIRONMENT"/share/pyodide-wheels/{itk_libs,vtk}-*.whl .
# In this order: itk_check needs the libraries of itk_libs.
printf "%s\n" itk_libs-*.whl vtk-*.whl itk_check-*.whl > wheel.txt
echo "Open http://localhost:$2/ in a browser; Ctrl-C here stops the server."
exec python3 -m http.server --bind 127.0.0.1 "$2"' serve "$PAGE" "$PORT"

#!/usr/bin/env bash
# Serve the demo page of vtk-web on this computer only, until Ctrl-C.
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

# shellcheck disable=SC2016
$GUIX shell -L "$REPO_ROOT/systole" \
    vtk-web:wheel pyodide-prebuilt python bash-minimal coreutils \
    -- bash -euc '
cd "$1"
ln -s "$2/index.html" "$2/main.js" "$2/scene.py" .
ln -s "$GUIX_ENVIRONMENT/lib/pyodide" pyodide
ln -s "$GUIX_ENVIRONMENT"/share/pyodide-wheels/vtk-*.whl .
echo vtk-*.whl > wheel.txt
echo "Open http://localhost:$3/ in a browser; Ctrl-C here stops the server."
exec python3 -m http.server --bind 127.0.0.1 "$3"' serve "$PAGE" "$HERE" "$PORT"

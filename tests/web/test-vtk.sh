#!/usr/bin/env bash
# Install the wheel of vtk-web in Pyodide, in Node.js, and check numbers that
# VTK computes.
#
# Nothing is drawn: that takes a browser, see tests/web/vtk-demo.
#
# Set GUIX to override the guix invocation, as for the other tests.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
GUIX=${GUIX:-guix}

# shellcheck disable=SC2016
$GUIX shell -L "$REPO_ROOT/systole" --container \
    --expose="$REPO_ROOT/tests/web/vtk=/src" \
    vtk-web:wheel pyodide-prebuilt node bash-minimal \
    -- bash -euc '
node /src/load-vtk.mjs "$GUIX_ENVIRONMENT/lib/pyodide" \
    "$GUIX_ENVIRONMENT"/share/pyodide-wheels/vtk-*.whl /src/use-vtk.py'

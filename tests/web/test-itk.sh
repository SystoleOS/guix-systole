#!/usr/bin/env bash
# Compile a Python extension against itk-web, that reads an image and filters
# it, and run it in Pyodide, in Node.js.  Its numbers must be those of the same
# code with the insight-toolkit of Guix on this computer.
#
# Set GUIX to override the guix invocation, as for the other tests.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
GUIX=${GUIX:-guix}
export GUIX

WHEEL=$(mktemp -d)
trap 'rm -r "$WHEEL"' EXIT
"$REPO_ROOT/tests/web/itk/make-wheel.sh" "$WHEEL"

# shellcheck disable=SC2016
$GUIX shell -L "$REPO_ROOT/systole" --container \
    --expose="$REPO_ROOT/tests/web=/src" --expose="$WHEEL=/wheel" \
    itk-web:wheel pyodide-prebuilt node bash-minimal \
    -- bash -euc '
node /src/load-wheels.mjs "$GUIX_ENVIRONMENT/lib/pyodide" /src/itk/use-itk.py \
    "$GUIX_ENVIRONMENT"/share/pyodide-wheels/itk_libs-*.whl /wheel/*.whl'

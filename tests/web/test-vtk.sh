#!/usr/bin/env bash
# Install the wheel of vtk-web in Pyodide, in Node.js, and check numbers that
# VTK computes.  Then run the demo page with stand-ins for a browser: it must
# say what is wrong when WebGL fails, and get through all steps when it works.
# Draw in many other ways too, to see that the shaders fit in the limits of
# browsers with protection against fingerprinting.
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
    --expose="$REPO_ROOT/tests/web/load-wheels.mjs=/load-wheels.mjs" \
    --expose="$REPO_ROOT/tests/web/vtk-demo=/demo" \
    vtk-web:wheel pyodide-prebuilt node bash-minimal coreutils \
    -- bash -euc '
wheel=$(echo "$GUIX_ENVIRONMENT"/share/pyodide-wheels/vtk-*.whl)
mkdir /tmp/page
cp /demo/main.js /demo/scene.py "$wheel" /tmp/page
basename "$wheel" > /tmp/page/wheel.txt
ln -s "$GUIX_ENVIRONMENT/lib/pyodide" /tmp/page/pyodide
cp -r /tmp/page /tmp/many
cp /src/draw-many.py /tmp/many/scene.py
cp -r /tmp/page /tmp/again
cp /src/draw-again.py /tmp/again/scene.py

# The checks are independent, so run them at the same time.
node /load-wheels.mjs "$GUIX_ENVIRONMENT/lib/pyodide" /src/use-vtk.py "$wheel" &
pids=$!
for case in no-webgl no-context gl-error no-link empty hidden simulated; do
    node /src/check-page.mjs /tmp/page $case &
    pids="$pids $!"
done
for case in many again; do
    node /src/check-page.mjs /tmp/$case $case &
    pids="$pids $!"
done
status=0
for pid in $pids; do wait $pid || status=1; done
exit $status'

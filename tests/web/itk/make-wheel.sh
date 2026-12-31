#!/usr/bin/env bash
# Compile the ITK filters of filters.h for this computer and for Pyodide, and
# pack a wheel to compare the two: with the module, an artificial image and the
# numbers that the filters gave here.
#
# usage: make-wheel.sh OUTPUT-DIRECTORY
#
# Set GUIX to override the guix invocation, as for the tests.

set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$HERE/../../.." && pwd)"
GUIX=${GUIX:-guix}
OUTPUT="$(cd "$1" && pwd)"

WORK=$(mktemp -d)
trap 'rm -r "$WORK"' EXIT
mkdir "$WORK/native" "$WORK/web"

# Two containers: the header paths of one compiler would confuse the other.
# The newest gcc-toolchain cannot compile std::isnan, so take the version that
# compiled insight-toolkit.
# shellcheck disable=SC2016
$GUIX shell -L "$REPO_ROOT/systole" --container \
    --expose="$HERE=/src" --share="$WORK/native=/work" \
    insight-toolkit gcc-toolchain@14 cmake-minimal make python \
    bash-minimal coreutils \
    -- bash -euc '
cd /work
{
    cmake -S /src -B /tmp/build -DNATIVE=ON -DCMAKE_BUILD_TYPE=Release
    cmake --build /tmp/build -j2
} > log 2>&1 || { tail -n 50 log; exit 1; }
python3 /src/make-image.py image.nii.gz
/tmp/build/native image.nii.gz > native.txt' &
native=$!

# shellcheck disable=SC2016
$GUIX shell -L "$REPO_ROOT/systole" --container \
    --expose="$HERE=/src" --share="$WORK/web=/work" \
    --expose="$REPO_ROOT/systole/systole/packages/assets/web=/assets" \
    itk-web emscripten pyodide-xbuildenv-prebuilt cmake-minimal make \
    python node bash-minimal coreutils \
    -- bash -euc '
cd /work
python=$GUIX_ENVIRONMENT/lib/pyodide-xbuildenv/pyodide-root/cpython
abi="-fwasm-exceptions -sSUPPORT_LONGJMP=wasm"
link="$abi -sSIDE_MODULE=1 -Wl,-rpath,\$ORIGIN/itk_libs"
{
    cmake -S /src -B /tmp/build -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_TOOLCHAIN_FILE=/assets/cmake/Platform/Emscripten.cmake \
        -DEMSCRIPTEN_ROOT_PATH="$GUIX_ENVIRONMENT/lib/emscripten" \
        -DCMAKE_MODULE_PATH=/assets/cmake \
        -DCMAKE_CXX_FLAGS="-fPIC $abi" \
        -DCMAKE_MODULE_LINKER_FLAGS="$link" \
        -DCMAKE_SKIP_RPATH=ON \
        -DITK_DIR="$GUIX_ENVIRONMENT/lib/cmake/ITK-5.4" \
        -DPYTHON_INCLUDE="$python/installs/python-3.14.2/include/python3.14"
    cmake --build /tmp/build -j2
} > log 2>&1 || { tail -n 50 log; exit 1; }
cp /tmp/build/itk_probe.so .' &
web=$!

status=0
wait $native || status=1
wait $web || status=1
[ $status = 0 ] || exit 1

$GUIX shell python -- python3 \
    "$REPO_ROOT/systole/systole/packages/assets/web/make-wheel.py" \
    --name itk-check --version 1.0 --license GPL-3.0-or-later \
    --summary "Test of ITK in Pyodide" \
    --platform pyemscripten_2026_0_wasm32 --output "$OUTPUT" \
    "$WORK/web/itk_probe.so=" "$HERE/itk_check.py=" \
    "$WORK/native/image.nii.gz=itk_check_data" \
    "$WORK/native/native.txt=itk_check_data"

#!/usr/bin/env bash
# Compile a Python extension that uses teem, LibArchive, JsonCpp, RapidJSON,
# SlicerExecutionModel and vtkAddon, and run it in Pyodide, in Node.js: in the
# release and in the variant with the faster loader.
#
# Set GUIX to override the guix invocation, as for the other tests.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
GUIX=${GUIX:-guix}

# Its FindOpenGL.cmake is what finds OpenGL for users of vtk-web.
SLICERWEB=$($GUIX build -L "$REPO_ROOT/systole" \
    -e '(@ (systole packages vtk-web) slicerweb-source)')

WHEEL=$(mktemp -d)
trap 'rm -r "$WHEEL"' EXIT

# shellcheck disable=SC2016
$GUIX shell -L "$REPO_ROOT/systole" --container \
    --expose="$REPO_ROOT/tests/web/slicer-deps=/src" --share="$WHEEL=/wheel" \
    --expose="$REPO_ROOT/systole/systole/packages/assets/web=/assets" \
    --expose="$SLICERWEB/cmake=/slicerweb-cmake" \
    teem-web libarchive-web jsoncpp-web rapidjson-for-slicer \
    slicerexecutionmodel-web vtkaddon-web vtk-web itk-web \
    emscripten pyodide-xbuildenv-prebuilt cmake-minimal make python \
    bash-minimal coreutils \
    -- bash -euc '
env=$GUIX_ENVIRONMENT
python=$env/lib/pyodide-xbuildenv/pyodide-root/cpython/installs/python-3.14.2
abi="-fwasm-exceptions -sSUPPORT_LONGJMP=wasm"
{
    cmake -S /src -B /tmp/build -DCMAKE_BUILD_TYPE=Release \
        -DCMAKE_TOOLCHAIN_FILE=/assets/cmake/Platform/Emscripten.cmake \
        -DEMSCRIPTEN_ROOT_PATH="$env/lib/emscripten" \
        -DCMAKE_MODULE_PATH="/assets/cmake;/slicerweb-cmake" \
        -DCMAKE_PREFIX_PATH="$env" \
        -DCMAKE_CXX_FLAGS="-fPIC $abi" \
        -DCMAKE_MODULE_LINKER_FLAGS="$abi -sSIDE_MODULE=1 \
-Wl,-rpath,\$ORIGIN -Wl,-rpath,\$ORIGIN/../vtk_libs \
-Wl,-rpath,\$ORIGIN/../itk_libs" \
        -DCMAKE_SKIP_RPATH=ON \
        -DVTK_DIR="$env/lib/cmake/vtk" \
        -DITK_DIR="$env/lib/cmake/ITK-5.4" \
        -DSlicerExecutionModel_DIR="$env/lib" \
        -DLibArchive_INCLUDE_DIR="$env/include" \
        -DLibArchive_LIBRARY="$env/lib/libarchive.so" \
        -DPython3_EXECUTABLE="$env/bin/python3" \
        -DPython3_INCLUDE_DIR="$python/include/python3.14"
    cmake --build /tmp/build -j4
} > /tmp/log 2>&1 || { tail -n 60 /tmp/log; exit 1; }
python3 /assets/make-wheel.py --name slicer-deps --version 1.0 \
    --license GPL-3.0-or-later --summary "Test of the libraries of Slicer" \
    --platform pyemscripten_2026_0_wasm32 --output /wheel \
    /tmp/build/slicer_deps_probe.so=slicer_deps /src/Scale.xml=slicer_deps \
    "$env/lib/libteem.so=slicer_deps" "$env/lib/libarchive.so=slicer_deps" \
    "$env/lib/ModuleDescriptionParser/libModuleDescriptionParser.so=slicer_deps" \
    "$env/lib/libvtkAddon.so=slicer_deps" "$env/lib/vtkAddonPython.so=slicer_deps"'

status=0
for pyodide in pyodide-prebuilt pyodide-for-slicer-prebuilt; do
    echo "== $pyodide"
    # shellcheck disable=SC2016
    $GUIX shell -L "$REPO_ROOT/systole" --container \
        --expose="$REPO_ROOT/tests/web=/src" --expose="$WHEEL=/wheel" \
        itk-web:wheel vtk-web:wheel pyodide-numpy-prebuilt "$pyodide" \
        node bash-minimal \
        -- bash -euc '
wheels=$GUIX_ENVIRONMENT/share/pyodide-wheels
node /src/load-wheels.mjs "$GUIX_ENVIRONMENT/lib/pyodide" \
    /src/slicer-deps/use-deps.py "$wheels"/numpy-*.whl \
    "$wheels"/itk_libs-*.whl "$wheels"/vtk-*.whl /wheel/*.whl' || status=1
done
exit $status

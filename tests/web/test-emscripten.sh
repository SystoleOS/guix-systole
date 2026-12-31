#!/usr/bin/env bash
# Compile for WebAssembly with the emscripten package and run the result in
# Node.js, step by step, up to a Python extension that Pyodide loads:
#
#   1. a C program;
#      and the HTML page for it;
#   2. a C++ program with WebAssembly exceptions and longjmp;
#   3. the same program, built by CMake;
#   4. a shared side module, loaded with dlopen;
#   5. a C++ extension module for Python, as a wheel, loaded by Pyodide.
#
# All in a container without network, where the store is read-only.  There is a
# compiler for the host in it too, whose header paths must not get in the way.
#
# Set GUIX to override the guix invocation, as for the other tests.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
GUIX=${GUIX:-guix}

# shellcheck disable=SC2086,SC2016
$GUIX shell -L "$REPO_ROOT/systole" --container \
    --expose="$REPO_ROOT/tests/web/emscripten=/src" \
    emscripten pyodide-prebuilt pyodide-xbuildenv-prebuilt \
    gcc-toolchain cmake-minimal make python node bash-minimal coreutils grep sed \
    -- bash -euc '
test -n "$C_INCLUDE_PATH"
mkdir /tmp/work
cd /tmp/work
abi="-O2 -fPIC -fwasm-exceptions -sSUPPORT_LONGJMP=wasm"
xbuildenv=$GUIX_ENVIRONMENT/lib/pyodide-xbuildenv
python=$xbuildenv/pyodide-root/cpython/installs/python-3.14.2

expect() {
    local step="$1" expected="$2" output
    shift 2
    output=$("$@")
    if [ "$output" != "$expected" ]; then
        echo "  FAILED $step: $output"
        return 1
    fi
    echo "  ok: $step: $output"
}

version() {
    expect "version" "5.0.3" emcc -dumpversion
    emcc --help > help.txt
    grep -q "Emscripten Compiler Frontend" help.txt
}

c() {
    emcc -O2 /src/hello.c -o hello.html
    grep -q hello.js hello.html
    expect "C program" "hello from C, sqrt(2) = 1.4142" node hello.js
}

cxx() {
    em++ $abi -std=c++20 /src/exceptions.cpp -o exceptions.js
    expect "C++ exceptions" "thrown destroyed=4 jumped=1 range=1" \
        node exceptions.js
}

cmake_build() {
    emcmake cmake -S /src -B cmake > cmake.log
    cmake --build cmake >> cmake.log
    expect "CMake" "thrown destroyed=4 jumped=1 range=1" \
        node cmake/exceptions.js
}

side_module() {
    em++ $abi -sSIDE_MODULE=1 /src/side.cpp -o side.wasm
    em++ $abi -sMAIN_MODULE=1 /src/main.cpp \
        --embed-file side.wasm@/side.wasm -o main.js
    expect "side module" "twice(21) = 42, caught negative: -1" node main.js
}

extension() {
    # The tag is what the Pyodide release says of itself.
    eval "$(grep -o "PYODIDE_ABI_VERSION ?= .*" \
                 $xbuildenv/pyodide-root/Makefile.envs | sed "s/ ?= /=/")"
    em++ $abi -sSIDE_MODULE=1 -I$python/include/python3.14 \
        /src/extension.cpp -o extension.so
    wheel=$(python3 /src/make-wheel.py extension.so \
                    pyemscripten_${PYODIDE_ABI_VERSION}_wasm32 .)
    expect "Pyodide wheel" \
        "Pyodide 314.0.7, Python 3.14.2 1.0 3.0 mean of an empty sequence" \
        node /src/load-wheel.mjs $GUIX_ENVIRONMENT/lib/pyodide $wheel
}

# The steps are independent, so run them at the same time.
pids=""
for step in version c cxx cmake_build side_module extension; do
    $step & pids="$pids $!"
done
status=0
for pid in $pids; do wait $pid || status=1; done
exit $status'

#!/usr/bin/env bash
# Bundle a small page with each version of the OpenBridge packages, in an
# environment of its own, and check in Node.js that the components work.
#
# No browser and no network: `guix shell --container' has neither.
#
# Set GUIX to override the guix invocation, as for the other tests.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
GUIX=${GUIX:-guix}

check() {
    local series="$1" expected="$2"
    echo "OpenBridge $series"
    # shellcheck disable=SC2086
    $GUIX shell -L "$REPO_ROOT/systole" --container \
        --expose="$REPO_ROOT/tests/web/openbridge=/page" \
        "openbridge-webcomponents-$series" \
        "openbridge-webcomponents-vue-$series" \
        node-vue node esbuild bash-minimal coreutils \
        -- bash -euc '
            cp -r /page /tmp/page
            cd /tmp/page
            ln -s "$GUIX_ENVIRONMENT/lib/node_modules" node_modules
            printf "{\"type\": \"module\"}" > package.json
            esbuild main.js --bundle --format=esm --minify --outdir=out \
                --loader:.ttf=file --loader:.svg=file \
                --metafile=meta.json --log-level=warning
            cp index.html out/
            test -s out/main.js
            test -s out/main.css
            node check.js meta.json "$1"' check "$expected"
}

# The environments are independent, so check them at the same time.
check 2.0 "2.0.0-next.155 Apache-2.0" & first=$!
check 2.1 "2.1.1 AGPL-3.0-only" & second=$!
status=0
wait "$first" || status=1
wait "$second" || status=1
exit "$status"

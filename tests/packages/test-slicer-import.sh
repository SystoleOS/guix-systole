#!/usr/bin/env bash
# Unit tests of the 'guix slicer-import' command, without network.
# Set GUIX to override the guix invocation, as in test-modules-load.sh.

set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
GUIX=${GUIX:-guix}

# shellcheck disable=SC2086
exec $GUIX repl -L "$REPO_ROOT/systole" -- "$REPO_ROOT/tests/packages/check-slicer-import.scm"

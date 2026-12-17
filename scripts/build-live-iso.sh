#!/usr/bin/env bash
# Build the Systole live ISO (the boot medium for systole-anywhere).
# Copyright © 2026 Rafael Palomar <rafael.palomar@ous-research.no>
# SPDX-License-Identifier: GPL-3.0-or-later
#
# Produces, in the output directory:
#   systole-live-<id>.iso           the image
#   systole-live-<id>.channels.scm  the exact channels it was built from
#   SHA256SUMS                      checksums of both (appended)
#
# Release mode (default): requires a clean tree whose HEAD is already on
# origin/main, i.e. already authenticated by the channel's signed history.
# The channels file is channels-lock.scm with guix-systole pinned to HEAD,
# so the ISO, the guix inside it and the systems it installs are one
# commit.  No key or signature is needed to build.
#
# Dev mode (--dev): builds from the working tree (-L systole) with
# channels-lock.scm unchanged.  For testing unpublished changes only.

set -euo pipefail

REPO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
LOCK="$REPO_DIR/channels-lock.scm"
OUT_DIR="$REPO_DIR/artifacts"
DEV=false
SSH_KEYS=()
ARCHIVE_KEYS=()

die() { echo "build-live-iso: $*" >&2; exit 1; }
info() { echo "build-live-iso: $*" >&2; }

usage() {
    cat <<EOF
Usage: $0 --authorized-key FILE [--authorized-key FILE ...]
          [--archive-key FILE ...] [--output-dir DIR] [--dev]

  --authorized-key FILE  SSH public key allowed to log in as root (repeatable,
                         at least one)
  --archive-key FILE     guix archive public key of a deployer, e.g.
                         /etc/guix/signing-key.pub (repeatable; needed for
                         systole-anywhere to push a prebuilt closure)
  --output-dir DIR       default: artifacts/
  --dev                  build from the working tree; see header
EOF
    exit "${1:-0}"
}

while [[ $# -gt 0 ]]; do
    case $1 in
        --authorized-key) [[ -f ${2:-} ]] || die "no such file: ${2:-}"
                          SSH_KEYS+=("$2"); shift 2 ;;
        --archive-key)    [[ -f ${2:-} ]] || die "no such file: ${2:-}"
                          ARCHIVE_KEYS+=("$2"); shift 2 ;;
        --output-dir)     OUT_DIR="$2"; shift 2 ;;
        --dev)            DEV=true; shift ;;
        -h|--help)        usage ;;
        *)                usage 1 ;;
    esac
done

[[ ${#SSH_KEYS[@]} -gt 0 ]] || die "at least one --authorized-key is required"
for k in "${SSH_KEYS[@]}"; do
    grep -qE '^(ssh-(ed25519|rsa)|ecdsa-sha2-)' "$k" \
        || die "$k does not look like an SSH public key"
    grep -q 'PRIVATE KEY' "$k" && die "$k is a PRIVATE key"
done
for k in "${ARCHIVE_KEYS[@]}"; do
    grep -q '^(public-key' "$k" || die "$k is not a guix archive public key"
done

cd "$REPO_DIR"
mkdir -p "$OUT_DIR"
OUT_DIR="$(cd "$OUT_DIR" && pwd)"
COMMIT="$(git rev-parse HEAD)"
SHORT="$(git rev-parse --short=12 HEAD)"

if $DEV; then
    ID="$SHORT-dev$(git diff --quiet HEAD || echo -dirty)"
    LOAD_PATH=(-L "$REPO_DIR/systole" -L "$REPO_DIR/system")
    CHANNELS="$OUT_DIR/systole-live-$ID.channels.scm"
    cp "$LOCK" "$CHANNELS"
    info "DEV build: modules from the working tree, channels-lock.scm as is"
else
    git diff --quiet HEAD && [[ -z $(git status --porcelain) ]] \
        || die "tree is not clean (use --dev for unpublished work)"
    git merge-base --is-ancestor HEAD origin/main \
        || die "HEAD $SHORT is not on origin/main (use --dev for unpublished work)"
    ID="$SHORT"
    # system/ is not part of the channel, so the live OS module always
    # comes from the (clean) checkout; systole/ comes from the channel.
    LOAD_PATH=(-L "$REPO_DIR/system")
    CHANNELS="$OUT_DIR/systole-live-$ID.channels.scm"
    # Pin guix-systole to HEAD: replace the first (commit ...) after
    # (name 'guix-systole).
    awk -v c="$COMMIT" '
        /\(name .guix-systole\)/ { in_s = 1 }
        in_s && /\(commit "/ { sub(/\(commit "[0-9a-f]+"/, "(commit \"" c "\""); in_s = 0 }
        { print }' "$LOCK" > "$CHANNELS"
    grep -q "$COMMIT" "$CHANNELS" || die "could not pin guix-systole in $CHANNELS"
fi

ISO="$OUT_DIR/systole-live-$ID.iso"

scm_string() {  # print FILE contents as a Scheme string literal
    local s
    s="$(cat "$1")"; s="${s//\\/\\\\}"; s="${s//\"/\\\"}"
    printf '"%s"' "$s"
}

EXPR="((@ (os live) systole-live-os) #:authorized-keys (list"
for k in "${SSH_KEYS[@]}"; do EXPR+=" $(scm_string "$k")"; done
EXPR+=") #:archive-keys (list"
for k in "${ARCHIVE_KEYS[@]}"; do EXPR+=" $(scm_string "$k")"; done
EXPR+=") #:channels-file \"$CHANNELS\")"

info "building $ISO (channels: $CHANNELS)"
GC_ROOT="$ISO.gcroot"
guix time-machine -C "$CHANNELS" -- \
     system image -t iso9660 "${LOAD_PATH[@]}" -r "$GC_ROOT" -e "$EXPR" >/dev/null
cp --no-preserve=mode "$(readlink -f "$GC_ROOT")" "$ISO"
rm -f "$GC_ROOT"

(cd "$OUT_DIR" && sha256sum "$(basename "$ISO")" "$(basename "$CHANNELS")" >> SHA256SUMS)
info "done:"
(cd "$OUT_DIR" && tail -n 2 SHA256SUMS)

#!/usr/bin/env bash
# Clean-machine acceptance test: Slicer from substitutes only, no builds.
# Copyright © 2026 Rafael Palomar <rafael.palomar@ous-research.no>
# SPDX-License-Identifier: GPL-3.0-or-later
#
# On a fresh Ubuntu machine (a VM, or a privileged container), as root:
#
#   1. installs Guix (Ubuntu's guix package) and Xvfb, if missing;
#   2. authorizes the signing key of substitutes.systoleos.io;
#   3. writes the channels the build hub built guix-systole COMMIT with
#      (scripts/slicer-dev-channels; COMMIT defaults to the last one the hub
#      built, from its health beacon);
#   4. GATE: `guix shell -m manifest.scm --dry-run` for slicer-bundle-5.12
#      must download everything: it fails if any package derivation would be
#      built (only trivial local derivations, such as the profile, are
#      allowed);
#   5. GATE: the real `guix shell` (timed) must not run any build phase;
#   6. GATE: Slicer starts under Xvfb and passes tests/slicer/smoke-test.py
#      and tests/slicer/bundle-test.py (timed).
#
# Do not run it on a workstation: it installs packages, changes the Guix
# ACL, and fills /gnu/store with the Slicer stack.
#
#   sudo tests/manual/test-clean-machine-substitutes.sh [COMMIT]
#
# Tunables (environment):
#   SUBSTITUTE_URLS  substitute servers, in order (default: the hub, then
#                    nonguix, bordeaux and ci.guix.gnu.org)
#   PACKAGES         manifest packages (default: slicer-bundle-5.12)
#   WORKDIR          where channels, manifest, profile and logs go
#                    (default: /var/tmp/systole-acceptance)
#   MAX_MINUTES      fail if the real `guix shell' takes longer (default: 60)
#   TESTS_REF        guix-systole ref the test scripts are fetched from when
#                    this script does not run from a checkout (default: COMMIT)
#
# In a container, run it with --privileged (guix-daemon needs namespaces);
# without systemd the script starts guix-daemon itself.
#
# Exit 0 = all gates passed, 1 = a gate failed, 2 = setup error.

set -euo pipefail

HUB="${HUB:-https://substitutes.systoleos.io}"
RAW="${RAW:-https://raw.githubusercontent.com/SystoleOS/guix-systole}"
SUBSTITUTE_URLS="${SUBSTITUTE_URLS:-$HUB https://substitutes.nonguix.org https://bordeaux.guix.gnu.org https://ci.guix.gnu.org}"
PACKAGES="${PACKAGES:-slicer-bundle-5.12}"
WORKDIR="${WORKDIR:-/var/tmp/systole-acceptance}"
MAX_MINUTES="${MAX_MINUTES:-60}"
COMMIT="${1:-${COMMIT:-}}"

# Signing key of substitutes.systoleos.io (doc/slicer-development.md).
HUB_KEY='(public-key (ecc (curve Ed25519)
  (q #BDA8A12E3AAC702388C280F5004F01C989B7A8F98513A812EA97703793D99FFA#)))'

# Derivations a profile always builds locally (#:local-build? #t), in a few
# seconds, whatever the substitutes: the profile and its hooks, and the
# channel instances of `guix time-machine'.
TRIVIAL_RE='-(profile|inferior-script\.scm|guix-systole|systole-artwork|nonguix|guix-package-cache|ca-certificate-bundle|fonts-dir|info-dir|manual-database|emacs-subdirs|glib-schemas|gtk-icon-themes|gtk-im-modules|xdg-desktop-database|xdg-mime-database|gdk-pixbuf-loaders|texlive-configuration|ghc-package-cache|linux-module-database|guix-command|guix-module-union|guix-.*-modules|compute-guix-derivation|config\.scm)\.drv$'

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_DIR="$(cd "$SCRIPT_DIR/../.." && pwd)"

failed=0
summary=()
note() { printf '\n== %s\n' "$*"; }
pass() { summary+=("ok    $*"); echo "ok    $*"; }
fail() { summary+=("FAIL  $*"); echo "FAIL  $*"; failed=1; }
die()  { echo "ERROR $*" >&2; exit 2; }
now()  { date +%s; }
mins() { awk -v s="$1" 'BEGIN { printf "%dm%02ds", s / 60, s % 60 }'; }

[[ $(id -u) -eq 0 ]] || die "run as root (it installs Guix and changes its ACL)"
mkdir -p "$WORKDIR"
cd "$WORKDIR"
exec > >(tee -a "$WORKDIR/acceptance.log") 2>&1
echo "acceptance test started $(date -u +%FT%TZ) on $(uname -srm)"
[[ -r /etc/os-release ]] && sed -n 's/^PRETTY_NAME=//p' /etc/os-release

# ---------------------------------------------------------------------------
note "1. Guix and Xvfb"
t0=$(now)
if ! command -v guix >/dev/null; then
  command -v apt-get >/dev/null || die "no guix and no apt-get: install Guix first"
  DEBIAN_FRONTEND=noninteractive apt-get update -q
  DEBIAN_FRONTEND=noninteractive apt-get install -y -q guix
fi
if ! command -v xvfb-run >/dev/null; then
  DEBIAN_FRONTEND=noninteractive apt-get install -y -q xvfb xauth
fi
command -v curl >/dev/null || DEBIAN_FRONTEND=noninteractive apt-get install -y -q curl
daemon_up() { guix build --dry-run -e '(@ (gnu packages base) hello)' >/dev/null 2>&1; }
if ! daemon_up; then
  if [[ -d /run/systemd/system ]]; then
    systemctl enable --now guix-daemon
  else
    echo "no systemd: starting guix-daemon"
    nohup guix-daemon --build-users-group=guixbuild >"$WORKDIR/guix-daemon.log" 2>&1 &
    sleep 3
  fi
  daemon_up || die "guix-daemon is not running"
fi
guix --version | head -n 1
pass "Guix installed and running ($(mins $(( $(now) - t0 ))))"

# ---------------------------------------------------------------------------
note "2. Substitute keys"
guix archive --authorize <<<"$HUB_KEY"
# Keys of the Guix build farms, shipped with Guix (the Ubuntu package does not
# always authorize them).
for k in /usr/share/guix/ci.guix.gnu.org.pub /usr/share/guix/bordeaux.guix.gnu.org.pub; do
  [[ -r $k ]] && guix archive --authorize <"$k"
done
# The nonguix key, for nonguix packages in the closure that the hub does not
# mirror.
guix archive --authorize <<'EOF'
(public-key (ecc (curve Ed25519)
  (q #C1FD53E5D4CE971933EC50C9F307AE2171A2D3B52C804642A7A35F84F3A4EA98#)))
EOF
pass "substitutes.systoleos.io, Guix and nonguix keys authorized"

# ---------------------------------------------------------------------------
note "3. Channels"
if [[ -z $COMMIT ]]; then
  COMMIT=$(curl -fsS --max-time 30 "$HUB/ci-status.txt" \
             | sed -n 's/.*guix-systole=\([0-9a-f]\{40\}\).*/\1/p' | head -n 1)
  [[ -n $COMMIT ]] || die "no guix-systole= commit in $HUB/ci-status.txt"
fi
echo "guix-systole commit: $COMMIT"
curl -fsS --max-time 30 -o slicer-dev-channels "$RAW/$COMMIT/scripts/slicer-dev-channels" \
  || die "cannot fetch scripts/slicer-dev-channels at $COMMIT"
bash slicer-dev-channels "$COMMIT" > channels.scm
cat channels.scm

{ echo "(specifications->manifest"
  echo " (list"
  for p in $PACKAGES; do echo "  \"$p\""; done
  echo " ))"; } > manifest.scm
cat manifest.scm

TM=(guix time-machine -C channels.scm --substitute-urls="$SUBSTITUTE_URLS" --)

# Guix itself at the pinned commit: timed and reported, not gated (it comes
# from the Guix build farms, not from the hub).
t0=$(now)
"${TM[@]}" describe > guix-pull.log 2>&1 || { tail -n 30 guix-pull.log; die "guix time-machine failed"; }
pull_secs=$(( $(now) - t0 ))
if grep -q "compiling\|building guix" guix-pull.log; then
  echo "note: guix time-machine compiled Guix itself (no substitute for it)"
fi
pass "pinned Guix ready via time-machine ($(mins "$pull_secs"))"

# ---------------------------------------------------------------------------
note "4. GATE: dry run downloads everything"
# Without grafts, so that the dry run lists the whole closure: with grafts,
# guix shell only knows what to graft after downloading the ungrafted
# packages, and graft derivations (built locally, but no compilation) carry
# the package names.
"${TM[@]}" shell -m manifest.scm --no-grafts --dry-run \
  --substitute-urls="$SUBSTITUTE_URLS" > dry-run.log 2>&1 \
  || { tail -n 30 dry-run.log; die "guix shell --dry-run failed"; }
sed -En '/(would|will) be built:/,/^[^ ]/p' dry-run.log | grep -o '/gnu/store/[^ ]*\.drv' \
  | sort -u > would-build.txt || true
grep -Ev -e "$TRIVIAL_RE" would-build.txt > would-build-real.txt || true
downloads=$(grep -oE '[0-9.]+ [KMG]?i?B? ?(would be|will be) downloaded|[0-9]+ items would be downloaded' dry-run.log | tail -n 1 || true)
if [[ -s would-build-real.txt ]]; then
  fail "dry run: $(wc -l < would-build-real.txt) derivation(s) would be BUILT:"
  sed 's/^/        /' would-build-real.txt
else
  pass "dry run: nothing to build ($(wc -l < would-build.txt) trivial local derivations; ${downloads:-downloads listed in dry-run.log})"
fi

# ---------------------------------------------------------------------------
note "5. GATE: real run (timed), no build phase"
t0=$(now)
"${TM[@]}" shell -m manifest.scm -r "$WORKDIR/profile" --verbosity=3 \
  --substitute-urls="$SUBSTITUTE_URLS" -- true > shell.log 2>&1 \
  || { tail -n 40 shell.log; die "guix shell failed"; }
shell_secs=$(( $(now) - t0 ))
# Package builds run the phases of a build system; downloads, grafts and
# profile hooks do not.
if grep -q "starting phase" shell.log; then
  fail "real run built packages from source:"
  grep -o "building /gnu/store/[^ ]*\.drv" shell.log | sort -u | grep -Ev -e "$TRIVIAL_RE" | sed 's/^/        /'
else
  pass "real run: substitutes only"
fi
if (( shell_secs > MAX_MINUTES * 60 )); then
  fail "real run took $(mins "$shell_secs") (> ${MAX_MINUTES}m)"
else
  pass "real run took $(mins "$shell_secs")"
fi
du -sh "$(readlink -f "$WORKDIR/profile")" 2>/dev/null || true
echo "closure size: $(guix size "$(readlink -f "$WORKDIR/profile")" 2>/dev/null | tail -n 1)"

# ---------------------------------------------------------------------------
note "6. GATE: Slicer smoke launch under Xvfb"
tests="$WORKDIR/tests"
mkdir -p "$tests"
for t in smoke-test.py bundle-test.py; do
  if [[ -r $REPO_DIR/tests/slicer/$t ]]; then
    cp "$REPO_DIR/tests/slicer/$t" "$tests/$t"
  else
    curl -fsS --max-time 30 -o "$tests/$t" "$RAW/${TESTS_REF:-$COMMIT}/tests/slicer/$t" \
      || { echo "no $t at ${TESTS_REF:-$COMMIT}; skipped"; rm -f "$tests/$t"; }
  fi
done

slicer_home="$WORKDIR/slicer-home"   # a first launch: no settings, no caches
run_slicer() {   # NAME ARGS...
  local name=$1; shift
  rm -rf "$slicer_home"; mkdir -p "$slicer_home"
  local t0; t0=$(now)
  set +e
  # shellcheck disable=SC2016  # expanded by the inner shell
  env -i HOME="$slicer_home" PATH="$WORKDIR/profile/bin:/usr/bin:/bin" LANG=C.UTF-8 \
      bash -c '. "$1/etc/profile"; shift; exec timeout 600 xvfb-run -a -s "-screen 0 1920x1080x24" "$@"' \
      sh "$WORKDIR/profile" Slicer --no-splash "$@" > "slicer-$name.log" 2>&1
  local rc=$?
  set -e
  cp "$slicer_home"/Slicer-*/*.log "slicer-$name.app.log" 2>/dev/null || true
  echo "$rc $(( $(now) - t0 ))"
}

read -r rc secs < <(run_slicer startup --python-code "slicer.util.exit(0)")
if [[ $rc -eq 0 ]]; then
  pass "Slicer starts and exits with its main window ($(mins "$secs"), first launch)"
else
  fail "Slicer startup exited with $rc; see $WORKDIR/slicer-startup.log"
fi
for t in smoke-test.py bundle-test.py; do
  [[ -r $tests/$t ]] || continue
  read -r rc secs < <(run_slicer "${t%.py}" --python-script "$tests/$t")
  grep -E '^(SMOKE|BUNDLE) ' "slicer-${t%.py}.log" | sed 's/^/        /' || true
  if [[ $rc -eq 0 ]]; then
    pass "$t ($(mins "$secs"))"
  else
    fail "$t exited with $rc; see $WORKDIR/slicer-${t%.py}.log"
  fi
done

# ---------------------------------------------------------------------------
note "Summary (guix-systole $COMMIT)"
printf '%s\n' "${summary[@]}"
echo "logs in $WORKDIR"
exit "$failed"

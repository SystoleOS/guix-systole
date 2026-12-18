#!/usr/bin/env bash
# Test of a Slicer development environment (doc/slicer-development.md):
# the Qt plugins of modules come from the profile and from the build tree.
#
# In a temporary directory, as an extension developer would:
#   1. load etc/slicer-dev/envrc (direnv's functions stubbed), with a
#      manifest of slicer-5.12, the SubjectHierarchy module package and the
#      build tools;
#   2. build the Units module of the Slicer source as an extension (a
#      project with find_package(Slicer)), into build/;
#   3. run Slicer offscreen, which loads the modules of build/ through
#      SLICER_ADDITIONAL_MODULE_PATHS, and check that the designer plugins of
#      SubjectHierarchy (profile) and of Units (build tree) are available to
#      QUiLoader, i.e. for the .ui files of scripted modules.
#
#   tests/slicer/sdk-test.sh
#
# By default the packages are those of this checkout (guix -L systole) on the
# guix and nonguix commits of channels-lock.scm, the ones the build hub uses.
# SLICER_SDK_CHANNELS=FILE uses a channels file instead (e.g. from
# scripts/slicer-dev-channels, to test a commit the hub built), without -L.
# Set KEEP=1 to keep the temporary directory.
#
# Exit 0 = pass, 1 = fail, 2 = setup error.

# The direnv functions below are called by the envrc it sources.
# shellcheck disable=SC2317,SC1090
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
work=$(mktemp -d "${TMPDIR:-/tmp}/slicer-sdk-test.XXXXXX")
if [[ -n ${KEEP:-} ]]; then
  echo "work directory: $work"
else
  trap 'rm -rf "$work"' EXIT
fi
cd "$work"

die() { echo "ERROR $*" >&2; exit 2; }

if [[ -n ${SLICER_SDK_CHANNELS:-} ]]; then
  cp "$SLICER_SDK_CHANNELS" channels.scm
else
  # channels-lock.scm without guix-systole, which comes from this checkout.
  guix repl -- /dev/stdin "$REPO_ROOT/channels-lock.scm" > channels.scm <<'EOF' \
    || die "cannot write channels.scm"
(use-modules (ice-9 match) (ice-9 pretty-print) (srfi srfi-1))
(define (name-of form)
  (any (match-lambda (('name ('quote n)) n) (_ #f)) (cdr form)))
(match (call-with-input-file (cadr (command-line)) read)
  (('list channels ...)
   (pretty-print
    `(list ,@(filter (lambda (c) (memq (name-of c) '(guix nonguix systole-artwork)))
                     channels)))))
EOF
  export SLICER_SDK_LOAD_PATH="$REPO_ROOT/systole"
fi

cat > manifest.scm <<'EOF'
(specifications->manifest
 (list "slicer-5.12" "slicer-subjecthierarchy-5.12"
       "cmake" "ninja" "gcc-toolchain@14"))
EOF

# 1. The development environment, from the envrc template.
# direnv's functions, called by the envrc.
watch_file() { :; }
source_env() { . "$1"; }
log_status() { echo "envrc: $*"; }
log_error() { echo "envrc: $*" >&2; }
cp "$REPO_ROOT/etc/slicer-dev/envrc" .envrc
# shellcheck disable=SC1091
. ./.envrc || die "the envrc did not load"
profile="$work/.guix-sdk/profile"
[[ -x $profile/bin/Slicer ]] || die "no Slicer in the development profile"

# 2. An extension: the Units module of the Slicer source, built on its own.
source=$(guix time-machine -C channels.scm -- build -S slicer-5.12 \
           ${SLICER_SDK_LOAD_PATH:+-L "$SLICER_SDK_LOAD_PATH"} 2>/dev/null | tail -n 1)
[[ -d $source/Modules/Loadable/Units ]] || die "no Slicer source"
mkdir -p ext
cat > ext/CMakeLists.txt <<EOF
cmake_minimum_required(VERSION 3.28)
project(SlicerSdkTestUnits)
find_package(Slicer REQUIRED)
include(\${Slicer_USE_FILE})
add_subdirectory("$source/Modules/Loadable/Units" Units)
EOF
cmake -S ext -B build -G Ninja -DCMAKE_BUILD_TYPE=Release > cmake.log 2>&1 \
  || { tail -n 30 cmake.log; die "cmake configure failed"; }
cmake --build build > build.log 2>&1 || { tail -n 30 build.log; die "build failed"; }
plugin=$(find build -path '*/qt-loadable-modules/designer/*UnitsModuleWidgetsPlugins*' | head -n 1)
if [[ -n $plugin ]]; then
  echo "ok    designer plugin in the build tree: ${plugin#build/}"
else
  echo "FAIL  no designer plugin of Units in build/lib/Slicer-*/qt-loadable-modules/designer"
  exit 1
fi

# 3. Slicer with the modules of the profile and of the build tree.
cat > check.py <<'EOF'
import sys
import qt, slicer
names = slicer.app.moduleManager().modulesNames()
available = set(qt.QUiLoader().availableWidgets())
ok = True
for what, cond in [
    ("Units module loaded from the build tree", "Units" in names),
    ("designer plugin of the build tree (qMRMLUnitWidget)", "qMRMLUnitWidget" in available),
    ("designer plugin of the profile (qMRMLSubjectHierarchyTreeView)",
     "qMRMLSubjectHierarchyTreeView" in available),
]:
    print("SDK", "ok  " if cond else "FAIL", what)
    ok = ok and cond
sys.stdout.flush()
slicer.app.exit(0 if ok else 1)
EOF
mkdir -p home
set +e
HOME="$work/home" QT_QPA_PLATFORM=offscreen timeout 600 \
  Slicer --no-splash --no-main-window --python-script check.py > slicer.log 2>&1
rc=$?
set -e
grep '^SDK ' slicer.log || tail -n 30 slicer.log
exit $(( rc == 0 ? 0 : 1 ))

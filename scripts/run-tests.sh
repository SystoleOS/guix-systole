#!/usr/bin/env bash
# Main test runner script for Guix-Systole
#
# Deliberately NOT `set -e`: run_test failures must feed the PASS/FAIL
# counters and the final summary instead of aborting the script.

set -uo pipefail

# Colors for output
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

# Test counters
TESTS_RUN=0
TESTS_PASSED=0
TESTS_FAILED=0

# Get repository root
REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT" || exit 1

# Override the guix invocation for pinned runs, e.g. in CI:
#   GUIX="guix time-machine -C channels-lock.scm --" ./scripts/run-tests.sh
export GUIX=${GUIX:-guix}

# Logging functions
log_info() {
    echo -e "${GREEN}[INFO]${NC} $1"
}

log_warn() {
    echo -e "${YELLOW}[WARN]${NC} $1"
}

log_error() {
    echo -e "${RED}[ERROR]${NC} $1"
}

# Test runner function
run_test() {
    local test_name="$1"
    local test_command="$2"

    TESTS_RUN=$((TESTS_RUN + 1))
    echo ""
    log_info "Running: $test_name"

    if eval "$test_command"; then
        TESTS_PASSED=$((TESTS_PASSED + 1))
        echo -e "${GREEN}✓${NC} $test_name passed"
        return 0
    else
        TESTS_FAILED=$((TESTS_FAILED + 1))
        echo -e "${RED}✗${NC} $test_name failed"
        return 1
    fi
}

# Test categories
test_packages() {
    log_info "=== Running Package Tests ==="

    for test_script in tests/packages/test-*.sh; do
        if [ -f "$test_script" ]; then
            run_test "$(basename "$test_script")" "$test_script" || true
        fi
    done
}

test_installer() {
    log_info "=== Running Installer Tests ==="

    for test_script in tests/installer/test-*.sh; do
        if [ -f "$test_script" ]; then
            run_test "$(basename "$test_script")" "$test_script" || true
        fi
    done
}

# Single source of truth for the lint list -- CI calls this script, so
# keep additions here rather than in the workflow files.
LINT_PACKAGES=(
    # The current Slicer stack (5.12) and the packages it builds on.  The
    # 5.8 stack is frozen; lint follows the stack under active work.
    "vtk-for-slicer-5.12"
    "vtkaddon-for-slicer-5.12"
    "itk-for-slicer-5.12"
    "pythonqt-commontk-for-slicer-5.12"
    "ctk-for-slicer-5.12"
    "slicer-5.12"
    "slicer-volumes-5.12"
    "ctkapplauncher"
    "teem-for-slicer"
    "netcdf-for-slicer"
    "libarchive-for-slicer"
    "qrestapi"
    # Still built against slicer-5.8 (no 5.12 variant yet).
    "openigtlink"
    "slicer-openigtlink-5.12"
    # Web packages.
    "emscripten"
    "pyodide-prebuilt"
    "pyodide-xbuildenv-prebuilt"
    "node-lit"
    "openbridge-webcomponents-2.0"
    "openbridge-webcomponents-2.1"
    "openbridge-webcomponents-vue-2.0"
    "openbridge-webcomponents-vue-2.1"
    "vtk-web-compile-tools"
    "vtk-web"
    "itk-web"
    "zlib-web"
    "teem-web"
    "libarchive-web"
    "jsoncpp-web"
    "slicerexecutionmodel-web-compile-tools"
    "slicerexecutionmodel-web"
    "vtkaddon-web"
    "pyodide-for-slicer-prebuilt"
    "pyodide-numpy-prebuilt"
    "slicer-web"
    "slicer-web-wheels"
)

LINT_ALLOWLIST="$REPO_ROOT/tests/lint-allowlist.regex"

# `guix lint` exits 0 even when it emits warnings, so gate on its
# output: anything not matching the allowlist of documented technical
# debt fails the check.
#
# --no-network runs only the deterministic, offline checkers.  The
# network checkers (refresh, archival, home-page, source, cve, ...)
# report facts about the outside world -- "can be upgraded to X",
# "updater failed", redirects -- so the gate went red whenever an
# upstream cut a release, independent of the commit under test.
# Upstream freshness is tracked separately, not as a merge gate.
lint_package() {
    local pkg="$1"
    local out status
    # shellcheck disable=SC2086
    out=$($GUIX lint -L "$REPO_ROOT/systole" --no-network "$pkg" 2>&1)
    status=$?
    if [ $status -ne 0 ]; then
        # Unknown package, module that fails to load, crashed checker.
        printf '%s\n' "$out"
        return 1
    fi
    # Gate only on diagnostics located in this channel's own files
    # ("<repo>/systole/...scm:L:C: ...").  Everything else in the
    # stream is the time-machine/inferior talking (channel
    # authentication warnings, substitute progress, profile hooks) and
    # varies with the host, not with the commit under test.
    out=$(printf '%s\n' "$out" | grep -F "$REPO_ROOT/systole/" || true)
    if [ -s "$LINT_ALLOWLIST" ]; then
        out=$(printf '%s\n' "$out" | grep -Ev -f "$LINT_ALLOWLIST" || true)
    fi
    out=$(printf '%s\n' "$out" | sed '/^[[:space:]]*$/d')
    if [ -n "$out" ]; then
        printf '%s\n' "$out"
        return 1
    fi
    return 0
}

test_lint() {
    log_info "=== Running Lint Tests ==="

    for package in "${LINT_PACKAGES[@]}"; do
        run_test "Lint $package" "lint_package $package" || true
    done
}

# The web packages do something, not just build: bundles are made and run in
# Node.js.  They build the packages under test, so they are not part of "all".
test_web() {
    log_info "=== Running Web Tests ==="

    for test_script in tests/web/test-*.sh; do
        run_test "$(basename "$test_script")" "$test_script" || true
    done
}

test_build() {
    log_info "=== Running Build Tests ==="
    log_warn "Build tests can take a long time."

    local packages=(
        "vtk-for-slicer-5.12"
        "itk-for-slicer-5.12"
        "ctk-for-slicer-5.12"
    )

    for package in "${packages[@]}"; do
        run_test "Build $package" \
            "timeout 7200 \$GUIX build -L \"$REPO_ROOT/systole\" $package" || true
    done
}

# Network-dependent lint checkers: facts about the outside world (new
# upstream releases, dead or redirected home pages, unreachable sources,
# known CVEs, Software Heritage archival).  Never a merge gate -- they
# change without any commit -- so they run weekly in a REPORT-ONLY job
# (.github/workflows/lint-network-weekly.yml).  CVE findings are reviewed,
# never allowlisted.
NETWORK_CHECKERS="home-page,source,github-url,cve,refresh,archival,synopsis,gnu-description"
NETWORK_LINT_EXTRA=(
    "slicer-bundle-5.12"
    "slicer-preview"
)

# Closures whose derivations must compute on every PR: the user-facing
# Slicer stacks.  `guix build -n` (dry run) evaluates the full closure --
# gexps, patches (search-patches/slicer-patch), origins, inputs -- without
# building anything, so it catches what module loading alone cannot
# (a missing patch file, a bad input reference, a broken gexp) in
# minutes on a GitHub-hosted runner.  Builds themselves happen on the
# build hub (Cuirass on hamming), never in GitHub Actions.  One guix
# invocation per target keeps each evaluation's memory bounded.
DERIVATION_TARGETS=(
    "slicer-all-5.8"
    "slicer-all-5.10"
    "slicer-bundle-5.12"
    "slicer-preview"
    "openbridge-webcomponents-vue-2.0"
    "openbridge-webcomponents-vue-2.1"
    "vtk-web"
    "itk-web"
    "slicerexecutionmodel-web"
    "vtkaddon-web"
    "slicer-web"
    "slicer-web-wheels"
)

# Print a report (Markdown) of every network-checker diagnostic located in
# this channel's files, CVEs first.  Always returns 0: report, not gate.
lint_network_report() {
    local pkg out
    local all cves
    all=$(mktemp); cves=$(mktemp)
    for pkg in "${LINT_PACKAGES[@]}" "${NETWORK_LINT_EXTRA[@]}"; do
        # shellcheck disable=SC2086
        out=$($GUIX lint -L "$REPO_ROOT/systole" -c "$NETWORK_CHECKERS" "$pkg" 2>&1)
        # Diagnostics located in our files, plus lint's own errors
        # (unknown package, crashed checker) so nothing fails silently.
        out=$(printf '%s\n' "$out" | grep -E -e "^$REPO_ROOT/systole/" -e '^guix lint: error' \
                  | sed "s#$REPO_ROOT/##" || true)
        [ -n "$out" ] || continue
        printf '%s\n' "$out" | grep -iE 'CVE-[0-9]{4}-' >>"$cves" || true
        printf '%s\n' "$out" | grep -viE 'CVE-[0-9]{4}-' \
            | sed "s#^#- \`$pkg\` #" >>"$all" || true
    done
    echo "## Network lint report ($(date -u +%F))"
    echo
    echo "Checkers: \`$NETWORK_CHECKERS\`."
    echo "Packages: ${LINT_PACKAGES[*]} ${NETWORK_LINT_EXTRA[*]}."
    echo
    echo "### CVEs (review each; never allowlist)"
    if [ -s "$cves" ]; then sort -u "$cves" | sed "s/^/- /"; else echo "None reported."; fi
    echo
    echo "### Other findings"
    if [ -s "$all" ]; then cat "$all"; else echo "None."; fi
    rm -f "$all" "$cves"
    return 0
}

derivation_check() {
    local pkg="$1"
    # shellcheck disable=SC2086
    $GUIX build -L "$REPO_ROOT/systole" --dry-run "$pkg"
}

test_derivations() {
    log_info "=== Running Derivation (dry-run) Tests ==="

    for package in "${DERIVATION_TARGETS[@]}"; do
        run_test "Derivations $package" "derivation_check $package" || true
    done
}

# Print usage
usage() {
    cat <<EOF
Usage: $0 [OPTIONS] [CATEGORY]

Test runner for Guix-Systole

CATEGORIES:
    all         Run packages + installer + lint tests (default; no builds)
    packages    Run package tests
    installer   Run installer tests (module loading only)
    lint        Run lint tests (offline checkers only: the merge gate)
    lint-network  Report network-checker findings (weekly job; never fails)
    derivations Compute (dry-run) the derivations of the Slicer stacks
    web         Build and try the web packages in Node.js
    build       Run build tests (slow!)

OPTIONS:
    -h, --help      Show this help message
    -v, --verbose   Verbose output

EXAMPLES:
    $0                  # Run all tests except builds
    $0 lint             # Run only lint tests
    $0 packages         # Run only package tests
    $0 build            # Actually compile the VTK, ITK and CTK of Slicer

VM TESTS:
    For comprehensive VM-based system tests (boots full VMs):
        ./scripts/run-vm-tests.sh [basic|deploy-key|no-ssh|all]

    VM tests verify:
    - Installer boots successfully in QEMU
    - Deploy key SSH configuration works correctly
    - Services are running as expected

    Note: VM tests are slower (2-5 minutes each) and require more resources.

EOF
}

# Main execution
main() {
    local category="${1:-all}"

    log_info "Guix-Systole Test Runner"
    log_info "Repository: $REPO_ROOT"
    echo ""

    case "$category" in
        packages)
            test_packages
            ;;
        installer)
            test_installer
            ;;
        lint)
            test_lint
            ;;
        lint-network)
            lint_network_report
            exit 0
            ;;
        derivations)
            test_derivations
            ;;
        web)
            test_web
            ;;
        build)
            test_build
            ;;
        all)
            test_packages
            test_installer
            test_lint
            log_warn "Build tests not included in 'all'. Run '$0 build' explicitly."
            ;;
        -h|--help)
            usage
            exit 0
            ;;
        *)
            log_error "Unknown test category: $category"
            usage
            exit 1
            ;;
    esac

    # Print summary
    echo ""
    echo "============================================"
    log_info "Test Summary"
    echo "============================================"
    echo "Tests run:    $TESTS_RUN"
    echo -e "Tests passed: ${GREEN}$TESTS_PASSED${NC}"
    echo -e "Tests failed: ${RED}$TESTS_FAILED${NC}"
    echo ""

    if [ $TESTS_FAILED -eq 0 ]; then
        log_info "All tests passed! 🎉"
        exit 0
    else
        log_error "Some tests failed"
        exit 1
    fi
}

# Parse command line arguments
while [[ $# -gt 0 ]]; do
    case $1 in
        -v|--verbose)
            set -x
            shift
            ;;
        -h|--help)
            usage
            exit 0
            ;;
        *)
            break
            ;;
    esac
done

main "$@"

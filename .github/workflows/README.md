# GitHub Actions Workflows

CI for guix-systole. The testing workflows share one design:
they bootstrap a GNU Guix release binary as a launcher only
(`.github/actions/install-guix`: signed release tarball, pinned
SHA-256, root daemon with build users), then run the relevant
`scripts/run-tests.sh` category through
`guix time-machine -C channels-lock.scm` — so every check executes
against the exact Guix + channel commits the project actually ships
with, not the bootstrap Guix. (Ubuntu's `apt` Guix 1.4.0 can no longer
build the pinned Guix; see the action for how to bump the release.) Locally you reproduce a CI run
with:

```bash
GUIX="guix time-machine -C channels-lock.scm --" ./scripts/run-tests.sh <category>
```

Before the tests, the four gate workflows run `scripts/fetch-pinned-guix`:
it fetches the pinned channels once, so that an outage of a channel host
(codeberg.org, gitlab.com, github.com) does not turn a check red.  At most
3 attempts of 35 minutes each, 1 and 2 minutes apart; only a network error
or the time limit is retried, anything else fails at once.  The tests
themselves are never retried.  Test it with
`tests/ci/test-fetch-pinned-guix.sh` (fake guix, no network).

## Workflows

### package-tests.yml
**Triggers:** PR and push to main/dev when `systole/`, `tests/`,
`scripts/run-tests.sh`, or `channels-lock.scm` change.
**Runs:** `./scripts/run-tests.sh packages` —
`tests/packages/check-packages.scm` in `guix repl` script mode:
discovers and loads every `(systole ...)` module, touches every
exported package (name + version), and verifies the channel's public
API contract (load-bearing names like `slicer-5.8`, `slicer-all-5.10`).
It also runs `tests/packages/check-nonfree.scm`: every non-free package,
and every package with a non-free package anywhere in its input closure,
must be `#:substitutable? #f`, so the build hub (Cuirass on hamming)
never builds, publishes or relays it.

### installer-tests.yml
**Triggers:** PR and push when `system/`, `systole/`,
`tests/installer/`, or `channels-lock.scm` change (installer modules
import `(systole ...)` modules, so channel changes re-run these too).
**Runs:** `./scripts/run-tests.sh installer` —
`tests/installer/check-installer.scm` inside
`guix shell guile guile-newt guile-parted guile-webutils`, loading all
installer/OS modules and verifying the ISO-build entry points.
`(os install)` imports nonguix modules, which is why the pinned channel
set is required — the bootstrap Guix alone could never load them.

### guix-lint-check.yml
**Triggers:** PR and push to main/dev when `systole/`,
`tests/lint-allowlist.regex`, `scripts/run-tests.sh`, or
`channels-lock.scm` change.
**Runs:** `./scripts/run-tests.sh lint`. The package list lives in the
`LINT_PACKAGES` array in `scripts/run-tests.sh` and the accepted
warnings in `tests/lint-allowlist.regex` — single sources of truth
shared with local runs. `guix lint` exits 0 even on warnings, so the
runner gates on lint's exit status plus the diagnostics located in the
channel's own files (time-machine output never reaches the gate);
anything not matching the allowlist fails the check.  Only the offline
checkers run (`--no-network`, which keeps `derivation`): the network
checkers live in the weekly report below.

### lint-network-weekly.yml (report only)
**Triggers:** weekly (Mondays 05:00 UTC) and `workflow_dispatch`.
**Runs:** `./scripts/run-tests.sh lint-network`: the network-dependent
`guix lint` checkers (home-page, source, github-url, cve, refresh,
archival, synopsis, gnu-description) on `LINT_PACKAGES` plus
`NETWORK_LINT_EXTRA`.  Never fails: findings go to the job summary and
to one issue labelled `lint-network` (body replaced weekly, closed when
clean).  CVE findings are reviewed, never allowlisted.  The merge gate
(`guix-lint-check.yml`) runs `guix lint --no-network` only.

### fork-drift.yml (report only)
**Triggers:** weekly (Mondays 06:00 UTC), `workflow_dispatch`, and PRs
that touch the script or its manifest (report in the job summary only).
**Runs:** `scripts/fork-drift` on the patch branches of
`etc/fork-drift.tsv` (see `doc/forks.md`): commits upstream gained since
the package's commit, patches upstream already carries, whether the
series still applies to upstream, and whether the branch still equals the
vendored patches.  No Guix and no secret: it reads public repositories
and writes one issue labelled `fork-drift` (body replaced weekly, closed
when clean).  Locally: `scripts/fork-drift --work /tmp/fork-drift`.

### substitute-health.yml
**Triggers:** daily at 08:00 UTC (schedule; default branch only) and
`workflow_dispatch`.
**Runs:** `scripts/check-substitute-health.sh` against the health beacon
the build hub publishes with every relay push
(`https://substitutes.systoleos.io/ci-status.txt`), fetched with up to 5
attempts and exponential backoff.  Flags a beacon older than 36 h,
coverage under 90 %, or an errored relay-realize.  Fails (and opens or
comments on an issue labelled `substitute-health`) only when the problem
is sustained: at once for a stale beacon, after 2 bad runs in a row
otherwise, and after 3 when coverage is low only because the hub is
still rebuilding or mirroring after a channel update.  The streak lives
in the Actions cache; shorter streaks show in the job summary only.  The
issue is closed when healthy again.  No Guix.

### derivations-check.yml
**Triggers:** PR and push to main/dev when `systole/`,
`scripts/run-tests.sh`, or `channels-lock.scm` change.
**Runs:** `./scripts/run-tests.sh derivations` -- `guix build --dry-run`
of each entry in `DERIVATION_TARGETS` (the Slicer stacks), one guix
invocation per target.  Computes every derivation in the closures
(patches, origins, gexps, inputs) without building anything, so it
catches breakage module loading cannot see.  Builds happen on the build
hub (Cuirass on hamming), not here.

### commit-message-check.yml
**Triggers:** every PR event and push to main.
**Runs:** the `SystoleOS/guix-systole-check-commit-message-action`,
enforcing the `[Prefix][Component] Title` commit format
(see CONTRIBUTING.md).

## What is *not* run in CI

- **Package builds** — hours per package; run locally with
  `./scripts/run-tests.sh build` or `guix build -m manifest.scm`.
- **VM installer tests** — `tests/installer/installer.scm` (module
  `(tests installer installer)`) boots full QEMU VMs and needs KVM plus
  long build times; run locally or on a self-hosted runner:
  `./scripts/run-vm-tests.sh [basic|deploy-key|no-ssh|all]`.
- **Installer ISO builds** — multi-gigabyte artifacts; built locally
  with `scripts/build-installer-with-deploy.sh` (which uses the same
  `channels-lock.scm` pin by default).

## Maintenance notes

- Add lint packages to `LINT_PACKAGES` in `scripts/run-tests.sh`, not
  to the workflow files.
- Accept a new lint warning by adding a pattern to
  `tests/lint-allowlist.regex` in the same commit that introduces it.
- Bump `channels-lock.scm` and the `.guix-channel` dependency pins
  together; the workflows re-run automatically on lock changes.

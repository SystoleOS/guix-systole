#!/usr/bin/env bash
# check-substitute-health.sh — is the SystoleOS build hub alive and useful?
#
# Public copy of OUH-MESHLab/ivs-infrastructure scripts/check-substitute-health.sh
# (the build hub's own repository, which also publishes the beacon); keep
# the two in sync.  Run daily by .github/workflows/substitute-health.yml.
#
# Reads the public health beacon relay-push publishes with every sync
# (<url>/ci-status.txt) and reports when:
#   * the beacon is missing or older than MAX_AGE_HOURS (relay stopped —
#     the 2026-08-12 failure that went unnoticed for three months);
#   * the last coverage-probe line is an ERROR or below COVERAGE_MIN %;
#   * the last relay-realize line is an ERROR.
# HTTP only: runs anywhere (operator box, a scheduled CI job, a monitor).
#
# The beacon is fetched up to FETCH_ATTEMPTS times with exponential
# backoff (FETCH_BACKOFF seconds, doubling), so a network blip or a
# beacon caught mid-upload is not reported as an outage.
#
# Coverage dips right after a channel update are expected: the hub needs
# a day or so to rebuild and mirror the new closure.  When coverage is the
# only problem and the beacon shows that work in progress (realize
# pending=N>0 or relay push misses=N>0), the result is "catching up"
# (exit 3), not "unhealthy"; callers decide how long to tolerate it.
#
#   scripts/check-substitute-health.sh [URL]
#   COVERAGE_MIN=90 MAX_AGE_HOURS=36 scripts/check-substitute-health.sh
#
# Exit 0 = healthy, 1 = unhealthy, 2 = unreachable after all attempts,
#      3 = catching up (coverage low while the hub rebuilds or mirrors),
#      4 = beacon stale (relay stopped; already a sustained outage).
# Reasons go to stdout.
set -uo pipefail
URL="${1:-${PUBLIC_SUBSTITUTE_URL:-https://substitutes.systoleos.io}}"
MAX_AGE_HOURS="${MAX_AGE_HOURS:-36}"
COVERAGE_MIN="${COVERAGE_MIN:-90}"
FETCH_ATTEMPTS="${FETCH_ATTEMPTS:-5}"
FETCH_BACKOFF="${FETCH_BACKOFF:-30}"

status="" delay=$FETCH_BACKOFF
for (( attempt = 1; attempt <= FETCH_ATTEMPTS; attempt++ )); do
  if status=$(curl -fsS --max-time 30 "$URL/ci-status.txt" 2>&1); then
    break
  fi
  echo "retry fetch attempt ${attempt}/${FETCH_ATTEMPTS} failed: ${status}"
  status=
  (( attempt < FETCH_ATTEMPTS )) && sleep "$delay" && delay=$(( delay * 2 ))
done
if [[ -z "$status" ]]; then
  echo "UNREACHABLE: $URL/ci-status.txt (after ${FETCH_ATTEMPTS} attempts)"
  exit 2
fi
field() { sed -n "s/^$1=//p" <<<"$status" | head -n 1; }
num()   { grep -oE "(^| )$1=[0-9]+" <<<"$2" | head -n 1 | tr -dc '0-9'; }

bad=0 stale=0 low_coverage=0
fail() { echo "FAIL  $*"; bad=1; }

gen=$(field generated)
if ! gen_epoch=$(date -d "$gen" +%s 2>/dev/null); then
  fail "no parsable generated= timestamp"
else
  age_h=$(( ($(date +%s) - gen_epoch) / 3600 ))
  if (( age_h >= MAX_AGE_HOURS )); then
    echo "FAIL  beacon is ${age_h}h old (>= ${MAX_AGE_HOURS}h): relay-push stopped"
    stale=1
  else
    echo "ok    beacon ${age_h}h old"
  fi
fi

cov=$(field coverage)
pct=$(grep -oE 'coverage=[0-9]+(\.[0-9]+)?%' <<<"$cov" | tail -n 1 | tr -dc '0-9.')
if [[ -z "$cov" || "$cov" == *" ERROR "* ]]; then
  fail "coverage probe: ${cov:-no line}"
elif [[ -z "$pct" ]]; then
  fail "coverage probe line has no coverage=: $cov"
elif (( ${pct%%.*} < COVERAGE_MIN )); then
  echo "LOW   coverage ${pct}% < ${COVERAGE_MIN}%: $cov"
  low_coverage=1
else
  echo "ok    coverage ${pct}%"
fi

rea=$(field realize)
if [[ -z "$rea" || "$rea" == *" ERROR "* ]]; then
  fail "relay-realize: ${rea:-no line}"
else
  echo "ok    realize: ${rea#* }"
fi

push=$(field push)
echo "      push: $push"

(( stale )) && exit 4
(( bad )) && exit 1
if (( low_coverage )); then
  pending=$(num pending "$rea") misses=$(num misses "$push")
  if (( ${pending:-0} > 0 || ${misses:-0} > 0 )); then
    echo "CATCHING UP: realize pending=${pending:-?}, push misses=${misses:-?}"
    exit 3
  fi
  echo "FAIL  coverage below ${COVERAGE_MIN}% with nothing pending or unmirrored"
  exit 1
fi
exit 0

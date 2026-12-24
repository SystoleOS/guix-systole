#!/usr/bin/env bash
# Test scripts/fetch-pinned-guix with a fake guix (no network, ~10 s):
#   ./tests/ci/test-fetch-pinned-guix.sh

set -uo pipefail
script=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)/scripts/fetch-pinned-guix
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cases=0

# Each call takes the next word of $PLAN as its behaviour.
cat >"$tmp/guix" <<'EOF'
#!/usr/bin/env bash
n=$(($(cat "$T/calls") + 1)); echo "$n" >"$T/calls"
cache=$XDG_CACHE_HOME/guix/checkouts/partial
[ -e "$cache" ] && echo "$n" >>"$T/dirty"
mkdir -p "$cache"
echo "Updating channel 'guix' from Git repository..."
set -- $PLAN
case ${!n} in
    ok) echo "guix 6d10a59" ;;
    ssl) echo "guix time-machine: error: Git error: SSL error: unknown error"; exit 1 ;;
    tls) echo "Backtrace:"
         echo "Throw to key \`gnutls-error' with args \`(#<gnutls-error-enum Error in the pull function.> handshake)'."; exit 1 ;;
    hang) echo "SWH vault: requested bundle cooking, waiting for completion..."
          # A child that ignores SIGTERM, like the worst clone.
          bash -c 'trap "" TERM; echo $$ >>"$T/children"; while :; do sleep 0.2; done' &
          wait ;;
    stubborn) trap '' TERM; echo $$ >>"$T/children"; while :; do sleep 0.2; done ;;
    pin) echo "guix time-machine: error: Git error: object not found - no match for id"; exit 1 ;;
    cert) echo "guix time-machine: error: Git error: the SSL certificate is invalid"; exit 1 ;;
    http404) echo "guix time-machine: error: Git error: unexpected http status code: 404"; exit 1 ;;
    build) echo "warning: Git error: SSL error: unknown error"
           printf 'building...\nbuilding...\n'
           echo "guix time-machine: error: build of \`/gnu/store/x-profile.drv' failed"; exit 1 ;;
    killed) kill -KILL $$ ;;
esac
EOF
chmod +x "$tmp/guix"

# The cases run at the same time, each in its own directory.
check() {
    cases=$((cases + 1))
    mkdir "$tmp/$cases"
    run_case "$tmp/$cases" "$@" >"$tmp/$cases/result" 2>&1 &
}

run_case() {                    # DIR NAME PLAN EXIT CALLS TEXT
    local dir=$1 name=$2 plan=$3 want=$4 calls=$5 text=$6
    local out status bad='' pid
    echo 0 >"$dir/calls"
    out=$(T=$dir PLAN=$plan CI=true XDG_CACHE_HOME=$dir/cache GUIX=$tmp/guix \
          FETCH_LIMIT=2 FETCH_WAIT=0 FETCH_GRACE=1 "$script" 2>&1)
    status=$?
    [ "$status" -eq "$want" ] || bad+=" exit=$status"
    [ "$(cat "$dir/calls")" -eq "$calls" ] || bad+=" calls=$(cat "$dir/calls")"
    grep -qF -- "$text" <<<"$out" || bad+=" text-missing"
    [ ! -e "$dir/dirty" ] || bad+=" partial-checkout-reused"
    if [ -e "$dir/children" ]; then
        while read -r pid; do
            kill -0 "$pid" 2>/dev/null && { bad+=" child-left"; kill -KILL "$pid"; }
        done <"$dir/children"
    fi
    if [ -z "$bad" ]; then
        echo "ok   $name"
    else
        printf 'FAIL %s:%s\n%s\n' "$name" "$bad" "$out"
    fi
}

check "works the first time"            "ok"               0 1 "Fetched the pinned Guix"
check "network error, then success"     "ssl ok"           0 2 "attempt 1: network error"
check "TLS trace, then success"         "tls ok"           0 2 "attempt 1: network error"
check "hang, then success"              "hang ok"          0 2 "attempt 1: stopped at the 2 s limit"
check "hang ignoring SIGTERM, success"  "stubborn ok"      0 2 "attempt 1: stopped at the 2 s limit"
check "three network errors"            "ssl ssl ssl ok"   1 3 "in 3 attempts (last: network error)"
check "three hangs"                     "hang hang hang ok" 1 3 "in 3 attempts (last: stopped"
check "bad pin fails at once"           "pin ok"           1 1 "not retried"
check "bad certificate fails at once"   "cert ok"          1 1 "not retried"
check "HTTP 404 fails at once"          "http404 ok"       1 1 "not retried"
check "build failure fails at once"     "build ok"         1 1 "not retried"
check "killed early fails at once"      "killed ok"        1 1 "not retried"

wait
failed=0
for ((i = 1; i <= cases; i++)); do
    cat "$tmp/$i/result"
    grep -q '^ok ' "$tmp/$i/result" || failed=1
done

mkdir -p "$tmp/cache/guix"
if CI='' XDG_CACHE_HOME=$tmp/cache GUIX=$tmp/guix "$script" >/dev/null 2>&1 \
       || [ ! -d "$tmp/cache/guix" ]; then
    echo "FAIL ran outside CI"; failed=1
else
    echo "ok   refuses to run outside CI"
fi
exit "$failed"

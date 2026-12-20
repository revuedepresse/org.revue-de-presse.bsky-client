#!/usr/bin/env bash
# Regression: a run starved of CPU writes nothing, and silence alone
# cannot tell it apart from a run that is stuck. watched_scryer/1 stops
# a quiet run only when the run is also making no progress; a quiet run
# that is still burning CPU is left to the overall limit.
set -uo pipefail

cd "$(dirname "$0")/.." || exit 1
# shellcheck source=../fun.sh
. ./fun.sh
set +e

failures=0
check() {
    local label="$1" expected="$2" actual="$3"
    if [ "${expected}" = "${actual}" ]; then
        echo "[OK] watched_scryer progress: ${label}"
    else
        echo "[KO] watched_scryer progress: ${label}: expected ${expected}, got ${actual}"
        failures=$((failures + 1))
    fi
}

fake="$(mktemp -d)"
printf '#!/usr/bin/env bash\neval "$1"\n' > "${fake}/scryer-prolog"
chmod +x "${fake}/scryer-prolog"
export PATH="${fake}:${PATH}"

# Quiet, but working: no output for longer than the idle limit while
# spending CPU throughout. This is the shape of a run the slice is
# throttling, which the watchdog used to kill as though it were stuck.
out="$(WORKER_IDLE_TIMEOUT=2 WORKER_TIMEOUT=60 watched_scryer \
    'end=$((SECONDS+6)); while [ $SECONDS -lt $end ]; do :; done; echo finished' 2>&1)"
rc=$?
check "a quiet run that is still working is not stopped" 0 "${rc}"
check "it runs to its own end" true "$(grep -q '^finished$' <<<"${out}" && echo true || echo false)"
check "it is not labelled stalled" false "$(grep -q 'worker_stalled' <<<"${out}" && echo true || echo false)"
check "the quiet stretch is reported" true "$(grep -q 'worker_quiet' <<<"${out}" && echo true || echo false)"

# Quiet and idle: the case the watchdog exists for, unchanged.
out="$(WORKER_IDLE_TIMEOUT=2 WORKER_TIMEOUT=60 watched_scryer 'sleep 30; echo late' 2>&1)"
rc=$?
check "a quiet run doing nothing is still stopped" 124 "${rc}"
check "that stop is still labelled" true "$(grep -q 'worker_stalled(idle_timeout(2))' <<<"${out}" && echo true || echo false)"
check "nothing runs after that stop" false "$(grep -q '^late$' <<<"${out}" && echo true || echo false)"

# A working run still cannot outlive the overall limit.
out="$(WORKER_IDLE_TIMEOUT=2 WORKER_TIMEOUT=4 watched_scryer \
    'end=$((SECONDS+30)); while [ $SECONDS -lt $end ]; do :; done' 2>&1)"
rc=$?
check "a working run is still bounded by the overall limit" 124 "${rc}"

rm -rf "${fake}"
[ "${failures}" -eq 0 ]

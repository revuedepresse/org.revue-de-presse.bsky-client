#!/usr/bin/env bash
# Regression: the per-run feed captures do not accumulate.
#
# They are written on every run, not only on a crash, so a release that
# never pruned them collected 24,680 files. A crash must still keep its
# own, which is the reason they exist.
set -o nounset -o pipefail

cd "$(dirname "${0}")/.." || exit 1
# shellcheck disable=SC1091
source ./fun.sh

failures=0
check() {
    if [ "${2}" = "${3}" ]; then
        printf '[OK] %s\n' "${1}"
    else
        printf '[KO] %s: expected %s, got %s\n' "${1}" "${3}" "${2}"
        failures=$((failures + 1))
    fi
}

work="$(mktemp -d)"
trap 'rm -rf "${work}"' EXIT
cd "${work}" || exit 1
mkdir -p var/tmp/segv-investigation

# a capture from a run that has ended, and one from a run still going
sleep 300 &
live_pid=$!
dead_pid=999999
while kill -0 "${dead_pid}" 2>/dev/null; do dead_pid=$((dead_pid + 1)); done

printf 'body\n' > "var/tmp/segv-investigation/last-feed-body-pid-${dead_pid}.txt"
printf 'pairs.\n' > "var/tmp/segv-investigation/last-feed-pairs-pid-${dead_pid}.pl"
printf 'body\n' > "var/tmp/segv-investigation/last-feed-body-pid-${live_pid}.txt"

check 'the writer of a finished run is seen as gone' \
    "$(capture_writer_alive "var/tmp/segv-investigation/last-feed-body-pid-${dead_pid}.txt" && echo alive || echo gone)" 'gone'
check 'the writer of a running run is seen as alive' \
    "$(capture_writer_alive "var/tmp/segv-investigation/last-feed-body-pid-${live_pid}.txt" && echo alive || echo gone)" 'alive'

# a crash keeps its own captures beside the manifest
preserve_segv_captures 'did:plc:someone' 139 > /dev/null 2>&1
crash_dir="$(find var/tmp/segv-investigation -maxdepth 1 -type d -name 'crash-*' | head -1)"
check 'a crash wrote a manifest' "$([ -f "${crash_dir}/manifest.txt" ] && echo yes || echo no)" 'yes'
check 'the crash kept the body of the run that died' \
    "$([ -f "${crash_dir}/last-feed-body-pid-${dead_pid}.txt" ] && echo yes || echo no)" 'yes'
check 'the crash kept the pairs of the run that died' \
    "$([ -f "${crash_dir}/last-feed-pairs-pid-${dead_pid}.pl" ] && echo yes || echo no)" 'yes'
check 'the crash did not take a running run captures' \
    "$([ -f "${crash_dir}/last-feed-body-pid-${live_pid}.txt" ] && echo yes || echo no)" 'no'

# and then the originals are rotated, except the ones still being written
discard_finished_run_captures
check 'the finished run captures are gone' \
    "$(find var/tmp/segv-investigation -maxdepth 1 -name "last-feed-*-pid-${dead_pid}.*" | wc -l | tr -d ' ')" '0'
check 'the running run capture is left alone' \
    "$([ -f "var/tmp/segv-investigation/last-feed-body-pid-${live_pid}.txt" ] && echo yes || echo no)" 'yes'
check 'what the crash kept survives the rotation' \
    "$([ -f "${crash_dir}/last-feed-body-pid-${dead_pid}.txt" ] && echo yes || echo no)" 'yes'

kill "${live_pid}" 2>/dev/null
wait "${live_pid}" 2>/dev/null

if [ "${failures}" -gt 0 ]; then
    printf '[KO] run_captures_rotation_test: %d check(s) failed\n' "${failures}"
    exit 1
fi
printf '[OK] run_captures_rotation_test passed\n'

#!/usr/bin/env bash
# Regression: a feed walk must not grow with the number of pages it walks.
#
# Scryer gives heap space back on backtracking and at no other time, so a
# page read inside a deterministic recursion is held until the run ends.
# Walking many pages then costs memory in proportion to how many: in
# production a run grew 80 MB a page, past a gigabyte, and the runs sharing
# its memory limit were all stalled into silence and killed at the idle
# limit with 124.
#
# The same walk over 8 and over 40 stub pages must cost about the same.
set -uo pipefail

cd "$(dirname "$0")/.." || exit 1

failures=0
check() {
    local label="$1" expected="$2" actual="$3"
    if [ "${expected}" = "${actual}" ]; then
        echo "[OK] feed_pages: ${label}"
    else
        echo "[KO] feed_pages: ${label}: expected ${expected}, got ${actual}"
        failures=$((failures + 1))
    fi
}

# Peak resident size of one walk, in MiB, with the walk's own report.
walk() {
    local pages="$1" out peak rss
    out="$(mktemp)"
    PAGES="${pages}" scryer-prolog ./tests/feed_pages_memory_test.pl -g halt >"${out}" 2>&1 &
    local pid=$!
    peak=0
    while kill -0 "${pid}" 2>/dev/null; do
        rss="$(ps -o rss= -p "${pid}" 2>/dev/null | tr -d ' ')"
        case "${rss}" in
            ''|*[!0-9]*) ;;
            *) [ "${rss}" -gt "${peak}" ] && peak="${rss}" ;;
        esac
        sleep 0.2
    done
    wait "${pid}"
    walk_status=$?
    walk_report="$(cat "${out}")"
    walk_peak_mib=$(( peak / 1024 ))
    rm -f "${out}"
}

walk 8
few_peak="${walk_peak_mib}"
check "a short walk reports its pages" true \
    "$(grep -q '^\[OK\] feed_pages: walked 8 pages' <<<"${walk_report}" && echo true || echo false)"
check "a short walk exits cleanly" 0 "${walk_status}"

walk 40
many_peak="${walk_peak_mib}"
check "a long walk reports its pages" true \
    "$(grep -q '^\[OK\] feed_pages: walked 40 pages' <<<"${walk_report}" && echo true || echo false)"
check "a long walk exits cleanly" 0 "${walk_status}"

# Five times the pages, within half as much memory again: the walk holds one
# page, not all of them. A driver that keeps every page lands near 5x here.
allowed=$(( (few_peak * 3) / 2 ))
check "40 pages cost no more than 8 pages and a half (peak ${many_peak} MiB vs ${few_peak} MiB, allowed ${allowed} MiB)" \
    true "$([ "${many_peak}" -le "${allowed}" ] && echo true || echo false)"

[ "${failures}" -eq 0 ]

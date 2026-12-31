#!/usr/bin/env bash
# A worker started with a password the server no longer takes follows its
# settings file to the new one.
#
# Usage: bash tests/pg/rotated_password_test.sh (from the repository root,
# with the DATABASE_* settings of the test database exported).
set -Euo pipefail

work_dir="$(mktemp -d)"
trap 'rm -rf "${work_dir}"' EXIT

accepted="${DATABASE_PASSWORD}"
refused='no-longer-accepted'

function settings_holding() {
    printf 'DATABASE_HOST=%s\nDATABASE_PASSWORD=%s\nLOG_LEVEL=info\n' "${DATABASE_HOST}" "${1}"
}

settings_holding "${accepted}" > "${work_dir}/rotated"
settings_holding "${refused}" > "${work_dir}/stale"
settings_holding "${refused}" > "${work_dir}/rotating"
settings_holding "${accepted}" > "${work_dir}/rotating.next"

# Rewritten once the cases before it are over and the last one is waiting.
(
    sleep "${ROTATE_AFTER_SECONDS:-25}"
    mv "${work_dir}/rotating.next" "${work_dir}/rotating"
) &

DATABASE_PASSWORD="${refused}" \
SETTINGS_ROTATED="${work_dir}/rotated" \
SETTINGS_ROTATING="${work_dir}/rotating" \
SETTINGS_STALE="${work_dir}/stale" \
    scryer-prolog ./tests/pg/rotated_password_test.pl -g 'run_test' -g 'halt(1)' < /dev/null
status=$?

if [ -e "${work_dir}/rotating.next" ]; then
    printf '[KO] the last case was over before its settings were rewritten\n'
    status=1
fi

wait
exit "${status}"

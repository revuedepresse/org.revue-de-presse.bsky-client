#!/usr/bin/env bash
set -Eeuo pipefail

# The worker's entrypoint. With no argument it opens the interpreter, which is
# what the image did before this script existed; with arguments it runs them,
# so a one-off goal can be driven without a bespoke image.
function cmd_service() {
    local interpreter
    interpreter="${SCRYER_PROLOG:-/usr/local/bin/scryer-prolog}"

    if [ ! -x "${interpreter}" ]; then
        printf 'The interpreter is not executable: %s.%s' "${interpreter}" $'\n' 1>&2
        return 1
    fi

    if [ "${#}" -eq 0 ]; then
        exec "${interpreter}"
    fi

    exec "${interpreter}" "${@}"
}

cmd_service "$@"

#!/usr/bin/env bash
set -Eeuo pipefail

function configure() {
    local name
    local value

    for envar in $(env | grep -vE '^(SHELL|HOME|USER|PATH|ACTOR|AUTHOR|FEED_SINCE|FEED_CURSOR|LIST_IMPORT_MEMBER_FEEDS|TEXT|RUST_BACKTRACE|RUST_LIB_BACKTRACE)' | cut -f 1 -d '='); do
        unset "${envar}"
    done

    for env_var in $(\cat ./.env.local | grep -vE '^#'); do
        name="$(echo ${env_var} | cut -d '=' -f 1)"
        value="$(echo ${env_var} | cut -d '=' -f 2)"
        export "${name}"="${value}"
    done

    # Surface any Rust-side panic backtrace so a SIGSEGV or panic in
    # scryer-prolog (or its FFI deps like postgresql-prolog) can be
    # captured in worker logs and pasted into upstream issues / PRs.
    # SIGSEGV itself bypasses the panic handler; the env var still
    # helps when the crash is reachable via panic_unwind first.
    export RUST_BACKTRACE="${RUST_BACKTRACE:-full}"
    export RUST_LIB_BACKTRACE="${RUST_LIB_BACKTRACE:-full}"

    # Scryer's shell/2 runs commands through $SHELL and fails when it
    # is not in the environment, which is how a systemd unit starts
    # the worker. Default it to /bin/sh, as cron does. printenv reads
    # the exported value: bash assigns SHELL when it starts without
    # one but does not export it, so ${SHELL:-} alone would not do.
    SHELL="$(printenv SHELL || true)"
    export SHELL="${SHELL:-/bin/sh}"

    # Prefer the in-tree patched scryer-prolog binary if it has been
    # built. deps/scryer-prolog ships ahead of the published release
    # by the commit `b02e0c47 fix: Guard Unifier::unify_constant
    # against bogus arena pointers` -- which is the fix for the
    # EXC_BAD_ACCESS @ 0x301c7 SIGSEGV that takes down the worker
    # mid-iteration of the getAuthorFeed maplist on the legacy
    # v0.10.0-96 binary. Falling back to whatever scryer-prolog is
    # already on PATH keeps fresh checkouts working without forcing
    # a `cargo build --release` up front; the worker will SIGSEGV
    # against an unpatched binary but `classify_worker_exit` /
    # `preserve_segv_captures` will at least say so out loud.
    local patched_scryer="./deps/scryer-prolog/target/release/scryer-prolog"
    if [ -x "${patched_scryer}" ]; then
        export PATH="$(cd "$(dirname "${patched_scryer}")" && pwd):${PATH}"
    fi
}

# Runs scryer-prolog with its arguments and stops it when it writes
# nothing for WORKER_IDLE_TIMEOUT seconds, or after WORKER_TIMEOUT
# seconds in all. A run blocked on a read writes nothing; a working
# run logs every request and post. A stopped run returns 124, as
# timeout(1) does, after logging worker_stalled(idle_timeout(N)) or
# worker_stalled(timeout(N)).
function sweep_stale_run_dirs() {
    local parent="${TEMP_DIR:-}"
    if [ -z "${parent}" ] || [ ! -d "${parent}" ]; then
        return 0
    fi

    local minutes=$(( (${WORKER_TIMEOUT:-2700} / 60) + 15 ))
    find "${parent}" -maxdepth 1 -type d -name 'run-*' -mmin "+${minutes}" \
        -exec rm -rf {} + 2>/dev/null || true
    return 0
}

#% run_process_tree <pid> -> that pid and every descendant of it
#
# The watched pid is the timeout wrapper's, and the work happens in its
# children, so a measurement that reads the wrapper alone reads zero.
function run_process_tree() {
    local pid="$1" child
    printf '%s\n' "${pid}"
    for child in $(pgrep -P "${pid}" 2>/dev/null); do
        run_process_tree "${child}"
    done
}

#% cpu_time_hundredths <[[DD-]HH:]MM:SS> -> that span in hundredths of a second
function cpu_time_hundredths() {
    local text="${1:-}" days=0 fraction=0 seconds=0 part
    [ -n "${text}" ] || { printf '0'; return 0; }
    case "${text}" in
        *-*) days="${text%%-*}"; text="${text#*-}" ;;
    esac
    # ps on some systems reports hundredths after a dot, as in 0:01.00.
    case "${text}" in
        *.*) fraction="${text##*.}"; text="${text%.*}" ;;
    esac
    days="${days#0}"
    fraction="${fraction#0}"
    local IFS=':'
    for part in ${text}; do
        part="${part#0}"
        seconds=$(( seconds * 60 + ${part:-0} ))
    done
    printf '%s' $(( (${days:-0} * 86400 + seconds) * 100 + ${fraction:-0} ))
}

#% run_cpu_hundredths <pid> -> CPU time the run has spent, in hundredths
function run_cpu_hundredths() {
    local total=0 pid spent
    for pid in $(run_process_tree "$1"); do
        if [ -r "/proc/${pid}/stat" ]; then
            # utime and stime are fields 14 and 15, in ticks of 10 ms.
            # A command name can hold spaces and parentheses, so the
            # split starts after the last closing parenthesis.
            spent="$(awk '{ rest = substr($0, index($0, ")") + 2); split(rest, f, " "); print f[12] + f[13] }' \
                "/proc/${pid}/stat" 2>/dev/null)"
            total=$(( total + ${spent:-0} ))
        else
            spent="$(ps -o time= -p "${pid}" 2>/dev/null | tr -d ' ')"
            total=$(( total + $(cpu_time_hundredths "${spent}") ))
        fi
    done
    printf '%s' "${total}"
}

function watched_scryer() {
    local idle="${WORKER_IDLE_TIMEOUT:-300}"
    local total="${WORKER_TIMEOUT:-2700}"

    sweep_stale_run_dirs

    # The run's own scratch directory. This wrapper outlives whatever it
    # kills, so it is the only party that can clean up after a run that
    # was stopped rather than finished.
    local run_temp_dir=''
    if [ -n "${TEMP_DIR:-}" ]; then
        mkdir -p "${TEMP_DIR}"
        run_temp_dir="$(mktemp -d "${TEMP_DIR}/run-$$-XXXXXX")"
        trap "rm -rf \"${TEMP_DIR}\"/run-$$-*" EXIT INT TERM
    fi

    local fifo
    fifo="$(mktemp -u)"
    mkfifo "${fifo}"

    if [ -n "${run_temp_dir}" ]; then
        TEMP_DIR="${run_temp_dir}" \
            timeout --kill-after=10 "${total}" scryer-prolog "$@" > "${fifo}" 2>&1 &
    else
        timeout --kill-after=10 "${total}" scryer-prolog "$@" > "${fifo}" 2>&1 &
    fi
    local pid=$!

    local line
    local stalled=0
    local waited_since
    local progress="${WORKER_PROGRESS_HUNDREDTHS:-50}"
    local cpu_before cpu_after
    while true; do
        waited_since="${SECONDS}"
        cpu_before="$(run_cpu_hundredths "${pid}")"
        line=''
        if IFS= read -r -t "${idle}" line; then
            printf '%s\n' "${line}"
        # bash 4+ returns more than 128 on a timeout, bash 3.2 returns 1
        # as at the end of output: the time spent waiting tells them apart.
        elif [ $? -gt 128 ] || [ $(( SECONDS - waited_since )) -ge "${idle}" ]; then
            cpu_after="$(run_cpu_hundredths "${pid}")"
            if [ $(( cpu_after - cpu_before )) -ge "${progress}" ]; then
                printf 'worker_quiet(working(cpu_hundredths(%s)))\n' \
                    "$(( cpu_after - cpu_before ))"
                continue
            fi
            stalled=1
            stop_stalled_run "${pid}"
            break
        else
            # End of output, possibly after a last line with no newline.
            [ -n "${line}" ] && printf '%s' "${line}"
            break
        fi
    done < "${fifo}"

    local rc=0
    wait "${pid}" || rc=$?
    rm -f "${fifo}"
    if [ -n "${run_temp_dir}" ]; then
        rm -rf "${run_temp_dir}"
    fi

    if [ "${stalled}" -eq 1 ]; then
        printf 'worker_stalled(idle_timeout(%s))\n' "${idle}" >&2
        return 124
    fi
    if [ "${rc}" -eq 124 ]; then
        printf 'worker_stalled(timeout(%s))\n' "${total}" >&2
    fi
    return "${rc}"
}

# Stops a stalled run: TERM to timeout(1), which passes it on to
# scryer-prolog, then KILL to both after 10 seconds.
function stop_stalled_run() {
    local pid="${1}"
    kill -TERM "${pid}" 2>/dev/null || return 0
    local _
    for _ in $(seq 1 20); do
        kill -0 "${pid}" 2>/dev/null || return 0
        sleep 0.5
    done
    pkill -KILL -P "${pid}" 2>/dev/null
    kill -KILL "${pid}" 2>/dev/null
    return 0
}

function com__atproto__server__createSession() {
    configure

    local access_jwt
    access_jwt='write('"'access jwt: '"'),atom_chars(AtomicAccessJwt,AccessJwt),write(AtomicAccessJwt),nl'

    local refresh_jwt
    refresh_jwt='write('"'refresh jwt: '"'),atom_chars(AtomicRefreshJwt,RefreshJwt),write(AtomicRefreshJwt),nl'

    watched_scryer -g 'com__atproto__server__createSession(AccessJwt, RefreshJwt),'"${access_jwt},${refresh_jwt}" \
        ./src/com/atproto/server/createSession.pl
}

function com__atproto__repo__createRecord() {
    configure

    local env_var_input
    env_var_input=${TEXT:-}

    local text
    text="${1:-${env_var_input}}"

    if [ -z "${text}" ]; then
        printf 'A %s is expected as %s (%s).%s' 'non-empty string' '1st argument' 'Post text' $'\n'
        return 1
    fi

    watched_scryer \
        -g 'com__atproto__repo__createRecord("'"${text}"'", Props)' \
        -g halt \
        ./src/com/atproto/repo/createRecord.pl
}

# https://docs.bsky.app/docs/api/app-bsky-actor-get-profile
function app__bsky__actor__getProfile() {
    configure

    local env_var_input
    env_var_input=${ACTOR:-}

    local actor
    actor="${1:-${env_var_input}}"

    if [ -z "${actor}" ]; then
        printf 'A %s is expected as %s (%s).%s' 'non-empty string' '1st argument' 'Handle or DID of account to fetch profile of.' $'\n'
        return 1
    fi

    watched_scryer \
        -g 'app__bsky__actor__getProfile("'"${actor}"'", Prop)' \
        -g halt \
        ./src/app/bsky/actor/getProfile.pl
}

# https://docs.bsky.app/docs/api/app-bsky-feed-get-author-feed
function app__bsky__feed__getAuthorFeed() {
    configure

    local env_var_input
    env_var_input=${AUTHOR:-}

    local author
    author="${1:-${env_var_input}}"

    if [ -z "${author}" ]; then
        printf 'A %s is expected as %s (%s).%s' 'non-empty string' '1st argument' 'Handle or DID of author to fetch feed of.' $'\n'
        return 1
    fi

    mkdir -p /tmp/segv-investigation var/tmp/segv-investigation

    # Enable coredumps for the scryer process. With the host's default
    # kernel.core_pattern=core the kernel drops a `core` file in the
    # process's cwd on SIGSEGV; preserve_segv_captures picks it up
    # alongside the Prolog-side captures. Clear any stale core from a
    # previous run first so we don't archive the wrong dump.
    ulimit -c unlimited 2>/dev/null || true
    rm -f ./core 2>/dev/null || true

    set +e
    watched_scryer \
        -g 'app__bsky__feed__getAuthorFeed("'"${author}"'", Prop).' \
        -g halt \
        ./src/app/bsky/feed/getAuthorFeed.pl
    local rc=$?
    set -e

    if [ "${rc}" -ne 0 ]; then
        preserve_segv_captures "${author}" "${rc}"
    fi
    discard_finished_run_captures

    return "${rc}"
}

# When a process is killed by a signal, the shell reports rc = 128 + signo.
# This is a UNIX convention -- a clean prolog failure stays in 1..127 and a
# signal kill (SIGSEGV = 11 -> 139, SIGABRT = 6 -> 134, SIGKILL = 9 -> 137)
# lands above 128. We surface that boundary as a labelled error so cron /
# supervisor / operator logs can grep `worker_crashed_by_signal=` and
# distinguish a VM crash from "the predicate returned false".
function classify_worker_exit() {
    local rc=$1
    if [ "${rc}" -ge 128 ]; then
        local signo=$((rc - 128))
        local signame
        signame=$(kill -l "${signo}" 2>/dev/null || echo "UNKNOWN")
        printf 'worker_crashed_by_signal=%d signal_name=SIG%s exit_code=%d\n' \
            "${signo}" "${signame}" "${rc}"
    else
        printf 'worker_failed_cleanly exit_code=%d\n' "${rc}"
    fi
}

# Snapshot whatever the Prolog-side capture writers left under
# /tmp/segv-investigation into var/tmp/segv-investigation/crash-<ts>-pid<n>/
# the moment the worker exits non-zero. Production cron / supervisor
# restarts the worker and the next call would otherwise overwrite the
# captured terms, so we copy them out into a project-local, persistent
# location with a manifest. var/tmp/* is gitignored.
# True while the run that wrote a capture is still going. The pid is in the
# file name, which is why the Prolog writes it there: two collectors run at
# once and neither may clear the other's evidence.
function capture_writer_alive() {
    local path="${1}" pid
    pid="${path##*-pid-}"
    pid="${pid%%.*}"
    case "${pid}" in
        ''|*[!0-9]*) return 0 ;;
    esac
    kill -0 "${pid}" 2>/dev/null
}

# The per-run captures exist so that a run which dies has its last response on
# disk; once the run has ended they are either already beside a manifest or of
# no further use. Without this they accumulate for every run forever: they are
# written on every call, not only on a crash.
function discard_finished_run_captures() {
    local f
    for f in var/tmp/segv-investigation/last-feed-*-pid-*; do
        [ -f "${f}" ] || continue
        capture_writer_alive "${f}" && continue
        rm -f "${f}" 2>/dev/null || true
    done
}

function preserve_segv_captures() {
    local author=$1
    local rc=$2
    local ts
    ts=$(date -u +%Y%m%dT%H%M%SZ)
    local dest="var/tmp/segv-investigation/crash-${ts}-pid$$"
    local classification
    classification=$(classify_worker_exit "${rc}")
    mkdir -p "${dest}"
    {
        printf 'timestamp_utc=%s\n' "${ts}"
        printf 'exit_code=%d\n' "${rc}"
        printf '%s\n' "${classification}"
        printf 'author=%s\n' "${author}"
        printf 'host=%s\n' "$(hostname)"
        printf 'scryer_version=%s\n' "$(scryer-prolog --version 2>/dev/null || echo unknown)"
        printf 'git_head=%s\n' "$(git rev-parse --short HEAD 2>/dev/null || echo unknown)"
    } > "${dest}/manifest.txt"
    local f
    for f in last-by-indexed-at.pl last-feed-body.txt last-feed-pairs.pl; do
        if [ -f "/tmp/segv-investigation/${f}" ]; then
            cp "/tmp/segv-investigation/${f}" "${dest}/"
        fi
    done
    # The Prolog side writes one pair per run, named for its own pid, under the
    # project-local directory -- not the machine-wide one above, and not under
    # the bare names. A capture whose writer is gone belongs to the run that
    # just died, so it is the one worth keeping beside the manifest.
    for f in var/tmp/segv-investigation/last-feed-*-pid-*; do
        [ -f "${f}" ] || continue
        if ! capture_writer_alive "${f}"; then
            cp "${f}" "${dest}/" 2>/dev/null || true
        fi
    done

    # If the kernel left a coredump in cwd (because ulimit -c was
    # raised before the scryer launch), move it into the capture
    # dir and record which binary it corresponds to so a later gdb
    # session can resolve symbols against the right scryer build.
    if [ -f ./core ]; then
        mv ./core "${dest}/coredump"
        readlink -f "$(command -v scryer-prolog 2>/dev/null)" \
            > "${dest}/coredump.binary.txt" 2>/dev/null || true
    fi

    echo "[crash-capture] ${classification} captures_at=${dest}" >&2
}

# https://docs.bsky.app/docs/api/app-bsky-graph-get-list
function app__bsky__graph__getList() {
    configure

    local env_var_input
    env_var_input=${LIST_AT_URI:-}

    local at_uri
    at_uri="${1:-${env_var_input}}"

    if [ -z "${at_uri}" ]; then
        printf 'A %s is expected as %s (%s).%s' 'non-empty string' '1st argument' 'Reference (AT-URI) of the list record to hydrate.' $'\n'
        return 1
    fi

    watched_scryer \
        -g 'app__bsky__graph__getList("'"${at_uri}"'", Prop).' \
        -g 'halt.' \
        ./src/app/bsky/graph/getList.pl
}

function links__expand_day() {
    configure

    local day
    day="${1:-$(date -I -d yesterday 2>/dev/null || date -v-1d +%F)}"

    watched_scryer \
        -g 'expand_day_links("'"${day}"'").' \
        -g 'halt.' \
        ./src/infrastructure/link/expand_day.pl
}
alias links-expand-day='links__expand_day'


function infrastructure__list__count() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), count(pg_session(C0, C), Count), writeq(Count), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_list.pl
}

function infrastructure__list__query() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), query(pg_session(C0, C), Result), writeq(Result), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_list.pl
}

function infrastructure__list__next_event_id() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), next_event_id(pg_session(C0, C), Result), writeq(Result), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_list.pl
}

function infrastructure__list__next_id() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), next_id(pg_session(C0, C), Result), writeq(Result), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_list.pl
}

function infrastructure__list_item__count() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), count(pg_session(C0, C), Count), writeq(Count), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_list_item.pl
}

function infrastructure__list_item__query() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), query(pg_session(C0, C), Result), writeq(Result), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_list_item.pl
}

function infrastructure__list_item__next_id() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), next_id(pg_session(C0, C), Result), writeq(Result), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_list_item.pl
}

function infrastructure__publisher__count() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), count(pg_session(C0, C), Count), writeq(Count), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_publisher.pl
}

function infrastructure__publisher__query() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), query(pg_session(C0, C), Result), writeq(Result), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_publisher.pl
}

function infrastructure__publisher__next_id() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), next_id(pg_session(C0, C), Result), writeq(Result), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_publisher.pl
}

function infrastructure__status__count() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), count(pg_session(C0, C), Count), writeq(Count), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_status.pl
}

function infrastructure__status__query() {
    configure

    watched_scryer \
        -g 'query(Result), write_term(Result, [double_quotes(true)]).' \
        -g 'halt.' \
        ./src/infrastructure/repository/repository_status.pl
}

function infrastructure__status__next_id() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), next_id(pg_session(C0, C), Result), writeq(Result), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_status.pl
}

function infrastructure__popularity__count() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), count(pg_session(C0, C), Count), writeq(Count), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_popularity.pl
}

function infrastructure__popularity__query() {
    configure

    watched_scryer \
        -g 'query(Result), write_term(Result, [double_quotes(true)]).' \
        -g 'halt.' \
        ./src/infrastructure/repository/repository_popularity.pl
}

function infrastructure__popularity__next_id() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), next_id(pg_session(C0, C), Result), writeq(Result), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_popularity.pl
}

function infrastructure__publication__count() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), count(pg_session(C0, C), Count), writeq(Count), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_publication.pl
}

function infrastructure__publication__query() {
    configure

    watched_scryer \
        -g 'query(Result), write_term(Result, [double_quotes(true)]).' \
        -g 'halt.' \
        ./src/infrastructure/repository/repository_publication.pl
}

function infrastructure__publication__next_id() {
    configure

    watched_scryer \
        -g 'open_pg_connection(C0), next_id(pg_session(C0, C), Result), writeq(Result), close_pg_connection(C).' \
        -g 'halt.' \
        ./src/infrastructure/pg/connection.pl \
        ./src/infrastructure/repository/repository_publication.pl
}

# https://docs.bsky.app/docs/api/app-bsky-graph-get-lists
function app__bsky__graph__getLists() {
    configure

    local env_var_input
    env_var_input=${ACTOR:-}

    local actor
    actor="${1:-${env_var_input}}"

    if [ -z "${actor}" ]; then
        printf 'A %s is expected as %s (%s).%s' 'non-empty string' '1st argument' 'Handle or DID of account to fetch profile of.' $'\n'
        return 1
    fi

    watched_scryer -g 'app__bsky__graph__getLists("'"${actor}"'", Prop)' \
        ./src/app/bsky/graph/getLists.pl -g halt
}

function list_endpoints() {
    \cat ./doc/api.json |
        jq '.paths' |
        jq 'keys[]' |
        grep -v 'unspecced\|ozone' |
        grep '"/' |
        tr -d ',' |
        tr -d '"' |
        sed -E 's#/#.#g'
}

function list_namespaces() {
    list_endpoints |
        sed -E 's#(.+)\.[^.]*$#\1#g' |
        tr '.' '/' |
        uniq |
        xargs -I{} sh -c 'echo ./src${1}' shell {}
}

function list_accessors() {
    local cmd
    cmd='echo /src${1}'
    cmd="${cmd}"' | tr "." "/"'
    cmd="${cmd}"' | sed -E "s#^#.#g"'
    cmd="${cmd}"' | sed -E "s#(.*)#\1.pl#g"'

    make list-endpoints |
        xargs -I{} sh -c "${cmd}" shell {}
}

function list_api_spec_keys() {
    local cmd
    cmd='echo ${1} > $(echo ${1}'
    # shellcheck disable=SC2089
    cmd="${cmd}"' | sed -E "s#/#./#g"'
    cmd="${cmd}"' | sed -E "s#(.*)#doc/endpoints/\1.key.json#g")'

    \cat ./doc/api.json |
        jq '.paths | to_entries | .[] | .key' |
        xargs -I{} sh -c "${cmd}" shell {}
}

function list_api_spec_values() {
    local value
    # shellcheck disable=SC2045
    for i in $(ls -1 ./doc/endpoints/*key.json); do
        value="$(echo $i | sed -E 's#key#value#')"
        jq ".paths | $(echo '."'"$(\cat $i)"'"')" ./doc/api.json \
            >"${value}"
    done
}

function must_have_run() {
    local status="${1}"
    local what="${2}"

    if [ "${status}" -ne 0 ]; then
        printf '%s %s (%s %s).%s' 'Could not run' "${what}" 'exit status' "${status}" $'\n' 1>&2
        rm -f ./test.log
        exit 1
    fi
}

function test() {
    if ! ls ./tests/types/string/formats/*_test.pl >/dev/null 2>&1; then
        printf '%s.%s' 'No string-format tests found at ./tests/types/string/formats/' $'\n'
        exit 1
    fi
    # An array, so a dropped line continuation cannot silently turn these
    # into arguments of something that will not run them.
    local prolog_tests=(
        ./tests/types/string/formats/*_test.pl
        ./tests/memoize_arity_test.pl
        ./tests/iterate_or_report_failure_test.pl
        ./tests/feed_post_shapes_test.pl
        ./tests/stored_payload_line_break_test.pl
        ./tests/clean_text_test.pl
        ./tests/list_item_from_event_test.pl
        ./tests/list_item_optional_fields_test.pl
        ./tests/feed_pairs_capture_test.pl
    )
    local prolog_test
    for prolog_test in "${prolog_tests[@]}"; do
        if [ ! -r "${prolog_test}" ]; then
            printf '%s %s.%s' 'Not a readable test file:' "${prolog_test}" $'\n' 1>&2
            exit 1
        fi
    done

    scryer-prolog "${prolog_tests[@]}" -g halt |
        tee ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the Prolog tests'
    # The LPTP proofs are about the mirrors under proofs/kernel/. If a mirror
    # stops answering what the shipped module answers, every theorem beside it
    # stops saying anything about this collector -- so the agreement is checked
    # here, with the suite, rather than left to whoever remembers.
    scryer-prolog ./tests/proofs_bridge_test.pl -g 'run_test' |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the proofs bridge test'

    # The shapes a post's own link has to be told apart from: the author's
    # bio facets, a quoted post's card, and the `#view` copy beside the
    # record form.
    scryer-prolog ./tests/record_links_test.pl -g halt |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the record links test'

    # Scryer only reports a missing predicate when the call runs: check
    # imports and client.pl arities statically.
    python3 -I ./tests/client_arity_check.py . |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the client arity check'
    # Every shell-out must go through os_ext:shell_or_throw/3.
    bash ./tests/no_direct_shell_call_test.sh |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the direct shell call test'
    # A run that writes nothing for WORKER_IDLE_TIMEOUT seconds is stopped.
    bash ./tests/watched_scryer_test.sh |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the watched scryer test'
    # And the watchdog must stop only runs that are stuck: a run the
    # slice is throttling writes nothing either, and killing it loses
    # the work it was still doing.
    bash ./tests/watched_scryer_progress_test.sh |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the watched scryer progress test'
    # The captures a run leaves behind are rotated once it has ended, and a
    # crash still keeps its own beside the manifest.
    bash ./tests/run_captures_rotation_test.sh |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the run captures rotation test'
    # And a walk must not grow with the pages it walks, or a long run goes
    # quiet under its own memory and is stopped by the watchdog above.
    bash ./tests/feed_pages_memory_test.sh |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the feed pages memory test'
    # And a request must give up before the watchdog does, or a peer that
    # says nothing costs the whole run. The runner spawns the scenarios
    # in a child of its own: a fetch with no deadline never returns, and
    # a test that waits for one in its own process hangs instead of
    # failing.
    TEMP_DIR="${TEMP_DIR:-$(pwd)/var/tmp}" scryer-prolog ./tests/bounded_fetch_runner.pl |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the bounded fetch test'
    # What a run that was stopped rather than finished leaves behind.
    TEMP_DIR="${TEMP_DIR:-$(pwd)/var/tmp}" scryer-prolog ./tests/run_temp_dir_test.pl |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the run temp dir test'
    # Where the walk goes after a page it has stored. TEMP_DIR is the
    # cutoff's: resolve_cutoff_date/3 shells out for the date.
    TEMP_DIR="${TEMP_DIR:-$(pwd)/var/tmp}" scryer-prolog ./tests/feed_next_page_test.pl -g halt |
        tee -a ./test.log
    must_have_run "${PIPESTATUS[0]}" 'the feed next page test'
    # shellcheck disable=SC2046
    if [ $(grep -c '\[KO\]' ./test.log) -gt 0 ]; then
        printf '%s.%s' 'Some tests failed' $'\n'
        rm ./test.log
        exit 1
    else
        printf '%s.%s' 'All tests passed successfully' $'\n'
    fi
    rm ./test.log
}

# --- staging database helpers -----------------------------------------
#
# Procedures backing the `make staging-db-*` targets. They are kept
# here (rather than inlined in the Makefile) so the same shell logic
# is callable from a regular shell: `bash -c '. ./fun.sh && staging_db_create'`.
#
# DATABASE_* credentials come from ./.env.local via staging_db_load_env;
# the staging DB name is hardcoded to match the SQL files under
# var/migrations/2026-05-25-staging-*.sql.

function staging_db_name() {
    printf '%s' 'org_revue_de_presse_staging'
}

# Source DATABASE_* (and everything else) from ./.env.local into the
# current shell so the psql wrapper below has the credentials it needs.
# Uses `set -a` to auto-export each assignment without unsetting the
# parent shell's unrelated env vars (`configure` does that for the
# scryer runs; we don't need that here).
function staging_db_load_env() {
    if [ ! -f ./.env.local ]; then
        echo "[staging-db] missing ./.env.local; run from the repo root" >&2
        return 1
    fi
    set -a
    # shellcheck disable=SC1091
    . ./.env.local
    set +a
}

# psql wrapper that picks the connection from .env.local and applies
# the same flags every staging-db helper wants: ON_ERROR_STOP=1 so the
# Makefile (or caller) sees a non-zero exit on the first SQL error.
function staging_db_psql() {
    local db="$1"
    shift
    staging_db_load_env
    PGPASSWORD="${DATABASE_PASSWORD}" psql \
        -h "${DATABASE_HOST}" -p "${DATABASE_PORT}" \
        -U "${DATABASE_USERNAME}" -d "${db}" \
        -v ON_ERROR_STOP=1 "$@"
}

function staging_db_create() {
    staging_db_psql postgres \
        -f var/migrations/2026-05-25-staging-create-db.sql
}

function staging_db_schema() {
    staging_db_psql "$(staging_db_name)" \
        -f var/migrations/2026-05-25-staging-schema.sql
}

function staging_db_drop() {
    staging_db_psql postgres \
        -c "DROP DATABASE IF EXISTS $(staging_db_name);"
}

function staging_db_truncate() {
    staging_db_psql "$(staging_db_name)" \
        -c "TRUNCATE TABLE status_popularity, publication, weaving_status RESTART IDENTITY;"
}

set +Eeuo pipefail

# ---------------------------------------------------------------------------
# Provisioning
#
# The container definitions live under provisioning/containers, as they do in
# the sibling projects. The build context is the repository root, because the
# image needs the submodules: deps/scryer-prolog is where the interpreter is
# built from, and deps/postgresql-prolog is the database driver.
# ---------------------------------------------------------------------------

#% provisioning_compose_file -> the compose file these procedures drive.
function provisioning_compose_file() {
    printf '%s' "${PWD}/provisioning/containers/docker-compose.yaml"
}

#% provision_requirements -> whether this checkout can build the image.
function provision_requirements() {
    local missing
    missing=0

    if [ ! -f 'deps/scryer-prolog/Cargo.toml' ]; then
        printf 'The interpreter submodule is not checked out: run %s.%s' \
            'git submodule update --init --recursive deps/scryer-prolog' $'\n' 1>&2
        missing=1
    fi

    if [ ! -f 'deps/postgresql-prolog/postgresql.pl' ]; then
        printf 'The database driver submodule is not checked out: run %s.%s' \
            'git submodule update --init --recursive deps/postgresql-prolog' $'\n' 1>&2
        missing=1
    fi

    if [ "${missing}" -ne 0 ]; then
        return 1
    fi

    printf 'The requirements are in place.%s' $'\n'
}

#% provision_build [<platform>] -> build the worker image.
#
# Without a platform the image is built for the machine doing the building.
# Pass one -- linux/amd64, linux/arm64 -- to build for another, which goes
# through buildx and QEMU and takes considerably longer.
function provision_build() {
    local platform
    platform="${1:-}"

    provision_requirements || return 1

    if [ -z "${platform}" ]; then
        docker build \
            --file provisioning/containers/worker/Dockerfile \
            --tag "${WORKER_IMAGE:-org.revue-de-presse.bsky-client:latest}" \
            .
        return
    fi

    docker buildx build \
        --platform "${platform}" \
        --file provisioning/containers/worker/Dockerfile \
        --tag "${WORKER_IMAGE:-org.revue-de-presse.bsky-client:latest}" \
        --load \
        .
}

#% provision_up -> start the worker and its database.
function provision_up() {
    docker compose --file "$(provisioning_compose_file)" up --detach --build
}

#% provision_down -> stop them and remove the containers.
function provision_down() {
    docker compose --file "$(provisioning_compose_file)" down --remove-orphans
}

#% provision_shell -> a shell in the worker container.
function provision_shell() {
    docker compose --file "$(provisioning_compose_file)" \
        run --rm --entrypoint /bin/bash worker
}

#% provision_logs -> follow the worker's output.
function provision_logs() {
    docker compose --file "$(provisioning_compose_file)" logs --follow worker
}

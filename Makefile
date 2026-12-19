SHELL:=/bin/bash

.PHONY: configure create_session create_poste doc doc-setup doc-clean doc-serve scryer-prolog-build proofs-setup check-proofs check-proof-obligations

COMPOSE_PROJECT_NAME ?= 'org_example_bsky'
WORKER ?= 'org.example.bsky'
TMP_DIR ?= '/tmp/tmp_${WORKER}'

help:
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-30s\033[0m %s\n", $$1, $$2}'

configure: ### Export environments variables from dot env file 
	@. fun.sh && configure

app__bsky__actor__getProfile: ### app.bsky.actor.getProfile
	@/bin/bash -c '. fun.sh && app__bsky__actor__getProfile'

app__bsky__feed__getAuthorFeed: ### app.bsky.feed.getAuthorFeed
	@/bin/bash -c '. fun.sh && app__bsky__feed__getAuthorFeed'

app__bsky__graph__getList: ### app.bsky.graph.getList
	@/bin/bash -c '. fun.sh && app__bsky__graph__getList'

app__bsky__graph__getLists: ### app.bsky.graph.getLists
	@/bin/bash -c '. fun.sh && app__bsky__graph__getLists'

infrastructure__list__count: ### Count list records
	@/bin/bash -c '. fun.sh && infrastructure__list__count'

infrastructure__list__query: ### Query list records
	@/bin/bash -c '. fun.sh && infrastructure__list__query'

infrastructure__list__next_event_id: ### Next list event id
	@/bin/bash -c '. fun.sh && infrastructure__list__next_event_id'

infrastructure__list__next_id: ### Next list id
	@/bin/bash -c '. fun.sh && infrastructure__list__next_id'

infrastructure__list_item__count: ### Count list item records
	@/bin/bash -c '. fun.sh && infrastructure__list_item__count'

infrastructure__list_item__query: ### Query list item records
	@/bin/bash -c '. fun.sh && infrastructure__list_item__query'

infrastructure__list_item__next_id: ### Next list item record id
	@/bin/bash -c '. fun.sh && infrastructure__list_item__next_id'

infrastructure__popularity__count: ### Count popularity records
	@/bin/bash -c '. fun.sh && infrastructure__popularity__count'

infrastructure__popularity__query: ### Query popularity records
	@/bin/bash -c '. fun.sh && infrastructure__popularity__query'

infrastructure__popularity__next_id: ### Next popularity record id
	@/bin/bash -c '. fun.sh && infrastructure__popularity__next_id'

infrastructure__publication__count: ### Count publication records
	@/bin/bash -c '. fun.sh && infrastructure__publication__count'

infrastructure__publication__query: ### Query publication records
	@/bin/bash -c '. fun.sh && infrastructure__publication__query'

infrastructure__publication__next_id: ### Next publication record id
	@/bin/bash -c '. fun.sh && infrastructure__publication__next_id'

infrastructure__publisher__count: ### Count publisher records
	@/bin/bash -c '. fun.sh && infrastructure__publisher__count'

infrastructure__publisher__query: ### Query publisher records
	@/bin/bash -c '. fun.sh && infrastructure__publisher__query'

infrastructure__publisher__next_id: ### Next publisher record id
	@/bin/bash -c '. fun.sh && infrastructure__publisher__next_id'

infrastructure__status__count: ### Count status records
	@/bin/bash -c '. fun.sh && infrastructure__status__count'

infrastructure__status__query: ### Query status records
	@/bin/bash -c '. fun.sh && infrastructure__status__query'

infrastructure__status__next_id: ### Next status record id
	@/bin/bash -c '. fun.sh && infrastructure__status__next_id'

com__atproto__repo__createRecord: ### com.atproto.repo.createRecord
	@/bin/bash -c '. fun.sh && com__atproto__repo__createRecord'

com__atproto__server__createSession: ### com.atproto.server.createSession
	@/bin/bash -c '. fun.sh && com__atproto__server__createSession'

list-endpoints: ### List endpoints from Bluesky API documentation
	@/bin/bash -c '. fun.sh && list_endpoints'

list-namespaces: ### List endpoints namespaces
	@/bin/bash -c '. fun.sh && list_namespaces'

list-accessors: ### List endpoints accessors
	@/bin/bash -c '. fun.sh && list_accessors'

list-api-spec-keys: ### List API spec keys
	@/bin/bash -c '. fun.sh && list_api_spec_keys'

list-api-spec-values: ### List API spec values
	@/bin/bash -c '. fun.sh && list_api_spec_values'

test: ## Test the client
	@/bin/bash -c '. fun.sh && test'

compose-up: ### Start the test Postgres container (waits until healthy)
	@docker compose up -d postgres
	@printf 'Waiting for postgres to become healthy '
	@until [ "$$(docker compose ps --format '{{.Service}} {{.Health}}' 2>/dev/null | awk '$$1=="postgres"{print $$2}')" = "healthy" ]; do printf '.'; sleep 1; done
	@echo ' ok'

compose-down: ### Stop the test Postgres container and drop its volume
	@docker compose down -v

test-scram: compose-up ### Round-trip SCRAM-SHA-256 against the containerized Postgres
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/scram_test.pl -g 'run_test'

test-pg-query: compose-up ### Round-trip bind-param INSERT/SELECT through connection.pl
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/pg_query_test.pl -g 'run_test'

test-synchronous-commit: compose-up ### PG_SYNCHRONOUS_COMMIT=off turns synchronous_commit off on each new connection; unset keeps the server's default
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/synchronous_commit_test.pl -g 'run_test'

test-idempotence: compose-up ### Verify ON CONFLICT (hash) DO NOTHING on the publication table
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/idempotence_test.pl -g 'run_test'

test-repository-inserts: compose-up ### Exercise repository_status:insert/4 and repository_popularity:insert_without_unicity_check/3 end-to-end
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/repository_inserts_test.pl -g 'run_test' -g 'halt(1)'

test-repository-publisher: compose-up ### Exercise repository_publisher:insert/3 (new + duplicate paths), by_criteria/4 (hit + miss) and the $$1::bigint / $$2::bigint bind casts
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/repository_publisher_test.pl -g 'run_test' -g 'halt(1)'

test-repository-list: compose-up ### Exercise repository_list:insert/3, by_list_uri/3 (hit + miss) and the $$2::bigint bind cast on list_id
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/repository_list_test.pl -g 'run_test' -g 'halt(1)'

import-link-expansions: ### Turn a resolver's findings into publication_link upserts (MAP=path/to/findings.jsonl)
	@test -n "$(MAP)" || { echo 'Set MAP to the resolver output, e.g. MAP=findings.jsonl' >&2; exit 1; }
	@python3 -I ./var/import-link-expansions.py "$(MAP)"

test-record-links: ### The record shapes a post's own link has to be told apart from, without a database
	@scryer-prolog ./tests/record_links_test.pl -g 'run_test' -g 'halt'

links-expand-day: ### Expand the shortened links of a day before it is ranked (DAY=YYYY-MM-DD, default yesterday)
	@/bin/bash -c '. fun.sh && links__expand_day "$(DAY)"'

test-facet-laws: ## Check the facet laws by enumeration
	@scryer-prolog ./tests/facet_laws_enumeration_test.pl -g 'run_test' < /dev/null

test-facet-text: ### Pure: the whole address replaces the cut one, by the byte range the facet names
	@scryer-prolog ./tests/facet_text_test.pl -g 'run_test' < /dev/null

test-ingest-whole-address: ### Pure: the collector stores the whole address, so no later pass has to recover it
	@scryer-prolog ./tests/ingest_whole_address_test.pl -g 'run_test' < /dev/null

harvest-cut-addresses: ### Pair the addresses Bluesky cut short with the whole ones in the facets stored beside them (DAYS=500). Reads only; prints a map on stdout
	@python3 -I ./var/harvest-cut-addresses.py "$(or $(DAYS),500)"

test-harvest-cut-addresses: ### Pure: which cut addresses the facets can settle, and which are refused rather than guessed
	@python3 -I ./tests/cut_addresses_harvest_test.py

test-cut-addresses: ### Pure: the ranking-file rewriter reaches addresses Bluesky cut short, in every spelling the served files use
	@python3 -I ./tests/cut_addresses_rewrite_test.py

test-proofs-bridge: ### The obligation the proofs rest on: the LPTP mirrors answer what the shipped modules answer
	@scryer-prolog ./tests/proofs_bridge_test.pl -g 'run_test'

test-expand-day: compose-up ### The day pass, without the network: links read from the rows, addresses written back into them
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/expand_day_test.pl -g 'run_test'

test-ingest-resolution: compose-up ### Reaches the network: a live shortened link is resolved by the worker itself at ingestion
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/ingest_resolution_test.pl -g 'run_test'

test-ingest-expansion: compose-up ### End-to-end: a collected post is stored with the address its shortened link leads to, on both ingest branches
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/ingest_expansion_test.pl -g 'run_test'

test-link-shortener: ### Pure: which addresses in a post are shortened, and how they are replaced
	@scryer-prolog ./tests/link_shortener_test.pl -g 'run_test'

test-link-expansion: compose-up ### Ingest: an unresolved link is noted, a resolved one is stored expanded, a refused one is left alone
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/link_expansion_test.pl -g 'run_test'

test-stored-payload: compose-up ### Regression: stored list payloads decode back to JSON (no-break spaces, escaped quotes)
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/stored_payload_test.pl -g 'run_test' -g 'halt(1)'

test-repository-list-item: compose-up ### Exercise repository_list_item:insert/3, the by-screen-name lookups (hit + miss) and insert_list_items_if_not_exists/3
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/repository_list_item_test.pl -g 'run_test' -g 'halt(1)'

test-by-indexed-at: compose-up ### Reproducer for the by_indexed_at/2 SIGSEGV under the SELECT/INSERT/SELECT cycle
	@set -a; . ./.env.test; set +a; \
	RUST_BACKTRACE=full RUST_LIB_BACKTRACE=full \
	scryer-prolog ./tests/pg/by_indexed_at_test.pl -g 'run_test'

test-by-indexed-at-integration: ### Integration reproducer: drives by_indexed_at/2 against production rows via .env.local (read-only). Requires the patched scryer-prolog binary to survive.
	@set -a; . ./.env.local; set +a; \
	RUST_BACKTRACE=full RUST_LIB_BACKTRACE=full \
	scryer-prolog ./tests/pg/by_indexed_at_integration_test.pl -g 'run_test'

test-segv-replay: ### Replays /tmp/segv-investigation/last-by-indexed-at.pl against the live wire client. SIGSEGV here means the wire path alone is enough to reproduce.
	@set -a; . ./.env.local; set +a; \
	RUST_BACKTRACE=full RUST_LIB_BACKTRACE=full \
	scryer-prolog ./tests/pg/segv_replay_test.pl -g 'run_test'

test-extract-lookup-ust-id: ### Regression: repository_status:extract_lookup_ust_id/2 rejects malformed lookup replies
	@scryer-prolog ./tests/pg/extract_lookup_ust_id_test.pl -g 'run_test'

test-list-import-handlers: compose-up ### Drive onGetList / onGetProfile / onGetListItem on one session and check the list's rows and relationships
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/list_import_handlers_test.pl -g 'run_test' -g 'halt(1)'

test-list-import-handlers-psql: compose-up ### list import handlers under PG_BACKEND=psql
	@set -a; . ./.env.test; set +a; \
	PG_BACKEND=psql scryer-prolog ./tests/pg/list_import_handlers_test.pl -g 'run_test' -g 'halt(1)'

test-member-new-handle: compose-up ### Regression: a member recorded under an old handle is found by DID and its weaving_user row moves to the current handle
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/member_new_handle_test.pl -g 'run_test' -g 'halt(1)'

test-member-new-handle-psql: compose-up ### member handle rename under PG_BACKEND=psql
	@set -a; . ./.env.test; set +a; \
	PG_BACKEND=psql scryer-prolog ./tests/pg/member_new_handle_test.pl -g 'run_test' -g 'halt(1)'

test-list-member-profile: compose-up ### Regression: re-running a list import skips getProfile for members already in publishers_list
	@mkdir -p ./var/tmp
	@set -a; . ./.env.test; set +a; \
	TEMP_DIR=$(CURDIR)/var/tmp scryer-prolog ./tests/pg/list_member_profile_test.pl -g 'run_test' -g 'halt(1)'

test-list-member-profile-psql: compose-up ### list member profile skip under PG_BACKEND=psql
	@mkdir -p ./var/tmp
	@set -a; . ./.env.test; set +a; \
	PG_BACKEND=psql TEMP_DIR=$(CURDIR)/var/tmp scryer-prolog ./tests/pg/list_member_profile_test.pl -g 'run_test' -g 'halt(1)'

test-client-arity: ### Static check: imported predicates exist, and calls to pg/client.pl use exported arities
	@python3 -I ./tests/client_arity_check.py .

test-feed-since: ### FEED_SINCE=YYYY-MM-DD moves getAuthorFeed's pagination cut-off (backfill), FEED_CURSOR resumes it at a page; unset keeps two days from the newest page
	@mkdir -p var/tmp; TEMP_DIR=$(CURDIR)/var/tmp scryer-prolog ./tests/feed_since_test.pl -g halt

test-list-item-from-event: ### Regression: every coop-medias.org member decodes into its weaving_user row (profiles without chat settings)
	@mkdir -p var/tmp; TEMP_DIR=$(CURDIR)/var/tmp scryer-prolog ./tests/list_item_from_event_test.pl -g halt

test-list-member-feed: ### Regression: a member's feed failing during a list import does not abort the import
	@mkdir -p var/tmp; TEMP_DIR=$(CURDIR)/var/tmp scryer-prolog ./tests/list_member_feed_test.pl -g halt

test-shell-unavailable: ### Regression: without SHELL (systemd units), shell/2 fails silently; shell_or_throw/3 must run commands under /bin/sh then, and throw shell_unavailable/1 when the shell cannot run
	@mkdir -p var/tmp; env -u SHELL TEMP_DIR=$(CURDIR)/var/tmp scryer-prolog ./tests/shell_unavailable_test.pl -g halt

test-configure-shell: ### Regression: fun.sh configure exports SHELL (default /bin/sh) so scryer's shell/2 runs under systemd units, which have none
	@bash ./tests/configure_shell_test.sh

test-watched-scryer: ### Regression: a worker run that writes nothing for WORKER_IDLE_TIMEOUT seconds, or runs past WORKER_TIMEOUT, is stopped and labelled worker_stalled
	@bash ./tests/watched_scryer_test.sh

test-no-direct-shell-call: ### Guard: no shell/2 call in src/ outside os_ext:shell_or_throw/3
	@bash ./tests/no_direct_shell_call_test.sh

test-memoize-arity: ### Regression: getAuthorFeed no longer assertz's wide responses (scryer max_arity = 255)
	@scryer-prolog ./tests/memoize_arity_test.pl -g halt

test-iterate-or-report-failure: ### Regression: silent maplist failure on the feed surfaces as a labelled throw, not a quiet success
	@scryer-prolog ./tests/iterate_or_report_failure_test.pl -g halt

test-malformed-post-skip: ### Regression: insert_record_args/9 defaults Bluesky-omitted-at-zero fields and labels missing required fields instead of silently failing the maplist
	@scryer-prolog ./tests/malformed_post_skip_test.pl -g halt

staging-db-create: ### Create the org_revue_de_presse_staging database (fresh, empty; for stress-testing the pg_session refactor under full insert load)
	@/bin/bash -c '. fun.sh && staging_db_create'

staging-db-schema: ### Apply the staging schema (weaving_status / publication / status_popularity / scram_probe) inside org_revue_de_presse_staging
	@/bin/bash -c '. fun.sh && staging_db_schema'

staging-db-drop: ### Drop org_revue_de_presse_staging entirely (irreversible -- use to reset the stress-test substrate)
	@/bin/bash -c '. fun.sh && staging_db_drop'

staging-db-truncate: ### Empty the three worker tables in org_revue_de_presse_staging (faster than drop+recreate when you just need a clean run)
	@/bin/bash -c '. fun.sh && staging_db_truncate'

test-feed-post-shapes: ### Regression: JSON nulls decode, and posts by handles over 32 characters (bridged from Mastodon) are skipped instead of ending the feed
	@scryer-prolog ./tests/feed_post_shapes_test.pl -g halt

test-stored-payload-line-break: ### Stored payloads: line breaks between JSON tokens are escaped before the literal is read back, other characters kept
	@scryer-prolog ./tests/stored_payload_line_break_test.pl -g halt

test-feed-capture-replay: ### Hermetic replay of /tmp/segv-investigation/last-feed-pairs.pl through insert_record_args/9
	@scryer-prolog ./tests/feed_capture_replay_test.pl -g halt

test-already-indexed-by-uri: compose-up ### Regression: onGetAuthorFeed dedup keys on per-post URI, not page cursor (fix for the May 23-24 throughput collapse)
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/already_indexed_by_uri_test.pl -g 'run_test'

test-remeasure-known-post: compose-up ### Regression: a post already stored gets a new status_popularity row each time the feed returns it
	@set -a; . ./.env.test; set +a; \
	scryer-prolog ./tests/pg/remeasure_known_post_test.pl -g 'run_test'

test-remeasure-known-post-psql: compose-up ### Known-post re-measurement under PG_BACKEND=psql (status ust_id recovered via the psql lookup)
	@mkdir -p ./var/tmp
	@set -a; . ./.env.test; set +a; \
	PG_BACKEND=psql TEMP_DIR=$(CURDIR)/var/tmp scryer-prolog ./tests/pg/remeasure_known_post_test.pl -g 'run_test'

test-repository-inserts-psql: compose-up ### repository_inserts test under PG_BACKEND=psql (shell-out fall-back transport)
	@set -a; . ./.env.test; set +a; \
	PG_BACKEND=psql scryer-prolog ./tests/pg/repository_inserts_test.pl -g 'run_test' -g 'halt(1)'

test-repository-publisher-psql: compose-up ### repository_publisher test under PG_BACKEND=psql
	@set -a; . ./.env.test; set +a; \
	PG_BACKEND=psql scryer-prolog ./tests/pg/repository_publisher_test.pl -g 'run_test' -g 'halt(1)'

test-repository-list-psql: compose-up ### repository_list test under PG_BACKEND=psql
	@set -a; . ./.env.test; set +a; \
	PG_BACKEND=psql scryer-prolog ./tests/pg/repository_list_test.pl -g 'run_test' -g 'halt(1)'

test-repository-list-item-psql: compose-up ### repository_list_item test under PG_BACKEND=psql
	@set -a; . ./.env.test; set +a; \
	PG_BACKEND=psql scryer-prolog ./tests/pg/repository_list_item_test.pl -g 'run_test' -g 'halt(1)'

test-already-indexed-by-uri-psql: compose-up ### Dedup-by-URI regression under PG_BACKEND=psql (verifies count_matching_records/2 seam)
	@set -a; . ./.env.test; set +a; \
	PG_BACKEND=psql scryer-prolog ./tests/pg/already_indexed_by_uri_test.pl -g 'run_test'

test-clean-text-psql: compose-up ### End-to-end: clean_text/2 is applied on the psql ingest path (repository_status:insert/3)
	@set -a; . ./.env.test; set +a; \
	PG_BACKEND=psql scryer-prolog ./tests/pg/clean_text_psql_test.pl -g 'run_test'

test-backend-default: ### pg_backend/1 falls back to "wire" when PG_BACKEND is unset
	@unset PG_BACKEND; scryer-prolog ./tests/pg/backend_default_test.pl -g 'run_test'

probe-prod-auth: ### Read-only auth probe against the DB defined in .env.local
	@set -a; . ./.env.local; set +a; \
	scryer-prolog ./src/infrastructure/pg/probe.pl -g 'run'

scryer-prolog-build: ### Sync deps/scryer-prolog to the recorded SHA and rebuild the release binary (deps/scryer-prolog/target/release/scryer-prolog) -- fun.sh's `configure` prepends that path so the worker runs the patched VM.
	@git submodule update --init --recursive deps/scryer-prolog
	@cd deps/scryer-prolog && cargo build --release

scryer-prolog-build-with-debug-symbols: ### Build scryer-prolog at the recorded SHA WITH full DWARF debug symbols (debuginfo=2). Same release optimizations + same code path as scryer-prolog-build, but the resulting binary is unstripped, so a coredump from a SIGSEGV can be analysed with gdb to resolve function names, file/line numbers, and inlined frames. Use when investigating a fresh crash captured under var/tmp/segv-investigation*/.
	@git submodule update --init --recursive deps/scryer-prolog
	@cd deps/scryer-prolog && RUSTFLAGS="-C debuginfo=2" cargo build --release

docker-segv-reproducer-build: ### Build the Docker image (org.revue-de-presse.bsky.segv-reproducer:debug) containing scryer-prolog compiled with full DWARF debug symbols + gdb + psql client. Uses the official rust:1.85-slim-bullseye toolchain image, so no local cargo install is required -- works anywhere Docker runs, including the production host.
	@git submodule update --init --recursive deps/scryer-prolog
	@docker compose -f compose.repro.yaml build segv-reproducer

docker-segv-reproducer-run: ### Run the concurrent SIGSEGV reproducer inside the debug-symbol container against the DB defined in .env.local. Env knobs: PARALLEL (default 3), REPRODUCER_ROUNDS (default 50), HOST_DUMP_DIR (default ./var/tmp/coredumps). Requires patched-VM captures under var/tmp/segv-investigation-pull/ or var/tmp/segv-investigation/. On a SIGSEGV the kernel writes a coredump per the host's kernel.core_pattern -- if that path is bind-mounted into the container at /coredumps the reproducer's tail summary lists it.
	@mkdir -p "$${HOST_DUMP_DIR:-./var/tmp/coredumps}"
	@set -a; . ./.env.local; set +a; \
		docker compose -f compose.repro.yaml run --rm segv-reproducer

docker-segv-gdb: ### Drop into an interactive gdb-equipped container for post-mortem analysis of a coredump produced by docker-segv-reproducer-run. Sources .env.local so DATABASE_* env vars are injected (silences compose interpolation warnings; gdb itself does not connect to PG). Mounts the repo read-only and ./var/tmp/coredumps (or $$HOST_DUMP_DIR) read-only at /coredumps. Then inside: gdb /usr/local/bin/scryer-prolog /coredumps/<dump>
	@set -a; . ./.env.local; set +a; \
		docker compose -f compose.repro.yaml run --rm segv-gdb

doc-setup: ### Clone doclog's own dependencies (teruel, djota) into deps/doclog
	@if [ ! -f deps/doclog/Makefile ]; then \
		echo "Initializing deps/doclog submodule"; \
		git submodule update --init deps/doclog; \
	fi
	@$(MAKE) -C deps/doclog setup

doc: ### Generate HTML documentation from doclog comments into ./doc/html
	@if [ ! -d deps/doclog/teruel ] || [ ! -d deps/doclog/djota ] || [ ! -d deps/doclog/scryer-prolog ]; then \
		$(MAKE) doc-setup; \
	fi
	@mkdir -p doc/html
	@bash deps/doclog/doclog.sh . doc/html

doc-clean: ### Remove generated documentation under doc/html
	@rm -rf doc/html

DOC_PORT ?= 8000

doc-serve: doc ### Rebuild then serve doc/html on http://localhost:$(DOC_PORT)
	@echo "Serving doc/html on http://localhost:$(DOC_PORT)"
	@python3 -m http.server $(DOC_PORT) --directory doc/html

# ── LPTP machine-checked proofs ──────────────────────────────────────────────
# The Makefile owns every path this toolchain touches. proofs-setup bootstraps
# the LPTP checkout (Stärk's prover, ported to Scryer) idempotently; check-proofs
# exports the only two absolute paths involved — LPTP_ROOT_DIR, which LPTP's own
# $(lib)/$(tmp) aliases resolve against, and PROOFS_DIR, which proofs/check.pl
# binds to its $(proofs) alias. Nothing below may assume a working directory:
# LPTP resolves a relative path against the directory of the file that loaded it,
# not against the directory the command was run from, so a proof file referred to
# relatively is read from somewhere else or not at all.
LPTP_DIR ?= tmp/lptp
LPTP_REPO ?= https://github.com/thierrymarianne/contrib-lptp
LPTP_BRANCH ?= lptp_and_scryer-prolog
SCRYER ?= scryer-prolog

CIAO_FORK_URL ?= https://github.com/thierrymarianne/contrib-ciao-priv.git
CIAO_FORK_REF ?= f5b60dbdfb7cbea6de19e9d87266490317f53965
CIAO_DIR ?= deps/ciao
CIAO_BIN ?= $(CIAO_DIR)/build/bin

ciao-setup: ### Recover the pinned Ciao + CiaoPP distribution into deps/ciao. Clones CIAO_FORK_URL at CIAO_FORK_REF on demand: it is a development dependency, so it is deliberately not a submodule and no ordinary clone or CI run fetches it. Every bundle and its exact upstream ref is listed in deps/ciao/CIAO-PINS.md.
	@[ -e $(CIAO_DIR)/.git ] || git clone --quiet $(CIAO_FORK_URL) $(CIAO_DIR) || { \
	  echo "ciao-setup: cannot clone $(CIAO_FORK_URL) -- it is a private fork;" >&2; \
	  echo "  set CIAO_FORK_URL to a reachable remote, or ask for access." >&2; exit 1; }
	@cd $(CIAO_DIR) && git fetch --quiet origin $(CIAO_FORK_REF) 2>/dev/null || true
	@cd $(CIAO_DIR) && git checkout --quiet $(CIAO_FORK_REF) || { \
	  echo "ciao-setup: $(CIAO_FORK_REF) not present in $(CIAO_DIR)" >&2; exit 1; }
	@echo "ciao-setup: deps/ciao at $(CIAO_FORK_REF)"

ciao-build: ciao-setup ### Build Ciao and CiaoPP inside deps/ciao/build. Writes nothing outside the repository and does not touch any instance already installed elsewhere. Fails three ways: a non-zero exit, a missing binary, or any error the log reports without setting the exit status -- a bundle dropped for a missing dependency and a file whose compilation aborts both leave the build reporting success.
	@cd $(CIAO_DIR) && ./ciao-boot.sh local-install > ../../var/log/ciao-build.log 2>&1
	@[ -x $(CIAO_BIN)/ciaopp ] && [ -x $(CIAO_BIN)/ciao ] || { \
	  echo "ciao-build: no ciao/ciaopp under $(CIAO_BIN); tail of var/log/ciao-build.log:" >&2; \
	  tail -20 var/log/ciao-build.log >&2; exit 1; }
	@if grep -nE 'ERROR|aborting|missing bundle' var/log/ciao-build.log >&2; then \
	  echo "ciao-build: the build reported the errors above; see var/log/ciao-build.log" >&2; \
	  exit 1; \
	fi
	@echo "ciao-build: ciao and ciaopp built under $(CIAO_BIN), no errors reported"

ciao-check: ### Report which bundles the built instance carries and confirm its CiaoPP runs. Fails if deps/ciao has not been built.
	@[ -x $(CIAO_BIN)/ciaopp ] || { echo "ciao-check: no CiaoPP in $(CIAO_BIN) -- run make ciao-build" >&2; exit 1; }
	@echo "bundles:" && ls -d $(CIAO_DIR)/*/ | sed 's|.*/\([^/]*\)/|  \1|' | grep -vxE '  (build|build-boot)'
	@echo "pins:" && sed -n '/^| /p' $(CIAO_DIR)/CIAO-PINS.md | sed 's/^/  /'
	@$(CIAO_BIN)/ciaopp --help > /dev/null 2>&1 && echo "ciaopp: runs"

project-planner-ciao: ### Regenerate proofs/ciao/planner_core.pl from src/link_expansion.pl
	@./var/project-planner-ciao.sh

ciao-analyse: ### Run CiaoPP's non-failure and determinism analyses over the projected planner core and report, per predicate, what it proved. Refuses to run if the projection has drifted from src/link_expansion.pl.
	@[ -x $(CIAO_BIN)/ciaopp ] || { echo "ciao-analyse: no CiaoPP in $(CIAO_BIN) -- run make ciao-build" >&2; exit 1; }
	@./var/project-planner-ciao.sh proofs/ciao/.projected.pl
	@diff -u proofs/ciao/planner_core.pl proofs/ciao/.projected.pl > /dev/null || { \
	  echo "ciao-analyse: proofs/ciao/planner_core.pl is NOT the projection of src/link_expansion.pl. Run make project-planner-ciao." >&2; \
	  diff -u proofs/ciao/planner_core.pl proofs/ciao/.projected.pl >&2 || true; \
	  rm -f proofs/ciao/.projected.pl; exit 1; }
	@rm -f proofs/ciao/.projected.pl
	@cd proofs/ciao && $(abspath $(CIAO_BIN))/ciaopp -A planner_core.pl -f ana_nf=nf -f ana_det=det -o .analysed.pl > /dev/null 2>&1
	@./var/ciao-report.sh proofs/ciao/.analysed.pl
	@rm -f proofs/ciao/.analysed.pl

ciao-upgrade: ### Re-point every bundle in deps/ciao at its current upstream ref and rewrite CIAO-PINS.md. Changes the working tree only -- review the diff, rebuild, then commit inside deps/ciao. CIAO_TAG selects the core tag (default v1.26.0).
	@./var/ciao-upgrade.sh

ciao-clean: ### Remove the build products under deps/ciao, leaving the pinned sources
	@cd $(CIAO_DIR) && rm -rf build build-boot

proofs-setup: ### Clone and build the LPTP proof checker into tmp/lptp (does nothing if already there)
	@[ -d $(LPTP_DIR) ] || git clone -b $(LPTP_BRANCH) $(LPTP_REPO) $(LPTP_DIR)
	@[ -f $(LPTP_DIR)/src/lptp.pl ] || $(MAKE) -C $(LPTP_DIR) lptp

# Every gate below reads the log rather than the exit status, because LPTP
# reports a rejected proof as a message and leaves Prolog's exit code at 0: a
# run whose every lemma failed looks exactly like a clean one from the shell.
# The last gate counts: a .pr file missing its `:- bye(<name>).` terminator is
# never finalised, so its lemmas are not checked at all and nothing is reported
# about them -- silence from a file that was never opened is indistinguishable
# from silence from a file that passed, unless the o.k. lines are counted.
project-facet-core: ## Regenerate proofs/kernel/facets.pl from src/facet_text.pl
	@./var/project-facet-core.sh
	@echo "project-facet-core: proofs/kernel/facets.pl regenerated from src/facet_text.pl."

test-assertion-translation: proofs-setup ### Translate the paper's Ciao assertions into LPTP lemmas, diff against the recorded output, and machine-check the lemma that carries a proof
	@ASSERTIONS_FILE=tests/assertions/paper-examples.pl $(SCRYER) var/assertion-to-lptp.pl > tests/assertions/.translated 2>&1
	@diff -u tests/assertions/paper-examples.expected tests/assertions/.translated || { \
	  echo "test-assertion-translation: the translator no longer produces the recorded lemmas (diff above)." >&2; \
	  exit 1; }
	@export LPTP_ROOT_DIR=$$(cd $(LPTP_DIR) && pwd) && \
	  export ASSERTIONS_DIR=$$(cd tests/assertions && pwd) && \
	  $(SCRYER) -g "consult('$(LPTP_DIR)/src/lptp.pl'),consult('tests/assertions/check.pl')" -g halt 2>&1 \
	  > tests/assertions/.check.log
	@! grep -qE '! LPTP-(Error|Syntax|Warning):' tests/assertions/.check.log || { \
	  echo "test-assertion-translation: LPTP rejected a translated lemma:" >&2; \
	  grep -E '! LPTP-' tests/assertions/.check.log >&2; exit 1; }
	@grep -qE '! LPTP-Message: paper o\.k\.' tests/assertions/.check.log || { \
	  echo "test-assertion-translation: the proof file was never finalised, so its lemma was never checked." >&2; \
	  exit 1; }
	@echo "test-assertion-translation: the translation reproduces the paper's lemmas, and the proven one checks."

check-proofs: proofs-setup ### Machine-check every proof file listed in proofs/check.pl (log in proofs/check.log)
	@mkdir -p proofs/latex
	@./var/project-facet-core.sh proofs/kernel/facets.projected
	@diff -u proofs/kernel/facets.pl proofs/kernel/facets.projected > /dev/null || { \
	  echo "check-proofs: proofs/kernel/facets.pl is NOT the projection of src/facet_text.pl -- the laws below would be about a file nothing ships. Run 'make project-facet-core' and re-check the proofs." >&2; \
	  diff -u proofs/kernel/facets.pl proofs/kernel/facets.projected >&2 || true; \
	  rm -f proofs/kernel/facets.projected; exit 1; }
	@rm -f proofs/kernel/facets.projected
	@export LPTP_ROOT_DIR=$$(cd $(LPTP_DIR) && pwd) && \
	  export PROOFS_DIR=$$(pwd)/proofs && \
	  $(SCRYER) -g "consult('$(LPTP_DIR)/src/lptp.pl'),consult('proofs/check.pl')" -g halt 2>&1 | tee proofs/check.log
	@! grep -qE 'tried_to_consult|existence_error|syntax_error\(' proofs/check.log || { echo "check-proofs: a proof file FAILED TO LOAD (consult or syntax error -- see proofs/check.log). A load error means that file's proofs were never checked." >&2; exit 1; }
	@! grep -qE '! LPTP-(Error|Syntax):' proofs/check.log || { echo "check-proofs: LPTP reported errors (see proofs/check.log)" >&2; exit 1; }
	@! grep -qE '! LPTP-Warning:' proofs/check.log || { echo "check-proofs: LPTP reported warnings (see proofs/check.log)" >&2; exit 1; }
	@exp=$$(grep -cE '^[[:space:]]*check\(' proofs/check.pl); \
	  got=$$(grep -cE '! LPTP-Message: .* o\.k\.' proofs/check.log); \
	  [ "$$got" -eq "$$exp" ] || { echo "check-proofs: only $$got of $$exp proof files reported o.k. -- compare the o.k. lines in proofs/check.log against the check(...) entries in proofs/check.pl." >&2; exit 1; }
	@echo "check-proofs: all LPTP proofs check (warning-free)."

check-proof-obligations: ### Report how many stated laws are proven, per stage, from proofs/obligations.tsv
	@awk -F'\t' '/^#/ || NF < 6 { next } { total++; if ($$6 == "proven") proven++ } END { printf "obligations: %d proven of %d stated\n", proven, total }' proofs/obligations.tsv

provision-requirements: ### Check that the submodules the image needs are checked out
	@source ./fun.sh && provision_requirements

provision-build: ### Build the worker image for this machine (PLATFORM=linux/amd64 to cross-build)
	@source ./fun.sh && provision_build "$(PLATFORM)"

provision-up: ### Start the worker and its database from provisioning/containers
	@source ./fun.sh && provision_up

provision-down: ### Stop them and remove the containers
	@source ./fun.sh && provision_down

provision-shell: ### Open a shell in the worker container
	@source ./fun.sh && provision_shell

provision-logs: ### Follow the worker's output
	@source ./fun.sh && provision_logs

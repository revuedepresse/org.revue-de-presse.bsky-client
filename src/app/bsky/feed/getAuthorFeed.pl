:- module('getAuthorFeed', [
    app__bsky__feed__getAuthorFeed/2,
    feed_since/1,
    feed_start/2,
    next_after_page/4,
    report_iteration_failure/1,
    resolve_cutoff_date/3
]).

:- use_module('feed_pages', [
    walk_pages/6
]).

:- use_module(library(assoc)).
:- use_module(library(between)).
:- use_module(library(charsio)).
:- use_module(library(dcgs)).
:- use_module(library(dif)).
:- use_module(library(files)).
:- use_module('../../../infrastructure/http/fetch_within', [
    fetch_page/3,
    supported_method/1
]).
:- use_module(library(iso_ext)).
:- use_module(library(lists)).
:- use_module(library(os)).
:- use_module(library(pairs)).
:- use_module(library(reif)).
:- use_module(library(si)).
:- use_module(library(serialization/json)).
:- use_module(library(time)).

:- use_module('../../../domain/events/app/bsky/feed/event_getAuthorFeed', [
    onGetAuthorFeed/5
]).
:- use_module('../../../infrastructure/pg/connection', [
    open_pg_connection/1,
    close_pg_connection/1
]).
:- use_module('../../../configuration', [
    feed_pairs_capture/1,
    credentials_access_jwt/1
]).
:- use_module('../../../http', [
    public_bluesky_appview_api_endpoint/2,
    header_content_type_application_json/1
]).
:- use_module('../../../logger', [
    log_debug/1,
    log_error/1,
    log_info/1
]).
:- use_module('../../../parameters', [
    ensures_query_parameter/1,
    extract_single_required_parameter/2
]).
:- use_module('../../../serialization', [
    by_key/3,
    keys/3,
    pairs_to_assoc/2,
    to_json_chars/2,
    wrapped_pairs_to_assoc/2
]).
:- use_module('../../../stream', [
    read_stream/2,
    writeln/1,
    writeln/2
]).
:- use_module('../../../string', [concat_as_string/3]).
:- use_module('../../../api', [endpoint_spec_pairs/2]).
:- use_module('../../../temporal', [
    date_iso8601_days_ago/2,
    date_iso8601_days_before/3
]).

%% app__bsky__feed__getAuthorFeed_endpoint(+OperationId, +ParamName, +Param, -Endpoint).
app__bsky__feed__getAuthorFeed_endpoint(OperationId, ParamName, Param, Endpoint) :-
    public_bluesky_appview_api_endpoint(OperationId, EndpointWithoutParam),
    concat_as_string([EndpointWithoutParam, "?limit=15&filter=posts_no_replies&includePins=false&", ParamName, "=", Param], [], Endpoint).

%% app__bsky__feed__getAuthorFeed_headers(-ListHeaders).
app__bsky__feed__getAuthorFeed_headers(ListHeaders) :-
    header_content_type_application_json(ApplicationJsonContentTypeHeader),

    credentials_access_jwt(AccessJwt),
    append(["Bearer ", AccessJwt], BearerTokenChars),
    atom_chars(BearerToken, BearerTokenChars),

    ListHeaders = [
        ApplicationJsonContentTypeHeader,
        'Authorization'(BearerToken),
        'User-Agent'('Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/133.0.0.0 Safari/537.36')
    ].

%% send_request(+Session, +Params, +AnchorIn, -Carry, -ResponsePairs, -StatusCode).
%
% Session = pg_session(In, Out). Reads one page, stores its posts, and
% hands back `carry(Out, AnchorOut, Next)` -- what feed_pages:walk_pages/6
% needs to read the page after this one. The walk, not this predicate,
% is what goes on to that page.
send_request(pg_session(In, Out), Params, AnchorIn, carry(Out, AnchorOut, Next), ResponsePairs, StatusCode) :-
    endpoint_spec_pairs(SpecPairs, false),

    pairs_keys(SpecPairs, [string(Verb)]),
    pairs_to_assoc(SpecPairs, SpecAssoc),

    chars_si(Verb),
    atom_chars(VerbAtom, Verb),
    get_assoc(VerbAtom, SpecAssoc, EndpointSpecAssoc),
    get_assoc(parameters, EndpointSpecAssoc, Parameters),
    get_assoc(operationId, EndpointSpecAssoc, OperationId),

    extract_single_required_parameter(Parameters, RequiredParameter),
    get_assoc(name, RequiredParameter, ParamName),
    ensures_query_parameter(RequiredParameter),

    app__bsky__feed__getAuthorFeed_headers(ListHeaders),
    once(supported_method(VerbAtom)),

    once(resolve_endpoint(Params, OperationId, ParamName, ParamValue, Endpoint)),

    submit_request_once(
        request(Endpoint, ListHeaders),
        response(StatusCode, BodyChars)
    ),
    writeln([status_code|[StatusCode]], true),

    current_time(T), phrase(format_time("%Y/%m/%d (%H:%M:%S)", T), Time),
    writeln([current_time|[Time]], true),

    phrase(json_chars(pairs(ResponsePairs)), BodyChars),
    catch(capture_feed_response(BodyChars, ResponsePairs), _, true),
    pairs_to_assoc(ResponsePairs, FeedAssoc),
    get_assoc(feed, FeedAssoc, Feed),

    once(set_anchor_if_unset(AnchorIn, Feed, AnchorOut)),
    once(resolve_next_cursor(FeedAssoc, NextCursor)),
    writeln([next_cursor|[NextCursor]], true),

    length(Feed, HowManyPostsInFeed),
    numlist(HowManyPostsInFeed, IndicesStartingAt1),

    once(iterate_or_report_failure(pg_session(In, Out), NextCursor, HowManyPostsInFeed, Feed, IndicesStartingAt1)),
    once(next_after_page(NextCursor, ParamValue, AnchorOut, Next)),

    append([OperationId, " call failed"], FailedHttpRequestErrorMessage),
    chars_si(FailedHttpRequestErrorMessage),
    atom_chars(FailedHttpRequestErrorMessageAtom, FailedHttpRequestErrorMessage),

    if_(
        StatusCode = 200,
        true,
        throw(failed_http_request(FailedHttpRequestErrorMessageAtom, ResponsePairs, StatusCode))
    ).

    %% submit_request_once(+request, -Response).
    submit_request_once(request(Endpoint, Headers), Response) :-
        writeln([endpoint|[Endpoint]], true),
        once(fetch_page(Endpoint, Headers, Response)).

resolve_endpoint(actor(ParamValue)-cursor(Cursor), OperationId, ParamName, ParamValue, Endpoint) :-
    app__bsky__feed__getAuthorFeed_endpoint(OperationId, ParamName, ParamValue, EndpointWithoutCursor),
    append([EndpointWithoutCursor, "&cursor=", Cursor], Endpoint).
resolve_endpoint(Params, OperationId, ParamName, Params, Endpoint) :-
    \+ ( Params = actor(_)-cursor(_) ),
    app__bsky__feed__getAuthorFeed_endpoint(OperationId, ParamName, Params, Endpoint).

resolve_next_cursor(FeedAssoc, NextCursor) :- get_assoc(cursor, FeedAssoc, NextCursor).
resolve_next_cursor(FeedAssoc, 'none') :- \+ get_assoc(cursor, FeedAssoc, _).

% Dump of the latest HTTP body and the parsed pair list to disk, used to
% assemble a reproducer for the scryer unify_constant SIGSEGV.
%
% The directory is release-relative and the names carry the running
% process, so a capture says which collection and which run produced it.
% The previous path was machine-wide and fixed, so a capture could not say
% which collector or which run wrote it, and each call overwrote the one
% before it -- two collectors writing at once left a file belonging to
% neither.
capture_directory("var/tmp/segv-investigation").

ensure_capture_directory :-
    capture_directory(Dir),
    once(capture_directory_ready(Dir)).

capture_directory_ready(Dir) :-
    directory_exists(Dir).
capture_directory_ready(Dir) :-
    \+ directory_exists(Dir),
    make_directory_path(Dir).

capture_run_slug(Slug) :-
    pid(PID),
    number_chars(PID, Digits),
    append("pid-", Digits, Slug).

capture_paths(BodyPath, PairsPath) :-
    capture_directory(Dir),
    capture_run_slug(Slug),
    append([Dir, "/last-feed-body-", Slug, ".txt"], BodyPath),
    append([Dir, "/last-feed-pairs-", Slug, ".pl"], PairsPath).

capture_feed_response(BodyChars, ResponsePairs) :-
    ensure_capture_directory,
    capture_paths(BodyPath, PairsPath),
    open(BodyPath, write, BodyStream, [type(text)]),
    write(BodyStream, BodyChars),
    close(BodyStream),
    feed_pairs_capture(Wanted),
    once(pairs_captured(Wanted, PairsPath, ResponsePairs)).

%% pairs_captured(+Wanted, +PairsPath, +ResponsePairs)
%
% The parsed form is written only when a deployment asks for it. It is
% larger than the page it came from and the page yields it again, so a
% run that ends well has no use for it.
pairs_captured(0, _PairsPath, _ResponsePairs).
pairs_captured(Wanted, PairsPath, ResponsePairs) :-
    Wanted =\= 0,
    open(PairsPath, write, PairsStream, [type(text)]),
    write_canonical(PairsStream, last_feed_pairs(ResponsePairs)),
    write(PairsStream, '.'),
    nl(PairsStream),
    close(PairsStream).

%% iterate_or_report_failure(+Session, +NextCursor, +Total, +Feed, +Indices)
%
% Session = pg_session(In, Out). Folds the page's posts through
% onGetAuthorFeed/5, threading the connection from one post to the
% next. Where the walk goes after this page is next_after_page/4's.
%
% Already-indexed posts stop the per-page fold but not the walk: it
% carries on from the next page's cursor. This preserves the
% pre-refactor behaviour of bailing out of the page after the first
% already-known post while keeping the per-post catch in
% onGetAuthorFeed/5 active for everything else
% (pg_query_silently_failed and malformed_post are routed to
% skipped_post entries, unknown exceptions propagate).
iterate_or_report_failure(pg_session(In, Out), NextCursor, Total, Feed, Indices) :-
    fold_feed(pg_session(In, Out), Total, NextCursor, Feed, Indices).

%% fold_feed(+Session, +Total, +NextCursor, +Feed, +Indices)
%
% Session = pg_session(In, Out). Threads the connection through
% one onGetAuthorFeed/5 call per post. The catch handler dispatches
% on whether the call's session output (C1) was already bound by
% the inner pipeline (nonvar -> use as-is) or not (var -> set to
% the input). Pure two-clause dispatch via `already_indexed_handler/4`;
% no cuts.
fold_feed(pg_session(C, C), _Total, _NextCursor, [], _Indices).
fold_feed(pg_session(C0, COut), Total, NextCursor, [Post|Rest], [Idx|IdxRest]) :-
    catch(
        ( onGetAuthorFeed(pg_session(C0, C1), NextCursor, Total, Post, Idx),
          fold_feed(pg_session(C1, COut), Total, NextCursor, Rest, IdxRest)
        ),
        already_indexed_post(URI),
        already_indexed_handler(URI, C0, C1, COut)
    ).

already_indexed_handler(URI, _C0, C1, C1) :-
    nonvar(C1),
    writeln([post_indexed_before|[URI]], true).
already_indexed_handler(URI, C0, C1, C0) :-
    var(C1),
    C1 = C0,
    writeln([post_indexed_before|[URI]], true).

% Fallback for the maplist-over-feed path: log the count then
% propagate a labelled exception so the caller's catch in
% app__bsky__feed__getAuthorFeed/2 surfaces the silent maplist
% failure as a real error instead of letting the worker move on
% as if the page processed cleanly.
report_iteration_failure(HowManyPostsInFeed) :-
    writeln([onGetAuthorFeed_failed_with_posts_count|HowManyPostsInFeed], true),
    throw(maplist_silently_failed_over_feed(HowManyPostsInFeed)).

% Cutoff anchor for getAuthorFeed pagination. Threaded through the
% recursion as a value (the ISO-8601 most-recent indexedAt on the
% first non-empty page) or `none` until one is seen. No process
% global state.

% set_anchor_if_unset(+AnchorIn, +Feed, -AnchorOut).
set_anchor_if_unset(AnchorIso, _Feed, AnchorIso) :-
    dif(AnchorIso, none).
set_anchor_if_unset(none, [FirstWrapped|_], FirstIndexedAt) :-
    wrapped_pairs_to_assoc(FirstWrapped, FirstAssoc),
    get_assoc(post, FirstAssoc, FirstPost),
    get_assoc(indexedAt, FirstPost, FirstIndexedAt),
    writeln([cutoff_anchor_set|[FirstIndexedAt]], true).
set_anchor_if_unset(none, [], none) :-
    writeln([cutoff_anchor_skipped_empty_feed], true).

%% next_after_page(+NextCursor, +ParamValue, +Anchor, -Next)
%
% Says what the walk does once this page is stored: `stop(Reason)`, or
% `next(Params)` for the page at NextCursor. Deciding it here, instead
% of reaching for that page from inside this one, is what lets the page
% just stored be dropped before the next is read -- see feed_pages.pl.
next_after_page('none', _ParamValue, _Anchor, stop(fetched_all_available_feed_posts)) :-
    writeln('fetched all available feed posts', true).
next_after_page(NextCursor, ParamValue, Anchor, Next) :-
    dif(NextCursor, 'none'),
    once(feed_since(Since)),
    once(resolve_cutoff_date(Since, Anchor, CutoffDate)),
    cursor_date_prefix(NextCursor, CursorDate),
    once(continue_or_stop_at_cutoff(CursorDate, CutoffDate, NextCursor, ParamValue, Next)).

%% feed_since(-Since).
%
% since(Date) when FEED_SINCE holds a YYYY-MM-DD date, to backfill an
% account's posts down to that day; no_since when it is unset or
% empty. Any other value throws invalid_feed_since/1 rather than
% silently paging back two days.
feed_since(Since) :-
    once(feed_since_env(Since)).

feed_since_env(Since) :-
    getenv("FEED_SINCE", Value),
    feed_since_value(Value, Since).
feed_since_env(no_since) :-
    \+ getenv("FEED_SINCE", _).

feed_since_value([], no_since).
feed_since_value(Value, since(Value)) :-
    dif(Value, []),
    valid_date_chars(Value).
feed_since_value(Value, _Since) :-
    dif(Value, []),
    \+ valid_date_chars(Value),
    throw(invalid_feed_since(Value)).

%% feed_start(+Actor, -Params).
%
% actor(Actor)-cursor(Cursor) when FEED_CURSOR holds a feed cursor (an
% ISO-8601 timestamp), so a backfill resumes at the page a previous
% run stopped at instead of fetching again the pages it stored; the
% bare Actor, starting at the newest page, when it is unset or empty.
% Any other value throws invalid_feed_cursor/1.
feed_start(Actor, Params) :-
    once(feed_start_env(Actor, Params)).

feed_start_env(Actor, Params) :-
    getenv("FEED_CURSOR", Value),
    feed_start_value(Value, Actor, Params).
feed_start_env(Actor, Actor) :-
    \+ getenv("FEED_CURSOR", _).

feed_start_value([], Actor, Actor).
feed_start_value(Value, Actor, actor(Actor)-cursor(Value)) :-
    dif(Value, []),
    valid_cursor_chars(Value).
feed_start_value(Value, _Actor, _Params) :-
    dif(Value, []),
    \+ valid_cursor_chars(Value),
    throw(invalid_feed_cursor(Value)).

valid_cursor_chars([Y1,Y2,Y3,Y4,'-',M1,M2,'-',D1,D2,'T'|_]) :-
    valid_date_chars([Y1,Y2,Y3,Y4,'-',M1,M2,'-',D1,D2]).

valid_date_chars([Y1,Y2,Y3,Y4,'-',M1,M2,'-',D1,D2]) :-
    maplist(digit_char, [Y1,Y2,Y3,Y4,M1,M2,D1,D2]).

digit_char(Char) :-
    member(Char, "0123456789").

    % resolve_cutoff_date(+Since, +Anchor, -CutoffDate).
    %
    % With since(Date), pagination continues down to Date (backfill).
    % Otherwise Cutoff = (anchor - 2 days) when an anchor was captured
    % on a prior page (anchor = first page's most-recent indexedAt),
    % falling back to (now - 2 days) when no anchor is available.
    resolve_cutoff_date(since(Date), _Anchor, Date).
    resolve_cutoff_date(no_since, none, CutoffDate) :-
        date_iso8601_days_ago(2, CutoffIso),
        cursor_date_prefix(CutoffIso, CutoffDate).
    resolve_cutoff_date(no_since, AnchorIso, CutoffDate) :-
        dif(AnchorIso, none),
        date_iso8601_days_before(2, AnchorIso, CutoffDate).

    % cursor_date_prefix(+IsoChars, -DatePrefix).
    %
    % Takes the leading "YYYY-MM-DD" of an ISO-8601 timestamp.
    % Day precision is enough for the 2-day cutoff and sidesteps the
    % fractional-seconds lex-compare hazard ("...:00.5Z" vs "...:00Z").
    cursor_date_prefix(IsoChars, DatePrefix) :-
        length(DatePrefix, 10),
        append(DatePrefix, _, IsoChars).

    continue_or_stop_at_cutoff(CursorDate, CutoffDate, NextCursor, _ParamValue,
                               stop(stopped_cursor_more_than_two_days_before_anchor)) :-
        CursorDate @< CutoffDate,
        writeln([stopped_cursor_more_than_two_days_before_anchor|[NextCursor, cutoff(CutoffDate)]], true).
    continue_or_stop_at_cutoff(CursorDate, CutoffDate, NextCursor, ParamValue,
                               next(actor(ParamValue)-cursor(NextCursor))) :-
        \+ (CursorDate @< CutoffDate).

%% app__bsky__feed__getAuthorFeed(+Params, -Summary).
%
% [app.bsky.feed.getAuthorFeed](https://docs.bsky.app/docs/api/app-bsky-feed-get-author-feed)
%
% Summary is `feed_walked(pages(N), Reason)`: how many pages the walk
% read and what stopped it. It is deliberately small -- holding a page
% of the response past the page itself is what feed_pages.pl exists to
% prevent -- and no caller reads it beyond the log line below.
%
% Pagination walks distinct cursors, so the per-(actor,cursor) cache
% would never hit on a normal traversal; the kept-around dynamic
% memo table also exceeded scryer's 255 max_arity on every real
% response and crashed the worker. The predicate now delegates
% straight to the network call.
%
% The three lines this writes are not decoration. watched_scryer in
% fun.sh decides the run has stalled when nothing arrives on the pipe
% for WORKER_IDLE_TIMEOUT (300s) and kills it with 124, so a step that
% says nothing while it works is indistinguishable from a hang. Until
% this, the first line a run printed was the endpoint, inside
% send_request: resolving the window and opening the database
% connection happened in silence, and a run slow enough there -- a
% loaded host, a database handshake behind other work -- was killed
% before it had spoken once. One was, and the next
% attempt at the same actor returned 200 immediately.
%
% Announcing each step both restarts that clock at every boundary and
% names the step a future stall died in. It does not bound any single
% step: connect/6 in the vendored postgresql-prolog takes no timeout
% and scryer's socket open offers none, so a handshake that hangs past
% the idle limit still loses the run -- with a log line saying so,
% which is the whole of what this buys.
app__bsky__feed__getAuthorFeed(Actor, Props) :-
    writeln([feed_requested|[Actor]], true),
    once(feed_start(Actor, Params)),
    writeln([feed_window_resolved], true),
    open_pg_connection(Conn0),
    writeln([database_connection_opened], true),
    catch(
        ( walk_pages(app__bsky__feed__getAuthorFeed_page,
                     pg_session(Conn0, ConnFinal), Params, none, 0, Props),
          writeln([feed_walked|[Props]], true),
          close_pg_connection(ConnFinal) ),
        Err,
        ( best_effort_close_session(Conn0, ConnFinal),
          throw(Err) )
    ).

%% best_effort_close_session(+Conn0, +ConnFinal)
%
% On a throw mid-pagination we may have an unbound ConnFinal (the
% pipeline never reached the bind point). Close whatever we have:
% Conn0 always, ConnFinal too if a fresh one was opened. The two
% clauses dispatch on whether ConnFinal is bound; no cuts.
best_effort_close_session(Conn0, ConnFinal) :-
    nonvar(ConnFinal),
    close_pg_connection(ConnFinal),
    close_pg_connection_if_distinct(Conn0, ConnFinal).
best_effort_close_session(Conn0, ConnFinal) :-
    var(ConnFinal),
    close_pg_connection(Conn0).

close_pg_connection_if_distinct(Conn0, Conn0).
close_pg_connection_if_distinct(Conn0, ConnFinal) :-
    dif(Conn0, ConnFinal),
    close_pg_connection(Conn0).

%% app__bsky__feed__getAuthorFeed_page(+Session, +Params, +AnchorIn, -Carry).
%
% One page, as feed_pages:walk_pages/6 asks for it: the request, the
% page's posts stored, and `carry(Out, AnchorOut, Next)` handed back.
% A request that timed out twice stops the walk; any other refusal is
% logged and fails it, as it did before.
app__bsky__feed__getAuthorFeed_page(pg_session(In, Out), Params, AnchorIn, Carry) :-
    catch(
        send_request(pg_session(In, Out), Params, AnchorIn, Carry, _Pairs, _StatusCode),
        E,
        once(page_refused(E, In, AnchorIn, Carry))
    ).

%% page_refused(+Error, +Conn, +AnchorIn, -Carry)
%
% What a page that did not arrive does to the walk.
%
% A request that reached its deadline twice stops the walk where it
% stands: the pages already stored stay stored, the summary says why,
% and the session closes through the ordinary path. The connection
% carried back is the one handed in -- a request that never answered
% left it untouched.
page_refused(request_timed_out(Seconds), Conn, AnchorIn,
             carry(Conn, AnchorIn, stop(request_timed_out(after(Seconds))))) :-
    log_error([request_timed_out(after(Seconds), stopping_walk)]).
page_refused(failed_http_request(Message, _Pairs, _StatusCode), _Conn, _AnchorIn, _Carry) :-
    log_error([Message]),
    fail.
page_refused(E, _Conn, _AnchorIn, _Carry) :-
    E \= request_timed_out(_),
    E \= failed_http_request(_, _, _),
    log_error([E]),
    fail.

:- module('getList', [
    app__bsky__graph__getList/2,
    import_member/5,
    import_member_feed/2,
    member_feed/2,
    member_feeds/1,
    payload/2
]).

:- use_module(library(dif)).
:- use_module(library(assoc)).
:- use_module(library(charsio)).
:- use_module(library(clpz)).
:- use_module(library(dcgs)).
:- use_module(library(http/http_open)).
:- use_module(library(lists)).
:- use_module(library(os)).
:- use_module(library(pairs)).
:- use_module(library(reif)).
:- use_module(library(si)).
:- use_module(library(serialization/json)).
:- use_module(library(time)).

:- use_module('../../../app/bsky/actor/getProfile', [
    app__bsky__actor__getProfile/2
]).
:- use_module('../../../app/bsky/feed/getAuthorFeed', [
    app__bsky__feed__getAuthorFeed/2
]).
:- use_module('../../../domain/events/app/bsky/actor/event_getProfile', [
    onGetProfile/2
]).
:- use_module('../../../domain/events/app/bsky/graph/event_getList', [
    onGetList/3
]).
:- use_module('../../../domain/events/app/bsky/graph/event_getListItem', [
    onGetListItem/3
]).
:- use_module('../../../infrastructure/repository/repository_publisher', [
    recorded/3
]).
:- use_module('../../../infrastructure/pg/connection', [
    open_pg_connection/1,
    close_pg_connection/1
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
    extract_single_required_parameter/2
]).
:- use_module('../../../serialization', [
    by_key/3,
    char_code_at/2,
    keys/3,
    pairs_to_assoc/2,
    unwrap_pairs/2,
    wrapped_pairs_to_assoc/2
]).
:- use_module('../../../stream', [
    read_stream/2,
    writeln/1,
    writeln/2
]).
:- use_module('../../../string', [concat_as_string/3]).
:- use_module('../../../api', [endpoint_spec_pairs/2]).

%% app__bsky__graph__getList_endpoint(+OperationId, +ParamName, +Param, -Endpoint).
app__bsky__graph__getList_endpoint(OperationId, ParamName, Param, Endpoint) :-
    public_bluesky_appview_api_endpoint(OperationId, EndpointWithoutParam),
    concat_as_string([EndpointWithoutParam, "?limit=50&", ParamName, "=", Param], [], Endpoint).

%% app__bsky__graph__getList_headers(-ListHeaders).
app__bsky__graph__getList_headers(ListHeaders) :-
    header_content_type_application_json(ApplicationJsonContentTypeHeader),
    ListHeaders = [ApplicationJsonContentTypeHeader].

%% send_request(+Session, +MainListAtUri, -ResponsePairs, -StatusCode).
send_request(pg_session(C0, C), MainListAtUri, ResponsePairs, StatusCode) :-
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
    get_assoc(in, RequiredParameter, Where),

    once((
        Where = "query"
    ;   throw(error_unsupported_parameter(Where)) )),

    app__bsky__graph__getList_headers(ListHeaders),
    Options = [
        method(VerbAtom),
        status_code(StatusCode),
        request_headers(ListHeaders),
        headers(_ResponseHeaders)
    ],

    app__bsky__graph__getList_endpoint(OperationId, ParamName, MainListAtUri, Endpoint),
    once(http_open(Endpoint, Stream, Options)),

    read_stream(Stream, BodyChars),
    phrase(json_chars(pairs(ResponsePairs)), BodyChars),
    pairs_to_assoc(ResponsePairs, JSONAssoc),
    get_assoc(list, JSONAssoc, List),
    get_assoc(uri, List, ListUri),

    payload(BodyChars, Payload),

    % See ./domain/.../graph/event_getList.pl
    % where `onGetList` event handler is implemented
    onGetList(pg_session(C0, C1), ListUri, Payload),

    % Emits
    % - `onGetListItem` event handled by ./domain/.../graph/event_getListsItem.pl,
    % - `onGetProfile` event handled by ./domain/.../actor/event_getProfile.pl
    list_uri(pg_session(C1, C), MainListAtUri, JSONAssoc, ListUri),

    if_(
        dif(StatusCode, 200),
       (append([OperationId, " call failed"], FailedHttpRequestErrorMessage),
        chars_si(FailedHttpRequestErrorMessage),
        atom_chars(FailedHttpRequestErrorMessageAtom, FailedHttpRequestErrorMessage),
        log_error(['status code: ', StatusCode]),
        throw(failed_http_request(
            FailedHttpRequestErrorMessageAtom, ResponsePairs, StatusCode)
        )),
        writeln('getList status code': StatusCode, true)
    ).

%% payload(+BodyChars, -Payload).
%
% Stores the response body as received, as the base64 of its Prolog
% string literal (read back by serialization:stored_payload_json_chars/2).
payload(BodyChars, Payload) :-
    write_term_to_chars(BodyChars, [quoted(false),double_quotes(true)], Chars),
    chars_utf8bytes(Chars, Utf8Bytes),
    maplist(char_code_at, Utf8Bytes, Utf8BytesPayload),
    chars_base64(Utf8BytesPayload, Payload, []).

%% list_uri(+Session, +MainListAtUri, +JSONAssoc, -Uri).
list_uri(Session, MainListAtUri, JSONAssoc, Uri) :-
    get_assoc(list, JSONAssoc, List),
    get_assoc(items, JSONAssoc, ReversedItems),
    reverse(ReversedItems, Items),
    process_items(Session, MainListAtUri, Items),
    get_assoc(uri, List, Uri).

    %% process_items(+Session, +_MainListAtUri, +ItemsAssocs).
    %
    % Folds the connection through every item, first for the
    % profiles (publishers_list rows), then for the list items
    % (profile events and weaving_user records).
    process_items(pg_session(C0, C), MainListAtUri, ItemsAssocs) :-
        maplist(wrapped_pairs_to_assoc, ItemsAssocs, WrappedItemsAssocs),
        foldl(try_to_get_profile(MainListAtUri), WrappedItemsAssocs, C0, C1),
        foldl(on_get_list_item, WrappedItemsAssocs, ItemsAssocs, C1, C).

    %% on_get_list_item(+WrappedItemAssoc, +ItemAssoc, +In, -Out).
    % One member must never abort the whole list. catch/3 guards a throw;
    % the second disjunct guards a plain FAILURE, which is what a missing
    % optional field produces and what catch/3 cannot see.
    %
    % A member whose profile had no avatar failed from_event/2, and the
    % failure travelled up through this fold, process_items/3, list_uri/4
    % and send_request/4 to surface as get_list_request_failed/1 --
    % blaming an HTTP request that had in fact succeeded, and persisting
    % nothing for any of the members.
    %
    % once/1 commits to whichever branch ran, so a later member's failure
    % cannot backtrack into an earlier one and report it a second time.
    on_get_list_item(WrappedItemAssoc, ItemAssoc, In, Out) :-
        once((
            catch(onGetListItem(pg_session(In, Out), WrappedItemAssoc, ItemAssoc),
                  E,
                  ( Out = In,
                    log_error([list_item_error(E)]) ))
        ;   ( Out = In,
              log_error([list_item_failed]) )
        )).

    %% try_to_get_profile(+MainListAtUri, +Assoc, +In, -Out).
    %
    % The catch undoes the bindings of the goal it guards, so a
    % caught error leaves the session on its input connection.
    try_to_get_profile(MainListAtUri, Assoc, In, Out) :-
        catch(
            get_profile(MainListAtUri, Assoc, In, Out),
            E,
            ( Out = In,
              if_(
                  E = pre_existing_publisher(_),
                  writeln(cannot_select_publishers(E), true),
                  log_error([error_on_getProfile_event(E)])
              ) )
        ).

    %% get_profile(+MainListAtUri, +Assoc, +In, -Out).
    get_profile(MainListAtUri, Assoc, In, Out) :-
        import_member(
            fetchers(app__bsky__actor__getProfile, app__bsky__feed__getAuthorFeed),
            MainListAtUri, Assoc, In, Out
        ).

%% import_member(+Fetchers, +MainListAtUri, +Assoc, +In, -Out).
%
% Records one list member in publishers_list. A member already
% recorded for the list (an interrupted import being re-run) is
% skipped without any request. Otherwise its profile is fetched and
% handed to onGetProfile/2. `Fetchers` is `fetchers(FetchProfile,
% FetchFeed)`, called as call(FetchProfile, DID, ProfilePairs) and
% through import_member_feed/2; getList passes the Bluesky requests,
% tests pass stubs.
import_member(Fetchers, MainListAtUri, Assoc, In, Out) :-
    get_assoc(subject, Assoc, Subject),
    get_assoc(did, Subject, ActorParam),

    recorded(pg_session(In, Mid), row(MainListAtUri, ActorParam), Recorded),
    import_recorded_or_new_member(Recorded, Fetchers, MainListAtUri, ActorParam, Mid, Out).

import_recorded_or_new_member(true, _Fetchers, _MainListAtUri, ActorParam, Mid, Mid) :-
    log_info([member_already_recorded(ActorParam)]).
import_recorded_or_new_member(false, Fetchers, MainListAtUri, ActorParam, Mid, Out) :-
    import_new_member(Fetchers, MainListAtUri, ActorParam, Mid, Out).

%% import_new_member(+Fetchers, +MainListAtUri, +DID, +In, -Out).
import_new_member(fetchers(FetchProfile, FetchFeed), MainListAtUri, ActorParam, In, Out) :-
    writeln(gettingProfileByDID(ActorParam)),
    call(FetchProfile, ActorParam, Payload),
    import_member_feed(FetchFeed, ActorParam),

    writeln(received_payload(Payload)),
    pairs_to_assoc(Payload, PayloadAssoc),

    get_assoc(followersCount, PayloadAssoc, FollowersCount),
    get_assoc(followsCount, PayloadAssoc, FollowsCount),

    onGetProfile(pg_session(In, Out), props(MainListAtUri, FollowersCount, FollowsCount, ActorParam, Payload)).

%% member_feeds(-Option).
%
% `on` when LIST_IMPORT_MEMBER_FEEDS is "1", `off` when it is unset,
% empty or "0". The hourly fetch already collects every member's
% posts, so a list import only fetches them when asked to. Any other
% value throws invalid_list_import_member_feeds/1 rather than guessing.
member_feeds(Option) :-
    once(member_feeds_env(Option)).

member_feeds_env(Option) :-
    getenv("LIST_IMPORT_MEMBER_FEEDS", Value),
    member_feeds_setting(Value, Option).
member_feeds_env(off) :-
    \+ getenv("LIST_IMPORT_MEMBER_FEEDS", _).

member_feeds_setting("1", on).
member_feeds_setting("0", off).
member_feeds_setting([], off).
member_feeds_setting(Value, _Option) :-
    dif(Value, "1"),
    dif(Value, "0"),
    dif(Value, []),
    throw(invalid_list_import_member_feeds(Value)).

%% import_member_feed(+FetchFeed, +Actor).
%
% Runs member_feed/2 when member_feeds/1 is `on`; otherwise does not
% call FetchFeed at all.
import_member_feed(FetchFeed, Actor) :-
    member_feeds(Option),
    import_member_feed_option(Option, FetchFeed, Actor).

import_member_feed_option(on, FetchFeed, Actor) :-
    member_feed(FetchFeed, Actor).
import_member_feed_option(off, _FetchFeed, Actor) :-
    log_debug([member_feed_skipped(Actor)]).

%% member_feed(+FetchFeed, +Actor).
%
% Fetches a member's recent posts with call(FetchFeed, Actor, Props).
% Recording the membership does not depend on it (the hourly fetch
% covers the posts anyway), so a fetch that fails or throws is logged
% and the import goes on with the next step.
% Opt-in: see import_member_feed/2.
member_feed(FetchFeed, Actor) :-
    once(member_feed_attempt(FetchFeed, Actor)).

member_feed_attempt(FetchFeed, Actor) :-
    catch(call(FetchFeed, Actor, _Props), E, log_error([member_feed_error(Actor, E)])).
member_feed_attempt(_FetchFeed, Actor) :-
    log_error([member_feed_failed(Actor)]).

%% send_request_or_throw(+Session, +MainListAtUri, -Pairs, -StatusCode).
%
% Called under once/1: the request is sent once, and a request that
% fails without throwing throws get_list_request_failed/1.
send_request_or_throw(Session, MainListAtUri, Pairs, StatusCode) :-
    send_request(Session, MainListAtUri, Pairs, StatusCode).
send_request_or_throw(_Session, MainListAtUri, _Pairs, _StatusCode) :-
    throw(get_list_request_failed(MainListAtUri)).

%% [app.bsky.graph.getList](https://docs.bsky.app/docs/api/app-bsky-graph-get-list)
%
%% app__bsky__graph__getList(+MainListAtUri, -Props).
%
% Opens one connection for the whole list and closes it on every
% path, as app__bsky__feed__getAuthorFeed/2 does. A request that
% fails without throwing is turned into a throw so the connection
% is closed before the predicate fails. LIST_IMPORT_MEMBER_FEEDS is
% checked first, so a malformed value stops the import before any
% request instead of failing every member.
app__bsky__graph__getList(MainListAtUri, Props) :-
    member_feeds(_),
    open_pg_connection(Conn0),
    catch(
        ( once(send_request_or_throw(pg_session(Conn0, ConnFinal), MainListAtUri, Pairs, StatusCode)),
          close_session(Conn0, ConnFinal) ),
        E,
        ( best_effort_close_session(Conn0, ConnFinal),
          if_(
              E = failed_http_request(Message, Pairs, StatusCode),
              (log_error([Message]), fail),
              (log_error([E]), fail)
          ) )
    ),

    if_(
        dif(StatusCode, 200),
        (by_key("message", Pairs, ErrorMessageChars),
        chars_si(ErrorMessageChars),
        atom_chars(ErrorMessage, ErrorMessageChars),
        log_error([ErrorMessage]), fail),
        Props = Pairs
    ).

%% close_session(+Conn0, +ConnFinal)
close_session(Conn0, ConnFinal) :-
    close_pg_connection(ConnFinal),
    close_pg_connection_if_distinct(Conn0, ConnFinal).

%% best_effort_close_session(+Conn0, ?ConnFinal)
%
% Same contract as getAuthorFeed's: after a throw ConnFinal may be
% unbound, in which case only Conn0 is closed. No cuts.
best_effort_close_session(Conn0, ConnFinal) :-
    nonvar(ConnFinal),
    close_session(Conn0, ConnFinal).
best_effort_close_session(Conn0, ConnFinal) :-
    var(ConnFinal),
    close_pg_connection(Conn0).

close_pg_connection_if_distinct(Conn0, Conn0).
close_pg_connection_if_distinct(Conn0, ConnFinal) :-
    dif(Conn0, ConnFinal),
    close_pg_connection(Conn0).

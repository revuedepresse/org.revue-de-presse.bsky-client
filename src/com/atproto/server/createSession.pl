:- module(createSession, [
    com__atproto__server__createSession/2
]).

:- use_module(library(dcgs)).
:- use_module('../../../infrastructure/http/fetch_within', [
    fetch_page/4
]).
:- use_module(library(lists)).
:- use_module(library(serialization/json)).

:- use_module('../../../configuration', [credentials/2]).
:- use_module('../../../serialization', [by_key/3]).
:- use_module('../../../http', [
    personal_data_server_endpoint/2,
    header_content_type_application_json/1
]).
:- use_module('../../../logger', [
    log_debug/1,
    log_info/1,
    log_error/1
]).
:- use_module('../../../stream', [
    read_stream/2,
    read_stream/3
]).

% com__atproto__server__createSession_endpoint(-Endpoint).
com__atproto__server__createSession_endpoint(Endpoint) :-
    personal_data_server_endpoint("com.atproto.server.createSession", Endpoint).

handle_create_session_status(200) :- writeln(status_code(200)).
handle_create_session_status(StatusCode) :-
    StatusCode \= 200,
    throw(cannot_create_session('Failed to create session', StatusCode)).

% com__atproto__server__createSession(-AccessJwt, -RefreshJwt).
com__atproto__server__createSession(AccessJwt, RefreshJwt) :-
    catch(
        credentials(BlueskyHandle, BlueskyPassword),
        missing_credentials(Message),
        log_error([Message])
    ),

    append(["{\"identifier\": \"", BlueskyHandle, "\",\"password\": \"", BlueskyPassword, "\"}"], DataChars),

    header_content_type_application_json(ApplicationJsonContentTypeHeader),
    ListHeaders = [ApplicationJsonContentTypeHeader],

    com__atproto__server__createSession_endpoint(Endpoint),

    once(fetch_page(post(DataChars), Endpoint, ListHeaders,
                    response(StatusCode, BodyChars))),

    handle_create_session_status(StatusCode),

    phrase(json_chars(pairs(Pairs)), BodyChars),

    by_key("accessJwt", Pairs, AccessJwt),
    by_key("refreshJwt", Pairs, RefreshJwt).


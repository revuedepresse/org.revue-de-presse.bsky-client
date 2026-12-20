:- use_module(library(files)).
:- use_module(library(lists)).
:- use_module(library(os)).

:- use_module('../src/infrastructure/http/fetch_within', [
    fetch_within/3,
    fetch_with_retry/5,
    fetch_with_retry_destination/5
]).
:- use_module('verdict', [
    check/2,
    check_eq/3,
    check_sub/3
]).

% The port of the stub peer, handed over by the shell wrapper so the
% test never guesses a port that is already taken.
endpoint(Endpoint) :-
    getenv("STUB_PORT", Port),
    append(["http://127.0.0.1:", Port, "/xrpc/app.bsky.feed.getAuthorFeed"], Endpoint).

run_test :-
    endpoint(Endpoint),
    getenv("STUB_MODE", Mode),
    once(scenario(Mode, Endpoint)),
    atom_chars(ModeAtom, Mode),
    check(true, scenario_ran_to_its_end(ModeAtom)),
    halt.

% A peer that accepts the connection and then says nothing: the run
% must give up at its own deadline, not at the watchdog's.
scenario("silent", Endpoint) :-
    once(fetch_files(Before)),
    catch(
        ( fetch_within(2, request(get, Endpoint, []), Response),
          check(false, answered_without_a_peer(Response)) ),
        Error,
        once(timed_out_cleanly(Error))
    ),
    % A refusal throws, and a throw must not leave its config, body and
    % status files behind: nothing else prunes that directory.
    once(fetch_files(After)),
    % Counts, not names: a failure here prints in one line instead of
    % two screens of char lists.
    check_eq(After, Before, left_no_files_behind).
% And a peer that answers: the deadline must not cost us the fetch.
scenario("answers", Endpoint) :-
    catch(
        ( fetch_within(10, request(get, Endpoint,
                                   ['Content-Type'('application/json')]),
                       response(StatusCode, BodyChars)),
          check_eq(StatusCode, 200, status_code_read),
          check_eq(BodyChars, "{\"feed\":[]}", body_read) ),
        Error,
        check(false, refused_a_live_peer(Error))
    ).

% http_open/3 followed redirects inside its own builtin, and every
% endpoint ported to this client was written against one that did.
scenario("redirects", _Endpoint) :-
    getenv("STUB_PORT", Port),
    append(["http://127.0.0.1:", Port, "/moved"], Moved),
    catch(
        ( fetch_with_retry(10, get, Moved, [], response(StatusCode, BodyChars)),
          check_eq(StatusCode, 200, redirect_followed_to_its_target),
          check_eq(BodyChars, "{\"feed\":[]}", body_read_after_redirect) ),
        Error,
        check(false, refused_a_redirect(Error))
    ).
% A redirector whose destination refuses the reader: the address the
% chain ended at is what the link leads to, and it has to survive the
% refusal. Recorded as a verdict on the link instead, a 404 from the
% destination marks a live link dead and hides it from every later pass.
scenario("refuses-after-redirect", _Endpoint) :-
    getenv("STUB_PORT", Port),
    append(["http://127.0.0.1:", Port, "/moved"], Moved),
    append(["http://127.0.0.1:", Port, "/gone"], Gone),
    catch(
        ( fetch_with_retry_destination(10, get, Moved, [],
                                       response(StatusCode, Landed, _Body)),
          check_eq(StatusCode, 404, destination_refused_the_reader),
          check_eq(Landed, Gone, landing_survived_the_refusal) ),
        Error,
        check(false, refused_a_redirect(Error))
    ).
% A session and a record are POSTed with a body, which travels in a file
% of its own: it carries the credentials a session is asked for.
scenario("echoes", Endpoint) :-
    catch(
        ( fetch_with_retry(10, post("{\"identifier\":\"someone\"}"), Endpoint,
                           ['Content-Type'('application/json')],
                           response(StatusCode, BodyChars)),
          check_eq(StatusCode, 200, posted_within_the_deadline),
          check_sub(BodyChars, "\"verb\":\"POST\"", sent_a_post),
          check_sub(BodyChars, "someone", sent_its_body) ),
        Error,
        check(false, refused_a_post(Error))
    ).

% The fetch's own files, by the prefix temporary_file/2 gives them.
fetch_files(HowMany) :-
    getenv("TEMP_DIR", TempDir),
    directory_files(TempDir, Entries),
    findall(Entry, (member(Entry, Entries), append("fetch-", _, Entry)), Files),
    length(Files, HowMany).

timed_out_cleanly(request_timed_out(Seconds)) :-
    check_eq(Seconds, 2, gave_up_at_its_own_deadline).
timed_out_cleanly(Error) :-
    Error \= request_timed_out(_),
    check(false, wrong_error(Error)).

:- initialization(run_test).

:- module(list_item_optional_fields_test, [run_test/0]).

:- use_module(library(format)).
:- use_module(library(lists)).
:- use_module(library(charsio)).

:- use_module('../src/infrastructure/repository/repository_list_item', [
    from_event/2
]).

/*
Regression: importing the weaving-the-web list
at://did:plc:wt7gwpzq3tjsn3mwigesebue/app.bsky.graph.list/3mz6jeshtd22u
stopped at its 17th member and persisted nothing for the 21.

serialmapper.bsky.social is the only member of that list with no
avatar. Bluesky omits the key entirely rather than sending a null, and
from_event/2 read it with

    get_assoc(avatar, Subject, Avatar)

which FAILS on an absent key. from_event/2 therefore failed, and the
failure travelled a long way in silence: on_get_list_item_log_existing/3
failed, onGetListItem/3 failed -- its catch/3 guards throws, not
failures -- the foldl over the members failed, process_items/3 failed,
list_uri/4 failed, and send_request/4 failed. send_request_or_throw/4's
second clause finally reported it, several predicates away from the
cause, as

    get_list_request_failed('at://.../3mz6jeshtd22u')

naming the HTTP request, which had in fact succeeded.

The line below it already tolerates an absent displayName through
display_name_or_handle/2. avatar simply never got the same treatment,
and the SQL downstream has always expected it to be optional:

    COALESCE(NULLIF(r.usr_avatar::text, ''), ' ') AS string__avatar

This is the same shape as the getListFeed regression recorded in
list_feed_item_disposition_test.pl: one predicate failing on real data
aborts a whole run and reports it somewhere else entirely.
*/

check(Label, Actual, Expected) :-
    (   Actual == Expected
    ->  format("[OK] ~s~n", [Label])
    ;   format("[FAILED] ~s: got ~q, expected ~q~n", [Label, Actual, Expected])
    ).

check_succeeds(Label, Goal) :-
    (   call(Goal)
    ->  format("[OK] ~s~n", [Label])
    ;   format("[FAILED] ~s: the goal FAILED~n", [Label])
    ).

%% A payload as the worker stores it: base64 of the printed pairs term.
payload(SubjectPairs, Payload) :-
    append(["[string(\"subject\")-pairs([", SubjectPairs, "])]"], Inner),
    chars_utf8bytes(Inner, Utf8Bytes),
    maplist(char_code_of, Utf8Bytes, Utf8Chars),
    chars_base64(Utf8Chars, Payload, []).

char_code_of(Code, Char) :- char_code(Char, Code).

with_avatar(Pairs) :-
    Pairs = "string(\"avatar\")-string(\"https://cdn.example/a.jpg\"),string(\"did\")-string(\"did:plc:aaa\"),string(\"handle\")-string(\"a.bsky.social\"),string(\"displayName\")-string(\"A\"),string(\"description\")-string(\"d\"),string(\"createdAt\")-string(\"2026-01-01T00:00:00Z\"),string(\"indexedAt\")-string(\"2026-01-01T00:00:00Z\")".

without_avatar(Pairs) :-
    Pairs = "string(\"did\")-string(\"did:plc:6sjvlpkzvlxd72k2arsv22yd\"),string(\"handle\")-string(\"serialmapper.bsky.social\"),string(\"displayName\")-string(\"S\"),string(\"description\")-string(\"d\"),string(\"createdAt\")-string(\"2026-01-01T00:00:00Z\"),string(\"indexedAt\")-string(\"2026-01-01T00:00:00Z\")".

run_test :-
    format("a list member without an avatar must still be recorded~n", []),

    with_avatar(P1), payload(P1, Payload1),
    (   from_event(Payload1, row(Avatar1, _D1, _I1, H1, _N1))
    ->  check("a member with an avatar keeps it", Avatar1, "https://cdn.example/a.jpg"),
        check("and its handle", H1, "a.bsky.social")
    ;   format("[FAILED] a member with an avatar: from_event/2 FAILED~n", [])
    ),

    without_avatar(P2), payload(P2, Payload2),
    check_succeeds("a member with NO avatar is still read   <-- the regression",
                   from_event(Payload2, _Row2)),

    (   from_event(Payload2, row(_A2, _D2, _I2, H2, _N2))
    ->  check("and keeps its handle", H2, "serialmapper.bsky.social")
    ;   true
    ).

:- initialization(run_test).

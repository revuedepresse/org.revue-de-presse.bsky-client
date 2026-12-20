:- module(list_item_optional_fields_test, [main/0]).

:- use_module(library(charsio)).
:- use_module(library(lists)).

:- use_module('../src/infrastructure/repository/repository_list_item', [
    from_event/2
]).
:- use_module('quads', [run_quads/2]).

/*
Regression: importing a list stopped at its 17th member and persisted
nothing for the 21.

Its only member with no avatar was read with

    get_assoc(avatar, Subject, Avatar)

and Bluesky omits the key entirely rather than sending a null, so
get_assoc/3 FAILED on it. from_event/2 therefore failed, and the failure
travelled a long way in silence: on_get_list_item_log_existing/3 failed,
onGetListItem/3 failed -- its catch/3 guards throws, not failures -- the
foldl over the members failed, process_items/3 failed, list_uri/4
failed, and send_request/4 failed. send_request_or_throw/4's second
clause finally reported it, several predicates away from the cause, as
get_list_request_failed/1, naming an HTTP request that had in fact
succeeded.

The line below it already tolerated an absent displayName through
display_name_or_handle/2. avatar simply never got the same treatment,
and the SQL downstream has always expected it to be optional:

    COALESCE(NULLIF(r.usr_avatar::text, ''), ' ') AS string__avatar

so avatar_or_none/2 stands the same blank in. The second spec pins that
blank, not merely that the read succeeds: a member with no avatar that
decoded to an unbound or empty value would still break the column.

tests/list_item_from_event_test.pl covers the same predicate against a
recorded list fixture; these two shapes are built by hand so the
avatar-less case does not depend on a fixture continuing to contain one.
*/

%% payload(+SubjectPairs, -Payload)
%
% A payload as the worker stores it: base64 of the printed pairs term.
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
?- with_avatar(Pairs),
   payload(Pairs, Payload),
   from_event(Payload, row(Avatar, _ListId, _Did, Handle, _DisplayName)).
   Avatar = "https://cdn.example/a.jpg", Handle = "a.bsky.social".

% A member with no avatar is still read, and takes the placeholder.
?- without_avatar(Pairs),
   payload(Pairs, Payload),
   from_event(Payload, row(Avatar, _ListId, _Did, Handle, _DisplayName)).
   Avatar = " ", Handle = "serialmapper.bsky.social".

main :-
    run_quads("tests/list_item_optional_fields_test.pl", list_item_optional_fields_test).

:- initialization(main).

:- module(list_item_from_event_test, [main/0]).

:- use_module(library(assoc)).
:- use_module(library(charsio)).
:- use_module(library(dcgs)).
:- use_module(library(lists)).
:- use_module(library(pio)).
:- use_module(library(serialization/json)).

:- use_module('../src/infrastructure/repository/repository_list_item', [
    from_event/2
]).
:- use_module('../src/serialization', [
    char_code_at/2,
    wrapped_pairs_to_assoc/2
]).
:- use_module('quads', [run_quads/2]).

/*
Each list item is stored as an event whose payload from_event/2 decodes
into the member's weaving_user row. A profile whose "associated" object
has no "chat" (only "activitySubscription") must still decode, or the
member never gets a weaving_user row and its posts are never ranked.
*/

%% item_payload(+Item, -Handle, -Payload)
%
% Encodes a getList item the way event_getListItem's onGetListItem/3 does.
item_payload(Item, Handle, Payload) :-
    Item = pairs(UnwrappedPairs),
    wrapped_pairs_to_assoc(Item, Assoc),
    get_assoc(subject, Assoc, Subject),
    get_assoc(handle, Subject, Handle),
    write_term_to_chars(UnwrappedPairs, [quoted(true),double_quotes(true)], Chars),
    chars_utf8bytes(Chars, Utf8Bytes),
    maplist(char_code_at, Utf8Bytes, Utf8BytesPayload),
    chars_base64(Utf8BytesPayload, Payload, []).

undecodable(Item, Handles0, Handles) :-
    item_payload(Item, Handle, Payload),
    (   catch(from_event(Payload, row(_, _, _, Handle, _)), _, false)
    ->  Handles = Handles0
    ;   Handles = [Handle|Handles0]
    ).

fixture_items(Items) :-
    phrase_from_file(seq(Body), 'tests/fixtures/getList-coop-medias.json'),
    phrase(json_chars(pairs(Pairs)), Body),
    member(string("items")-list(Items), Pairs).

% Every member of the list decodes: a member that does not never gets a
% weaving_user row, and its posts are never ranked.
?- fixture_items(Items), foldl(undecodable, Items, [], Undecodable).
   Undecodable = [].

% A profile whose "associated" object carries no "chat", only an
% "activitySubscription", still decodes.
?- fixture_items(Items),
   member(Item, Items),
   item_payload(Item, "vert.eco", Payload),
   from_event(Payload, row(_Id, _ListId, Did, Handle, DisplayName)).
   Did = "did:plc:ittis6mfcchi54qe7m7d5mun", Handle = "vert.eco", DisplayName = "Vert, le média 💚".

% A member with no display name of its own is known by its handle.
?- fixture_items(Items),
   member(Item, Items),
   item_payload(Item, "lezephyrmag.bsky.social", Payload),
   from_event(Payload, row(_Id, _ListId, _Did, _Handle, DisplayName)).
   DisplayName = "lezephyrmag.bsky.social".

% And a profile with no "associated" object at all decodes.
?- fixture_items(Items),
   member(Item, Items),
   item_payload(Item, "vert.eco", _AnyPayload),
   Item = pairs(ItemPairs),
   select(string("subject")-pairs(SubjectPairs), ItemPairs, OtherItemPairs),
   select(string("associated")-_Associated, SubjectPairs, SubjectPairsWithoutAssociated),
   item_payload(pairs([string("subject")-pairs(SubjectPairsWithoutAssociated)|OtherItemPairs]),
                "vert.eco", Payload),
   from_event(Payload, row(_Id2, _ListId2, Did, Handle, _DisplayName)).
   Did = "did:plc:ittis6mfcchi54qe7m7d5mun", Handle = "vert.eco".

main :-
    run_quads("tests/list_item_from_event_test.pl", list_item_from_event_test).

:- initialization(main).

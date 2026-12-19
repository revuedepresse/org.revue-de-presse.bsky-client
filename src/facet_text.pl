:- module(facet_text, [text_with_whole_addresses/3]).

:- use_module(library(charsio)).
:- use_module(library(clpz)).
:- use_module(library(dif)).
:- use_module(library(lists)).

/**
Puts the whole address into a post's text, from the facets stored with it.

Bluesky writes a long address twice. The text carries the display form, cut
short -- `www.youtube.com/watch?v=X0HY...` -- and the record's facets carry the
whole one, with the byte range the display form occupies. Keeping the text
alone is what left 18,523 addresses needing recovery: a cut address, unlike a
shortened one, has no redirect to follow, so once the text is stored without
its facets the tail is gone for good and can only be read back out of the
status document afterwards.

This is the cheap half of that repair, done at the moment the post is read,
where the facets are still in hand. It is not a guess -- no prefix matching,
no ellipsis to recognise -- the facet names the bytes and the address that
belongs in them.

Three things the byte range demands:

  * Bluesky counts UTF-8 bytes, not characters. These are French-language
    posts, and one accent before a link shifts every offset past it, so the
    text is sliced as bytes and only then read back as characters.
  * A replacement is longer than what it replaces, which moves every offset
    after it. The facets are therefore applied from the last to the first, so
    no offset is disturbed before it has been used.
  * A range that does not fit the text describes some other text. There is
    nothing safe to do with it, so it is left alone rather than clamped.

A facet with no `uri` -- a mention, a hashtag -- indexes something that is not
an address, and is passed over.

No `( C -> T ; E )` and no `!`, per the sweep of 2026-05-19: the alternatives
are clauses dispatched on their heads, guarded by `dif/2` or by `zcompare/3`'s
three-way answer, and the one place that wants a single answer from several
says so with `once/1`.
*/

%% text_with_whole_addresses(+Text, +Facets, -WithWholeAddresses)
%
% One clause, because the shapes are told apart by `facet_list/2` rather than
% by a chain of guards here. A facets value that is not a list at all finds
% nothing in `member/2`, so the text comes back untouched without a clause
% having to say so.
text_with_whole_addresses(Text, Facets, Fixed) :-
    facet_list(Facets, List),
    chars_utf8bytes(Text, Bytes),
    length(Bytes, Total),
    findall(Start-End-Uri,
            ( member(Facet, List),
              % The first address a feature names is the one that belongs in
              % the range; `once/1` rather than a cut, as elsewhere here.
              once(facet_replacement(Facet, Start, End, Uri)),
              describes_text(Start, End, Total) ),
            Unsorted),
    by_descending_start(Unsorted, Descending),
    apply_each(Descending, Bytes, FixedBytes),
    chars_utf8bytes(Fixed, FixedBytes).

%% facet_list(+Facets, -List)
%
% Two disjoint clauses rather than a cut: the JSON reader hands facets over
% wrapped as `list([...])`, and a caller holding them already unwrapped hands
% over the list itself. `dif/2` keeps the second clause off the wrapped form.
facet_list(list(Facets), Facets).
facet_list(Facets, Facets) :-
    dif(Facets, list(_)).

%% describes_text(+Start, +End, +Total)
%
% The range belongs to the text in hand: it starts no earlier than the
% beginning, does not run backwards, and ends inside it.
describes_text(Start, End, Total) :-
    0 #=< Start,
    Start #=< End,
    End #=< Total.

%% facet_replacement(+Facet, -Start, -End, -Uri)
%
% The byte range and the address that belongs in it, for a facet that names
% an address at all.
facet_replacement(pairs(Entries), Start, End, Uri) :-
    member(string("index")-pairs(Index), Entries),
    member(string("byteStart")-number(Start), Index),
    member(string("byteEnd")-number(End), Index),
    member(string("features")-Features, Entries),
    feature_uri(Features, Uri).

%% feature_uri(+Features, -Uri)
%
% A link facet's features carry a `uri`; a mention's carry a `did` and a
% hashtag's a `tag`, and neither is an address.
feature_uri(Features, Uri) :-
    facet_list(Features, List),
    member(pairs(Feature), List),
    member(string("uri")-string(Uri), Feature).

%% by_descending_start(+Replacements, -Ordered)
%
% An insertion sort, written out rather than taken from a library: a post
% carries a handful of facets, and the ordering is the whole correctness
% argument for applying them, so it is stated next to the reason for it.
by_descending_start([], []).
by_descending_start([Replacement|Rest], Ordered) :-
    by_descending_start(Rest, Sorted),
    insert_by_start(Sorted, Replacement, Ordered).

insert_by_start([], Replacement, [Replacement]).
insert_by_start([Head|Rest], Replacement, Ordered) :-
    Head = HeadStart-_-_,
    Replacement = Start-_-_,
    zcompare(Order, Start, HeadStart),
    insert_ordered(Order, Head, Rest, Replacement, Ordered).

%% insert_ordered(+Order, +Head, +Rest, +Replacement, -Ordered)
%
% Dispatched on zcompare/3's answer, so the three cases are three heads.
insert_ordered(>, Head, Rest, Replacement, [Replacement, Head|Rest]).
insert_ordered(=, Head, Rest, Replacement, [Replacement, Head|Rest]).
insert_ordered(<, Head, Rest, Replacement, [Head|Ordered]) :-
    insert_by_start(Rest, Replacement, Ordered).

%% apply_each(+Replacements, +Bytes, -Replaced)
apply_each([], Bytes, Bytes).
apply_each([Replacement|Rest], Bytes, Replaced) :-
    apply_replacement(Replacement, Bytes, Once),
    apply_each(Rest, Once, Replaced).

%% apply_replacement(+Start-End-Uri, +Bytes, -Replaced)
apply_replacement(Start-End-Uri, Bytes, Replaced) :-
    Length is End - Start,
    length(Prefix, Start),
    append(Prefix, Rest, Bytes),
    length(Cut, Length),
    append(Cut, Suffix, Rest),
    chars_utf8bytes(Uri, UriBytes),
    append(Prefix, UriBytes, Head),
    append(Head, Suffix, Replaced).

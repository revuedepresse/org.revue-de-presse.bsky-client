:- module(facet_text, [text_with_whole_addresses/3]).

:- use_module(library(charsio)).
:- use_module(library(lists)).

/**
Puts the whole address into a post's text, from the facets stored with it.

Bluesky writes a long address twice. The text carries the display form, cut
short -- `www.youtube.com/watch?v=X0HY...` -- and the record's facets carry the
whole one, with the byte range the display form occupies. Keeping the text
alone is what left 18,523 addresses needing recovery: a cut address, unlike a
shortened one, has no redirect to follow, so once the text is stored without
its facets the tail is gone for good and can only be read back out of the
status document.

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
*/

%% text_with_whole_addresses(+Text, +Facets, -WithWholeAddresses)
%
% Facets as the JSON reader leaves them: `list([...])` or a bare list of
% `pairs([...])`. Anything else is a record shape we do not know, and the text
% is handed back untouched rather than half-rewritten.
text_with_whole_addresses(Text, list(Facets), Fixed) :-
    !,
    text_with_whole_addresses(Text, Facets, Fixed).
text_with_whole_addresses(Text, Facets, Fixed) :-
    proper_list(Facets),
    !,
    chars_utf8bytes(Text, Bytes),
    length(Bytes, Total),
    findall(Start-End-Uri,
            ( member(Facet, Facets),
              facet_replacement(Facet, Start, End, Uri),
              Start >= 0,
              End >= Start,
              End =< Total ),
            Unsorted),
    % Descending by where it starts, so each range still describes the bytes
    % it was measured against when its turn comes.
    by_descending_start(Unsorted, Descending),
    apply_each(Descending, Bytes, FixedBytes),
    chars_utf8bytes(Fixed, FixedBytes).

text_with_whole_addresses(Text, _, Text).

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

feature_uri(list(Features), Uri) :-
    !,
    feature_uri(Features, Uri).
feature_uri(Features, Uri) :-
    proper_list(Features),
    member(pairs(Feature), Features),
    member(string("uri")-string(Uri), Feature),
    !.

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

%% proper_list(+Term)
%
% Spelled out rather than taken from a library: Scryer's library(lists) does
% not export is_list/1.
proper_list([]).
proper_list([_|Tail]) :-
    proper_list(Tail).

apply_each([], Bytes, Bytes).
apply_each([Replacement|Rest], Bytes, Replaced) :-
    apply_replacement(Replacement, Bytes, Once),
    apply_each(Rest, Once, Replaced).

%% by_descending_start(+Replacements, -Ordered)
%
% An insertion sort, written out rather than taken from a library: a post
% carries a handful of facets, and the ordering is the whole correctness
% argument for applying them, so it is stated here next to the reason.
by_descending_start([], []).
by_descending_start([R|Rs], Ordered) :-
    by_descending_start(Rs, Rest),
    insert_by_start(Rest, R, Ordered).

insert_by_start([], R, [R]).
insert_by_start([S-E-U|Rest], Start-End-Uri, Ordered) :-
    (   Start >= S
    ->  Ordered = [Start-End-Uri, S-E-U|Rest]
    ;   Ordered = [S-E-U|Tail],
        insert_by_start(Rest, Start-End-Uri, Tail)
    ).

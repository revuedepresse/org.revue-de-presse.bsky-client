:- module(facet_text, [text_with_whole_addresses/3]).

:- use_module(library(charsio)).
:- use_module(library(dif)).
:- use_module(library(lists)).

/*
A post's text carries each long address cut short for display; the record's
facets carry the whole one, with the byte range it occupies.

The file is in two layers. Everything from facet_usable/3 down is written in
the fragment LPTP reads -- definite clauses, `is/2`, `<`, `=<`, `once/1`, and
negation of ground goals, and nothing else -- so proofs/kernel/facets.pl is a
projection of it rather than a transcription of it, and the laws in
proofs/kernel/facets.pr are about this text. Above that line sit the three
things LPTP cannot read: facet_list/2's dif/2, findall/3, and
chars_utf8bytes/2. Uris are converted to bytes before they cross the line, so
nothing below it touches an encoding.
*/

%% text_with_whole_addresses(+Text, +Facets, -WithWholeAddresses)
text_with_whole_addresses(Text, Facets, Fixed) :-
    facet_list(Facets, List),
    findall(Start-End-Uri,
            ( member(Facet, List),
              % The first address a feature names is the one that belongs in
              % the range; `once/1` rather than a cut, as elsewhere here.
              once(facet_replacement(Facet, Start, End, Uri)) ),
            Candidates),
    text_with_candidates(Candidates, Text, Fixed).

%% text_with_candidates(+Candidates, +Text, -WithWholeAddresses)
%
% A record that names no address leaves the text alone, and says so before
% the text is ever converted: the whole byte round trip is skipped rather
% than performed and undone. [F4 in proofs/obligations.tsv]
text_with_candidates([], Text, Text).
text_with_candidates([Candidate|Candidates], Text, Fixed) :-
    chars_utf8bytes(Text, Bytes),
    length(Bytes, Total),
    facet_encoded([Candidate|Candidates], Encoded),
    facet_usable_only(Encoded, Bytes, Usable),
    facet_descending(Usable, Descending),
    facet_accept(Descending, Total, Accepted),
    facet_apply_each(Accepted, Bytes, FixedBytes),
    chars_utf8bytes(Fixed, FixedBytes).

%% facet_encoded(+Candidates, -WithUrisAsBytes)
%
% Uris cross into the fragment as bytes, so nothing below the marker touches
% an encoding.
facet_encoded([], []).
facet_encoded([Start-End-Uri|Rest], [Start-End-UriBytes|More]) :-
    chars_utf8bytes(Uri, UriBytes),
    facet_encoded(Rest, More).

%% facet_list(+Facets, -List)
%
% The JSON reader hands facets over wrapped as `list([...])`, and a caller
% holding them already unwrapped hands over the list itself. `dif/2` keeps the
% second clause off the wrapped form, and keeps the predicate right when the
% argument is not yet bound.
facet_list(list(Facets), Facets).
facet_list(Facets, Facets) :-
    dif(Facets, list(_)).

%% facet_replacement(+Facet, -Start, -End, -Uri)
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

% ─────────────────────────────────────────────────────────────────────────
% Below this line: the fragment LPTP reads. See proofs/kernel/facets.pl.
% ─────────────────────────────────────────────────────────────────────────

%% facet_lead(+Byte)
%
% A byte that can begin a character: ASCII, or a UTF-8 lead byte. The
% continuation bytes 128..191 are the ones that cannot, and they are what an
% offset must not land on.
facet_lead(Byte) :-
    Byte =< 127.
facet_lead(Byte) :-
    192 =< Byte.

%% facet_at_boundary(+Bytes)
%
% What remains begins between characters: the text ended, or the next byte
% starts a character rather than continuing one.
facet_at_boundary([]).
facet_at_boundary([Byte|_Bytes]) :-
    facet_lead(Byte).

%% facet_usable(+Start, +End, +Bytes)
%
% A range worth acting on: non-empty, inside the text, and on character
% boundaries at both ends. An empty range names no text to replace, so putting
% an address there would add one the post never showed; a range that cuts a
% character in half makes the byte list invalid UTF-8.
%
% The two splits are the same two facet_splice/5 performs, in the same order,
% so the check costs one walk to End rather than one to Start and another to
% End.
facet_usable(Start, End, Bytes) :-
    0 =< Start,
    Start < End,
    facet_split(Start, Bytes, _Prefix, Rest),
    facet_at_boundary(Rest),
    Length is End - Start,
    facet_split(Length, Rest, _Cut, Suffix),
    facet_at_boundary(Suffix).

%% facet_usable_only(+Candidates, +Bytes, -Usable)
facet_usable_only([], _Bytes, []).
facet_usable_only([Start-End-Uri|Rest], Bytes, [Start-End-Uri|Kept]) :-
    facet_usable(Start, End, Bytes),
    facet_usable_only(Rest, Bytes, Kept).
facet_usable_only([Start-End-_Uri|Rest], Bytes, Kept) :-
    \+ facet_usable(Start, End, Bytes),
    facet_usable_only(Rest, Bytes, Kept).

%% facet_descending(+Usable, -Ordered)
%
% Insertion sort, highest start first. Two guarded clauses rather than a
% three-way comparison: the two cases a three-way dispatch would send to the
% same place are one case.
facet_descending([], []).
facet_descending([Replacement|Rest], Ordered) :-
    facet_descending(Rest, Sorted),
    facet_insert(Sorted, Replacement, Ordered).

facet_insert([], Replacement, [Replacement]).
facet_insert([HeadStart-HeadEnd-HeadUri|Rest], Start-End-Uri,
             [Start-End-Uri, HeadStart-HeadEnd-HeadUri|Rest]) :-
    HeadStart =< Start.
facet_insert([HeadStart-HeadEnd-HeadUri|Rest], Start-End-Uri,
             [HeadStart-HeadEnd-HeadUri|Ordered]) :-
    Start < HeadStart,
    facet_insert(Rest, Start-End-Uri, Ordered).

%% facet_accept(+Descending, +Limit, -Accepted)
%
% Walking from the last range to the first, keep one only if it ends at or
% before the start of the last one kept. Two ranges that overlap, or that share
% a start, cannot both survive -- so the list handed to facet_apply_each/3 is
% strictly separated, and every later substitution works on bytes no earlier
% one moved.
facet_accept([], _Limit, []).
facet_accept([Start-End-Uri|Rest], Limit, [Start-End-Uri|Kept]) :-
    End =< Limit,
    facet_accept(Rest, Start, Kept).
facet_accept([_Start-End-_Uri|Rest], Limit, Kept) :-
    Limit < End,
    facet_accept(Rest, Limit, Kept).

%% facet_apply_each(+Accepted, +Bytes, -Replaced)
facet_apply_each([], Bytes, Bytes).
facet_apply_each([Start-End-UriBytes|Rest], Bytes, Replaced) :-
    facet_splice(Start, End, UriBytes, Bytes, Once),
    facet_apply_each(Rest, Once, Replaced).

%% facet_splice(+Start, +End, +UriBytes, +Bytes, -Replaced)
facet_splice(Start, End, UriBytes, Bytes, Replaced) :-
    facet_split(Start, Bytes, Prefix, Rest),
    Length is End - Start,
    facet_split(Length, Rest, _Cut, Suffix),
    facet_append(Prefix, UriBytes, Head),
    facet_append(Head, Suffix, Replaced).

%% facet_split(+N, +Xs, -Prefix, -Rest)
facet_split(0, Xs, [], Xs).
facet_split(N, [X|Xs], [X|Ps], Rest) :-
    0 < N,
    M is N - 1,
    facet_split(M, Xs, Ps, Rest).

%% facet_append(+Xs, +Ys, -Zs)
facet_append([], Ys, Ys).
facet_append([X|Xs], Ys, [X|Zs]) :-
    facet_append(Xs, Ys, Zs).

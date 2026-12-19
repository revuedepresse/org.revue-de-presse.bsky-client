/* GENERATED -- do not edit. Run `make project-facet-core` after changing
   src/facet_text.pl, and `make check-proofs` will refuse to pass if this file
   and that one have drifted apart.

   This is the proven core of src/facet_text.pl with the module's directives
   removed, and nothing else: same predicates, same clauses, same text. That is
   what lets proofs/obligations.tsv settle the mirror's agreement with the
   shipped module by comparison rather than by a reviewer's assurance -- the
   weak point every other mirror in this directory still has.

   What is NOT here, because LPTP cannot read it, is the layer above that line
   in src/facet_text.pl: facet_list/2's dif/2, findall/3 and
   chars_utf8bytes/2. Uris are converted to bytes before they cross into this
   core, so nothing here touches an encoding. The laws below are therefore
   about splicing one list into another, and say nothing about what a byte
   means -- which is also why the boundary test facet_lead/1 performs is
   mechanical here and only meaningful one layer up.
*/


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

:- module(facet_laws_enumeration_test, [run_test/0]).

:- use_module(library(charsio)).
:- use_module(library(format)).
:- use_module(library(lists)).

:- use_module('../src/facet_text', [text_with_whole_addresses/3]).
:- use_module('quads', [run_quads/2]).

/*
The laws of src/facet_text.pl, checked by ENUMERATION rather than by example.

tests/facet_text_test.pl checks seven posts somebody thought of. The lemmas in
proofs/kernel/facets.pr check every post, but of a mirror. This checks every
post up to a size, of the shipped predicate itself -- so it covers what no
lemma reaches: the facet destructuring and the collection, which is the part
most exposed to somebody else's record format.

The alphabet is two characters, one of one byte and one of two, because the
byte/character distinction is what a facet offset turns on. Ranges run over
every pair including inverted and out-of-range ones, so the guard is exercised
rather than assumed.

This is a theorem about a bounded domain, not about every input. Extrapolating
past the bound is the small-scope hypothesis: a heuristic, and named as one in
proofs/README.md.

Run: make test-facet-laws
*/

% Scryer does not ship between/3 in library(lists); defined here rather than
% taking a dependency a test does not otherwise need.
between(Low, High, Low) :-
    Low =< High.
between(Low, High, X) :-
    Low < High,
    Next is Low + 1,
    between(Next, High, X).

alphabet(a).
alphabet('é').

uri_choice("U").
uri_choice("UVW").

text_of(0, []).
text_of(N, [C|Cs]) :-
    N > 0,
    M is N - 1,
    alphabet(C),
    text_of(M, Cs).

text_upto(Max, Text) :-
    between(0, Max, N),
    text_of(N, Text).

byte_length(Chars, Length) :-
    chars_utf8bytes(Chars, Bytes),
    length(Bytes, Length).

link_facet(Start, End, Uri, pairs([
    string("features")-list([pairs([
        string("$type")-string("app.bsky.richtext.facet#link"),
        string("uri")-string(Uri)])]),
    string("index")-pairs([
        string("byteEnd")-number(End),
        string("byteStart")-number(Start)])])).

mention_facet(Start, End, pairs([
    string("features")-list([pairs([
        string("$type")-string("app.bsky.richtext.facet#mention"),
        string("did")-string("did:plc:x")])]),
    string("index")-pairs([
        string("byteEnd")-number(End),
        string("byteStart")-number(Start)])])).

% A range the module should act on: non-empty, inside the text, and on
% character boundaries at both ends.
usable(Start, End, Bytes) :-
    length(Bytes, Total),
    0 =< Start,
    Start < End,
    End =< Total,
    aligned(Start, End, Bytes).

% A UTF-8 continuation byte: the second and later bytes of a character.
continuation(B) :-
    B >= 128,
    B =< 191.

% An offset that falls between characters rather than inside one. Bluesky only
% ever emits these; a range that cuts a character in half is malformed.
boundary(N, Bytes) :-
    length(Bytes, Total),
    (   N =:= Total
    ->  true
    ;   nth0(N, Bytes, Byte),
        \+ continuation(Byte)
    ).

aligned(Start, End, Bytes) :-
    boundary(Start, Bytes),
    boundary(End, Bytes).

% What the module should do, stated independently of how it does it: cut the
% range out and put the uri in its place.
spliced(Bytes, Start, End, Uri, Out) :-
    length(Prefix, Start),
    append(Prefix, Rest, Bytes),
    Length is End - Start,
    length(Cut, Length),
    append(Cut, Suffix, Rest),
    chars_utf8bytes(Uri, UriBytes),
    append(Prefix, UriBytes, Head),
    append(Head, Suffix, Out).

contains(Whole, Part) :-
    append(_, Tail, Whole),
    append(Part, _, Tail),
    !.

%% ---- the laws ----

same_bytes(A, B) :-
    chars_utf8bytes(A, Bytes),
    chars_utf8bytes(B, Bytes).

% Nothing the module should act on: the text comes back as it went in.
law_identity(Label, Text, Out) :-
    (   same_bytes(Text, Out)
    ->  true
    ;   chars_utf8bytes(Text, In), chars_utf8bytes(Out, O),
        format("[KO] ~w: the text changed~n  in  ~q~n  out ~q~n", [Label, In, O]),
        halt(1)
    ).

% Exactly one range to act on: the output is that splice and nothing else.
law_one_splice(Label, Text, Start, End, Uri, Out) :-
    chars_utf8bytes(Text, Bytes),
    (   spliced(Bytes, Start, End, Uri, Expected)
    ->  true
    ;   format("[KO] ~w: the oracle found no splice for ~d-~d~n", [Label, Start, End]),
        halt(1)
    ),
    chars_utf8bytes(Out, Got),
    (   Expected == Got
    ->  true
    ;   format("[KO] ~w: splice ~d-~d of ~q~n  want ~q~n  got  ~q~n",
               [Label, Start, End, Uri, Expected, Got]),
        halt(1)
    ).

% Ranges that conflict: exactly one of them is applied, whole, and the other is
% refused -- never both, and never a mangled blend of the two.
law_one_of_two(Text, S1, E1, U1, S2, E2, U2, Out) :-
    chars_utf8bytes(Text, Bytes),
    chars_utf8bytes(Out, Got),
    (   (   spliced(Bytes, S1, E1, U1, Got)
        ;   spliced(Bytes, S2, E2, U2, Got)
        )
    ->  true
    ;   format("[KO] conflicting ~d-~d / ~d-~d: output is neither splice~n  got ~q~n",
               [S1, E1, S2, E2, Got]),
        halt(1)
    ).

% Two separated ranges: the length is accounted for exactly, both addresses are
% present, and the bytes before the earlier range did not move.
law_two_separated(Text, S1, E1, U1, S2, E2, U2, Out) :-
    chars_utf8bytes(Text, Bytes),
    length(Bytes, Total),
    byte_length(U1, L1),
    byte_length(U2, L2),
    Expected is Total - (E1 - S1) - (E2 - S2) + L1 + L2,
    chars_utf8bytes(Out, OutBytes),
    length(OutBytes, Got),
    (   Expected =:= Got
    ->  true
    ;   format("[KO] length: ~d-~d and ~d-~d in ~d bytes: want ~d, got ~d~n",
               [S1, E1, S2, E2, Total, Expected, Got]),
        halt(1)
    ),
    chars_utf8bytes(U1, U1Bytes),
    chars_utf8bytes(U2, U2Bytes),
    (   ( contains(OutBytes, U1Bytes), contains(OutBytes, U2Bytes) )
    ->  true
    ;   format("[KO] an address went missing: ~d-~d / ~d-~d~n", [S1, E1, S2, E2]),
        halt(1)
    ),
    Lower is min(S1, S2),
    length(KeptIn, Lower),
    append(KeptIn, _, Bytes),
    (   append(KeptIn, _, OutBytes)
    ->  true
    ;   format("[KO] the bytes before ~d moved: ~d-~d / ~d-~d~n",
               [Lower, S1, E1, S2, E2]),
        halt(1)
    ).

separated(S1, E1, S2, E2) :-
    (   E1 =< S2
    ->  true
    ;   E2 =< S1
    ).

answer(Text, Facets, Out) :-
    (   text_with_whole_addresses(Text, Facets, Out)
    ->  true
    ;   format("[KO] no answer for ~q with ~q~n", [Text, Facets]),
        halt(1)
    ),
    law_encoder_grouped(Text),
    law_no_replacement_char(Text, Facets, Out).

%% law_encoder_grouped(+Text)
%
% The assumption F7 rests on, checked instead of trusted. facet_grouped/1 is
% the proofs' own relation, read out of proofs/kernel/facets.pl and run here as
% an oracle: it says a byte list begins at a character boundary and opens no
% continuation byte it did not lead. The proofs show the module preserves that
% property; what they cannot show is that chars_utf8bytes/2 establishes it in
% the first place, because the encoder is a builtin outside anything LPTP
% reads. So it is asserted of every text this sweep generates.
law_encoder_grouped(Text) :-
    chars_utf8bytes(Text, Bytes),
    (   user:facet_grouped(Bytes)
    ->  bump(encoder_grouped)
    ;   format("[KO] the encoder produced bytes that begin mid-character~n  ~q~n",
               [Bytes]),
        halt(1)
    ).

%% law_no_replacement_char(+Text, +Facets, +Out)
%
% U+FFFD is what decoding leaves behind where the bytes were not a character,
% and it is how the byte-splitting bug showed itself: the text came back with
% EF BF BD in place of the half character the splice had made. A post may only
% carry one out if it carried one in.
law_no_replacement_char(Text, Facets, Out) :-
    bump(no_damage),
    (   contains_replacement_char(Out),
        \+ contains_replacement_char(Text)
    ->  format("[KO] a replacement character appeared where the text had none~n  in  ~q~n  out ~q~n  facets ~q~n",
               [Text, Out, Facets]),
        halt(1)
    ;   true
    ).

contains_replacement_char(Chars) :-
    char_code(Char, 0xFFFD),
    member(Char, Chars).

%% ---- the enumeration ----

:- dynamic(tally/2).

bump(Key) :-
    (   retract(tally(Key, N))
    ->  M is N + 1
    ;   M = 1
    ),
    assertz(tally(Key, M)).

count(Key, N) :-
    (   tally(Key, N)
    ->  true
    ;   N = 0
    ).

case_none(Text) :-
    answer(Text, [], Bare),
    law_identity(no_facets_bare, Text, Bare),
    bump(none),
    answer(Text, list([]), Wrapped),
    law_identity(no_facets_wrapped, Text, Wrapped),
    bump(none).

case_mention(Text, Total) :-
    between(0, Total, Start),
    between(Start, Total, End),
    mention_facet(Start, End, Facet),
    answer(Text, list([Facet]), Out),
    law_identity(mention, Text, Out),
    bump(mention).

% One link facet, over every range including inverted, overlong, empty and
% character-splitting ones.
case_one(Text, Total) :-
    Hi is Total + 1,
    between(0, Hi, Start),
    between(0, Hi, End),
    uri_choice(Uri),
    link_facet(Start, End, Uri, Facet),
    answer(Text, list([Facet]), Out),
    chars_utf8bytes(Text, Bytes),
    (   usable(Start, End, Bytes)
    ->  law_one_splice(one, Text, Start, End, Uri, Out),
        bump(one_applied)
    ;   law_identity(one_refused, Text, Out),
        bump(one_refused)
    ).

% Two link facets, over every pair of ranges in and just past the text.
case_two(Text, Total) :-
    Hi is Total + 1,
    between(0, Hi, S1),
    between(0, Hi, E1),
    between(0, Hi, S2),
    between(0, Hi, E2),
    uri_choice(U1),
    U2 = "U",
    link_facet(S1, E1, U1, F1),
    link_facet(S2, E2, U2, F2),
    answer(Text, list([F1, F2]), Out),
    chars_utf8bytes(Text, Bytes),
    (   ( usable(S1, E1, Bytes), usable(S2, E2, Bytes) )
    ->  (   separated(S1, E1, S2, E2)
        ->  law_two_separated(Text, S1, E1, U1, S2, E2, U2, Out),
            bump(two_separated)
        ;   law_one_of_two(Text, S1, E1, U1, S2, E2, U2, Out),
            bump(two_conflicting)
        )
    ;   usable(S1, E1, Bytes)
    ->  law_one_splice(two_first_only, Text, S1, E1, U1, Out),
        bump(two_one_usable)
    ;   usable(S2, E2, Bytes)
    ->  law_one_splice(two_second_only, Text, S2, E2, U2, Out),
        bump(two_one_usable)
    ;   law_identity(two_refused, Text, Out),
        bump(two_refused)
    ).

sweep(Max) :-
    (   text_upto(Max, Text),
        chars_utf8bytes(Text, Bytes),
        length(Bytes, Total),
        bump(texts),
        (   case_none(Text)
        ;   case_mention(Text, Total)
        ;   case_one(Text, Total)
        ;   case_two(Text, Total)
        ),
        fail
    ;   true
    ).

max_chars(3).

% The other half of F7's hypothesis: the uri spliced in must itself begin at a
% character boundary. These are ASCII, so this passes trivially -- it is here
% so that it stops passing if the corpus ever grows a uri that does not.
forall_uri_grouped :-
    findall(Uri, uri_choice(Uri), Uris),
    maplist(law_encoder_grouped, Uris).

% One quad, because the sweep counts by asserting as it goes: asking it
% twice would count everything twice.
%
% The numbers are pinned rather than printed. The form this replaced
% computed the same counts, printed them and halted 0, so a law that
% stopped holding for some text left its case uncounted and said
% nothing: the total it printed was never compared with anything. A
% count that moves now rejects the quad, and whoever changed the laws or
% the corpus reads the new numbers and says which it is.
% The path is relative to tests/, because the quad is asked from
% tests/quads.pl and consult/1 resolves against the file that calls it.
?- consult('../proofs/kernel/facets'),
   forall_uri_grouped,
   max_chars(Max),
   sweep(Max),
   count(texts, Texts),
   count(none, None),
   count(mention, Mentions),
   count(one_applied, OneApplied),
   count(one_refused, OneRefused),
   count(two_separated, TwoSeparated),
   count(two_conflicting, TwoConflicting),
   count(two_one_usable, TwoOneUsable),
   count(two_refused, TwoRefused),
   count(encoder_grouped, EncoderGrouped),
   count(no_damage, NoDamage),
   Total is None + Mentions + OneApplied + OneRefused + TwoSeparated
            + TwoConflicting + TwoOneUsable + TwoRefused.
   Max = 3, Texts = 15, None = 30, Mentions = 197,
   OneApplied = 124, OneRefused = 826,
   TwoSeparated = 176, TwoConflicting = 476,
   TwoOneUsable = 8276, TwoRefused = 29006,
   EncoderGrouped = 39113, NoDamage = 39111, Total = 39111.

run_test :-
    run_quads("tests/facet_laws_enumeration_test.pl", facet_laws_enumeration_test).

:- initialization(run_test).

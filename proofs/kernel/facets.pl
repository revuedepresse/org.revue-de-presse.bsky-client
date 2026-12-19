/* LPTP mirror of the facet substitution, src/facet_text.pl.

   This file is PLAIN Prolog with no directives, because LPTP's gnd__compile/1
   reads it and derives the completion and induction axioms the proofs in
   facets.pr rest on. It is not loaded by the worker and never will be: the
   shipped module is written with findall/3, clpz constraints and
   chars_utf8bytes/2, none of which LPTP can see through.

   The transcription is the weak point of the whole arrangement and is named
   as such in proofs/obligations.tsv (row P4, which these rows cite as P1-P3
   do): nothing mechanical says this file still agrees with src/facet_text.pl.

   ENCODINGS

   1. BYTES ARE AN OPAQUE LIST. The shipped predicate converts text to UTF-8
      with chars_utf8bytes/2, substitutes, and converts back. Nothing here
      says what a byte is, and no law below depends on it: the laws are about
      splicing one list into another, and they hold of the byte list whatever
      the encoding maps it to. That the conversion round-trips is a property
      of the library and is NOT proven here -- it is written in
      proofs/README.md, under what is wanted and not proven, where no tool can
      read it as a guarantee.

   2. OFFSETS ARE PEANO NUMERALS: 0, s(0), s(s(0)), ... in place of the
      integers the facet carries, exactly as planner.pl encodes the budget.
      The shipped guard is what makes this faithful: describes_text/3 admits
      only 0 #=< Start #=< End #=< Total, so no negative offset and no offset
      past the end of the text ever reaches a substitution, and a natural
      number is what is left.

   3. A REPLACEMENT CARRIES ITS LENGTH, NOT ITS END. The shipped code computes
      `Length is End - Start` inside apply_replacement/3; the subtraction is
      done here by carrying r(Start, Length, Uri). Guarded by the same
      Start #=< End, so the length is a natural number -- which is the whole
      content of that subtraction.

   4. findall/3 IS UNFOLDED TO RECURSION. The shipped predicate collects the
      replacements with findall/3 and then applies them; k_apply_each/3 is
      the applying half, over the list the collecting half produced. No law
      below is about the collecting half, so nothing here claims the
      collection is complete -- that remains with the bridge test.

   5. THE ORDERING IS A PRECONDITION, NOT A STEP. by_descending_start/2 is not
      mirrored. What the proofs use instead is k_starts_at_least/2, the
      property the ordering exists to establish, so the laws say what holds
      of a correctly ordered list rather than re-deriving the sort. The sort
      itself is an open row.
*/

/* append/3. */
k_append([], Ys, Ys).
k_append([X|Xs], Ys, [X|Zs]) :-
    k_append(Xs, Ys, Zs).

/* k_split(N, Xs, Prefix, Rest): Prefix is the first N elements of Xs and Rest
   is what follows. The shipped code says this with length/2 and append/3 --
   `length(Prefix, Start), append(Prefix, Rest, Bytes)` -- which is the same
   relation written with the length separated out. */
k_split(0, Xs, [], Xs).
k_split(s(N), [X|Xs], [X|Ps], Rest) :-
    k_split(N, Xs, Ps, Rest).

/* N =< M on Peano numerals. */
k_le(0, 0).
k_le(0, s(_M)).
k_le(s(N), s(M)) :-
    k_le(N, M).

/* One substitution: the Uri replaces the Length elements that begin after
   Start. apply_replacement/3, with the subtraction already done. */
k_splice(N, L, Uri, Bytes, Replaced) :-
    k_split(N, Bytes, Prefix, Rest),
    k_split(L, Rest, Cut, Suffix),
    k_list(Cut),
    k_append(Prefix, Uri, Head),
    k_append(Head, Suffix, Replaced).

/* A whole pass, head first. apply_each/3. */
k_apply_each([], Bytes, Bytes).
k_apply_each([r(N, L, Uri)|Rest], Bytes, Replaced) :-
    k_splice(N, L, Uri, Bytes, Once),
    k_apply_each(Rest, Once, Replaced).

/* k_starts_at_least(Rs, M): every replacement in Rs begins at or after M.
   This is what applying the facets from the last to the first establishes,
   and it is the precondition of the law that the bytes below M survive. */
k_starts_at_least([], _M).
k_starts_at_least([r(N, _L, _Uri)|Rest], M) :-
    k_le(M, N),
    k_starts_at_least(Rest, M).

/* A proper list, so that a cut-out piece can be spoken about. */
k_list([]).
k_list([_X|Xs]) :-
    k_list(Xs).

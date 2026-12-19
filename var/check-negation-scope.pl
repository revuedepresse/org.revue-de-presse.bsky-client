:- use_module(library(lists)).
:- use_module(library(format)).
:- use_module(library(os)).

/**
Refuses a projected fragment in which a negated goal carries a variable
occurring nowhere else in its clause.

LPTP's compiler hoists such a variable to an existential OUTSIDE the
negation, so `\+ A = expanded(_)` is read as `ex v: A <> expanded(v)` --
satisfiable for A = expanded(1) by choosing v = 2 -- where the clause
means `fails (ex v: A = expanded(v))`. The reading is strictly weaker than
the code, which is the one direction a projection must never take: it
would let a proof claim something the running program does not do. The
same swap applies to a defined predicate, `\+ p(A, _)`, not only to
unification.

Run over the projected fragment, before it becomes a mirror.
*/

% The path arrives in NEGATION_SCOPE_FILE: this Scryer build exposes no
% argv, and getenv/2 is what the rest of the tooling would reach for.
main :-
    getenv("NEGATION_SCOPE_FILE", Chars),
    atom_chars(File, Chars),
    open(File, read, Stream),
    check_stream(Stream, File, 0, Bad),
    close(Stream),
    report(Bad, File).

report(0, File) :-
    format("check-negation-scope: ~w clean~n", [File]).
report(N, _) :-
    0 < N,
    format("check-negation-scope: ~d unscoped negation(s); see above~n", [N]),
    halt(1).

check_stream(Stream, File, Acc, Bad) :-
    read_term(Stream, Term, []),
    check_term(Term, Stream, File, Acc, Bad).

check_term(end_of_file, _, _, Acc, Acc).
check_term(Term, Stream, File, Acc, Bad) :-
    \+ Term = end_of_file,
    clause_parts(Term, Head, Body),
    negated_goals(Body, Negated),
    positive_goals(Body, Positive),
    term_variables(Head-Positive, Safe),
    unscoped(Negated, Safe, Offences),
    announce(Offences, Head, File),
    length(Offences, N),
    Next is Acc + N,
    check_stream(Stream, File, Next, Bad).

clause_parts((H :- B), H, B).
clause_parts(H, H, true) :-
    \+ H = (_ :- _).

negated_goals((A, B), Gs) :-
    negated_goals(A, As),
    negated_goals(B, Bs),
    append(As, Bs, Gs).
negated_goals(\+ G, [G]).
negated_goals(G, []) :-
    \+ G = (_, _),
    \+ G = (\+ _).

positive_goals((A, B), Gs) :-
    positive_goals(A, As),
    positive_goals(B, Bs),
    append(As, Bs, Gs).
positive_goals(\+ _, []).
positive_goals(G, [G]) :-
    \+ G = (_, _),
    \+ G = (\+ _).

unscoped([], _, []).
unscoped([G|Gs], Safe, Offences) :-
    term_variables(G, Vs),
    exclude_shared(Vs, Safe, Loose),
    unscoped(Gs, Safe, Rest),
    tagged(Loose, G, Rest, Offences).

tagged([], _, Rest, Rest).
tagged([V|Vs], G, Rest, [G|Rest]) :-
    \+ [V|Vs] = [].

exclude_shared([], _, []).
exclude_shared([V|Vs], Safe, Loose) :-
    exclude_shared(Vs, Safe, Rest),
    keep_unshared(V, Safe, Rest, Loose).

keep_unshared(V, Safe, Rest, Rest) :-
    memberchk_eq(V, Safe).
keep_unshared(V, Safe, Rest, [V|Rest]) :-
    \+ memberchk_eq(V, Safe).

memberchk_eq(V, [X|_]) :- V == X.
memberchk_eq(V, [X|Xs]) :- V \== X, memberchk_eq(V, Xs).

announce([], _, _).
announce([G|Gs], Head, File) :-
    functor(Head, Name, Arity),
    format("check-negation-scope: ~w: ~w/~w negates a goal with a variable bound nowhere else:~n    \\+ ~q~n",
           [File, Name, Arity, G]),
    announce(Gs, Head, File).

:- initialization(main).

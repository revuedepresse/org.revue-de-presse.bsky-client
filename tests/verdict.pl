:- module(verdict, [
    check/2,
    check_eq/3,
    check_sub/3,
    sub_chars/2
]).

/**
The verdicts a test prints, in one place.

Every test here printed its own `[ok, …]` and `[ko, …]` lines and
re-invented the comparisons that produce them. `check(A == B, Label)`
is the mistake that invites: it hands check/2 the term `A == B`, which
matches neither verdict, so the test says nothing and passes.
*/

:- use_module(library(format)).
:- use_module(library(lists)).

%% check(+Boolean, +Label)
%
% `Boolean` is `true` or `false` -- a comparison belongs in check_eq/3.
check(Outcome, Label) :-
    once(reported(Outcome, Label)).

reported(true, Label) :-
    format("[OK] ~q~n", [Label]).
reported(false, Label) :-
    format("[KO] ~q~n", [Label]).

%% check_eq(+Actual, +Expected, +Label)
%
% Two clauses, so a mismatch says what it got.
check_eq(Actual, Expected, Label) :-
    once(compared(Actual, Expected, Label)).

compared(Actual, Actual, Label) :-
    check(true, Label).
compared(Actual, Expected, Label) :-
    Actual \== Expected,
    check(false, mismatch(Label, got(Actual), expected(Expected))).

%% check_sub(+Haystack, +Needle, +Label)
check_sub(Haystack, Needle, Label) :-
    once(contained(Haystack, Needle, Label)).

contained(Haystack, Needle, Label) :-
    sub_chars(Haystack, Needle),
    check(true, Label).
contained(Haystack, Needle, Label) :-
    \+ sub_chars(Haystack, Needle),
    check(false, missing(Label, Needle)).

%% sub_chars(+Haystack, +Needle)
sub_chars(Haystack, Needle) :-
    once(( append(_, Tail, Haystack), append(Needle, _, Tail) )).

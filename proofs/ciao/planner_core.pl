% GENERATED from src/link_expansion.pl by var/project-planner-ciao.sh.
% Do not edit. `make ciao-analyse` refuses to run if this has drifted.
%
% The entry assertions state the modes the worker actually calls these in.
% Without them CiaoPP must assume any argument may be unbound, where the
% predicates genuinely can fail, and proves almost nothing.
:- module(planner_core, [
    expansion_decisions/4, plan_of/2, budget_left/3, refusal_status/2,
    answer_of_outcome/2, answer_of_status/2, resolved_or_same/3,
    known_answer/3, known_decision/3, spend/4
  ], [assertions, nativeprops, regtypes]).

:- use_module(library(lists)).

% compare/3 is total and deterministic on any two terms by the standard.
% CiaoPP has no property for it, so without this the dispatch below inherits
% a possibly_fails it cannot discharge.
:- trust comp compare(O, A, B) : ( term(O), term(A), term(B) ) + ( not_fails, is_det ).

:- entry known_decision(A, U, D) : ( ground(A), ground(U), var(D) ).
:- entry known_decision_(T, A, U, D) : ( ground(T), ground(A), ground(U), var(D) ).
:- entry spend(B, U, D, L) : ( int(B), ground(U), var(D), var(L) ).
:- entry budget_left(A, S, L) : ( int(A), int(S), var(L) ).
:- entry refusal_status(C, S) : ( int(C), var(S) ).
:- entry resolved_or_same(E, U, O) : ( ground(E), ground(U), var(O) ).
:- entry answer_of_status(S, A) : ( ground(S), var(A) ).
:- entry answer_of_outcome(O, A) : ( ground(O), var(A) ).
:- entry known_answer(U, K, R) : ( ground(U), ground(K), var(R) ).
:- entry expansion_decisions(Us, K, B, Ds) : ( ground(Us), ground(K), int(B), var(Ds) ).
:- entry plan_of(Ds, P) : ( ground(Ds), var(P) ).
:- entry decision(R, U, B, D, L) : ( ground(R), ground(U), int(B), var(D), var(L) ).

expansion_decisions([], _, _, []).
expansion_decisions([Url|Urls], Known, Budget, [Decision|Decisions]) :-
    known_answer(Url, Known, Result),
    decision(Result, Url, Budget, Decision, Left),
    expansion_decisions(Urls, Known, Left, Decisions).

known_answer(_, [], unknown).
known_answer(Url, [Url-Answer|_Pairs], answer(Answer)).
known_answer(Url, [Known-_Answer|Pairs], Result) :-
    \+ Url = Known,
    known_answer(Url, Pairs, Result).

decision(answer(Answer), Url, Budget, Decision, Budget) :-
    known_decision(Answer, Url, Decision).
decision(unknown, Url, Budget, Decision, Left) :-
    spend(Budget, Url, Decision, Left).

known_decision(Answer, Url, Decision) :-
    functor(Answer, Name, Arity),
    known_decision_(Name/Arity, Answer, Url, Decision).

known_decision_(expanded/1, Answer, Url, Decision) :-
    substitution(Answer, Url, Decision).
known_decision_(Tag, Answer, Url, leave(Url, Answer)) :-
    \+ Tag = expanded/1.

substitution(expanded(Expanded), Url, substitute(Url, Expanded)).

spend(Budget, Url, note(Url), 0) :-
    Budget =< 0.
spend(Budget, Url, ask(Url), Left) :-
    0 < Budget,
    Left is Budget - 1.

plan_of([], plan(substitutions([]), ask([]), note([]))).
plan_of([Decision|Decisions], Plan) :-
    plan_of(Decisions, Rest),
    plan_with(Decision, Rest, Plan).

plan_with(substitute(Url, Expanded),
          plan(substitutions(Pairs), Ask, Note),
          plan(substitutions([Url-Expanded|Pairs]), Ask, Note)).
plan_with(leave(_, _), Plan, Plan).
plan_with(ask(Url),
          plan(Pairs, ask(Ask), Note),
          plan(Pairs, ask([Url|Ask]), Note)).
plan_with(note(Url),
          plan(Pairs, Ask, note(Note)),
          plan(Pairs, Ask, note([Url|Note]))).

budget_left(Allowance, Spent, Left) :-
    compare(Ord, Allowance, Spent),
    budget_left_(Ord, Allowance, Spent, Left).

budget_left_(<, _Allowance, _Spent, 0).
budget_left_(=, _Allowance, _Spent, 0).
budget_left_(>, Allowance, Spent, Left) :-
    Left is Allowance - Spent.

resolved_or_same(Url, Url, unavailable(no_destination_in_page)).
resolved_or_same(Expanded, Url, resolved(Expanded)) :-
    \+ Expanded = Url.

refusal_status(Code, "dead") :-
    dead_code(Code).
refusal_status(Code, "blocked") :-
    \+ dead_code(Code).

dead_code(404).
dead_code(410).

answer_of_outcome(resolved(Expanded), expanded(Expanded)).
answer_of_outcome(refused(Code), Answer) :-
    refusal_status(Code, Status),
    answer_of_status(Status, Answer).
answer_of_outcome(unavailable(_), pending).

answer_of_status(Status, Answer) :-
    known_statuses(Statuses),
    answer_of_status_(Statuses, Status, Answer).

known_statuses(["dead"-dead, "blocked"-blocked, "pending"-pending]).

answer_of_status_([], _, pending).
answer_of_status_([Wanted-Answer|_Pairs], Wanted, Answer).
answer_of_status_([Status-_Answer|Pairs], Wanted, Found) :-
    \+ Status = Wanted,
    answer_of_status_(Pairs, Wanted, Found).

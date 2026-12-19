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

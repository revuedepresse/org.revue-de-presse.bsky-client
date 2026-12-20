% Quad-based tests: a test is the toplevel text itself, a query and the
% answer it is expected to give, read back out of the file it sits in.
%
% The comparison logic here -- check_qu_ad/2, unconj//1, contains/2,
% n_answers/4 and the reading of terms with their variable names -- is
% adapted from Scryer Prolog's own src/lib/numerics/quadtests.pl, by
% Mark Thom and contributors, BSD 3-Clause. Three things are different,
% each of which stopped the original being usable here:
%
%   1. It is a module with imports that resolve. The original has no
%      module declaration and imports its siblings bare, so
%      library(numerics/quadtests) cannot be loaded at all.
%   2. A solitary binding -- `E = error_not_enough_segments.` -- counts
%      as an answer description. The original's term_type/2 admits only
%      a conjunction, an alternation, `true` or `false`, so a lone
%      binding is taken for a predicate clause, filtered out, and its
%      query left unpaired. Most of what this suite asserts has that
%      shape.
%   3. The result is a term, not a side effect. The original's
%      maplist/3 fails on the first quad that does not hold, so there is
%      no report, no count, and nothing to say which quad broke -- and a
%      failed goal under `-g halt` exits 0, which would make a red suite
%      look green.

:- module(quads, [
    evaluated_quads/3,
    quads_in/2,
    run_quads/2
]).

:- use_module(library(dcgs)).
:- use_module(library(error)).
:- use_module(library(format)).
:- use_module(library(iso_ext)).
:- use_module(library(lists)).

:- dynamic('$anstack'/1).

%% run_quads(+File, +Module)
%
% Read the quads of `File`, check each against the program as it now
% stands, and print a verdict a line at a time. Halts with status 1 if
% any quad was rejected; returns otherwise.
%
% `Module` is the module the queries are asked in -- the test's own, so
% that a goal written plainly resolves against what that file imports
% rather than against what this one happens to. A query qualified by
% hand, `handle:is_valid_handle(...)`, goes where it says regardless.
run_quads(File, Module) :-
    quads_in(File, Quads),
    evaluated_quads(Quads, Module, evaluation(passed(Passed), rejected(Rejected))),
    maplist(report_quad(ok, Module), Passed),
    maplist(report_quad(ko, Module), Rejected),
    length(Passed, Held),
    length(Rejected, Broke),
    once(quads_verdict(Broke, Held, File)).

% double_quotes(true) so a query over text reads as the text it was
% written as, rather than as a list of one-character atoms.
report_quad(ok, _Module, shown(Query, Names)) :-
    format("[OK] ", []),
    write_term(Query, [quoted(true), double_quotes(true), variable_names(Names)]),
    nl.
report_quad(ko, Module, shown(Query, Names)) :-
    format("[KO] quad does not hold: ", []),
    write_term(Query, [quoted(true), double_quotes(true), variable_names(Names)]),
    nl,
    once(rejected_detail(Module, Query, Names)).

% What the query does when it is asked again -- asked again, because
% the verdict run is over and its bindings are gone. A quad that counts
% as it goes counts twice over, which is why the line says `asked
% again` rather than `gave`. Without this a rejection says only which
% quad broke, and `Failures = []` is a poor way to learn what was in
% the list.
rejected_detail(Module, Query, Names) :-
    catch(once(answered(Module, Query, Names)), Error, once(threw_instead(Error))).

answered(Module, Query, Names) :-
    call(Module:Query),
    format("     asked again, it gave ", []),
    write_term(Names, [quoted(true), double_quotes(true)]),
    nl.
answered(Module, Query, _Names) :-
    \+ call(Module:Query),
    format("     asked again, it has no answer~n", []).

threw_instead(Error) :-
    format("     asked again, it threw ~q~n", [Error]).

% Success returns rather than halts: the suite loads every test file
% into one process, so halting on the way out of the first would leave
% the rest unrun while reporting that all was well. A rejected quad
% does halt, with a status, because a goal that merely fails here would
% exit 0 and read as a pass.
quads_verdict(0, Held, File) :-
    format("[OK] ~s: ~d quads hold~n", [File, Held]).
quads_verdict(Broke, _Held, File) :-
    Broke > 0,
    format("[KO] ~s: ~d quad(s) do not hold~n", [File, Broke]),
    halt(1).

%% quads_in(+File, -Quads)
%
% The queries and answer descriptions of `File`, in the order they
% appear, as `Term-VariableNames` pairs. Predicate clauses are left out.
quads_in(File, Quads) :-
    setup_call_cleanup(
        open(File, read, Stream, [type(text)]),
        read_terms(Stream, Terms),
        close(Stream)
    ),
    terms_quads(Terms, Quads).

%% evaluated_quads(+Quads, -Evaluation)
%
% `evaluation(passed(Passed), rejected(Rejected))`, each a list of the
% queries that went that way. This is what the original has no way of
% saying.
% Each quad is asked exactly once. Collecting the passed and the
% rejected with a findall apiece would ask every one of them twice --
% harmless for a quad that only computes, wrong for one that counts as
% it goes, which came out as a sweep reporting three times its cases.
evaluated_quads(Quads, Module, evaluation(passed(Passed), rejected(Rejected))) :-
    once(quad_pairs(Quads, Pairs)),
    maplist(pair_outcome(Module), Pairs, Outcomes),
    findall(Query, member(passed(Query), Outcomes), Passed),
    findall(Query, member(rejected(Query), Outcomes), Rejected).

% A query and the answer description under it. An odd one out is a
% query whose answer description was taken for a clause, which is worth
% saying out loud rather than quietly checking one quad fewer.
quad_pairs([Query, Answer|Rest], [Query-Answer|Pairs]) :-
    quad_pairs(Rest, Pairs).
quad_pairs([], []).
quad_pairs([(?- Goal)-_], _) :-
    throw(query_without_an_answer_description(Goal)).

pair_outcome(Module, Query-Answer, Outcome) :-
    once(shown_query(Query, Shown)),
    % findall/3 rather than a conditional: it asks the quad once and
    % leaves a term saying how it went.
    findall(held, checked(Query, Answer, Module), Held),
    once(outcome_of(Held, Shown, Outcome)).

outcome_of([held|_Rest], Shown, passed(Shown)).
outcome_of([], Shown, rejected(Shown)).

% The query as it was written, not as it ended up: checking it leaves
% its variables bound, and a query that walks a fixture would otherwise
% report itself with the whole fixture inside it. The names are copied
% along with the goal so the report can call the variables what the
% file calls them.
shown_query((?- Goal)-VarNames, shown(Shown, Names)) :-
    copy_term(Goal-VarNames, Shown-Names).

% A quad that throws has not held. The original lets the error out,
% which ends the whole check at the first one.
checked(Query, Answer, Module) :-
    catch(check_qu_ad(Query, Answer, Module), _Error, false).

read_terms(Stream, Terms) :-
    read_terms_(Stream, [], Terms).

read_terms_(Stream, Terms0, Terms) :-
    read_term(Stream, Term, [variable_names(VarNames)]),
    once(read_terms_on(Term, VarNames, Stream, Terms0, Terms)).

read_terms_on(end_of_file, _VarNames, _Stream, Terms0, Terms) :-
    reverse(Terms0, Terms).
read_terms_on(Term, VarNames, Stream, Terms0, Terms) :-
    Term \== end_of_file,
    read_terms_(Stream, [Term-VarNames|Terms0], Terms).

terms_quads([Term|Terms], Quads) :-
    once(term_type(Term, Type)),
    once(quads_of_type(Type, Term, Terms, Quads)).
terms_quads([], []).

quads_of_type(clause, _Term, Terms, Quads) :-
    terms_quads(Terms, Quads).
quads_of_type(Type, Term, Terms, [Term|Quads]) :-
    Type \== clause,
    terms_quads(Terms, Quads).

% What a term read out of the file is. The `=`/2 case is the addition:
% an answer that binds one variable is the commonest shape there is.
term_type(Term-_VarNames, Type) :-
    once(shape_type(Term, Type)).

shape_type((?- _), query).
shape_type((_, _), answer_description).
shape_type((_ ; _), answer_description).
shape_type((_ = _), answer_description).
shape_type(true, answer_description).
shape_type(false, answer_description).
shape_type(_Other, clause).

% Everything below is upstream's, less its printing.
check_qu_ad(Q-QVN, A-AVN, Module) :-
    Q = ?-(G),
    once(checked_against(A, G, QVN, AVN, Module)).

checked_against(A, G, _QVN, _AVN, Module) :-
    A == true,
    call(Module:G).
checked_against(A, G, _QVN, _AVN, Module) :-
    A == false,
    \+ call(Module:G).
checked_against(A, G, QVN, AVN, Module) :-
    A \== true,
    A \== false,
    phrase(unconj(A), As),
    length(As, N),
    n_answers(N, Module:A, AVN, ADs),
    n_answers(N, Module:G, QVN, Answers),
    maplist(contains, ADs, Answers).
checked_against(A, G, QVN, AVN, Module) :-
    A \== true,
    A \== false,
    \+ phrase(unconj(A), _As),
    call(Module:G),
    call(Module:A),
    bindings_agree(AVN, QVN).

% The query's variables and the answer description's are different
% variables that happen to share names, so the two are compared name by
% name. Upstream compares the variable-name lists themselves with
% ==/2, which asks for more and checks less: a query that mentions a
% variable the answer does not -- `?- catch(f(_Subject), E, true).` --
% can never agree, while two lists that do match say nothing about what
% the variables were bound to.
bindings_agree(AVN, QVN) :-
    maplist(binding_in(QVN), AVN).

binding_in(QVN, Name=Value) :-
    memberchk(Name=Bound, QVN),
    Bound == Value.

% Answer-description AD (qua set-of-bindings) contains Answer.
contains(AD, Answer) :-
    append(Answer, _, AD).

% Unravel the nested (;)/1 applications of multiple-AD structures. An
% alternation has to end in `...`, or it is not read as one at all.
unconj(Conj) --> { Conj = (Elt ; Conj_) },
                 [Elt],
                 unconj(Conj_).
unconj(...) --> [].

empty_anstack :-
    (   retract('$anstack'(_)), fail
    ;   asserta('$anstack'([]))
    ).

push(VN) :-
    retract('$anstack'(As)),
    asserta('$anstack'([VN|As])).

backtrack(N) :-
    '$anstack'(Ans),
    length(Ans, N).

n_answers(N, G, VN, ADs) :-
    must_be(integer, N),
    once(answers_of(N, G, VN, ADs)).

answers_of(N, G, VN, ADs) :-
    N > 0,
    n_answers_(N, G, VN, ADs).
answers_of(N, _G, _VN, _ADs) :-
    N =< 0,
    domain_error(not_less_than_zero, N, n_answers/4).

n_answers_(N, G, VN, ADs) :-
    empty_anstack,
    call(G), push(VN),
    backtrack(N),
    !,
    retract('$anstack'(As)),
    reverse(As, ADs).

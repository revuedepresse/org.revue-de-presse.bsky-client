% Translate Ciao assertions into LPTP lemma statements.
%
% Implements the schemes of "Towards Relating Ciao Assertions and LPTP
% Theorems" (Perez, Lopez-Garcia, Morales, Hermenegildo, Mesnard; ICLP 2026,
% EPTCS 450, pp. 223-235), for the fragment the paper makes explicit:
%
%   success  p(X..) : Pre => Post      (its Eq. 2)
%   comp     p(X..) : Pre +  terminates|not_fails   (its Eq. 3, Table 4)
%   pred     p(X..) : Pre => Post + Comp             (its Eq. 5)
%
% Reads assertions from the file named by ASSERTIONS_FILE and writes LPTP
% lemma statements to standard output. Variable names are taken from the
% source text, as LPTP requires its step variables to match the clause's own
% names, lowercased.
%
% Properties outside Table 4 are reported rather than guessed at: the paper
% leaves the general Comp rendering open, and inventing one here would put a
% formula in a proof file that no published scheme backs.

:- module(assertion_to_lptp, [translate_file/1, main/0]).

:- use_module(library(lists)).
:- use_module(library(charsio)).
:- use_module(library(os)).
:- use_module(library(format)).

% Ciao's assertion operators, at priorities that give the intended parse:
% ':' binds tighter than '=>', and '+' tighter than both, so
% `p(X) : Pre => Post + Comp` reads as `(p(X):Pre) => (Post+Comp)`.
:- op(1150, fx, [pred, success, comp, calls, entry]).
:- op(900, xfx, =>).
:- op(600, xfy, :).

main :-
    getenv("ASSERTIONS_FILE", File),
    translate_file(File).

translate_file(File) :-
    declare_assertion_ops,
    open(File, read, Stream, [type(text)]),
    read_assertions(Stream, Assertions),
    close(Stream),
    collect_modes(Assertions, Modes),
    emit_header,
    emit_all(Assertions, Modes).

% The directives above fix the parse of this file; read_term/3 consults the
% table in force when it runs, so the same operators are declared again here.
declare_assertion_ops :-
    op(1150, fx, [pred, success, comp, calls, entry]),
    op(900, xfx, =>),
    op(600, xfy, :).

% ── reading ──────────────────────────────────────────────────────────────

read_assertions(Stream, Assertions) :-
    read_term(Stream, Term, [variable_names(Names)]),
    read_assertions_(Term, Names, Stream, Assertions).

read_assertions_(end_of_file, _Names, _Stream, []).
read_assertions_(Term, Names, Stream, [assertion(Term, Names)|Rest]) :-
    \+ Term = end_of_file,
    read_assertions(Stream, Rest).

% ── modes, read out of the entry assertions ──────────────────────────────
%
% An argument the worker passes unbound is an output. The paper's not_fails
% scheme quantifies outputs existentially and everything else universally,
% so the translation needs to know which is which; `var(V)` in an entry is
% where that is already written down.

collect_modes([], []).
collect_modes([assertion(Term, Names)|Rest], [mode(Name, Arity, Outs)|Modes]) :-
    entry_assertion(Term, Head, Body),
    functor(Head, Name, Arity),
    Head =.. [_|Args],
    var_marked_args(Args, Body, Names, Outs),
    collect_modes(Rest, Modes).
collect_modes([assertion(Term, _Names)|Rest], Modes) :-
    \+ entry_assertion(Term, _, _),
    collect_modes(Rest, Modes).

entry_assertion((:- entry Head : Body), Head, Body).

var_marked_args([], _Body, _Names, []).
var_marked_args([Arg|Args], Body, Names, [VarName|Outs]) :-
    conjunct_of(Body, var(Marked)),
    Marked == Arg,
    lptp_var_name(Arg, Names, VarName),
    var_marked_args(Args, Body, Names, Outs).
var_marked_args([Arg|Args], Body, Names, Outs) :-
    \+ ( conjunct_of(Body, var(Marked)), Marked == Arg ),
    var_marked_args(Args, Body, Names, Outs).

% ── the three schemes ────────────────────────────────────────────────────

emit_all([], _Modes).
emit_all([assertion(Term, Names)|Rest], Modes) :-
    emit_one(Term, Names, Modes),
    emit_all(Rest, Modes).

emit_one(Term, _Names, _Modes) :-
    entry_assertion(Term, _, _).
emit_one((:- success Head : Pre => Post), Names, _Modes) :-
    success_lemma(Head, Pre, Post, Names, Text),
    write_lemma(Text).
emit_one((:- comp Head : Body), Names, Modes) :-
    split_comp(Body, Pre, Comp),
    comp_lemma(Head, Pre, Comp, Names, Modes, Text),
    write_lemma(Text).
emit_one((:- pred Head : Pre => Rest), Names, Modes) :-
    split_comp(Rest, Post, Comp),
    success_lemma(Head, Pre, Post, Names, T1),
    write_lemma(T1),
    comp_lemma(Head, Pre, Comp, Names, Modes, T2),
    write_lemma(T2).
emit_one(Term, _Names, _Modes) :-
    \+ entry_assertion(Term, _, _),
    \+ Term = (:- success _ : _ => _),
    \+ Term = (:- comp _ : _),
    \+ Term = (:- pred _ : _ => _),
    untranslatable(Term).

% `: Pre + Comp` parses as `:`(Head, +(Pre, Comp)) at these priorities.
split_comp(Pre + Comp, Pre, Comp).
split_comp(Body, Body, none) :- \+ Body = _ + _.

% Eq. 2, curried as the paper's own worked examples print it:
%   all [args]: succeeds p(args) & Pre => Post
success_lemma(Head, Pre, Post, Names, Text) :-
    functor(Head, Name, _Arity),
    atom_chars(Name, NameChars),
    goal_text(Head, Names, GoalText),
    all_arg_names(Head, Names, AllVars),
    property_text(Pre, Names, PreText),
    property_text(Post, Names, PostText),
    quantifier_text(AllVars, QText),
    post_kind(Post, Kind),
    append_all([":- lemma(", NameChars, ":", Kind, ",\n    ", QText,
                "succeeds ", GoalText, " & ", PreText,
                "\n    => ", PostText, ",\n    []).\n"], Text).

% The paper names its success lemmas after the property proved -- plus:type,
% plus:ground -- which also keeps two success assertions on one predicate from
% colliding, as LPTP rejects a repeated lemma name.
post_kind(ground(_), "ground").
post_kind(Post, "type") :- \+ Post = ground(_).

% Eq. 3 with Table 4's rendering of the single Comp property.
comp_lemma(Head, Pre, terminates, Names, _Modes, Text) :-
    functor(Head, Name, _),
    atom_chars(Name, NameChars),
    goal_text(Head, Names, GoalText),
    all_arg_names(Head, Names, AllVars),
    property_text(Pre, Names, PreText),
    quantifier_text(AllVars, QText),
    append_all([":- lemma(", NameChars, ":termination,\n    ", QText,
                PreText, "\n    => terminates ", GoalText,
                ",\n    []).\n"], Text).
comp_lemma(Head, Pre, not_fails, Names, Modes, Text) :-
    functor(Head, Name, Arity),
    atom_chars(Name, NameChars),
    goal_text(Head, Names, GoalText),
    all_arg_names(Head, Names, AllVars),
    outputs_of(Name, Arity, Modes, Pre, Names, Head, Outs),
    subtract_names(AllVars, Outs, Universals),
    property_text(Pre, Names, PreText),
    quantifier_text(Universals, QText),
    existential_text(Outs, EText),
    append_all([":- lemma(", NameChars, ":not_fails,\n    ", QText,
                PreText, "\n    => (", EText,
                "~ terminates ", GoalText, " \\/ succeeds ", GoalText,
                "),\n    []).\n"], Text).
comp_lemma(_Head, _Pre, none, _Names, _Modes, "") .
comp_lemma(Head, _Pre, Comp, _Names, _Modes, Text) :-
    \+ member(Comp, [terminates, not_fails, none]),
    functor(Head, Name, Arity),
    atom_chars(Name, NameChars),
    number_chars(Arity, ArityChars),
    comp_name(Comp, CompName),
    append_all(["% UNTRANSLATED comp property on ", NameChars, "/", ArityChars,
                ": ", CompName,
                " -- Table 4 of the paper gives no rendering for it.\n"], Text).

comp_name(Comp, Chars) :- atom(Comp), atom_chars(Comp, Chars).
comp_name(Comp, "a compound property") :- \+ atom(Comp).

untranslatable((:- calls Head : _)) :-
    functor(Head, Name, Arity),
    atom_chars(Name, NameChars),
    number_chars(Arity, ArityChars),
    append_all(["% UNTRANSLATED calls assertion on ", NameChars, "/", ArityChars,
                " -- the paper gives no LPTP scheme for calls, and states\n",
                "% such an assertion can never be found true.\n"], Text),
    write_chars(Text).
untranslatable(Term) :-
    \+ Term = (:- calls _ : _),
    true.

% ── rendering properties, per Table 4 ────────────────────────────────────

property_text((A, B), Names, Text) :-
    property_text(A, Names, TA),
    property_text(B, Names, TB),
    append_all([TA, " & ", TB], Text).
property_text(Prop, Names, Text) :-
    \+ Prop = (_, _),
    atomic_property_text(Prop, Names, Text).

% ground(V) -> gr(?v)
atomic_property_text(ground(V), Names, Text) :-
    lptp_var_name(V, Names, Name),
    append_all(["gr(?", Name, ")"], Text).
% a type atom q(V) -> succeeds q(?v)
atomic_property_text(Prop, Names, Text) :-
    \+ Prop = ground(_),
    Prop =.. [Functor|Args],
    \+ Args = [],
    atom_chars(Functor, FunctorChars),
    arg_list_text(Args, Names, ArgsText),
    append_all(["succeeds ", FunctorChars, "(", ArgsText, ")"], Text).

% ── text helpers ─────────────────────────────────────────────────────────

goal_text(Head, Names, Text) :-
    Head =.. [Functor|Args],
    atom_chars(Functor, FunctorChars),
    arg_list_text(Args, Names, ArgsText),
    append_all([FunctorChars, "(", ArgsText, ")"], Text).

arg_list_text([Arg], Names, Text) :-
    lptp_var_name(Arg, Names, Name),
    append_all(["?", Name], Text).
arg_list_text([Arg, Next|Args], Names, Text) :-
    lptp_var_name(Arg, Names, Name),
    arg_list_text([Next|Args], Names, Rest),
    append_all(["?", Name, ",", Rest], Text).

all_arg_names(Head, Names, VarNames) :-
    Head =.. [_|Args],
    arg_names(Args, Names, VarNames).

arg_names([], _Names, []).
arg_names([Arg|Args], Names, [Name|Rest]) :-
    lptp_var_name(Arg, Names, Name),
    arg_names(Args, Names, Rest).

% LPTP variables are the source names, lowercased.
lptp_var_name(Var, Names, Lowered) :-
    name_of_var(Names, Var, Chars),
    maplist(lower_char, Chars, Lowered).

name_of_var([Name = V|_Names], Var, Chars) :-
    V == Var,
    atom_chars(Name, Chars).
name_of_var([_Name = V|Names], Var, Chars) :-
    \+ V == Var,
    name_of_var(Names, Var, Chars).

lower_char(C, L) :-
    char_code(C, Code),
    0'A =< Code, Code =< 0'Z,
    Lowered is Code + 32,
    char_code(L, Lowered).
lower_char(C, C) :-
    char_code(C, Code),
    \+ ( 0'A =< Code, Code =< 0'Z ).

quantifier_text([], "").
quantifier_text([V|Vs], Text) :-
    name_list_text([V|Vs], Inner),
    append_all(["all [", Inner, "]: "], Text).

existential_text([], "").
existential_text([V|Vs], Text) :-
    name_list_text([V|Vs], Inner),
    append_all(["ex ", Inner, ": "], Text).

name_list_text([V], V).
name_list_text([V, W|Vs], Text) :-
    name_list_text([W|Vs], Rest),
    append_all([V, ",", Rest], Text).

% Outputs come from the entry assertion when there is one; otherwise an
% argument no Pre property mentions is taken as an output, which is the rule
% the paper's own not_fails example follows.
outputs_of(Name, Arity, Modes, _Pre, _Names, _Head, Outs) :-
    member(mode(Name, Arity, Outs), Modes).
outputs_of(Name, Arity, Modes, Pre, Names, Head, Outs) :-
    \+ member(mode(Name, Arity, _), Modes),
    all_arg_names(Head, Names, AllVars),
    Head =.. [_|Args],
    unmentioned_args(Args, Pre, Names, AllVars, Outs).

unmentioned_args([], _Pre, _Names, _All, []).
unmentioned_args([Arg|Args], Pre, Names, All, [Name|Outs]) :-
    \+ mentions_var(Pre, Arg),
    lptp_var_name(Arg, Names, Name),
    unmentioned_args(Args, Pre, Names, All, Outs).
unmentioned_args([Arg|Args], Pre, Names, All, Outs) :-
    mentions_var(Pre, Arg),
    unmentioned_args(Args, Pre, Names, All, Outs).

mentions_var(Pre, Var) :-
    conjunct_of(Pre, Prop),
    Prop =.. [_|Args],
    member(A, Args),
    A == Var.

conjunct_of((A, _B), C) :- conjunct_of(A, C).
conjunct_of((_A, B), C) :- conjunct_of(B, C).
conjunct_of(P, P) :- \+ P = (_, _).

subtract_names([], _Remove, []).
subtract_names([N|Ns], Remove, Out) :-
    member(M, Remove), M == N,
    subtract_names(Ns, Remove, Out).
subtract_names([N|Ns], Remove, [N|Out]) :-
    \+ ( member(M, Remove), M == N ),
    subtract_names(Ns, Remove, Out).

append_all(Lists, Flat) :- foldl_append(Lists, [], Flat).

foldl_append([], Acc, Acc).
foldl_append([L|Ls], Acc, Out) :-
    append(Acc, L, Acc1),
    foldl_append(Ls, Acc1, Out).

emit_header :-
    write_chars("% GENERATED from Ciao assertions by var/assertion-to-lptp.pl.\n"),
    write_chars("% Scheme: arXiv:2607.20249, Eq. 2 (success), Eq. 3 and Table 4 (comp).\n\n").

write_lemma("").
write_lemma(Text) :- \+ Text = "", write_chars(Text), write_chars("\n").

write_chars([]).
write_chars([C|Cs]) :- put_char(C), write_chars(Cs).

:- initialization(main).

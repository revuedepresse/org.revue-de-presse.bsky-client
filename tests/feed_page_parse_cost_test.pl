:- module(feed_page_parse_cost_test, [run_test/0]).

:- use_module(library(dcgs)).
:- use_module(library(format)).
:- use_module(library(iso_ext)).
:- use_module(library(lists)).
:- use_module(library(serialization/json)).

/*
Reading a feed page costs work in proportion to the page's size, not to
how deeply it nests.

A page from the appview nests: a post holds an author, the author a
status, the status a record, the record an embed, the embed external
media, the media a blob reference. Every one of those objects has members
after the nested one. `library(serialization/json)` used to try the
shortest member list first while parsing, so a member that turned out not
to be the last was parsed once, rejected when the closing brace was not
there, and parsed again -- and the repetition compounded with each level,
making a page exponential in its depth rather than linear in its length.

Measured on a live page of fifteen posts, that cost 13.9 seconds of CPU
for 51 KB; three worker runs were killed at the overall timeout on
2026-12-25 after walking eight or nine pages in forty-five minutes, each
holding its share of a slice whose cores every run competes for.

The budgets below are inference counts rather than seconds because the
difference being guarded is a difference in the amount of work, which a
stopwatch only reports second-hand. Without the fix, the first of them
needs more than ten million inferences.
*/

%% nested_chars(+Depth, -Chars)
%
% A JSON object nested `Depth` levels deep, each level holding the nested
% object and one member after it -- the shape a feed page's post has, and
% the shape that made the cost compound.
nested_chars(0, "{\"leaf\":1}").
nested_chars(Depth, Chars) :-
    Depth > 0,
    Shallower is Depth - 1,
    nested_chars(Shallower, Inner),
    append(["{\"a\":", Inner, ",\"b\":\"s\"}"], Chars).

%% parses_within(+Depth, +Inferences)
parses_within(Depth, Inferences) :-
    nested_chars(Depth, Chars),
    call_with_inference_limit(
        once(phrase(json_chars(_), Chars)),
        Inferences,
        Result
    ),
    Result \== inference_limit_exceeded.

%% budget(+Depth, +Inferences)
%
% Twice the depth is twice the document and about twice the work: the
% three together say the cost grows with the page, not with its nesting.
budget(16, 20000).
budget(32, 50000).
budget(64, 100000).

report(Depth, Inferences) :-
    (   parses_within(Depth, Inferences)
    ->  format(
            "[OK] feed page parse cost: ~d levels deep read within ~d inferences~n",
            [Depth, Inferences]
        )
    ;   format(
            "[KO] feed page parse cost: ~d levels deep needed more than ~d inferences~n",
            [Depth, Inferences]
        ),
        format(
            "     parsing is exponential in nesting depth again, as it was before 2026-12-25~n",
            []
        ),
        halt(1)
    ).

report_all([]).
report_all([budget(Depth, Inferences)|Rest]) :-
    report(Depth, Inferences),
    report_all(Rest).

run_test :-
    findall(budget(Depth, Inferences), budget(Depth, Inferences), Budgets),
    report_all(Budgets).

:- initialization(run_test).

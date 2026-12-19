:- module(feed_pages_memory_test, [run_test/0]).

:- use_module(library(charsio)).
:- use_module(library(format)).
:- use_module(library(lists)).
:- use_module(library(os), [getenv/2]).

:- use_module('../src/app/bsky/feed/feed_pages', [
    walk_pages/6
]).

/*
Walks PAGES stub pages through the feed page driver, each page holding a
term the size of a real response, and reports what the walk carried.

The point of the walk is what the test around it measures from outside:
how much memory the process holds after it. Scryer reclaims heap space on
backtracking and never otherwise, so a driver that walks pages by
deterministic recursion keeps every page it has read for the whole run --
80 MB a page in production, three worker runs killed at the idle limit on
2026-12-19 once the slice they share was past its memory limit.

The stub stands in for a request: it holds a page-sized term, hands back
the session unchanged, an anchor, and either the next page or the stop.
What the driver must do with it is drop it before reading the next one.
*/

%% pages_wanted(-Pages)
pages_wanted(Pages) :-
    once(pages_wanted_(Pages)).

pages_wanted_(Pages) :-
    getenv("PAGES", Chars),
    number_chars(Pages, Chars).
pages_wanted_(8) :-
    \+ getenv("PAGES", _).

%% stub_page(+Total, +Session, +Params, +AnchorIn, -Carry)
%
% One page, as the driver asks for it. `Params = page(N)`, and the term
% held while the page is processed is the size of a response body.
stub_page(Total, pg_session(C, C), page(N), _AnchorIn, carry(C, Anchor, Next)) :-
    page_sized_term(Body),
    length(Body, 300000),
    atom_chars(Anchor, "2026-12-19T10:00:00Z"),
    once(next_page(N, Total, Next)).

%% page_sized_term(-Body)
%
% A response body's worth of characters: what a page costs to hold.
page_sized_term(Body) :-
    length(Body, 300000),
    maplist(=(x), Body).

%% next_page(+N, +Total, -Next)
next_page(N, Total, stop(all_pages_walked)) :-
    N >= Total.
next_page(N, Total, next(page(N1))) :-
    N < Total,
    N1 is N + 1.

run_test :-
    pages_wanted(Pages),
    walk_pages(stub_page(Pages), pg_session(no_connection, Out), page(1), none, 0, Summary),
    (   Summary == feed_walked(pages(Pages), all_pages_walked),
        Out == no_connection
    ->  format("[OK] feed_pages: walked ~d pages, carrying the session and the stop~n", [Pages])
    ;   format("[KO] feed_pages: expected feed_walked(pages(~d), all_pages_walked)~n", [Pages]),
        format("     got ~q with session ~q~n", [Summary, Out]),
        halt(1)
    ).

:- initialization(run_test).

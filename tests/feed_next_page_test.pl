:- module(feed_next_page_test, [run_test/0]).

:- use_module(library(format)).
:- use_module(library(lists)).

:- use_module('../src/app/bsky/feed/getAuthorFeed', [
    next_after_page/4
]).

/*
What a stored page says about the page after it.

The walk reads one page at a time and drops it (feed_pages.pl), so the
decision that used to be a recursive call from inside the page -- fetch
the next one, or stop -- is now an answer the page hands back. These are
the three answers: the feed is exhausted, the next cursor is inside the
window, or it is past the cutoff.
*/

run_test :-
    check_exhausted,
    check_inside_window,
    check_past_cutoff.

%% check_exhausted
%
% No cursor in the response: there is no page after this one.
check_exhausted :-
    once(getAuthorFeed:next_after_page('none', "did:plc:probe", none, Next)),
    expect(
        "a feed with no next cursor stops the walk",
        stop(fetched_all_available_feed_posts),
        Next
    ).

%% check_inside_window
%
% A cursor less than two days before the anchor: the walk goes on, at
% that cursor, for the same actor.
check_inside_window :-
    once(getAuthorFeed:next_after_page("2026-12-18T11:58:18Z", "did:plc:probe",
                                       "2026-12-19T12:00:00Z", Next)),
    expect(
        "a cursor inside the window asks for that page",
        next(actor("did:plc:probe")-cursor("2026-12-18T11:58:18Z")),
        Next
    ).

%% check_past_cutoff
%
% A cursor more than two days before the anchor: the walk stops there,
% whatever pages the service would still serve.
check_past_cutoff :-
    once(getAuthorFeed:next_after_page("2026-12-14T11:58:18Z", "did:plc:probe",
                                       "2026-12-19T12:00:00Z", Next)),
    expect(
        "a cursor past the cutoff stops the walk",
        stop(stopped_cursor_more_than_two_days_before_anchor),
        Next
    ).

%% expect(+Label, +Expected, +Actual)
expect(Label, Expected, Actual) :-
    (   Expected == Actual
    ->  format("[OK] feed_next_page: ~s~n", [Label])
    ;   format("[KO] feed_next_page: ~s~n", [Label]),
        format("     expected ~q~n     got      ~q~n", [Expected, Actual]),
        halt(1)
    ).

:- initialization(run_test).

% What a stored page says about the page after it.
%
% The walk reads one page at a time and drops it (feed_pages.pl), so the
% decision that used to be a recursive call from inside the page --
% fetch the next one, or stop -- is now an answer the page hands back.
% These are the three answers: the feed is exhausted, the next cursor is
% inside the window, or it is past the cutoff.
%
% The quads below are the test: tests/quads.pl reads them back out of
% this file.

:- module(feed_next_page_test, [run_test/0]).

:- use_module('../src/app/bsky/feed/getAuthorFeed', [
    next_after_page/4
]).
:- use_module('quads', [run_quads/2]).

% No cursor in the response: there is no page after this one.
?- getAuthorFeed:next_after_page(none, "did:plc:probe", none, Next).
   Next = stop(fetched_all_available_feed_posts).

% A cursor less than two days before the anchor: the walk goes on, at
% that cursor, for the same actor.
?- getAuthorFeed:next_after_page("2026-12-18T11:58:18Z", "did:plc:probe",
                                 "2026-12-19T12:00:00Z", Next).
   Next = next(actor("did:plc:probe")-cursor("2026-12-18T11:58:18Z")).

% A cursor more than two days before the anchor: the walk stops there,
% whatever pages the service would still serve.
?- getAuthorFeed:next_after_page("2026-12-14T11:58:18Z", "did:plc:probe",
                                 "2026-12-19T12:00:00Z", Next).
   Next = stop(stopped_cursor_more_than_two_days_before_anchor).

run_test :-
    run_quads("tests/feed_next_page_test.pl", feed_next_page_test).

:- initialization(run_test).

% getAuthorFeed pages back until its cut-off date: two days before the
% newest post by default. FEED_SINCE=YYYY-MM-DD moves the cut-off to
% that date, to backfill an account's posts once; without it nothing
% changes.
%
% FEED_CURSOR=<cursor> starts that backfill at the page a previous run
% stopped at, instead of fetching again the pages it already stored.
%
% The quads below are the test: tests/quads.pl reads them back out of
% this file and asks them in this module, so the predicates under test
% are visible to them. The form this replaces had to compute every
% outcome before asserting it, because its assertion ran the goal in a
% module where those predicates were not in scope.

:- module(feed_since_test, [main/0]).

:- use_module(library(os)).

:- use_module('../src/app/bsky/feed/getAuthorFeed', [
    feed_since/1,
    feed_start/2,
    resolve_cutoff_date/3
]).
:- use_module('quads', [run_quads/2]).

% The default cut-off is two days before the anchor.
?- resolve_cutoff_date(no_since, "2026-10-24T09:30:00.000Z", Cutoff).
   Cutoff = "2026-10-22".

% A date given takes its place, with or without an anchor to count from.
?- resolve_cutoff_date(since("2026-05-25"), "2026-10-24T09:30:00.000Z", Cutoff).
   Cutoff = "2026-05-25".

?- resolve_cutoff_date(since("2026-05-25"), none, Cutoff).
   Cutoff = "2026-05-25".

% What the environment says, and what it means when it says nothing.
?- unsetenv("FEED_SINCE"), feed_since(Since).
   Since = no_since.

?- setenv("FEED_SINCE", "2026-05-25"), feed_since(Since).
   Since = since("2026-05-25").

?- setenv("FEED_SINCE", ""), feed_since(Since).
   Since = no_since.

% A date written the other way round is refused rather than guessed at.
?- setenv("FEED_SINCE", "25/05/2026"),
   catch(feed_since(_Since), invalid_feed_since(_Value), Outcome = refused).
   Outcome = refused.

% With no cursor, a walk starts at the newest page: the parameters are
% the actor alone.
?- unsetenv("FEED_CURSOR"), feed_start("probe.bsky.social", Params).
   Params = "probe.bsky.social".

?- setenv("FEED_CURSOR", ""), feed_start("probe.bsky.social", Params).
   Params = "probe.bsky.social".

% A cursor starts the walk at its own page.
?- setenv("FEED_CURSOR", "2025-09-30T17:16:58.734Z"),
   feed_start("probe.bsky.social", Params),
   unsetenv("FEED_CURSOR").
   Params = actor("probe.bsky.social")-cursor("2025-09-30T17:16:58.734Z").

% A cursor that is not a timestamp is refused, and so is a date with no
% time of day.
?- setenv("FEED_CURSOR", "yesterday"),
   catch(feed_start("probe.bsky.social", _Params), invalid_feed_cursor(_Value), Outcome = refused),
   unsetenv("FEED_CURSOR").
   Outcome = refused.

?- setenv("FEED_CURSOR", "2025-09-30"),
   catch(feed_start("probe.bsky.social", _Params), invalid_feed_cursor(_Value), Outcome = refused),
   unsetenv("FEED_CURSOR").
   Outcome = refused.

main :-
    run_quads("tests/feed_since_test.pl", feed_since_test).

:- initialization(main).

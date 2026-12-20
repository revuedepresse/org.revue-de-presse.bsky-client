% Regression test for the production crash:
%
%     error(representation_error(max_arity), assertz/1)
%     % Warning: initialization failed for:
%     %   app__bsky__feed__getAuthorFeed("...", Prop)
%
% Scryer Prolog caps compound arity at 255 when compiling a clause for
% a dynamic predicate. The legacy memoize wrapper for
% `app__bsky__feed__getAuthorFeed/2` did
%
%     assertz(app__bsky__feed__getAuthorFeed_memoized(Params, Props))
%
% where `Props` was the raw JSON-DCG parse of the feed response. Real
% responses (15+ posts, each with multiple nested objects) push the
% inner pair list past 254 elements, so the assertz throws and the
% worker dies.
%
% The first quad below documents the runtime limit that breaks assertz.
% The second says the public predicate no longer goes through any
% dynamic-clause storage, and so cannot reach the limit.

:- module(memoize_arity_test, [main/0]).

:- use_module(library(lists)).

:- use_module('../src/app/bsky/feed/getAuthorFeed', [
    app__bsky__feed__getAuthorFeed/2
]).
:- use_module('quads', [run_quads/2]).

:- dynamic(legacy_memo/2).

% A JSON-DCG-shaped pair list of length N.
build_pairs(0, []).
build_pairs(N, [string("k")-string("v")|Rest]) :-
    N > 0,
    N1 is N - 1,
    build_pairs(N1, Rest).

?- build_pairs(300, BigPairs),
   catch(assertz(legacy_memo(actor("a")-cursor("c"), BigPairs)),
         error(representation_error(max_arity), assertz/1),
         Outcome = thrown_max_arity).
   Outcome = thrown_max_arity.

?- current_predicate(getAuthorFeed:app__bsky__feed__getAuthorFeed_memoized/2).
   false.

main :-
    run_quads("tests/memoize_arity_test.pl", memoize_arity_test).

:- initialization(main).

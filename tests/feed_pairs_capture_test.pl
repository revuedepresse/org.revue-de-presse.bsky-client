% A run keeps the page it fetched, not the parsed form of it.
%
% The parsed form came to three and a half times the size of the page it
% came from -- 319 KB against 90 KB -- and was written on every run,
% while a run that ends well never reads it back: the page yields it
% again. It is written only when a deployment asks for it, and the
% default is a fact here rather than the shadow of a goal that failed.
%
% The quads below are the test: tests/quads.pl reads them back out of
% this file.

:- module(feed_pairs_capture_test, [main/0]).

:- use_module('../src/settings').
:- use_module('quads', [run_quads/2]).

?- settings:setting(feed_pairs_capture, [], R).
   R = setting(0).

?- settings:setting(feed_pairs_capture, ["CAPTURE_FEED_PAIRS"-"0"], R).
   R = setting(0).

?- settings:setting(feed_pairs_capture, ["CAPTURE_FEED_PAIRS"-"1"], R).
   R = setting(1).

?- settings:setting_variable(feed_pairs_capture, V).
   V = "CAPTURE_FEED_PAIRS".

main :-
    run_quads("tests/feed_pairs_capture_test.pl", feed_pairs_capture_test).

:- initialization(main).

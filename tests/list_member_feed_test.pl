:- module(list_member_feed_test, [main/0]).

:- use_module(library(lists)).
:- use_module(library(os)).

:- use_module('../src/app/bsky/graph/getList', [
    import_member_feed/2,
    member_feed/2,
    member_feeds/1
]).
:- use_module('quads', [run_quads/2]).

/*
Importing a list also fetches each member's recent posts. Recording the
membership must not depend on that fetch: when a page fails (a refused
or rate-limited request, an error while storing a post), member_feed/2
reports a failure or an error instead of propagating it.
*/

/*
The hourly fetch already collects every member's posts, so the import
only fetches them when LIST_IMPORT_MEMBER_FEEDS=1: by default
import_member_feed/2 must not call the fetcher at all.
*/

:- dynamic(fetched_feed/1).

recording_feed(Actor, fetched) :- assertz(fetched_feed(Actor)).

%% feed_fetches(+Setting, -Count)
%
% Runs import_member_feed/2 with LIST_IMPORT_MEMBER_FEEDS set to
% Setting (unset for `unset`) and counts the fetches.
feed_fetches(Setting, Count) :-
    retractall(fetched_feed(_)),
    (   Setting = unset
    ->  unsetenv("LIST_IMPORT_MEMBER_FEEDS")
    ;   setenv("LIST_IMPORT_MEMBER_FEEDS", Setting)
    ),
    import_member_feed(list_member_feed_test:recording_feed, "did:plc:probe"),
    findall(A, fetched_feed(A), As),
    length(As, Count).

option(Setting, Option) :-
    (   Setting = unset
    ->  unsetenv("LIST_IMPORT_MEMBER_FEEDS")
    ;   setenv("LIST_IMPORT_MEMBER_FEEDS", Setting)
    ),
    catch(member_feeds(Option), invalid_list_import_member_feeds(_), Option = refused).

failing_feed(_Actor, _Props) :- fail.
throwing_feed(_Actor, _Props) :- throw(failed_http_request(probe, [], 429)).
succeeding_feed(_Actor, fetched).

% Recording a membership does not depend on the fetch: member_feed/2
% succeeds whether the fetch fails, throws or works.
?- member_feed(list_member_feed_test:failing_feed, "did:plc:probe").
   true.

?- member_feed(list_member_feed_test:throwing_feed, "did:plc:probe").
   true.

?- member_feed(list_member_feed_test:succeeding_feed, "did:plc:probe").
   true.

% Member feeds are off unless the setting says otherwise, and a setting
% that means neither is refused rather than read as one of them.
?- option(unset, Option).
   Option = off.

?- option("", Option).
   Option = off.

?- option("0", Option).
   Option = off.

?- option("1", Option).
   Option = on.

?- option("yes", Option).
   Option = refused.

% And the import itself fetches nothing until it is opted into.
?- feed_fetches(unset, Count).
   Count = 0.

?- feed_fetches("1", Count).
   Count = 1.

main :-
    run_quads("tests/list_member_feed_test.pl", list_member_feed_test).

:- initialization(main).

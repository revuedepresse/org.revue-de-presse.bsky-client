:- module(feed_pages, [
    walk_pages/6
]).

:- meta_predicate(walk_pages(4, ?, ?, ?, ?, ?)).

/**
Walks a paginated feed one page at a time.

Scryer gives heap space back when it backtracks and at no other time:
nothing the engine has read is freed while a goal keeps succeeding. A
walk that reads page after page inside one deterministic recursion
therefore holds every page it has read until the run ends, however dead
those pages are. A worker measured on 2026-12-19 grew by about 80 MB a
page, through a gigabyte and on, until the runs sharing its memory limit
were all stalled into silence and killed at the idle limit with 124.

So each page is read under `findall/3`, which proves the page's goal,
copies its answer out, and gives back everything the proof used -- the
body, the parsed response, the terms each post was stored from. What
comes out is only what the walk needs for the page after it: the
connection, the anchor, the next page's parameters. Peak memory is then
one page's worth, whatever the page count.

The stop condition and the request both belong to the caller: `Step` is
called once per page as

    call(Step, pg_session(In, Out), Params, AnchorIn,
         carry(Out, AnchorOut, Next))

with `Next` either `stop(Reason)` or `next(NextParams)`. A step that
fails fails the walk; a step that throws throws through it.
*/

%% walk_pages(+Step, +Session, +Params, +AnchorIn, +Walked, -Summary)
%
% Session = pg_session(In, Out): the connection the first page is read
% through, and the one the last page left behind. `Walked` is how many
% pages the walk has read so far (0 at the call site), and `Summary` is
% `feed_walked(pages(N), Reason)` once the step asks it to stop.
%
% One answer is asked for and one is expected: `once/1` keeps a step
% from being asked a second time -- its page is stored, and storing it
% again is not idempotent -- and the one-element list is what fails the
% walk when a page could not be read at all.
walk_pages(Step, pg_session(In, Out), Params, AnchorIn, Walked, Summary) :-
    findall(
        carry(Conn, Anchor, Next),
        once(call(Step, pg_session(In, Conn), Params, AnchorIn, carry(Conn, Anchor, Next))),
        [carry(Carried, AnchorOut, NextPage)]
    ),
    Walked1 is Walked + 1,
    walk_pages_next(NextPage, Step, pg_session(Carried, Out), AnchorOut, Walked1, Summary).

%% walk_pages_next(+Next, +Step, +Session, +Anchor, +Walked, -Summary)
%
% Two clauses, told apart by the step's answer alone: no cut, and the
% recursive call is the walk's last goal.
walk_pages_next(stop(Reason), _Step, pg_session(C, C), _Anchor, Walked,
                feed_walked(pages(Walked), Reason)).
walk_pages_next(next(Params), Step, pg_session(In, Out), Anchor, Walked, Summary) :-
    walk_pages(Step, pg_session(In, Out), Params, Anchor, Walked, Summary).

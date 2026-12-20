% A worker that leaves a file in its scratch directory and then says
% nothing, so the watchdog stops it the way it stops a stalled run.
% Whether that file survives is what run_temp_dir_test asks.

:- use_module(library(format)).
:- use_module(library(iso_ext)).
:- use_module(library(time)).

:- use_module('../../src/os_ext', [temporary_file/2]).

run :-
    temporary_file("busy-worker", Path),
    setup_call_cleanup(
        open(Path, write, Stream),
        format(Stream, "~s", ["a file the run left behind"]),
        close(Stream)
    ),
    % Long enough that the watchdog's idle timeout always arrives first.
    sleep(600).

:- initialization(run).

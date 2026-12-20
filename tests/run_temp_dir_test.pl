% A run that is stopped rather than finished still has files to its
% name: the curl config with its bearer token, a response body, the
% dates it asked the shell for. Nothing inside Prolog can remove them
% once the process is gone, so the wrapper that does the stopping owns
% a directory per run and takes it away afterwards.
%
% Two things are checked here: that a stalled, killed run leaves no
% trace, and that the sweep which covers a killed *wrapper* removes a
% stale run directory while leaving a current one alone.

:- use_module(library(charsio)).
:- use_module(library(files)).
:- use_module(library(format)).
:- use_module(library(lists)).
:- use_module(library(os)).
:- use_module(library(process)).
:- use_module(library(time)).

:- use_module('verdict', [check_eq/3, check_sub/3, sub_chars/2]).

budget(40).
poll_interval(0.2).

run_test :-
    getenv("TEMP_DIR", Parent),
    once(stalled_run_leaves_nothing(Parent, First)),
    once(sweep_takes_only_stale_dirs(Parent, Second)),
    append(First, Second, Outcomes),
    once(final_verdict(Outcomes)).

% A printed [KO] is not a failing test: a goal that merely prints goes
% on succeeding, and `-g halt` would exit 0 over it. The outcomes are
% collected so the exit status can carry them.
final_verdict(Outcomes) :-
    \+ member(failed, Outcomes),
    format("[OK] run_temp_dir_test passed~n", []),
    halt.
final_verdict(Outcomes) :-
    member(failed, Outcomes),
    findall(failed, member(failed, Outcomes), Failures),
    length(Failures, HowMany),
    format("[KO] run_temp_dir_test: ~d check(s) failed~n", [HowMany]),
    halt(1).

% Print a verdict and say which way it went.
verdict_eq(Actual, Expected, Label, cleared) :-
    Actual == Expected,
    check_eq(Actual, Expected, Label).
verdict_eq(Actual, Expected, Label, failed) :-
    Actual \== Expected,
    check_eq(Actual, Expected, Label).

verdict_sub(Haystack, Needle, Label, cleared) :-
    sub_chars(Haystack, Needle),
    check_sub(Haystack, Needle, Label).
verdict_sub(Haystack, Needle, Label, failed) :-
    \+ sub_chars(Haystack, Needle),
    check_sub(Haystack, Needle, Label).

% A run the watchdog stops: its scratch directory, and the file the run
% put there, must both be gone when the wrapper returns.
stalled_run_leaves_nothing(Parent, [Stopped, NoDirs, NoStrays]) :-
    once(shell_said(". fun.sh && WORKER_IDLE_TIMEOUT=2 \
watched_scryer ./tests/stubs/busy_worker.pl", Parent, Said)),
    once(verdict_sub(Said, "worker_stalled", watchdog_stopped_the_run, Stopped)),
    once(entries_with(Parent, "run-", RunDirs)),
    once(verdict_eq(RunDirs, 0, left_no_run_directory, NoDirs)),
    once(entries_with(Parent, "busy-worker", Strays)),
    once(verdict_eq(Strays, 0, left_no_file_of_its_own, NoStrays)).

% The wrapper can itself be killed, and then its own cleanup cannot
% run. The sweep is what covers that, and it must not touch a run that
% is merely in progress.
sweep_takes_only_stale_dirs(Parent, [Swept, Spared]) :-
    append(["mkdir -p '", Parent, "/run-stale-probe' '", Parent,
            "/run-fresh-probe' && touch -t 202601010000 '", Parent,
            "/run-stale-probe'"], Setup),
    once(shell_said(Setup, Parent, _)),
    once(shell_said(". fun.sh && sweep_stale_run_dirs", Parent, _)),
    once(entry_exists(Parent, "run-stale-probe", Stale)),
    once(verdict_eq(Stale, absent, swept_the_stale_directory, Swept)),
    once(entry_exists(Parent, "run-fresh-probe", Fresh)),
    once(verdict_eq(Fresh, present, spared_the_current_directory, Spared)),
    append(["rm -rf '", Parent, "/run-fresh-probe'"], Teardown),
    once(shell_said(Teardown, Parent, _)).

% Runs a command in the project's own shell and gives back everything
% it said, out and err together, read once it has exited.
shell_said(Command, TempDir, Chars) :-
    process_create("/bin/bash", ["-c", Command],
                   [ environment(["TEMP_DIR"=TempDir]),
                     stdin(null),
                     stdout(pipe(Said)),
                     stderr(pipe(Complained)),
                     process(Child) ]),
    budget(Budget),
    poll_interval(Interval),
    Attempts is truncate(Budget / Interval),
    once(awaited_child(Attempts, Child)),
    read_stream(Said, SaidChars),
    read_stream(Complained, ComplainedChars),
    append(SaidChars, ComplainedChars, Chars).

awaited_child(0, Child) :-
    process_kill(Child),
    process_wait(Child, _Status).
awaited_child(Attempts, Child) :-
    Attempts > 0,
    process_wait(Child, Status, [timeout(0)]),
    once(child_status(Status, Attempts, Child)).

child_status(timeout, Attempts, Child) :-
    poll_interval(Interval),
    sleep(Interval),
    Left is Attempts - 1,
    awaited_child(Left, Child).
child_status(Status, _Attempts, _Child) :-
    Status \== timeout.

read_stream(Stream, Chars) :-
    get_n_chars(Stream, _, Chars).

% How many entries of a directory carry this prefix. A count, not the
% names: a failure then prints in one line.
entries_with(Directory, Prefix, HowMany) :-
    directory_files(Directory, Entries),
    findall(Entry,
            ( member(Entry, Entries), append(Prefix, _, Entry) ),
            Found),
    length(Found, HowMany).

entry_exists(Directory, Name, present) :-
    directory_files(Directory, Entries),
    memberchk(Name, Entries).
entry_exists(Directory, Name, absent) :-
    directory_files(Directory, Entries),
    \+ memberchk(Name, Entries).

:- initialization(run_test).

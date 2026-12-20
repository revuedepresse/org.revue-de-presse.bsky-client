:- use_module(library(files)).
:- use_module(library(lists)).
:- use_module(library(os)).
:- use_module(library(process)).
:- use_module(library(format)).
:- use_module(library(time)).

:- use_module('../src/os_ext', [
    temporary_file/2
]).
:- use_module('../src/stream', [
    read_stream/2,
    writeln/2
]).
:- use_module('verdict', [
    check/2,
    sub_chars/2
]).

/**
Regression: a page request gives up at its own deadline.

Production evidence: a run logged its endpoint, never logged a status
code, and died at the watchdog's 300s idle limit. The peer had accepted
the connection and said nothing. http_open/3 bounds neither the connect,
the header wait, nor the body read, so the run waited for as long as the
peer cared to hold it.

The scenarios live in bounded_fetch_test.pl and run in a child of this
one. The child is what makes the red phase observable: a fetch with no
deadline never returns, and a test that waits for it in its own process
hangs instead of failing. process_wait/3's timeout option takes only 0
or infinite, so the deadline here is a poll loop around timeout(0).
*/

scenario_mode("silent").
scenario_mode("answers").
scenario_mode("redirects").
scenario_mode("echoes").
scenario_mode("refuses-after-redirect").

% Twenty seconds for a scenario whose own deadlines are 2 and 10: long
% enough that a slow machine is not called a hang, short enough that a
% hang is not called a pass.
scenario_budget(20).
% How often the runner looks, in seconds.
poll_interval(0.2).

run_test :-
    findall(Mode, scenario_mode(Mode), Modes),
    maplist(run_scenario, Modes, Outcomes),
    once(final_verdict(Outcomes)).

% The suite reads `[KO]` lines, the Makefile target reads the exit
% status, and a runner that only printed would pass the second.
final_verdict(Outcomes) :-
    \+ member(failed, Outcomes),
    format("[OK] bounded_fetch_test passed~n", []),
    halt.
final_verdict(Outcomes) :-
    member(failed, Outcomes),
    findall(failed, member(failed, Outcomes), Failures),
    length(Failures, HowMany),
    format("[KO] bounded_fetch_test: ~d scenario(s) failed~n", [HowMany]),
    halt(1).

run_scenario(Mode, Outcome) :-
    temporary_file("peer-port", PortPath),

    once(start_peer(Mode, PortPath, Peer)),
    once(peer_port(PortPath, Mode, Port)),
    once(run_child(Mode, Port, Ending)),
    once(stop_peer(Peer)),
    once(reported_outcome(Ending, Mode, Outcome)),
    once(discard([PortPath])).

start_peer(Mode, PortPath, Peer) :-
    process_create("scryer-prolog",
                   ["./tests/stubs/http_peer.pl", "--", Mode, PortPath],
                   [stdin(null), stdout(null), stderr(null), process(Peer)]).

% The peer writes its port once it is listening, so a readable port is
% also the signal that it is up.
peer_port(PortPath, _Mode, Port) :-
    scenario_budget(Budget),
    poll_interval(Interval),
    Attempts is truncate(Budget / Interval),
    once(awaited_port(Attempts, PortPath, Port)).

awaited_port(0, _PortPath, _Port) :-
    throw(peer_never_came_up).
awaited_port(Attempts, PortPath, Port) :-
    Attempts > 0,
    once(port_or_wait(Attempts, PortPath, Port)).

port_or_wait(_Attempts, PortPath, Port) :-
    file_exists(PortPath),
    once(file_chars(PortPath, Chars)),
    Chars \== [],
    catch(number_chars(Port, Chars), _, false).
port_or_wait(Attempts, PortPath, Port) :-
    poll_interval(Interval),
    sleep(Interval),
    Left is Attempts - 1,
    awaited_port(Left, PortPath, Port).

run_child(Mode, Port, Outcome) :-
    number_chars(Port, PortChars),
    getenv("TEMP_DIR", TempDir),
    % A pipe, not a file: stdout(file(Path)) leaves the file empty in
    % this engine, child exit status notwithstanding. The pipe is read
    % only once the child is gone -- reading it while it runs is the
    % hang this test exists to catch -- so a scenario must print little
    % enough not to fill the buffer, which these print by the line.
    process_create("scryer-prolog",
                   ["./tests/bounded_fetch_test.pl", "-g", "halt"],
                   [ environment(["STUB_PORT"=PortChars,
                                  "STUB_MODE"=Mode,
                                  "TEMP_DIR"=TempDir]),
                     stdin(null),
                     stdout(pipe(Said)),
                     stderr(pipe(Complained)),
                     process(Child) ]),
    scenario_budget(Budget),
    poll_interval(Interval),
    Attempts is truncate(Budget / Interval),
    once(awaited_child(Attempts, Child, Ending)),
    once(child_words(Said, Complained, Chars)),
    Outcome =.. [Ending, Chars].

child_words(Said, Complained, Chars) :-
    read_stream(Said, SaidChars),
    read_stream(Complained, ComplainedChars),
    append(SaidChars, ComplainedChars, Chars).

awaited_child(0, Child, never_returned) :-
    process_kill(Child),
    process_wait(Child, _Status).
awaited_child(Attempts, Child, Outcome) :-
    Attempts > 0,
    process_wait(Child, Status, [timeout(0)]),
    once(child_status(Status, Attempts, Child, Outcome)).

child_status(timeout, Attempts, Child, Outcome) :-
    poll_interval(Interval),
    sleep(Interval),
    Left is Attempts - 1,
    awaited_child(Left, Child, Outcome).
child_status(Status, _Attempts, _Child, returned) :-
    Status \== timeout.

stop_peer(Peer) :-
    process_kill(Peer),
    process_wait(Peer, _Status).

% What the child wrote is the verdict. A scenario that stopped half way
% through its conjunction leaves its earlier `[ok, …]` lines behind, so
% the end marker -- not the absence of `[ko, …]` -- is what says it ran.
reported_outcome(never_returned(_Chars), Mode, failed) :-
    scenario_budget(Budget),
    atom_chars(ModeAtom, Mode),
    check(false, bounded_fetch(ModeAtom, fetch_never_returned(after(Budget)))).
reported_outcome(returned(Chars), Mode, Outcome) :-
    atom_chars(ModeAtom, Mode),
    once(verdicts_of(Chars, ModeAtom, Outcome)).

% The child's own verdicts are the test's, so they are passed through
% rather than summarised: a suite log that holds them says which check
% ran, and the end marker says the scenario reached its last one.
verdicts_of(Chars, ModeAtom, Outcome) :-
    format("~s", [Chars]),
    once(ending_of(Chars, ModeAtom, Outcome)).

ending_of(Chars, ModeAtom, cleared) :-
    sub_chars(Chars, "scenario_ran_to_its_end"),
    \+ sub_chars(Chars, "[KO]"),
    check(true, bounded_fetch(ModeAtom, peer_scenario_cleared)).
ending_of(Chars, ModeAtom, failed) :-
    sub_chars(Chars, "[KO]"),
    check(false, bounded_fetch(ModeAtom, scenario_reported_a_failure)).
ending_of(Chars, ModeAtom, failed) :-
    \+ sub_chars(Chars, "scenario_ran_to_its_end"),
    \+ sub_chars(Chars, "[KO]"),
    check(false, bounded_fetch(ModeAtom, scenario_stopped_early)).

file_chars(Path, Chars) :-
    open(Path, read, Stream, [type(text)]),
    read_stream(Stream, Chars).

discard([]).
discard([Path|Paths]) :-
    once(discarded(Path)),
    discard(Paths).

discarded(Path) :-
    file_exists(Path),
    delete_file(Path).
discarded(Path) :-
    \+ file_exists(Path).

:- initialization(run_test).

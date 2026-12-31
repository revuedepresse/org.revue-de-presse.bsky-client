:- module(rotated_password_test, [run_test/0]).

:- use_module(library(format)).
:- use_module(library(lists)).
:- use_module(library(os)).
:- use_module(library(reif)).

:- use_module('../../src/infrastructure/pg/connection', [
    close_pg_connection/1,
    open_pg_connection/1,
    pg_query_simple/3
]).

%% outcome(-Outcome)
%
% connected or refused, as opening a connection ends. Any other error is left
% to stop the test.
outcome(Outcome) :-
    catch(connection_used(Outcome), pg_connection_refused, Outcome = refused).

%% connection_used(-Outcome)
connection_used(connected) :-
    open_pg_connection(Conn),
    pg_query_simple(Conn, "SELECT 1", data(_, [["1"]])),
    close_pg_connection(Conn).

%% expect(+Case, +Expected)
expect(Case, Expected) :-
    outcome(Outcome),
    if_(Outcome = Expected,
        format("[ok] ~s: ~w~n", [Case, Outcome]),
        ( format("[KO] ~s: ~w, expected ~w~n", [Case, Outcome, Expected]),
          halt(1) )).

%% expect_one_solution
%
% Nothing is left to retry behind an open connection: a later failure in the
% caller must not open a second one.
expect_one_solution :-
    findall(Conn, open_pg_connection(Conn), Conns),
    maplist(close_pg_connection, Conns),
    length(Conns, Count),
    if_(Count = 1,
        format("[ok] one connection is opened~n", []),
        ( format("[KO] ~d connections are opened~n", [Count]),
          halt(1) )).

%% run_test/0
%
% Run by rotated_password_test.sh, which starts it with a password the
% server refuses, and writes the settings files named here.
run_test :-
    getenv("SETTINGS_ROTATED", Rotated),
    getenv("SETTINGS_ROTATING", Rotating),
    getenv("SETTINGS_STALE", Stale),
    unsetenv("DATABASE_SETTINGS_FILE"),
    expect("no settings file", refused),
    setenv("DATABASE_PASSWORD_WAIT_SECONDS", "2"),
    setenv("DATABASE_SETTINGS_FILE", "/nonexistent/settings"),
    expect("a settings file that is not there", refused),
    setenv("DATABASE_SETTINGS_FILE", Stale),
    expect("a settings file that never changes", refused),
    unsetenv("DATABASE_PASSWORD_WAIT_SECONDS"),
    setenv("DATABASE_SETTINGS_FILE", Rotated),
    expect("a settings file already rewritten", connected),
    expect_one_solution,
    setenv("DATABASE_SETTINGS_FILE", Rotating),
    expect("a settings file rewritten while waiting", connected),
    format("[OK] rotated_password_test passed~n", []),
    halt(0).

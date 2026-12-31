:- module(rotated_password_test, [run_test/0]).

:- use_module(library(format)).
:- use_module(library(lists)).
:- use_module(library(os)).

:- use_module('../../src/infrastructure/pg/connection', [
    close_pg_connection/1,
    open_pg_connection/1,
    pg_query_simple/3
]).

outcome(connected) :-
    catch(open_pg_connection(Conn), pg_connection_refused, false),
    pg_query_simple(Conn, "SELECT 1", data(_, [["1"]])),
    close_pg_connection(Conn).

expect_connected(Case) :-
    (   outcome(connected)
    ->  format("[ok] ~s: connected~n", [Case])
    ;   format("[KO] ~s: not connected~n", [Case]), halt(1) ).

expect_refused(Case) :-
    (   catch((open_pg_connection(_), false), Error, true),
        Error == pg_connection_refused
    ->  format("[ok] ~s: refused~n", [Case])
    ;   format("[KO] ~s: expected pg_connection_refused~n", [Case]), halt(1) ).

%% run_test/0
%
% Run by rotated_password_test.sh, which starts it with a password the
% server refuses, and writes the settings files named here.
run_test :-
    getenv("SETTINGS_ROTATED", Rotated),
    getenv("SETTINGS_ROTATING", Rotating),
    getenv("SETTINGS_STALE", Stale),
    unsetenv("DATABASE_SETTINGS_FILE"),
    expect_refused("no settings file"),
    setenv("DATABASE_PASSWORD_WAIT_SECONDS", "2"),
    setenv("DATABASE_SETTINGS_FILE", "/nonexistent/settings"),
    expect_refused("a settings file that is not there"),
    setenv("DATABASE_SETTINGS_FILE", Stale),
    expect_refused("a settings file that never changes"),
    unsetenv("DATABASE_PASSWORD_WAIT_SECONDS"),
    setenv("DATABASE_SETTINGS_FILE", Rotated),
    expect_connected("a settings file already rewritten"),
    setenv("DATABASE_SETTINGS_FILE", Rotating),
    expect_connected("a settings file rewritten while waiting"),
    format("[OK] rotated_password_test passed~n", []),
    halt(0).

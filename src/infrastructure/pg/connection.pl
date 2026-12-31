:- module(connection, [
    open_pg_connection/1,
    close_pg_connection/1,
    pg_query/4,
    pg_query_simple/3,
    pg_transaction/2
]).

/**
Stateless Postgres connection primitives.

The previous version cached a single connection in the global
blackboard (bb_put/bb_get) so a Scryer run paid the handshake cost
once. The cache was the source of the silent-failure cascade: a
wire desync on any cached connection made every subsequent query
silently fail.

The new shape is purely functional: open_pg_connection/1 hands a
fresh `postgresql(Stream)` term to the caller; close_pg_connection/1
disposes of one. Higher layers thread the connection through their
calls inside a `pg_session(In, Out)` compound. There is no
module-level connection state.

pg_query/4 / pg_query_simple/3 take the connection term explicitly.
Their callers are responsible for threading it.
*/

:- use_module(library(charsio), [get_n_chars/3]).
:- use_module(library(dcgs)).
:- use_module(library(dif)).
:- use_module(library(lists)).
:- use_module(library(os), [getenv/2]).
:- use_module(library(reif)).
:- use_module(library(time), [sleep/1]).

:- use_module('../../configuration', [
    database_db_name/1,
    database_host/1,
    database_password/1,
    database_port/1,
    database_username/1
]).

:- use_module('../../../deps/postgresql-prolog/postgresql', [
    connect/6,
    query/3,
    query/4
]).

%% open_pg_connection(-Conn)
%
% Open a fresh wire connection (SCRAM-SHA-256 handshake if the
% server demands it). Returns the `postgresql(Stream)` term.
% Throws on connect failure -- no silent failure.
%
% A server that refuses the password may be rotating it: the settings file
% named by DATABASE_SETTINGS_FILE is then read again until it holds another
% password, for up to DATABASE_PASSWORD_WAIT_SECONDS (60). Throws
% pg_connection_refused when it never does, or when no file is named.
open_pg_connection(Conn) :-
    database_password(Pass),
    password_wait_seconds(Seconds),
    connect_as_settings_change(Pass, Seconds, Conn),
    set_synchronous_commit(Conn).

%% connect_as_settings_change(+Pass, +Seconds, -Conn)
%
% Conn is opened with Pass, or with what the settings file holds within
% Seconds when the server refuses Pass.
connect_as_settings_change(Pass, Seconds, Conn) :-
    connection_attempt(Pass, Attempt),
    connection_or_retry(Attempt, Pass, Seconds, Conn).

%% connection_or_retry(+Attempt, +Pass, +Seconds, -Conn)
connection_or_retry([Conn|_], _Pass, _Seconds, Conn).
connection_or_retry([], Refused, Seconds, Conn) :-
    changed_password(Refused, Seconds, Pass, SecondsLeft),
    connect_as_settings_change(Pass, SecondsLeft, Conn).

%% connection_attempt(+Pass, -Attempt)
%
% [Conn], or [] when the server refuses: connect/6 fails on a refusal and
% throws when the server cannot be reached.
connection_attempt(Pass, Attempt) :-
    database_username(User),
    database_host(Host),
    database_port(PortChars),
    number_chars(Port, PortChars),
    database_db_name(DB),
    findall(Conn, connect(User, Pass, Host, Port, DB, Conn), Attempt).

%% changed_password(+Refused, +Seconds, -Pass, -SecondsLeft)
%
% Pass is the first password seen in the settings file that is not Refused.
% Throws pg_connection_refused after Seconds. A second is spent whichever way
% it goes, so a file and a server that never agree cannot keep a worker here.
changed_password(Refused, Seconds, Pass, SecondsLeft) :-
    compare(Order, Seconds, 0),
    password_in_time(Order, Refused, Seconds, Pass, SecondsLeft).

%% password_in_time(+Order, +Refused, +Seconds, -Pass, -SecondsLeft)
%
% Order is how Seconds compares with 0.
password_in_time(>, Refused, Seconds, Pass, SecondsLeft) :-
    Seconds1 is Seconds - 1,
    settings_passwords(Passwords),
    first_or_default(Passwords, Refused, Current),
    if_(Current = Refused,
        ( sleep(1),
          changed_password(Refused, Seconds1, Pass, SecondsLeft) ),
        ( Pass = Current,
          SecondsLeft = Seconds1 )).
password_in_time(=, _Refused, _Seconds, _Pass, _SecondsLeft) :-
    throw(pg_connection_refused).
password_in_time(<, _Refused, _Seconds, _Pass, _SecondsLeft) :-
    throw(pg_connection_refused).

%% first_or_default(+List, +Default, -Element)
first_or_default([], Default, Default).
first_or_default([Element|_], _Default, Element).

%% password_wait_seconds(-Seconds)
%
% 0 when no settings file is named: there is nothing to wait for.
password_wait_seconds(Seconds) :-
    environment_values("DATABASE_SETTINGS_FILE", Paths),
    wait_for_settings(Paths, Seconds).

%% wait_for_settings(+Paths, -Seconds)
wait_for_settings([], 0).
wait_for_settings([_|_], Seconds) :-
    environment_values("DATABASE_PASSWORD_WAIT_SECONDS", Values),
    first_or_default(Values, "60", Chars),
    number_chars(Seconds, Chars).

%% environment_values(+Name, -Values)
%
% [Value], or [] when the variable is not set.
environment_values(Name, Values) :-
    findall(Value, getenv(Name, Value), Values).

%% settings_passwords(-Passwords)
%
% The passwords the settings file holds now, in its order: [] when it cannot
% be read or holds none.
settings_passwords(Passwords) :-
    findall(Pass, settings_password(Pass), Passwords).

%% settings_password(-Pass)
settings_password([C|Cs]) :-
    getenv("DATABASE_SETTINGS_FILE", Path),
    catch(file_chars(Path, Chars), _, false),
    append(["\n", Chars, "\n"], Lines),
    phrase((..., "\nDATABASE_PASSWORD=", line([C|Cs]), "\n", ...), Lines).

%% file_chars(+Path, -Chars)
file_chars(Path, Chars) :-
    open(Path, read, Stream, [type(text)]),
    get_n_chars(Stream, _, Chars),
    close(Stream).

%% line(?Chars)//
%
% Chars up to the end of a line.
line([]) --> [].
line([C|Cs]) --> [C], { dif(C, '\n') }, line(Cs).

%% set_synchronous_commit(+Conn)
%
% PG_SYNCHRONOUS_COMMIT=off makes the connection's commits return
% before their flush to disk. Unset keeps the server's default.
set_synchronous_commit(Conn) :-
    getenv("PG_SYNCHRONOUS_COMMIT", "off"),
    query(Conn, "SET synchronous_commit = off", _).
set_synchronous_commit(_) :-
    \+ getenv("PG_SYNCHRONOUS_COMMIT", "off").

%% close_pg_connection(+Conn)
%
% Close the connection's underlying stream. Best-effort: errors
% during close are swallowed because callers want to dispose of
% the connection regardless of stream state (it may already be
% closed at peer if we're reacting to a wire silent failure).
close_pg_connection(postgresql(Stream)) :-
    catch(close(Stream), _, true).
close_pg_connection(Conn) :-
    Conn \= postgresql(_).

%% pg_query(+Conn, +SQL, +Params, -Result)
%
% Extended protocol with bind parameters on the given connection.
% Conn is the term returned by open_pg_connection/1. Use $1, $2,
% ... placeholders and pass values in Params (each value a list of
% chars, or the atom `null`).
%
% Result is one of:
%   - data([])              for INSERT/UPDATE/DELETE with no RETURNING.
%   - data([Row, ...])      for SELECT or INSERT ... RETURNING.
%   - error(ErrorString)    on a server-reported error.
%
% Throws wire_silent_failure(Detail) when the wire library detects
% a desync (EOF, unexpected response shape). Never silently fails.
pg_query(Conn, SQL, Params, Result) :-
    query(Conn, SQL, Params, Result).

%% pg_query_simple(+Conn, +SQL, -Result)
%
% Simple protocol (no bind params). Use only with SQL that contains
% no caller-controlled values.
pg_query_simple(Conn, SQL, Result) :-
    query(Conn, SQL, Result).

%% pg_transaction(+Conn, :Goal)
%
% Runs Goal inside a BEGIN/COMMIT transaction on the given
% connection. ROLLBACKs and re-raises on throw.
pg_transaction(Conn, Goal) :-
    pg_query_simple(Conn, "BEGIN", _),
    catch(
        ( call(Goal),
          pg_query_simple(Conn, "COMMIT", _) ),
        E,
        ( pg_query_simple(Conn, "ROLLBACK", _),
          throw(E) )
    ).

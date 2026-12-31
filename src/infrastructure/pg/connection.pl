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
    once(password_wait_seconds(Seconds)),
    once(connect_as_settings_change(Pass, Seconds, Conn)),
    set_synchronous_commit(Conn).

connect_as_settings_change(Pass, Seconds, Conn) :-
    connection_attempt(Pass, Attempt),
    connection_or_retry(Attempt, Pass, Seconds, Conn).

connection_or_retry([Conn], _Pass, _Seconds, Conn).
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
    findall(Conn, once(connect(User, Pass, Host, Port, DB, Conn)), Attempt).

%% changed_password(+Refused, +Seconds, -Pass, -SecondsLeft)
%
% The first password in the settings file that is not the refused one.
changed_password(Refused, Seconds, Pass, SecondsLeft) :-
    settings_passwords(Passwords),
    once(password_or_wait(Passwords, Refused, Seconds, Pass, SecondsLeft)).

% A second is spent whichever way this goes on, so that a file and a server
% that never agree cannot keep a worker here.
password_or_wait([Pass], Refused, Seconds, Pass, SecondsLeft) :-
    dif(Pass, Refused),
    Seconds > 0,
    SecondsLeft is Seconds - 1.
password_or_wait(Passwords, Refused, Seconds, Pass, SecondsLeft) :-
    unchanged(Passwords, Refused),
    Seconds > 0,
    sleep(1),
    Seconds1 is Seconds - 1,
    changed_password(Refused, Seconds1, Pass, SecondsLeft).
password_or_wait(_Passwords, _Refused, Seconds, _Pass, _SecondsLeft) :-
    Seconds =< 0,
    throw(pg_connection_refused).

unchanged([], _Refused).
unchanged([Refused], Refused).

password_wait_seconds(0) :-
    \+ getenv("DATABASE_SETTINGS_FILE", _).
password_wait_seconds(Seconds) :-
    getenv("DATABASE_SETTINGS_FILE", _),
    getenv("DATABASE_PASSWORD_WAIT_SECONDS", Chars),
    number_chars(Seconds, Chars).
password_wait_seconds(60) :-
    getenv("DATABASE_SETTINGS_FILE", _),
    \+ getenv("DATABASE_PASSWORD_WAIT_SECONDS", _).

%% settings_passwords(-Passwords)
%
% [Pass] as the settings file holds it now, or [] when it cannot be read or
% holds none.
settings_passwords(Passwords) :-
    findall(Pass, once(settings_password(Pass)), Passwords).

settings_password(Pass) :-
    getenv("DATABASE_SETTINGS_FILE", Path),
    catch(file_chars(Path, Chars), _, false),
    append(["\n", Chars, "\n"], Lines),
    phrase((..., "\nDATABASE_PASSWORD=", line(Pass), "\n", ...), Lines),
    dif(Pass, []).

file_chars(Path, Chars) :-
    open(Path, read, Stream, [type(text)]),
    get_n_chars(Stream, _, Chars),
    close(Stream).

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

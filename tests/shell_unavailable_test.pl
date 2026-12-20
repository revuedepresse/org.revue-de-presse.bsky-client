:- module(shell_unavailable_test, [main/0]).

:- use_module(library(lists)).
:- use_module(library(os)).

:- use_module('../src/os_ext', [
    shell_or_throw/3
]).
:- use_module('../src/temporal', [
    date_iso8601/1,
    date_iso8601_days_ago/2,
    date_iso8601_days_before/3
]).
:- use_module('../src/serialization', [
    beautify_json/2
]).
:- use_module('quads', [run_quads/2]).

/*
Scryer's shell/2 runs commands through $SHELL and fails, without
raising anything, when SHELL is unset or empty (a systemd unit has
none).

Every shell-out goes through os_ext:shell_or_throw/3, which must run
the command under /bin/sh when SHELL is unset or empty, and throw
shell_unavailable/1 when shell/2 still cannot run it (forced here with
a SHELL that does not exist).

The Makefile target starts scryer under `env -u SHELL`; each quad sets
up the SHELL it needs itself.

The quads below are the test: tests/quads.pl reads them back out of
this file. The form this replaces wrapped every goal in a helper that
turned a throw or a failure into a term, so that one could not abort
the suite; a quad that throws or fails is simply a quad that does not
hold.
*/

without_shell :- unsetenv("SHELL").
empty_shell :- setenv("SHELL", "").
missing_shell :- setenv("SHELL", "/nonexistent/shell").

% A command runs with no SHELL set, and /bin/sh is what it ran under.
?- without_shell, shell_or_throw("true", probe, Status).
   Status = 0.

?- without_shell, shell_or_throw("true", probe, _Status), getenv("SHELL", Shell).
   Shell = "/bin/sh".

% An empty SHELL is as good as none.
?- empty_shell, shell_or_throw("true", probe, Status).
   Status = 0.

% The dates a walk needs are computed with no shell set.
?- without_shell, date_iso8601_days_before(2, "2026-10-24T09:30:00.000Z", Date).
   Date = "2026-10-22".

?- without_shell, date_iso8601_days_ago(2, Date), length(Date, Length).
   Length = 20.

?- without_shell, date_iso8601(Date), length(Date, Length).
   Length = 20.

% A SHELL that cannot run anything throws, rather than failing quietly
% as shell/2 does on its own.
?- missing_shell,
   catch(shell_or_throw("true", probe, _Status), shell_unavailable(_Shell), Outcome = threw).
   Outcome = threw.

?- missing_shell,
   catch(date_iso8601_days_before(2, "2026-10-24T09:30:00.000Z", _Date),
         shell_unavailable(_Shell),
         Outcome = threw).
   Outcome = threw.

?- missing_shell,
   catch(beautify_json("/nonexistent-beautify-json-input", _JSON),
         shell_unavailable(_Shell),
         Outcome = threw).
   Outcome = threw.

main :-
    run_quads("tests/shell_unavailable_test.pl", shell_unavailable_test),
    setenv("SHELL", "/bin/sh").

:- initialization(main).

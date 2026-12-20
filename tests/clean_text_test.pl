% Parity tests for src/clean_text.pl. Every case mirrors one from
% next/lib/cleanText.spec.ts or social/linkedin/test/cleanText.spec.ts,
% so the Prolog ingest-side cleaner and the JS legacy-fallback cleaner
% stay behaviour-compatible.
%
% The quads below are the test: tests/quads.pl reads them back out of
% this file. They were a table of case/3 terms walked by a loop, which
% counted its own passes -- the cases are now the queries themselves.
%
% DB-free and HTTP-free.

:- module(clean_text_test, [run_test/0]).

:- use_module('../src/clean_text', [
    clean_text/2,
    repair_mojibake/2
]).
:- use_module('quads', [run_quads/2]).

% repairs Ã© -> é
?- repair_mojibake("CafÃ©", Out).
   Out = "Café".

% repairs Ã¨ -> è
?- repair_mojibake("IsraÃ«l", Out).
   Out = "Israël".

% repairs multiple sequences
?- repair_mojibake("L\'HumanitÃ© attaquÃ©e", Out).
   Out = "L\'Humanité attaquée".

% leaves valid UTF-8 untouched
?- repair_mojibake("Café déjà-vu", Out).
   Out = "Café déjà-vu".

% leaves plain ASCII untouched
?- repair_mojibake("hello world", Out).
   Out = "hello world".

% returns empty string for empty
?- repair_mojibake([], Out).
   Out = [].

% empty -> empty
?- clean_text([], Out).
   Out = [].

% strips wrapping straight quotes
?- clean_text("\"Hello\"", Out).
   Out = "Hello".

% decodes literal backslash-n into LF
?- clean_text("line one\\nline two", Out).
   Out = "line one\nline two".

% decodes escaped quotes inside body
?- clean_text("L\\\'Espagne et l\\\'Italie", Out).
   Out = "L\'Espagne et l\'Italie".

% decodes \xa0\ as space and collapses runs
?- clean_text("1er\\xa0\\mai", Out).
   Out = "1er mai".

% decodes 4-hex \x202f\ (NNBSP) as space
?- clean_text("connue\\x202f\\: attaquer", Out).
   Out = "connue : attaquer".

% decodes 4-hex \x2026 (HORIZONTAL ELLIPSIS)
?- clean_text("voir aussi\\x2026", Out).
   Out = "voir aussi…".

% decodes CSS-style \2f\ as printable ASCII
?- clean_text("A\\2f\\B", Out).
   Out = "A/B".

% strips bare backslashes after other transforms
?- clean_text("foo\\!bar", Out).
   Out = "foo!bar".

% trims surrounding whitespace
?- clean_text("   hello   ", Out).
   Out = "hello".

% repairs mojibake before stripping artefacts
?- clean_text("\"CafÃ©\"", Out).
   Out = "Café".

% does not confuse 2-digit \xa0\ with 4-digit
?- clean_text("1er\\xa0\\mai", Out).
   Out = "1er mai".

% an emoji string passes through unchanged
?- repair_mojibake("🌷 CafÃ©", Out).
   Out = "🌷 CafÃ©".

run_test :-
    run_quads("tests/clean_text_test.pl", clean_text_test).

:- initialization(run_test).

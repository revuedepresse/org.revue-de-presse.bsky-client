% A stored payload is the Prolog string literal of a JSON text, in
% which jq writes line breaks as they are. stored_payload_json_chars/2
% escapes them before reading the literal back, and leaves every other
% character as it is. The quads below are the test: tests/quads.pl
% reads them back out of this file.

:- module(stored_payload_line_break_test, [main/0]).

:- use_module('../src/serialization', [
    stored_payload_json_chars/2
]).
:- use_module('quads', [run_quads/2]).

% A line break between JSON tokens survives the round trip.
?- stored_payload_json_chars("\"{\n  \\\"a\\\": 1\n}\"", JSONChars).
   JSONChars = "{\n  \"a\": 1\n}".

% And an escaped line break inside a JSON string stays escaped.
?- stored_payload_json_chars("\"{\\\"a\\\":\\\"b\\\\nc\\\"}\"", JSONChars).
   JSONChars = "{\"a\":\"b\\nc\"}".

main :-
    run_quads("tests/stored_payload_line_break_test.pl", stored_payload_line_break_test).

:- initialization(main).

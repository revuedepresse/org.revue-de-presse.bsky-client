% Text a handle may be made of. The quad below is the test:
% tests/quads.pl reads it back out of this file.

:- module(has_only_ascii_chars_test, [main/0]).

:- use_module('../../../../src/types/string/formats/has_only_ascii_chars').
:- use_module('../../../quads', [run_quads/2]).

% An emoji is not an ascii character, and the message says where the
% subject went wrong rather than merely that it did.
?- catch(has_only_ascii_chars:has_only_ascii_chars("😅.test"), type_error(Message), true).
   Message = 'Subject must start with an ascii char.'.

main :-
    run_quads("tests/types/string/formats/has_only_ascii_chars_test.pl", has_only_ascii_chars_test).

:- initialization(main).

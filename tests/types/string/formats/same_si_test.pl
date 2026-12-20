% Two pieces of text are the same text, or say which two they were.
% The quads below are the test: tests/quads.pl reads them back out of
% this file.

:- module(same_si_test, [main/0]).

:- use_module('../../../../src/types/string/formats/same_si').
:- use_module('../../../quads', [run_quads/2]).

?- catch(same_si:same_si("%", "i"), E, true).
   E = error_must_be_same("%", "i").

?- same_si:same_si("%", "%").
   true.

main :-
    run_quads("tests/types/string/formats/same_si_test.pl", same_si_test).

:- initialization(main).

% What an at-identifier is, written as the toplevel says it: a query,
% and the answer it gives. The quads are the test -- tests/quads.pl
% reads them back out of this file and checks each against the module
% imported below.

:- module(at_identifier_test, [main/0]).

:- use_module(library(os)).

:- use_module('../../../../src/types/string/formats/at_identifier').
:- use_module('../../../quads', [run_quads/2]).

% A handle is a valid at-identifier.
?- at_identifier:is_valid_at_identifier("i9.A-3").
   true.

% So is a DID, down to the underscore a DID may end on.
?- at_identifier:is_valid_at_identifier("did:web:i%3Ad_").
   true.

% A handle needs two labels.
?- catch(at_identifier:is_valid_at_identifier("i%3A"), E, true).
   E = error_must_have_two_labels_at_least.

% Percent signs are not among the characters a label may carry.
?- catch(at_identifier:is_valid_at_identifier("i%.3A"), E, true).
   E = type_error('Subject must contain only allowed characters.').

% A label does not start with a digit, nor with a hyphen, nor end on one.
?- catch(at_identifier:is_valid_at_identifier("i9.3A"), E, true).
   E = error_must_not_start_with_digit.

?- catch(at_identifier:is_valid_at_identifier("i9.-3A"), E, true).
   E = error_must_not_start_with(-).

?- catch(at_identifier:is_valid_at_identifier("i9.3A-"), E, true).
   E = error_must_not_end_with(-).

% `did:` and nothing else is empty where a method belongs.
?- catch(at_identifier:is_valid_at_identifier("did:"), E, true).
   E = error_must_not_be_empty.

% A DID is three segments: the scheme, a method and an identifier.
?- catch(at_identifier:is_valid_at_identifier("did:method"), E, true).
   E = error_not_enough_segments.

% And the method is one of those this collector knows.
?- catch(at_identifier:is_valid_at_identifier("did:method:id"), E, true).
   E = error_method_must_be_supported.

% A percent escape takes two hexadecimal digits, and cannot be the last
% thing in the identifier.
?- catch(at_identifier:is_valid_at_identifier("did:web:i%10d"), E, true).
   E = error_invalid_percent_encoding.

?- catch(at_identifier:is_valid_at_identifier("did:web:i%30d%"), E, true).
   E = error_identifier_must_not_end_with('%').

% A trailing colon leaves the last segment empty.
?- catch(at_identifier:is_valid_at_identifier("did:web:i%3Ad:"), E, true).
   E = error_must_not_be_empty.

main :-
    setenv("ENVIRONMENT", "production"),
    run_quads("tests/types/string/formats/at_identifier_test.pl", at_identifier_test).

:- initialization(main).

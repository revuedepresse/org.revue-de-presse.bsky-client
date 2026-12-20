% What a DID identifier is, written as the toplevel says it. The quads
% below are the test: tests/quads.pl reads them back out of this file.

:- module(did_identifier_test, [main/0]).

:- use_module(library(os)).

:- use_module('../../../../src/types/string/formats/did_identifier').
:- use_module('../../../quads', [run_quads/2]).

% Which characters a DID may carry.
?- catch(did_identifier:has_only_allowed_chars("_!%1-test.0fr"), type_error(E), true).
   E = 'Subject must contain only allowed characters.'.

?- did_identifier:has_only_allowed_chars("_%1-test.0fr").
   true.

% The prefix every DID starts on.
?- did_identifier:must_start_with("did:", "did:").
   true.

?- catch(did_identifier:must_start_with("_did:stuff", "did:"), E, true).
   E = error_must_start_with("did:").

% A method is a lowercase-alphabetic segment of its own, neither
% missing nor empty.
?- catch(did_identifier:must_have_valid_method_format("did:A"), E, true).
   E = error_not_enough_segments.

?- catch(did_identifier:must_have_valid_method_format("did:A:"), E, true).
   E = error_must_not_be_empty.

?- catch(did_identifier:must_have_valid_method_format("did:A:id"), E, true).
   E = error_method_must_be_lowercase_alpha_only.

?- did_identifier:must_have_valid_method_format("did:a:id").
   true.

% The identifier is the last segment, and there is no segment after it.
?- catch(did_identifier:must_have_valid_identifier_format("did:a:id:"), E, true).
   E = error_too_many_segments.

?- catch(did_identifier:must_have_valid_identifier_format("did:a:id%"), E, true).
   E = error_identifier_must_not_end_with('%').

?- catch(did_identifier:must_have_valid_identifier_format("did:a:id:rest"), E, true).
   E = error_too_many_segments.

% Only the methods this collector knows are accepted.
?- catch(did_identifier:is_valid_did_identifier("did:weba:i%3A_d-0"), E, true).
   E = error_method_must_be_supported.

?- did_identifier:is_valid_did_identifier("did:web:i_d-0").
   true.

?- did_identifier:is_valid_did_identifier("did:plc:i%3A_d-0").
   true.

% A percent escape takes two characters after the sign, and they have to
% be hexadecimal digits.
?- catch(did_identifier:must_have_valid_percent_encoding("i%%"), E, true).
   E = error_must_have_at_least_n_characters(2).

?- catch(did_identifier:must_have_valid_percent_encoding("i%1"), E, true).
   E = error_must_have_at_least_n_characters(2).

?- catch(did_identifier:must_have_valid_percent_encoding("i%1A"), E, true).
   E = error_invalid_percent_encoding.

% Text with no percent sign has nothing to escape, and a well-formed
% escape passes.
?- did_identifier:must_have_valid_percent_encoding("i3A").
   true.

?- did_identifier:must_have_valid_percent_encoding("i%3A").
   true.

main :-
    setenv("LOG_LEVEL", "info"),
    run_quads("tests/types/string/formats/did_identifier_test.pl", did_identifier_test).

:- initialization(main).

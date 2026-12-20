% What a handle is, written as the toplevel says it. The quads below
% are the test: tests/quads.pl reads them back out of this file.
%
% Where a rule depends on the environment, the query sets it: the old
% form set it between cases, which left the rules depending on the
% order the cases happened to run in.

:- module(handle_test, [main/0]).

:- use_module(library(lists)).
:- use_module(library(os)).

:- use_module('../../../../src/types/string/formats/handle').
:- use_module('../../../quads', [run_quads/2]).

% A handle is at most 253 characters. 254 is one too many.
?- append(["0123401234012340123401234012340123401234012340123401234012340123401234012340123401234012340123401234",
           "0123401234012340123401234012340123401234012340123401234012340123401234012340123401234012340123401234",
           "123401234012340123401234012340123401234012340123401234"], Subject),
   \+ handle:has_valid_length(Subject).
   true.

?- append(["0123401234012340123401234012340123401234012340123401234012340123401234012340123401234012340123401234",
           "0123401234012340123401234012340123401234012340123401234012340123401234012340123401234012340123401234",
           "12340123401234012340123401234012340123401234012340123"], Subject),
   handle:has_valid_length(Subject).
   true.

% Two labels at least.
?- catch(handle:has_two_labels_at_least("jay"), E, true).
   E = error_must_have_two_labels_at_least.

?- handle:has_two_labels_at_least("jay.bsky").
   true.

% Neither a leading nor a trailing period.
?- catch(handle:has_no_proceeding_ascii_period(".jay.bsky"), E, true).
   E = error_must_not_start_with('.').

?- handle:has_no_proceeding_ascii_period("jay.bsky").
   true.

?- catch(handle:has_no_trailing_ascii_period("jay.bsky."), E, true).
   E = error_must_not_end_with('.').

?- handle:has_no_trailing_ascii_period("jay.bsky").
   true.

% A label of 64 characters is one too long; 63 passes.
?- catch(handle:with_labels_having_valid_length("0123401234012340123401234012340123401234012340123401234012340123.0"), E, true).
   E = invalid_label_length.

?- handle:with_labels_having_valid_length("012340123401234012340123401234012340123401234012340123401234012.0").
   true.

% Which characters a label may carry, and what it may begin or end on.
?- catch(handle:has_only_allowed_chars("jo@hn"), type_error(Message), true).
   Message = 'Subject must contain only allowed characters.'.

% The atom is parenthesised because Scryer reads a trailing `-`, quoted
% or not, as a prefix operator still waiting for its argument.
?- catch(handle:not_starting_with_hyphen("-john"), error_must_not_start_with(C), true).
   C = (-).

% not_ending_with_hyphen/1 is what carries this rule. The case this
% replaces asked has_only_allowed_chars/1, which does not enforce it and
% does not throw -- and passed anyway, because the old assertion
% compared its expected atom against an unbound variable by unification.
?- catch(handle:not_ending_with_hyphen("john-"), error_must_not_end_with(C), true).
   C = (-).

?- handle:not_ending_with_hyphen("john").
   true.

?- catch(handle:not_starting_with_digit("0john"), E, true).
   E = error_must_not_start_with_digit.

?- handle:not_starting_with_digit("j0ohn").
   true.

% `test` is a handle's top-level domain in development and in testing,
% and is not one in production.
?- setenv("ENVIRONMENT", "development"), handle:not_disallowed_top_level_domain("test").
   true.

?- setenv("ENVIRONMENT", "testing"), handle:not_disallowed_top_level_domain("test").
   true.

?- setenv("ENVIRONMENT", "production"),
   catch(handle:not_disallowed_top_level_domain("test"), E, true).
   E = disallowed_top_level_domain("test").

% `arpa` is disallowed whichever environment this runs in.
?- setenv("ENVIRONMENT", "testing"),
   catch(handle:not_disallowed_top_level_domain("arpa"), E, true).
   E = disallowed_top_level_domain("arpa").

% The rule reaches the last label of a handle, not only a bare domain.
?- setenv("ENVIRONMENT", "production"),
   catch(handle:with_last_label_distinct_from_disallowed_top_level_domain("joe.onion"), E, true).
   E = disallowed_top_level_domain("onion").

% And all of it together.
?- catch(handle:is_valid_handle("test.-0fr"), E, true).
   E = error_must_not_start_with(-).

?- catch(handle:is_valid_handle("test.0-.fr"), E, true).
   E = error_must_not_end_with(-).

?- catch(handle:is_valid_handle("test.0fr"), E, true).
   E = error_must_not_start_with_digit.

?- setenv("ENVIRONMENT", "production"), handle:is_valid_handle("test.fr").
   true.

main :-
    setenv("LOG_LEVEL", "info"),
    run_quads("tests/types/string/formats/handle_test.pl", handle_test).

:- initialization(main).

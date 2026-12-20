% Where a subject comes apart, and into what. The quads below are the
% test: tests/quads.pl reads them back out of this file.

:- module(split_subject_test, [main/0]).

:- use_module('../../../../src/types/string/formats/split_subject').
:- use_module('../../../quads', [run_quads/2]).

% The subject has to be ground: there is nothing to split otherwise.
?- catch(split_subject:split_subject(_Handle, '.', ["jay","bsky"]), instantiation_error(Message), true).
   Message = 'Subject must be ground.'.

% A separator on its own leaves an empty label either side of it.
?- split_subject:split_subject(".", '.', Labels).
   Labels = ["",""].

% No separator, one label.
?- split_subject:split_subject("jay", '.', Labels).
   Labels = ["jay"].

?- split_subject:split_subject("jay.bsky", '.', Labels).
   Labels = ["jay","bsky"].

?- split_subject:split_subject("jay.bsky.social", '.', Labels).
   Labels = ["jay","bsky","social"].

% A label may be a digit, may carry hyphens inside it, and keeps the
% case it was written in.
?- split_subject:split_subject("8.cn", '.', Labels).
   Labels = ["8","cn"].

?- split_subject:split_subject("name.t--t", '.', Labels).
   Labels = ["name","t--t"].

?- split_subject:split_subject("XX.LCS.MIT.EDU", '.', Labels).
   Labels = ["XX","LCS","MIT","EDU"].

?- split_subject:split_subject("a.co", '.', Labels).
   Labels = ["a","co"].

% Punycode labels are labels like any other: the `xn--` prefix is not
% treated apart.
?- split_subject:split_subject("xn--notarealidn.com", '.', Labels).
   Labels = ["xn--notarealidn","com"].

?- split_subject:split_subject("xn--fiqa61au8b7zsevnm8ak20mc4a87e.xn--fiqs8s", '.', Labels).
   Labels = ["xn--fiqa61au8b7zsevnm8ak20mc4a87e","xn--fiqs8s"].

?- split_subject:split_subject("xn--ls8h.test", '.', Labels).
   Labels = ["xn--ls8h","test"].

?- split_subject:split_subject("example.t", '.', Labels).
   Labels = ["example","t"].

% The separator is whichever one it is asked for: a DID splits on the
% colon, and a trailing one leaves the last label empty.
?- split_subject:split_subject("did:a:id", ':', Labels).
   Labels = ["did","a","id"].

?- split_subject:split_subject("did:a:id:", ':', Labels).
   Labels = ["did","a","id",""].

main :-
    run_quads("tests/types/string/formats/split_subject_test.pl", split_subject_test).

:- initialization(main).

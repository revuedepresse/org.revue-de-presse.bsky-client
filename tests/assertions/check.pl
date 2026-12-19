/* Drives LPTP over the lemma var/assertion-to-lptp.pl produced from the
   assertions in paper-examples.pl, against the program in plus.pl.

   Consulted after LPTP itself; ASSERTIONS_DIR arrives from the Makefile and
   binds LPTP's $(proofs) alias, because LPTP resolves a relative path against
   the directory of the file that loaded it, not the working directory. */

:- use_module(library(os)).

main_check :-
    getenv("ASSERTIONS_DIR", Chars),
    atom_chars(Dir, Chars),
    set(proofs, Dir),
    compile_gr($(proofs)/plus),
    check($(proofs)/paper).

:- initialization(main_check).

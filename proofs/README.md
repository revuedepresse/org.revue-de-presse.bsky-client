# Machine-checked proofs of the link handling

Sixteen of the twenty-two laws in `obligations.tsv` are proven and machine-
checked; five are partial and one is open. The checker's own verdict is
reproduced, not committed: `make check-proofs` writes it to `proofs/check.log`, which is
generated and ignored, as are the `.gr` and `.thm` files LPTP compiles and
the LaTeX it renders under `proofs/latex/`. Run it to see `recogniser o.k.`,
`planner o.k.`, `arithmetic o.k.` and `facets o.k.` for yourself.

LPTP (Stärk's Logic Program Theorem Prover, running on Scryer Prolog via
[contrib-lptp], branch `lptp_and_scryer-prolog`) machine-checks theorems about
pure Prolog. What it is here to check is the part of this collector that can
lose a link: the address rewriter in `src/link_shortener.pl`, the expansion
planner in `src/infrastructure/link/unfurl.pl`, the ledger's verdicts in
`src/infrastructure/repository/repository_publication_link.pl`, and the facet
substitution in `src/facet_text.pl`, which reads back the addresses Bluesky
stores cut short.

    make proofs-setup   # clone and build the checker into tmp/lptp (idempotent)
    make check-proofs   # check every proof file listed in check.pl; log in check.log

`check-proofs` reads its verdict out of `check.log`, not out of the exit
status: LPTP reports a rejected proof as a message and leaves Prolog's exit
code at 0, so a run in which every lemma failed looks, from the shell, exactly
like a clean one. It also counts the `o.k.` lines against the `check(` goals in
`check.pl`, because a proof file missing its `:- bye(<name>).` terminator is
never finalised and its lemmas are never checked -- and a file that was never
opened is as silent as one that passed.

## Why the denominator comes first

`obligations.tsv` is the point of this directory today. It lists one row per
law we intend to prove, written from the code paths that can lose links rather
than from the proofs that exist, so a law nobody has approached is a visible
open row instead of an absence. Eleven of the fourteen are proven and three
are partial, each saying in its own words what is missing. A
list of proofs
could never have said that; neither can a test suite, because a test covers the
one input written in it and an obligation is a statement about every input.

Read the count with:

    make check-proof-obligations

## Why the last two groups are there

The planner rows (`P1`-`P3`) and the ledger row (`L1`) exist because an
unproven version of them cost 812 links. A first run met some
eight hundred shortened links it had never seen and asked about all of them
back to back; the redirector stopped answering, its `403` block pages were read
as a verdict on the links, and 812 live addresses were written off as dead. The
budget, the pacing, and the distinction between `blocked` and `dead` were the
fix. They are also exactly the kind of invariant a passing test cannot defend:
the budget is a counter threaded by hand through `expansion_pairs/4`, and
nothing but a proof says that thread is never dropped on some path through a
day's worth of links.

## Adding a proof

LPTP checks pure Prolog, not the shipped modules. There are two ways to give it
something to read, and this directory now uses both.

**A mirror**, which is what `recogniser.pl` and `planner.pl` are: the shipped
clauses restated in LPTP's fragment (reified conditions unfolded to clausal
dispatch, `if_/3` expanded, library calls restated). Put it in `kernel/`,
compile it with `compile_gr($(proofs)/kernel/<name>)` in `check.pl`, and add one
`check($(proofs)/<file>)` goal per proof file. A mirror owes its own obligation,
row `P4`: nothing mechanically establishes that it agrees with `src/`, and the
bridge test compares the two on a corpus rather than proving them equal.

**A projection**, which is what `facets.pl` is. `src/facet_text.pl` is split by
a marker comment: above it the shell, which may use `dif/2`, `findall/3` and
Scryer builtins; below it a core written in the fragment LPTP reads, with
nothing but `is/2`, `<`, `=<`, `\+` and clausal dispatch.
`var/project-facet-core.sh` concatenates a header with everything below the
marker, and `make check-proofs` regenerates the projection and refuses to pass
if it differs from the committed `facets.pl` by one character. The subject of
those proofs is therefore the text the collector ships, and `P4` does not apply
to them. What they owe instead is `P5`: LPTP proves nothing about arithmetic, so
`kernel/arithmetic.pr` states five axioms about `<`, `=<` and `is/2` -- exactly
the five the proofs cite, since an axiom nothing uses is assumption surface for
nothing. Prefer a projection where the code can be written in the
fragment: a short list of arithmetic axioms a reader can check by eye is a
smaller debt than an open-ended comparison of two programs.

Paths: the Makefile owns the only two absolute paths involved, `LPTP_ROOT_DIR`
and `PROOFS_DIR`. Every file reference goes through LPTP's `$(proofs)` alias,
because LPTP resolves a relative path against the directory of the file that
loaded it rather than the working directory.

[contrib-lptp]: https://github.com/thierrymarianne/contrib-lptp

## What is wanted and not proven

These belong here, in prose, rather than in `obligations.tsv`: a row in that
file means a law with a checked proof attached, so anything short of that has
to be written where no tool can read it as a guarantee.

- **`shortened_url_t/2` is total** — that every address gets a verdict rather
  than a failure. The bridge found a live instance the first time it ran over
  the collected corpus: given `chrome-error://chromewebdata/`, which the
  browser resolver had left among its results, the predicate fails instead of
  answering false, because `url_after_scheme/2` has no clause for an address
  that is neither http nor https. Nothing reaches it that way today —
  `shortened_urls_in_text/2` only ever passes it what `urls_in_text/2` found,
  and that is always http(s) — but `tfilter/3` over a failing condition fails
  the whole scan, and the post is then stored with no expansion at all. What
  is proven today is that there is at most one verdict and that it is true or
  false; that there is always one needs groundness reasoning these proofs do
  not set up.
- **The mirrors are complete**, not merely in agreement on the corpus. The
  bridge compares them on the addresses the rankings actually carry and on
  posts built from the shapes production sends; it does not prove the
  relations equal for every input.
- **`chars_utf8bytes/2` round-trips.** It does not, and exhaustive enumeration
  found where: a byte range cutting a two-byte character in half splices
  invalid UTF-8, and decoding substitutes U+FFFD -- 172 of 172 such cases
  corrupted the post. The module now refuses those ranges (row `F7`), so the
  round trip holds of every byte list it actually builds, but that refusal is
  not provable in the core, which treats bytes as opaque and has no notion of
  a character. The rest of the gap stands as written: The facet laws (`F1`, `F2`, `F4`) are
  about splicing one list into another, and `proofs/kernel/facets.pl` says
  nothing about what a byte is -- deliberately, because the laws hold of the
  byte list whatever the encoding maps it to. What is therefore not proven is
  the step on either side of them: that converting the text to UTF-8 and back
  returns the text. It is a Scryer builtin, outside anything LPTP can read,
  and it is the reason the module indexes bytes at all -- Bluesky measures a
  facet in bytes, so a character-indexed substitution is correct until the
  first accented letter and wrong after it. `tests/facet_text_test.pl` pins
  that with an accented-prefix case; nothing proves it.
- **`text_with_whole_addresses/3` is total** -- that every post gets a text
  back rather than a failure. The same gap as `shortened_url_t/2` above and
  for the same reason: `describes_text/3` admits only `0 #=< Start #=< End
  #=< Total`, which is what lets the mirror use natural numbers at all, but a
  facet whose range is out of order or past the end of the text is dropped by
  a constraint rather than answered about, and the proofs do not set up the
  groundness reasoning that would turn "at most one answer" into "always one".
- **The ordering the facet laws assume is the ordering the module
  produces.** This was the open row `F3`, discharged by reading an insertion
  sort. It is now proven, and not of the sort: the pass refuses any range
  reaching beyond the limit it was offered, and the limit offered to the rest
  of the list is the start of the range just kept
  (`facets:accept:head:bounded`, `facets:accept:tail`). What remains is the
  length of the list. `F6` proves that the NEXT accepted range still indexes
  the bytes Bluesky measured; carrying that down a list of any length needs a
  relation over the whole list -- "every start here is at or above m" -- and
  the module has no such predicate. Adding one to carry a proof would put dead
  code in the collector, so `F2` stays partial and
  `tests/facet_laws_enumeration_test.pl` closes it by exhaustion for the
  shapes that occur: 0, 1 and 2 ranges over every pair of offsets, 39111
  cases, every law holding unconditionally.

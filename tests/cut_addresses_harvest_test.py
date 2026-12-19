"""Which cut addresses can be put back, and from what.

Bluesky stores a long address twice: the display form in the post's text, cut
short with an ellipsis, and the whole address in the record's facets. The
harvester pairs the two. Every rule below cost a wrong measurement to find, so
each is pinned here rather than left to the regex:

  * the escape boundary -- stored text is escaped, so a link on its own line is
    preceded by the two characters `\\` and `n`. Stripping a leading n/t/r
    unconditionally reads 99% of addresses correctly and eats the `r` of
    rue89bordeaux.com; the rule is to strip it only when the backslash is
    really there;
  * www -- a post may write an address the facet spells with www, or the
    reverse;
  * a short prefix is no evidence: two articles by one publisher share their
    first characters, so a prefix too short to distinguish them is refused
    rather than guessed;
  * a pattern that spans two links matches neither, and must be reported
    rather than paired with whichever URL happens to be first.

Run: python3 -I ./tests/cut_addresses_harvest_test.py
"""
import importlib.util
import os
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
SOURCE = os.path.join(HERE, os.pardir, 'var', 'harvest-cut-addresses.py')

spec = importlib.util.spec_from_file_location('harvest', SOURCE)
harvest = importlib.util.module_from_spec(spec)
spec.loader.exec_module(harvest)

FACETS = [
    'https://www.youtube.com/watch?v=X0HYRAfeD6o&t=1234s',
    'https://rue89bordeaux.com/2025/11/une-enquete-au-long-cours/',
    'https://www.lesjours.fr/obsessions/une-obsession/ep1-le-debut/',
]

CASES = [
    # label, stored text, expected pairs
    ('a cut address on its own line, after an escaped newline',
     'un article\\nwww.youtube.com/watch?v=X0HY...',
     [('www.youtube.com/watch?v=X0HY...',
       'https://www.youtube.com/watch?v=X0HYRAfeD6o&t=1234s')]),

    ('a host whose own first letter is r, after an escape',
     'a lire\\nrue89bordeaux.com/2025/11/une-enq...',
     [('rue89bordeaux.com/2025/11/une-enq...',
       'https://rue89bordeaux.com/2025/11/une-enquete-au-long-cours/')]),

    ('a host whose first letter is n, not preceded by a backslash',
     'voir nrue89bordeaux.com/2025/11/une-enq...',
     []),

    ('the post omits the www the facet carries',
     'voir lesjours.fr/obsessions/une-obs...',
     [('lesjours.fr/obsessions/une-obs...',
       'https://www.lesjours.fr/obsessions/une-obsession/ep1-le-debut/')]),

    ('a literal ellipsis, not three dots',
     'voir www.youtube.com/watch?v=X0HY\u2026',
     [('www.youtube.com/watch?v=X0HY\u2026',
       'https://www.youtube.com/watch?v=X0HYRAfeD6o&t=1234s')]),

    ('a prefix too short to tell two articles apart is refused',
     'voir lesjours.fr/o...',
     []),

    ('a pattern spanning two links pairs with neither',
     'dons\\nnarval.info/dons\\n\\nwww.youtube.com/watch?v=EmcK...',
     []),

    ('an address the facets do not carry',
     'voir www.mediapart.fr/journal/une-autre-enq...',
     []),
]


def main():
    failures = []
    for label, text, expected in CASES:
        got = sorted(harvest.pairs_in(text, FACETS))
        if got != sorted(expected):
            failures.append('%s:\n     expected %r\n     got      %r'
                            % (label, sorted(expected), got))
    for problem in failures:
        print('FAIL ' + problem)
    if failures:
        print('%d of %d checks failed' % (len(failures), len(CASES)))
        return 1
    print('all %d checks passed' % len(CASES))
    return 0


if __name__ == '__main__':
    sys.exit(main())

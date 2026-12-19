"""Pair the addresses Bluesky cut short with the whole ones stored beside them.

Bluesky stores a long address twice: the display form in the post's text, cut
short with an ellipsis, and the whole address in the record's facets. Our
pipeline keeps the text, so the ranking files and the pages built from them
carry a prefix with no tail -- and a prefix with no tail has no redirect to
follow, unlike a shortened address. It can only be read back out of the
facets, which is what this does.

Nothing here reaches the network, and nothing here writes: it reads the two
columns and prints the pairs it is sure of, as the same `{address: whole}`
object `rewrite-ranking-files.py` already consumes. The caller decides what to
do with them.

Four rules decide "sure of", and every one of them cost a wrong measurement:

  * The stored text is escaped, so a link on its own line is preceded by the
    two characters `\\` and `n`, whose second reads as part of the host.
    Stripping a leading n/t/r unconditionally recovers 97% of addresses and
    eats the `r` of rue89bordeaux.com; stripping it only where the backslash
    is really there recovers 99.96%.
  * A post may write an address the facet spells with `www.`, or the reverse,
    so both spellings of the facet are offered to the prefix.
  * A prefix too short to tell two of a publisher's articles apart is refused
    rather than guessed: a host and one path character would match whichever
    facet came first.
  * A pattern that spans two links -- `narval.info/dons\\n\\nwww.youtube.com/
    watch?v=EmcK...` -- belongs to neither and is reported, not paired. Seven
    addresses in the whole corpus are of this kind.

Usage:
    python3 -I harvest-cut-addresses.py <days> [--psql psql] > map.json
"""
import json
import os
import re
import subprocess
import sys

# A cut address: a host, a path, then the ellipsis that ends it. The path is
# allowed query characters because the ellipsis, not the charset, is what stops
# it.
CUT = re.compile(r'((?:https?://)?[\w.-]+\.[a-z]{2,}/[^\s"]*?(?:\.\.\.|…))', re.I)
URL = re.compile(r'https?://[^\s"\')]+', re.I)
ELLIPSIS = re.compile(r'(?:\.\.\.|…)$')

# How much path a prefix must carry before it is evidence rather than a guess.
MIN_PATH = 8


def bare(url):
    return re.sub(r'^https?://', '', url, flags=re.I)


def spellings(url):
    """A facet address as the post may have written it: as it stands, and
    without the `www.` a post often leaves out."""
    stripped = bare(url)
    if stripped.lower().startswith('www.'):
        return [stripped, stripped[4:]]
    return [stripped]


def unescaped(text, start, token):
    """Drop the `n` of an escaped newline from the head of a match, and only
    then: a host whose own first letter is n, t or r keeps it."""
    if start > 0 and text[start - 1] == '\\' and token[:1].lower() in ('n', 't', 'r'):
        return token[1:]
    return token


def pairs_in(text, facet_urls):
    """Every (cut address, whole address) this post's own facets can settle."""
    found = {}
    for match in CUT.finditer(text):
        token = unescaped(text, match.start(), match.group(1))
        prefix = bare(ELLIPSIS.sub('', token))
        _, _, path = prefix.partition('/')
        if len(path) < MIN_PATH:
            continue
        whole = next((url for url in facet_urls
                      for spelling in spellings(url)
                      if spelling.startswith(prefix)), None)
        if whole is not None:
            found[token] = whole
    return list(found.items())


# The worker's own test for a base64 column, not a naive decode: some
# publication rows store their text plain. `ust_api_document` is always base64,
# but holds a Prolog term rather than JSON, so this test -- which expects a
# leading I or W -- does not apply to it and it is decoded outright.
def base64_test(column):
    return ("({c} ~ E'^[A-Za-z0-9+/=\\n]+$' "
            "AND length(replace({c}, chr(10), '')) % 4 = 0 "
            "AND left({c}, 1) IN ('I', 'W'))").format(c=column)


def decoded(column):
    return ("CASE WHEN {test} THEN convert_from(decode(replace({c}, chr(10), ''), "
            "'base64'), 'UTF8') ELSE {c} END").format(test=base64_test(column), c=column)


def query(days):
    return """
COPY (
  SELECT {text},
         convert_from(decode(s.ust_api_document, 'base64'), 'UTF8')
    FROM public.publication p
    JOIN public.weaving_status s ON s.ust_status_id = p.document_id
   WHERE p.document_id LIKE 'at://%'
     AND p.published_at >= NOW() - INTERVAL '{days} days'
     AND {text} ~ '[.][.][.]|…'
) TO STDOUT WITH (FORMAT csv)
""".format(text=decoded('p.text'), days=int(days))


def main():
    days = sys.argv[1] if len(sys.argv) > 1 else '500'
    psql = os.environ.get('RESTORING_PSQL', 'psql')
    rows = subprocess.run(psql.split() + ['--no-psqlrc', '--quiet',
                                          '--set', 'ON_ERROR_STOP=1',
                                          '-c', query(days)],
                          capture_output=True, text=True, check=True).stdout

    import csv
    csv.field_size_limit(10_000_000)
    pairs, scanned, cut, missed = {}, 0, 0, 0
    for text, document in csv.reader(rows.splitlines()):
        scanned += 1
        facets = URL.findall(document)
        settled = dict(pairs_in(text, facets))
        pairs.update(settled)
        for match in CUT.finditer(text):
            token = unescaped(text, match.start(), match.group(1))
            prefix = bare(ELLIPSIS.sub('', token))
            if len(prefix.partition('/')[2]) < MIN_PATH:
                continue
            cut += 1
            if token not in settled:
                missed += 1

    print('rows scanned      : %d' % scanned, file=sys.stderr)
    print('cut addresses     : %d' % cut, file=sys.stderr)
    print('paired            : %d' % (cut - missed), file=sys.stderr)
    print('left alone        : %d' % missed, file=sys.stderr)
    print('distinct addresses: %d' % len(pairs), file=sys.stderr)
    json.dump(pairs, sys.stdout, ensure_ascii=False)


if __name__ == '__main__':
    main()

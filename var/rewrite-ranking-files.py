"""Put the article's address into the ranking files, in place, in every spelling.

The files under shared/publications are what the API serves: one per day per
list, generated when the day was ranked. They are rewritten here by
substituting the addresses themselves, NOT by re-ranking: re-running the
ranking query today would compute a different top ten from today's popularity
numbers and quietly rewrite published history.

Four spellings have to be reached.

  * The address written in full, `https://l.x/abc`.
  * The same with every solidus escaped, `https:\\/\\/l.x\\/abc`, which is how
    the older encoder wrote it.
  * The address written with no scheme at all, `u.afp.com/Symi`, which is
    Bluesky's display form and by far the commonest: 429 distinct addresses
    against 18 written in full. The served files carry no facets, so the front
    end supplies the scheme when it linkifies; replacing bare with bare keeps
    that working and keeps the text as its author's client wrote it.
  * The bare address with its one solidus escaped.

This is the same substitution rewrite-json3.py performed, by a different
route. That one compiled a pattern per pair per spelling -- 17,508 of them --
and swept all 5,401 files with each: 94 million scans of 879MB, which after
thirteen hours of CPU had not finished a dry run. Here one pattern recognises
*any* shortened address, in any of the four spellings, and the replacement
function looks the match up in the ledger. One pass per file, so the cost is
the corpus read once, not once per pair.

The lookup also removes a hazard the per-pair sweep carried: matching a
literal prefix, `l.x/abc` would have matched inside `l.x/abcd` and corrupted
it. Here the path is consumed maximally and then looked up, so an unknown
code is left alone.

A bare address needs a left boundary, or `bit.ly/x` would also match inside
`foo.bit.ly/x` and inside an archived `.../web/2023/bit.ly/x`.

Each file keeps its inode, so its owner, mode and ACL survive -- which a
write-to-temp-and-rename would not.
"""
import json
import os
import re
import sys

MAP, DIRECTORY = sys.argv[1], sys.argv[2]
DRY = '--apply' not in sys.argv


def plain(url):
    return json.dumps(url, ensure_ascii=False)[1:-1]


def escaped(url):
    return json.dumps(url, ensure_ascii=True)[1:-1].replace('/', '\\/')


def bare(url):
    return re.sub(r'^https?://', '', url)


with open(MAP, encoding='utf-8') as handle:
    pairs = json.load(handle)

# Two indexes, because a bare occurrence names no scheme and the ledger keys
# all carry one: the bare spelling is resolved through the ledger's own idea
# of which scheme that address has, never through a guessed `https://`.
by_full = {}
by_bare = {}
for short, expanded in pairs.items():
    by_full[short] = expanded
    by_bare[bare(short)] = expanded

# A cut address is keyed by its lookup form: no scheme, real soliduses, and
# one spelling of the ellipsis. The served files write that ellipsis three
# ways -- three full stops, a literal one, and the escape `\u2026`, whose
# characters on disk are a backslash and `u2026` -- and the ledger may hold
# either of the first two, so both sides are canonicalised before they meet.
ELLIPSIS = re.compile(r'(?:\.\.\.|\u2026|\\u2026)$')


def cut_key(text):
    return ELLIPSIS.sub('...', bare(text.replace('\\/', '/')))


by_cut = {}
for short in pairs:
    if ELLIPSIS.search(short):
        by_cut[cut_key(short)] = pairs[short]

hosts = sorted({key.split('/', 1)[0] for key in by_bare}, key=len, reverse=True)
host_alternation = '|'.join(re.escape(host) for host in hosts)

# `\\?/` is a solidus that may wear a backslash, which is what tells the two
# generations of encoder apart. The full form is tried first and, being
# earlier in the text, wins anyway; the bare form carries the boundary.
PATTERN = re.compile(
    # A cut address is recognised first. The shortener alternatives below stop
    # at the first character outside `[A-Za-z0-9_%-]`, so against
    # `watch?v=X0HY...` they would match `watch`, look that up, miss, and
    # consume the prefix -- leaving the ellipsis unreachable. This alternative
    # is anchored on the ellipsis instead, which is what makes it safe to let
    # the path run over query characters at all.
    r'(?:(?<=\\n)|(?<=\\t)|(?<=\\r)|(?<![A-Za-z0-9./_-]))'
    r'(?P<cut>(?:https?:(?:\\?/){2})?(?:' + host_alternation + r')'
    r'(?:\\?/)[^\s"]*?(?:\.\.\.|\u2026|\\u2026))'
    r'|'
    r'(?P<full>https?:(?:\\?/){2}(?:' + host_alternation + r')(?:\\?/)[A-Za-z0-9_%-]+)'
    r'|'
    # A bare address needs a left boundary, or `bit.ly/x` would also match
    # inside `foo.bit.ly/x`. That boundary cannot be "the preceding character
    # is not a hostname character", because the stored text is escaped: a link
    # written on its own line is preceded by `\n`, two characters whose second
    # is the letter `n`. Reading that as a hostname character skips every
    # address after a line break -- most of this corpus, whose convention is
    # arrow, line break, link. So an escape counts as a boundary too, while a
    # genuine letter still does not: `nbit.ly/x` stays as it is.
    r'(?:(?<=\\n)|(?<=\\t)|(?<=\\r)|(?<![A-Za-z0-9./_-]))'
    r'(?P<bare>(?:' + host_alternation + r')(?:\\?/)[A-Za-z0-9_%-]+)'
)

hits = {}
misses = {}


def substitute(match):
    text = match.group(0)
    was_escaped = '\\/' in text
    spell = escaped if was_escaped else plain
    key = text.replace('\\/', '/')

    if match.group('cut') is not None:
        expanded = by_cut.get(cut_key(text))
        if expanded is None:
            misses[cut_key(text)] = misses.get(cut_key(text), 0) + 1
            return text
        # Written bare, it stays bare where the destination is https, by the
        # same rule as a bare shortened address; written with a scheme, it
        # keeps one.
        if text.replace('\\/', '/').startswith('http'):
            target = expanded
        else:
            target = bare(expanded) if expanded.startswith('https://') else expanded
        form = 'cut-escaped' if was_escaped else 'cut'
        value = spell(target)
    elif match.lastgroup == 'full' or match.group('full') is not None:
        expanded = by_full.get(key)
        if expanded is None:
            misses[key] = misses.get(key, 0) + 1
            return text
        form = 'escaped' if was_escaped else 'plain'
        value = spell(expanded)
    else:
        expanded = by_bare.get(key)
        if expanded is None:
            misses[key] = misses.get(key, 0) + 1
            return text
        # A bare occurrence stays bare only where the destination is https;
        # an http destination is written out in full, since the front end
        # would otherwise supply the wrong scheme.
        target = bare(expanded) if expanded.startswith('https://') else expanded
        form = 'bare-escaped' if was_escaped else 'bare'
        value = spell(target)

    if value == text:
        return text
    hits[form] = hits.get(form, 0) + 1
    return value


files = changed = refused = 0
skip = os.path.realpath(MAP)
for name in sorted(os.listdir(DIRECTORY)):
    if not name.endswith('.json'):
        continue
    path = os.path.join(DIRECTORY, name)
    if os.path.realpath(path) == skip:
        continue
    with open(path, encoding='utf-8') as handle:
        body = handle.read()
    files += 1
    updated = PATTERN.sub(substitute, body)
    if updated == body:
        continue
    try:
        json.loads(updated)
    except ValueError as error:
        print('REFUSED (would not parse): %s: %s' % (name, error), file=sys.stderr)
        refused += 1
        continue
    changed += 1
    if not DRY:
        with open(path, 'w', encoding='utf-8') as handle:
            handle.write(updated)

print('%s: %d files read, %d %s, %d refused' %
      ('APPLIED' if not DRY else 'DRY RUN', files, changed,
       'changed' if not DRY else 'would change', refused))
for form in ('plain', 'escaped', 'bare', 'bare-escaped', 'cut', 'cut-escaped'):
    print('  %-14s %6d substitutions' % (form, hits.get(form, 0)))
print('  %-14s %6d occurrences in %d distinct addresses the ledger cannot expand'
      % ('unmatched', sum(misses.values()), len(misses)))
for key in sorted(misses, key=lambda k: -misses[k])[:15]:
    print('      %-40s %5d' % (key, misses[key]))

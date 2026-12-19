"""The ranking-file rewriter must also put back addresses Bluesky cut short.

A shortened address is a whole address that redirects; a cut one is a whole
address with its tail removed for display, marked by a trailing ellipsis. The
rewriter already knows four spellings of the first kind. The second kind adds
two difficulties the first never had:

  * the path carries query characters -- `watch?v=X0HY...` -- which the
    shortener pattern's `[A-Za-z0-9_%-]+` cannot express at all;
  * the ellipsis itself is written three ways in the served files: three
    full stops, a literal `…`, and the escape `\\u2026` that json.dumps
    produces, whose characters in the file are a backslash and `u2026`.

Run: python3 -I ./tests/cut_addresses_rewrite_test.py
"""
import json
import os
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
REWRITER = os.path.join(HERE, os.pardir, 'var', 'rewrite-ranking-files.py')

WHOLE = 'https://www.youtube.com/watch?v=X0HYRAfeD6o&t=1234s'
CUT_BARE = 'www.youtube.com/watch?v=X0HY...'
CUT_FULL = 'https://www.youtube.com/watch?v=X0HY...'

# Each case: the text as the post wrote it, and how the served file spells it.
# `ensure_ascii` is the difference between a literal `…` in the file and the
# escape `\u2026`; the older encoder additionally escaped every solidus.
CASES = [
    ('bare, three dots',       'www.youtube.com/watch?v=X0HY...',      False, False),
    ('full, three dots',       'https://www.youtube.com/watch?v=X0HY...', False, False),
    ('bare, literal ellipsis', 'www.youtube.com/watch?v=X0HY\u2026',   False, False),
    ('bare, escaped ellipsis', 'www.youtube.com/watch?v=X0HY\u2026',   True,  False),
    ('bare, escaped solidus',  'www.youtube.com/watch?v=X0HY...',      False, True),
]

# An address the map cannot answer is left exactly as it stands, and a cut form
# whose host merely ends in a mapped host is not a match.
UNTOUCHED = [
    'www.youtube.com/watch?v=NOTINMAP...',
    'notwww.youtube.com/watch?v=X0HY...',
]


def file_body(written, ascii_only, escape_solidus):
    body = json.dumps([{'text': 'voir ' + written + ' pour la suite'}],
                      ensure_ascii=ascii_only)
    if escape_solidus:
        body = body.replace('/', '\\/')
    return body


def run_case(label, written, ascii_only, escape_solidus):
    with tempfile.TemporaryDirectory() as directory:
        mapping = os.path.join(directory, 'map.json')
        with open(mapping, 'w', encoding='utf-8') as handle:
            json.dump({CUT_BARE: WHOLE}, handle)
        target = os.path.join(directory, '2026-12-17.json')
        body = file_body(written, ascii_only, escape_solidus)
        with open(target, 'w', encoding='utf-8') as handle:
            handle.write(body)
        result = subprocess.run(
            [sys.executable, '-I', REWRITER, mapping, directory, '--apply'],
            capture_output=True, text=True)
        if result.returncode != 0:
            return '%s: rewriter exited %d: %s' % (label, result.returncode, result.stderr.strip())
        with open(target, encoding='utf-8') as handle:
            after = handle.read()
        try:
            restored = json.loads(after)
        except ValueError as error:
            return '%s: file no longer parses: %s' % (label, error)
        got = restored[0]['text']
        # Whatever the spelling on disk, what the reader ends up with is the
        # whole address -- bare where it was bare, since the front end supplies
        # the scheme.
        if 'watch?v=X0HYRAfeD6o&t=1234s' not in got:
            return '%s: expected the whole address, got %r' % (label, got)
        if '...' in got or '\u2026' in got:
            return '%s: the cut marker survived: %r' % (label, got)
    return None


def run_untouched(written):
    with tempfile.TemporaryDirectory() as directory:
        mapping = os.path.join(directory, 'map.json')
        with open(mapping, 'w', encoding='utf-8') as handle:
            json.dump({CUT_BARE: WHOLE}, handle)
        target = os.path.join(directory, '2026-12-17.json')
        body = json.dumps([{'text': 'voir ' + written}], ensure_ascii=False)
        with open(target, 'w', encoding='utf-8') as handle:
            handle.write(body)
        subprocess.run([sys.executable, '-I', REWRITER, mapping, directory, '--apply'],
                       capture_output=True, text=True)
        with open(target, encoding='utf-8') as handle:
            after = handle.read()
        if after != body:
            return 'expected %r to be left alone, file became %r' % (written, after)
    return None


# The four spellings of a *shortened* address the rewriter already handled.
# Reordering the pattern to reach cut addresses first must not cost any of
# them, so they are checked here rather than assumed.
SHORT_WHOLE = 'https://www.lemonde.fr/un-article-entier'
SHORTENED = [
    ('shortened bare',          'l.lemonde.fr/AbC',       False, False),
    ('shortened full',          'https://l.lemonde.fr/AbC', False, False),
    ('shortened bare-escaped',  'l.lemonde.fr/AbC',       False, True),
    ('shortened full-escaped',  'https://l.lemonde.fr/AbC', False, True),
]


def run_shortened(label, written, ascii_only, escape_solidus):
    with tempfile.TemporaryDirectory() as directory:
        mapping = os.path.join(directory, 'map.json')
        with open(mapping, 'w', encoding='utf-8') as handle:
            json.dump({'https://l.lemonde.fr/AbC': SHORT_WHOLE}, handle)
        target = os.path.join(directory, '2026-12-17.json')
        body = file_body(written, ascii_only, escape_solidus)
        with open(target, 'w', encoding='utf-8') as handle:
            handle.write(body)
        subprocess.run([sys.executable, '-I', REWRITER, mapping, directory, '--apply'],
                       capture_output=True, text=True)
        with open(target, encoding='utf-8') as handle:
            got = json.loads(handle.read())[0]['text']
        if 'un-article-entier' not in got:
            return '%s: expected the whole address, got %r' % (label, got)
        if 'l.lemonde.fr/AbC' in got.replace('\\/', '/'):
            return '%s: the shortened address survived: %r' % (label, got)
    return None


def main():
    checks = ([run_case(*case) for case in CASES]
              + [run_shortened(*case) for case in SHORTENED]
              + [run_untouched(w) for w in UNTOUCHED])
    failures = [problem for problem in checks if problem is not None]
    for problem in failures:
        print('FAIL ' + problem)
    if failures:
        print('%d of %d checks failed' % (len(failures), len(checks)))
        return 1
    print('all %d checks passed' % len(checks))
    return 0


if __name__ == '__main__':
    sys.exit(main())

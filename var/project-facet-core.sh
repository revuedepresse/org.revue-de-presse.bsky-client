#!/usr/bin/env bash
# Project the proven core of src/facet_text.pl into proofs/kernel/facets.pl.
#
# The mirror is not a transcription of the module: it is the same clauses with
# the module's directives removed, which is why `make check-proofs` can settle
# their agreement with a comparison instead of a reviewer's word. Everything
# below the marker in src/facet_text.pl is written in the fragment LPTP reads.
set -euo pipefail
repo="$(cd "$(dirname "$0")/.." && pwd)"
marker='Below this line: the fragment LPTP reads'
out="${1:-$repo/proofs/kernel/facets.pl}"

{
  cat "$repo/proofs/kernel/facets.header"
  awk -v marker="$marker" '
    index($0, marker) { found = 1; next }
    found && /^% ───/ { next }
    found { print }
  ' "$repo/src/facet_text.pl"
} > "$out"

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
projected="$(mktemp)"
trap 'rm -f "$projected"' EXIT

awk -v marker="$marker" '
  index($0, marker) { found = 1; next }
  found && /^% ───/ { next }
  found { print }
' "$repo/src/facet_text.pl" > "$projected"

# The proof-only section may CALL a shipped predicate; a shipped predicate may
# never call it. Were that to slip, a lemma could be proven of a core the
# collector does not run, which is the whole failure this projection exists to
# rule out -- so it is checked rather than remembered.
# A negated goal carrying a variable bound nowhere else in its clause is read
# by LPTP under the wrong quantifier, strictly weaker than the code. Refuse
# the projection rather than mirror a formula the program does not satisfy.
NEGATION_SCOPE_FILE="$projected" scryer-prolog "$repo/var/check-negation-scope.pl" > /dev/null || {
  echo "project-facet-core: the projected fragment negates a goal LPTP would read under the wrong quantifier. Run var/check-negation-scope.pl over it for the clause." >&2
  exit 1
}

while read -r name; do
  [ -n "$name" ] || continue
  if grep -q "\b${name}(" "$projected"; then
    echo "project-facet-core: ${name} is defined in facets.aux but reached from the shipped fragment of src/facet_text.pl. Proof-only predicates must stay unreachable from what ships." >&2
    exit 1
  fi
done < <(sed -n 's/^\([a-z][A-Za-z0-9_]*\)(.*/\1/p' "$repo/proofs/kernel/facets.aux" | sort -u)

{
  cat "$repo/proofs/kernel/facets.header"
  cat "$projected"
  cat "$repo/proofs/kernel/facets.aux"
} > "$out"

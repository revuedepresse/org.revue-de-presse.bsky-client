#!/bin/sh
# Projects the self-contained core of src/link_expansion.pl into a Ciao module
# carrying the call modes CiaoPP needs, so that what CiaoPP analyses is the
# shipped text and not a copy of it. `make ciao-analyse` diffs the result, as
# `make check-proofs` does for the LPTP projection.
set -eu
repo="$(cd "$(dirname "$0")/.." && pwd)"
out="${1:-$repo/proofs/ciao/planner_core.pl}"
src="$repo/src/link_expansion.pl"

names='known_answer decision known_decision known_decision_ substitution spend plan_of plan_with budget_left budget_left_ refusal_status dead_code answer_of_outcome answer_of_status known_statuses answer_of_status_ resolved_or_same expansion_decisions'

mkdir -p "$(dirname "$out")"
{
  echo "% GENERATED from src/link_expansion.pl by var/project-planner-ciao.sh."
  echo "% Do not edit. \`make ciao-analyse\` refuses to run if this has drifted."
  echo "%"
  echo "% The entry assertions state the modes the worker actually calls these in."
  echo "% Without them CiaoPP must assume any argument may be unbound, where the"
  echo "% predicates genuinely can fail, and proves almost nothing."
  echo ":- module(planner_core, ["
  echo "    expansion_decisions/4, plan_of/2, budget_left/3, refusal_status/2,"
  echo "    answer_of_outcome/2, answer_of_status/2, resolved_or_same/3,"
  echo "    known_answer/3, known_decision/3, spend/4"
  echo "  ], [assertions, nativeprops, regtypes])."
  echo
  echo ":- use_module(library(lists))."
  echo
  cat "$repo/proofs/ciao/entries.pl"
  echo
  awk -v names="$names" '
    BEGIN { n = split(names, a, / +/); for (i = 1; i <= n; i++) if (a[i] != "") want[a[i]] = 1 }
    /^[a-z][A-Za-z0-9_]*\(/ {
      name = $0; sub(/\(.*/, "", name); keep = (name in want)
    }
    /^[^ \t]/ && !/^[a-z]/ { keep = 0 }
    keep && !/^[ \t]*%/ { print }
  ' "$src"
} > "$out"

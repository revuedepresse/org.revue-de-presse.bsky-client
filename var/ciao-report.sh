#!/bin/sh
# Reads a CiaoPP output file and reports, per predicate, what the non-failure
# and determinism analyses concluded. Internal predicates CiaoPP invents while
# splitting clauses ($disj, and the name/arity/N forms) are left out: they are
# not predicates this project wrote.
set -eu
rows="$(awk '
  /^:- true pred / {
    line = $0; sub(/^:- true pred /, "", line)
    name = line; sub(/\(.*/, "", name); gsub(/'"'"'/, "", name)
    internal = (index(name, "$disj") > 0 || index(name, "/") > 0)
    props = ""; next
  }
  { if (!internal && name != "") props = props $0 }
  /\.[ \t]*$/ {
    if (!internal && name != "" && props != "") {
      if (index(props, "not_fails") > 0) nf[name] = "NOT_FAILS"
      else if (!(name in nf)) nf[name] = "possibly_fails"
      if (index(props, "is_det") > 0) dt[name] = "IS_DET"
      else if (!(name in dt)) dt[name] = "-"
      all[name] = 1
    }
    name = ""; props = ""
  }
  END { for (p in all) printf "%-24s %-16s %s\n", p, nf[p], dt[p] }
' "$1" | sort)"
printf '%-24s %-16s %s\n' "predicate" "non-failure" "determinism"
echo "------------------------------------------------------------"
printf '%s\n' "$rows"
echo "------------------------------------------------------------"
printf 'proved total: %s/%s   proved deterministic: %s/%s\n' \
  "$(printf '%s\n' "$rows" | grep -c NOT_FAILS || true)" \
  "$(printf '%s\n' "$rows" | grep -c . || true)" \
  "$(printf '%s\n' "$rows" | grep -c IS_DET || true)" \
  "$(printf '%s\n' "$rows" | grep -c . || true)"

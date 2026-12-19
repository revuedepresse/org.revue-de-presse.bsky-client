#!/bin/sh
# Re-points every bundle vendored in deps/ciao at its current upstream ref and
# rewrites CIAO-PINS.md. Changes the working tree only: review the diff and
# commit inside deps/ciao yourself, because an upgrade can break the build --
# see CIAO-PINS.md for the bundles already dropped for that reason.
#
# CIAO_TAG selects the tag for core and builder, which come from ciao-lang/ciao,
# the only one of these repositories that is tagged at all.
set -eu
CIAO_TAG="${CIAO_TAG:-v1.26.0}"
work="$(cd "$(dirname "$0")/../deps/ciao" && pwd)"
stage="$(mktemp -d)"
trap 'rm -rf "$stage"' EXIT
pins="$work/CIAO-PINS.md"

bundles="$(cd "$work" && ls -d */ 2>/dev/null | tr -d '/' | grep -vE '^(build|build-boot)$' | tr '\n' ' ')"

{
  echo "# Ciao distribution pins"
  echo
  echo "Recovered by \`make ciao-setup\`; re-pointed at upstream by \`make ciao-upgrade\`."
  echo "Only \`ciao\` is tagged upstream; every other bundle is pinned by commit."
  echo
  echo "| bundle | upstream | pinned at |"
  echo "|---|---|---|"
} > "$pins"

git clone --quiet --depth 1 --branch "$CIAO_TAG" https://github.com/ciao-lang/ciao.git "$stage/ciao"
ciao_sha="$(cd "$stage/ciao" && git rev-parse --short=9 HEAD)"

for b in $bundles; do
  case "$b" in
    core|builder)
      rm -rf "${work:?}/$b"
      cp -R "$stage/ciao/$b" "$work/$b"
      printf '| `%s` | ciao-lang/ciao | tag `%s` (`%s`) |\n' "$b" "$CIAO_TAG" "$ciao_sha" >> "$pins"
      ;;
    *)
      if git clone --quiet --depth 1 "https://github.com/ciao-lang/$b.git" "$stage/$b" 2>/dev/null; then
        sha="$(cd "$stage/$b" && git rev-parse --short=9 HEAD)"
        rm -rf "$stage/$b/.git" "${work:?}/$b"
        cp -R "$stage/$b" "$work/$b"
        printf '| `%s` | ciao-lang/%s | `%s` (untagged) |\n' "$b" "$b" "$sha" >> "$pins"
      else
        printf '| `%s` | NOT FOUND upstream | left as vendored |\n' "$b" >> "$pins"
        echo "ciao-upgrade: no upstream repository ciao-lang/$b; left untouched" >&2
      fi
      ;;
  esac
done

for f in ciao-boot.sh ciao-boot.bat CHANGELOG.md INSTALLATION.md; do
  [ -f "$stage/ciao/$f" ] && cp "$stage/ciao/$f" "$work/$f" || true
done

echo "ciao-upgrade: deps/ciao re-pointed at $CIAO_TAG and current bundle heads."
echo "ciao-upgrade: review 'git -C deps/ciao diff', rebuild with 'make ciao-build', then commit in deps/ciao."

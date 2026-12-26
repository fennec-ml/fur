#!/bin/sh
# The first program of the README, outside of this repository, with the package as it is installed and nothing left of its build. CI runs this, and it takes a
# minute.

set -eu
cd "$(dirname "$0")/.."
there=$(mktemp -d)
trap 'rm -rf "$there"' EXIT

# the fence with this word that is the nth in the README
nth() {
  awk -v fence="\`\`\`$1" -v n="$2" '$0 == fence && ++seen == n { on = 1; next } on && $0 == "```" { exit } on' README.md
}

mkdir "$there/source" "$there/counter"
nth dune-project 1 > "$there/counter/dune-project"
nth dune 1 > "$there/counter/dune"
nth ocaml 1 > "$there/counter/counter.mlx"
nth ocaml 2 > "$there/counter/index.mlx"
nth ocaml 3 > "$there/counter/browser.mlx"

# as from the archive of a release, with what is not committed yet
state=$(git stash create)
git archive "${state:-HEAD}" | tar xf - -C "$there/source"
cd "$there/source"
dune build --root . --profile release --workspace release.workspace @install
if grep -n "hunt\|untested" _build/default/META.fur; then echo "whoever installs fur would get hunt" >&2; exit 1; fi
dune install --root . --profile release --prefix "$there/prefix" --display quiet
rm -rf "$there/source"
# what a switch of opam knows by itself
export PATH="$there/prefix/bin:$PATH"
export OCAMLPATH="$there/prefix/lib${OCAMLPATH:+:$OCAMLPATH}"

cd "$there/counter"
dune build --root . --profile release
grep -q '<output>3</output>' _build/default/index.html
size=$(gzip -9c _build/default/browser.bc.js | wc -c | tr -d ' ')
[ "$size" -lt 26000 ] || { echo "the page loads $size bytes of JavaScript, and the README says 25 KB" >&2; exit 1; }
cat _build/default/index.html

#!/usr/bin/env bash
# Repin every repository in .github/opam-repositories.yml to the current head
# of its default branch.
set -euo pipefail

file="$(git rev-parse --show-toplevel)/.github/opam-repositories.yml"

# Entries may or may not have a '#<sha>' yet.
for url in $(grep -oE 'git\+https://[^#[:space:]]+' "$file"); do
  sha=$(git ls-remote "${url#git+}" HEAD | awk '$2 == "HEAD" { print $1 }')
  [[ $sha =~ ^[0-9a-f]{40}$ ]] || { echo "no HEAD commit for $url" >&2; exit 1; }
  pattern=$(printf '%s' "$url" | sed 's/[][\.*^$|+?(){}]/\\&/g')
  sed -E "s|$pattern(#[0-9a-f]*)?|$url#$sha|" "$file" > "$file.tmp"
  grep -qF "$url#$sha" "$file.tmp" || { echo "failed to pin $url" >&2; exit 1; }
  mv "$file.tmp" "$file"
  echo "$url#$sha"
done

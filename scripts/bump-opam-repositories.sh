#!/usr/bin/env bash
# Repin every repository in .github/opam-repositories.yml to the current head
# of its default branch. Nothing is written unless every entry can be pinned.
set -euo pipefail

file="$(git rev-parse --show-toplevel)/.github/opam-repositories.yml"
# A new entry can be written with HEAD in place of the sha.
entry='^([A-Za-z0-9_-]+): https://github\.com/([A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+)/archive/([0-9a-f]{40}|HEAD)\.tar\.gz$'

trap 'rm -f "$file.tmp"' EXIT
pinned=()
: > "$file.tmp"
while IFS= read -r line || [[ -n $line ]]; do
  if [[ $line =~ $entry ]]; then
    name=${BASH_REMATCH[1]}
    repo=${BASH_REMATCH[2]}
    sha=$(git ls-remote "https://github.com/$repo.git" HEAD | awk '$2 == "HEAD" { print $1 }')
    [[ $sha =~ ^[0-9a-f]{40}$ ]] || { echo "no HEAD commit for $repo" >&2; exit 1; }
    line="$name: https://github.com/$repo/archive/$sha.tar.gz"
    pinned+=("$line")
  elif [[ ! $line =~ ^[[:space:]]*(#.*)?$ ]]; then
    echo "unrecognized entry in $file: $line" >&2
    exit 1
  fi
  printf '%s\n' "$line" >> "$file.tmp"
done < "$file"

((${#pinned[@]})) || { echo "no repositories in $file" >&2; exit 1; }
mv "$file.tmp" "$file"
printf '%s\n' "${pinned[@]}"

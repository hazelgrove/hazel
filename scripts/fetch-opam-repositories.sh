#!/usr/bin/env bash
# usage: fetch-opam-repositories.sh DIR
#
# Download the commits pinned in .github/opam-repositories.yml, extract each
# under DIR, and print the name: URL mapping that setup-ocaml takes.
set -euo pipefail

(($# == 1)) || { echo "usage: $0 DIR" >&2; exit 2; }
file="$(git rev-parse --show-toplevel)/.github/opam-repositories.yml"
entry='^([A-Za-z0-9_-]+): (https://github\.com/[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+/archive/([0-9a-f]{40})\.tar\.gz)$'

mkdir -p "$1"
dest=$(cd "$1" && pwd)
count=0
while IFS= read -r line || [[ -n $line ]]; do
  if [[ $line =~ $entry ]]; then
    name=${BASH_REMATCH[1]}
    url=${BASH_REMATCH[2]}
    # setup-ocaml keys its opam cache on these paths, so they carry the sha.
    dir="$dest/$name-${BASH_REMATCH[3]}"
    mkdir "$dir"
    curl -fsSL --retry 3 "$url" | tar -xz --strip-components=1 -C "$dir"
    test -f "$dir/repo" || { echo "$url is not an opam repository" >&2; exit 1; }
    echo "$name: file://$dir"
    count=$((count + 1))
  elif [[ ! $line =~ ^[[:space:]]*(#.*)?$ ]]; then
    echo "unrecognized entry in $file: $line" >&2
    exit 1
  fi
done < "$file"

((count)) || { echo "no repositories in $file" >&2; exit 1; }

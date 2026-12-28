#!/bin/bash
set -eu
d="$1/_build/default/src"
ocamlopt -I "$d/.adapton.objs/byte" -I "$d/.adapton.objs/native" "$d/adapton.cmxa" next/root.ml -o next/root.exe
next/root.exe

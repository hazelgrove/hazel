#!/usr/bin/env python3
"""Run a bounded Mutaml review of the new side of a Hazel diff."""

import argparse
from collections import defaultdict, deque
import json
import os
from pathlib import Path
import random
import re
import resource
import subprocess
import sys
import tempfile
import time


OPAM = ["opam", "exec", "--switch=hazel-js-upgrade", "--"]
SCRIPT = Path(__file__).resolve()


def run(*args, **kw):
    return subprocess.run(args, check=True, **kw)


def output(*args):
    return subprocess.check_output(args, text=True).rstrip("\n")


def git(*args):
    return output("git", *args)


def steve(cpu, mem, *cmd, **kw):
    run("steve", "build", "--cpu", str(cpu), "--mem", str(mem), "--", *cmd, **kw)


def changes(base, head, only):
    # Keep both sides of renames in the pathspec. A pathspec with just the
    # new name makes git show the entire file as newly added.
    names = git("diff", "--name-status", "-z", "-M", "--diff-filter=AMR",
                base, head, "--").split("\0")
    result = {}
    fields = iter(names[:-1])
    for status in fields:
        paths = [next(fields), next(fields)] if status.startswith("R") else [next(fields)]
        path = paths[-1]
        if not path.startswith("src/") or not path.endswith((".re", ".ml")):
            continue
        if only and path not in only:
            continue
        if git("check-attr", "-z", "linguist-generated", "--", path).split("\0")[2] in (
                "set", "true"):
            continue
        patch = git("diff", "--no-ext-diff", "--no-color", "-M", "-U0",
                    base, head, "--", *paths)
        hunks = [(int(n), int(size or 1)) for n, size in
                 re.findall(r"^@@ -[\d,]+ \+(\d+)(?:,(\d+))? @@", patch, re.M) if size != "0"]
        if hunks:
            result[path] = hunks
    return result


# Count token-bearing lines using the same lexers as the build. In particular,
# a comment can start before a diff hunk, and strings can contain /* and //.
TOKENS = """
let emit (a : Lexing.position) (b : Lexing.position) =
  for i = a.pos_lnum to b.pos_lnum - Bool.to_int (b.pos_cnum = b.pos_bol) do
    Printf.printf "%d " i
  done

let scan path =
  In_channel.with_open_bin path (fun channel ->
    let buf = Lexing.from_channel channel in
    Location.init buf path;
    if Filename.check_suffix path ".re" then (
      let state = Reason.Reason_lexer.init buf in
      let rec loop () =
        match Reason.Reason_lexer.token state with
        | Reason.Reason_parser.EOF, _, _ -> ()
        | (DOCSTRING _ | COMMENT _ | EOL), _, _ -> loop ()
        | _, a, b -> emit a b; loop ()
      in loop ()
    ) else (
      Lexer.init ();
      while Lexer.token buf <> Parser.EOF do
        emit buf.lex_start_p buf.lex_curr_p
      done
    ));
  print_newline ()

let () = Array.iteri (fun i path -> if i > 0 then scan path) Sys.argv
"""


def source_count(hunks):
    Path("tokens.ml").write_text(TOKENS)
    run(*OPAM, "ocamlfind", "ocamlopt", "-package", "reason,compiler-libs.common",
        "-linkpkg", "tokens.ml", "-o", "tokens.exe")
    lines = subprocess.check_output(["./tokens.exe", *hunks], text=True).splitlines()
    if len(lines) != len(hunks):
        raise ValueError("incomplete lexer output")
    count = 0
    for ranges, raw in zip(hunks.values(), lines):
        code = set(map(int, raw.split()))
        count += sum(i in code for n, size in ranges for i in range(n, n + size))
    return count


def interleave(groups, rng):
    queues = list(groups)
    rng.shuffle(queues)
    active = deque(map(iter, queues))
    while active:
        group = active.popleft()
        item = next(group, None)
        if item is not None:
            yield item
            active.append(group)


def sample(edits, cap, seed):
    if len(edits) <= cap:
        return edits
    rng = random.Random(seed)
    files = defaultdict(lambda: defaultdict(list))
    for edit in edits:
        files[edit["file"]][edit["hunk"]].append(edit)
    for groups in files.values():
        for group in groups.values():
            rng.shuffle(group)
    order = interleave((interleave(groups.values(), rng) for groups in files.values()), rng)
    return [next(order) for _ in range(cap)]

#!/usr/bin/env python3
"""Print the PR 2888 table. Run from the repository root with the JS switch installed.

    export DUNE_CACHE=enabled
    ulimit -s 49152
    python3 bench/count_2888.py

Each cell gets a fresh Node process and the same two-definition warmup.
The only files added to each archived tree are a private Dune target and its
driver. Nothing runs in the working checkout's build directory.
"""

import os
from pathlib import Path
import subprocess
import sys
import tempfile

REVISIONS = ("1914ec3d7c", "d2b5be499c", "d87d9ad7d1")
SIZES = (100, 300, 900)
ACTIONS = {
    "load": "Load file",
    "paste": "Paste whole file",
    "ten": "Paste ten definitions",
    "undo": "Undo one digit",
    "space": "Space (whole key)",
    "paren": "Open parenthesis (whole key)",
}

DUNE = """(executable
 (name counts)
 (libraries core editorWork web buildInfoFixed)
 (modes js)
 (js_of_ocaml (link_flags (:standard --no-source-map))))
"""

DRIVER = r'''
open Haz3lcore;
let settings = EditorWork.settings;
let statics = EditorWork.statics(~is_dynamic_term=false);

let count = f => {
  ignore(EditorWork.take_work());
  let result = f();
  let blocks = EditorWork.take_work();
  (result, blocks);
};

let perform = (zipper, statics, syntax, action) =>
  switch (Perform.go(~settings, ~statics, ~syntax, ~root=Exp, action,
                     {zipper, col_target: None})) {
  | Ok(z) => z
  | Error(e) => failwith(Action.Failure.show(e))
  };

/* Put the caret at a boundary in the middle definition, with the caches
   that the editor already has when an action arrives. */
let middle = (text, row, col) => {
  let z = EditorWork.zipper_of(text);
  let st = statics(z);
  let syntax = EditorWork.syntax(z, st);
  let goal = Util.Point.mk(~row, ~col);
  let z = Move.to_point(~measured=syntax.measured, ~goal, z) |> Option.get;
  (z, st, syntax);
};

let check = (text, z) =>
  if (PersistentZipper.to_string(z) != text) {
    failwith("unexpected editor contents");
  };

/* Use the page's actual history. Set up a single scratchpad, type 2 after
   the 1, and count only the Undo action that restores the saved page. */
let undo = (text, z, st, syntax) => {
  open Web;
  let cell = CellEditor.Model.mk({
    root: Exp, state: {zipper: z, col_target: None}, syntax,
  });
  let editor = {...cell, editor: {...cell.editor, statics: st}};
  let pad = ScratchMode.Scratchpad.mk_code(~name="counts", ~editor, ());
  let editors: Editors.Model.t = Scratch({current: 0, scratchpads: [pad]});
  let initial: History.Model.t = {
    current: {
      globals: Globals.Model.init(), editors,
      explain_this: ExplainThisModel.init,
      selection: Editors.Selection.default_selection(editors),
    },
    undo_stack: [], redo_stack: [],
  };
  let apply = (action, m) =>
    History.Update.update(~import_log=_ => (), ~get_log_and=_ => (),
                          ~schedule_action=_ => (), action, m).model;
  let zipper = (m: History.Model.t) =>
    Page.Update.get_editor(m.current).editor.state.zipper;
  let typed = apply(Globals(ActiveEditor(Insert("2"))), initial);
  if (PersistentZipper.to_string(zipper(typed)) == text) {
    failwith("the key did not edit the program");
  };
  let (restored, blocks) = count(() => apply(Globals(Undo), typed));
  check(text, zipper(restored));
  blocks;
};

let measure = (n, action) => {
  let text = EditorWork.let_chain(n);
  let row = n / 2;
  let through_one = Printf.sprintf("let x%d = x%d + 1", row, row - 1);
  let after = String.length(through_one);
  switch (action) {
  | "load" =>
    let (file, blocks) = count(() =>
      PersistentZipper.parse_text(~source="counts", ~root=Exp, text));
    check(text, Option.get(file));
    blocks;
  | "paste" =>
    let z = Zipper.init();
    let syntax = CachedSyntax.init(z);
    let (pasted, blocks) = count(() =>
      perform(z, CachedStatics.empty, syntax, Paste(text)));
    check(text, pasted);
    blocks;
  | "ten" =>
    let (z, st, syntax) = middle(text, row, 0);
    /* Use the same definitions with fresh names and no final expression. */
    let ten = EditorWork.let_chain(10);
    let lines = String.sub(ten, 0, String.rindex(ten, '\n') + 1)
      |> String.map(c => c == 'x' ? 'y' : c);
    let (pasted, blocks) = count(() => perform(z, st, syntax, Paste(lines)));
    let prefix = EditorWork.let_chain(row);
    let i = String.rindex(prefix, '\n') + 1;
    check(String.sub(text, 0, i) ++ lines
          ++ String.sub(text, i, String.length(text) - i), pasted);
    blocks;
  | "undo" =>
    let (z, st, syntax) = middle(text, row, after);
    undo(text, z, st, syntax);
  | "space" | "paren" =>
    let (col, key) = action == "space" ? (after, " ") : (after - 1, "(");
    let (z, st, syntax) = middle(text, row, col);
    /* CachedStatics.init constructs the term. No second MakeTerm, layout,
       evaluation or rendering is charged to a whole key. */
    let (_, blocks) = count(() => statics(perform(z, st, syntax, Insert(key))));
    blocks;
  | _ => failwith("unknown action")
  };
};

let () = {
  let warm = EditorWork.zipper_of(EditorWork.let_chain(2));
  ignore(EditorWork.syntax(warm, statics(warm)));
  let result = measure(int_of_string(Sys.argv[1]), Sys.argv[2]);
  Printf.printf("BLOCKS %.0f\n%!", result);
};
'''


def collect(revision, root):
    archive = root / "source.tar"
    subprocess.run(["git", "archive", "-o", archive, revision], check=True)
    subprocess.run(["tar", "-xf", archive], cwd=root, check=True)
    archive.unlink()
    target = root / "bench/counts"
    target.mkdir()
    (target / "dune").write_text(DUNE)
    (target / "counts.re").write_text(DRIVER)
    build = ["opam", "exec", "--switch=hazel-js-upgrade", "--",
             "dune", "build", "--root", "."]
    if os.environ.get("DUNE_JOBS"):
        build.extend(["-j", os.environ["DUNE_JOBS"]])
    subprocess.run(build + ["bench/counts/counts.bc.js"], cwd=root, check=True)
    node = ["node", "--stack-size=8192", "-r", "./test/idb_stub.js",
            "-r", "./bench/scaling/count_work.js",
            "_build/default/bench/counts/counts.bc.js"]
    counts = {}
    for action in ACTIONS:
        for n in SIZES:
            out = subprocess.check_output(node + [str(n), action], cwd=root, text=True)
            (value,) = [int(s[7:]) for s in out.splitlines() if s.startswith("BLOCKS ")]
            print(revision, action, n, value, file=sys.stderr, flush=True)
            counts[action, n] = value
    return counts


def main():
    results = []
    for revision in REVISIONS:
        with tempfile.TemporaryDirectory() as directory:
            results.append(collect(revision, Path(directory)))
    print("| V8 blocks | Definitions | dev 1914ec3d7c | #2695 d2b5be499c | #2888 d87d9ad7d1 |")
    print("|---|---:|---:|---:|---:|")
    for action, name in ACTIONS.items():
        for n in SIZES:
            values = " | ".join(f"{r[action, n]:,}" for r in results)
            print(f"| {name} | {n} | {values} |")


if __name__ == "__main__":
    main()

open Util;
open Haz3lcore;

[@deriving (show({ with_path: false }), sexp, yojson)]
type tree('a) = Tree.p('a);

module Abbr = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type p('a) =
    | Just('a)
    | Abbr(option(index))
  and index = int;

  let get_just =
    fun
    | Just(a) => a
    | Abbr(_) => failwith("Abbr.get_just: Abbr");

  let get_just_opt =
    fun
    | Just(a) => Some(a)
    | Abbr(_) => None;

  let map_just = f =>
    fun
    | Just(a) => Just(f(a))
    | Abbr(i) => Abbr(i);

  let update_before_add = index =>
    fun
    | Abbr(Some(i)) when i >= index => Abbr(Some(i + 1))
    | _ as a => a;

  let update_after_del = index =>
    fun
    | Abbr(Some(i)) when i == index => Abbr(None)
    | Abbr(Some(i)) when i > index => Abbr(Some(i - 1))
    | _ as a => a;
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type abbr('a) = Abbr.p('a);

[@deriving (show({ with_path: false }), sexp, yojson)]
type abbr_trees('a) = list(tree(abbr('a)));

/* The goal tree follows the last tree of the assignment even if staff
   add abbreviations. All other starter trees are numbered from the front. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type starter =
  | GoalTree(Tree.pos)
  | EarlierTree(int, Tree.pos);

[@deriving (show({ with_path: false }), sexp, yojson)]
type p('code) = {
  id: Id.t,
  title: string,
  module_name: string,
  prompt: string,
  max_points: int,
  prelude: 'code,
  setup: 'code,
  rule_set: Language.RuleImage.rule_set,
  trees: abbr_trees(deduction('code)),
}
and deduction('code) = {
  jdmt: 'code,
  [@sexp.option]
  starter: option(starter),
  rule: option(Language.RuleImage.t),
};

let map_jdmt = (f, d) => {
  ...d,
  jdmt: f(d.jdmt),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type pos =
  | Prelude
  | Setup
  | Trees(int, Tree.pos);

let root_of_pos = (pos: pos): Sort.t =>
  switch (pos) {
  | Prelude => Exp
  | Setup => Exp
  | Trees(_, _) => Drv(Exp)
  };

// UI functionality

let zipper_of_code = (code, ~root) => {
  switch (Parser.to_zipper(code, ~root)) {
  | None => failwith("Transition failed.")
  | Some(zipper) => zipper
  };
};

let init = (~root: Sort.t) =>
  "" |> zipper_of_code(~root) |> Editor.Model.mk(~root);

let get_trees_pos =
  fun
  | Trees(i, pos) => (i, pos)
  | _ as pos =>
    failwith("DerivationExercise.get_trees_pos: " ++ show_pos(pos));

/* A fresh deduction has no starter, including when replacing a reference. */
let blank_deduction = (~rule=None, pos: pos): abbr(deduction('a)) =>
  Abbr.Just({
    jdmt: init(~root=root_of_pos(pos)),
    starter: None,
    rule,
  });

let add_premise = (m: p('a), ~pos, ~index): p('a) => {
  let (i, tree_pos) = get_trees_pos(pos);
  let trees =
    m.trees
    |> List.nth_exn(_, i)
    |> Tree.insert(blank_deduction(pos), index, _, tree_pos)
    |> ListUtil.put_nth(i, _, m.trees);
  {
    ...m,
    trees,
  };
};

/* Remove a premise subtree at [pos]. (Internal helper — the exported
   [del_premise] below additionally handles the top-level-abbr case.) */
let del_premise_internal = (m: p('a), ~pos): p('a) => {
  let (i, pos) = get_trees_pos(pos);
  let (index, pos) = Tree.pos_split_last(pos);
  let trees =
    m.trees
    |> List.nth_exn(_, i)
    |> Tree.remove(index, _, pos)
    |> snd
    |> ListUtil.put_nth(i, _, m.trees);
  {
    ...m,
    trees,
  };
};

let add_abbr = (m: p('a), ~index): p('a) => {
  let abbr = Tree.empty(blank_deduction(Trees(0, Value)));
  let trees =
    m.trees
    |> List.mapi(~f=i =>
         i >= index ? Tree.map(Abbr.update_before_add(index)) : Fn.id
       )
    |> ListUtil.insert(abbr, _, index);
  {
    ...m,
    trees,
  };
};

let del_abbr = (m: p('a), ~index): p('a) => {
  let trees =
    m.trees
    |> ListUtil.remove(_, index)
    |> List.mapi(~f=i =>
         i >= index ? Tree.map(Abbr.update_after_del(index)) : Fn.id
       );
  {
    ...m,
    trees,
  };
};

/* Remove the selected premise; if the selection is a top-level abbreviation
   tree (at [Value] position), remove the whole abbreviation. */
let del_premise = (m: p('a), ~pos): p('a) =>
  switch (get_trees_pos(pos)) {
  | (index, Value) => del_abbr(m, ~index)
  | _ => del_premise_internal(m, ~pos)
  };

let pop_premise = (m: p('a), ~pos): p('a) => {
  let (index, pos) = get_trees_pos(pos);
  let abbr = m.trees |> List.nth_exn(_, index) |> Tree.nth_node(_, pos);
  let trees =
    m.trees
    |> List.mapi(~f=i =>
         i >= index ? Tree.map(Abbr.update_before_add(index)) : Fn.id
       )
    |> ListUtil.map_nth(
         index,
         Tree.put_nth_node(Tree.empty(Abbr.Abbr(Some(index))), _, pos),
       )
    |> ListUtil.insert(abbr, _, index);
  {
    ...m,
    trees,
  };
};

let push_premise = (m: p('a), ~pos): p('a) => {
  let (index, pos) = get_trees_pos(pos);
  let addr_index =
    switch (m.trees |> List.nth_exn(_, index) |> Tree.nth(_, pos)) {
    | Abbr.Abbr(Some(i)) => i
    | _ => failwith("DerivationExercise.push_premise: not an abbreviation")
    };
  /* The abbreviation stays in place, so the inlined copy needs its own ids */
  let abbr =
    m.trees
    |> List.nth_exn(_, addr_index)
    |> Tree.map(
         Abbr.map_just(d =>
           {
             ...d,
             starter: None,
             jdmt: Editor.Model.refresh_ids(d.jdmt),
           }
         ),
       );
  let trees =
    m.trees |> ListUtil.map_nth(index, Tree.put_nth_node(abbr, _, pos));
  {
    ...m,
    trees,
  };
};

let switch_rule = (m: p('a), ~pos: pos, ~rule): p('a) => {
  let (i, path) = get_trees_pos(pos);
  let tree = List.nth_exn(m.trees, i);
  let trees =
    tree
    |> Tree.nth(_, path)
    |> (
      fun
      | Abbr.Just(d) =>
        Abbr.Just({
          ...d,
          rule,
        })
      | Abbr(_) => blank_deduction(~rule, pos)
    )
    |> Tree.put_nth(_, tree, path)
    |> ListUtil.put_nth(i, _, m.trees);
  {
    ...m,
    trees,
  };
};

let switch_abbr = (m: p('a), ~pos: pos, ~index): p('a) => {
  let (i, pos) = get_trees_pos(pos);
  let tree = List.nth_exn(m.trees, i);
  let trees =
    Abbr.Abbr(index)
    |> Tree.empty
    |> Tree.put_nth_node(_, tree, pos)
    |> ListUtil.put_nth(i, _, m.trees);
  {
    ...m,
    trees,
  };
};

/* Menu helpers: pre-pend [None] to a list of options so the UI can render
   a "no selection" choice before the real entries. */
let with_none = l => [None, ...List.map(~f=Option.some, l)];
let all_abbrs = pos =>
  pos |> get_trees_pos |> fst |> List.init(_, ~f=Fn.id) |> with_none;

[@deriving (show({ with_path: false }), sexp, yojson)]
type hint = string;

[@deriving (show({ with_path: false }), sexp, yojson)]
type spec = p(Zipper.t);

[@deriving (show({ with_path: false }), sexp, yojson)]
type transitionary_spec = p(string);

let pos_after_add_premise = (~pos, ~index): pos => {
  let (i, tree_pos) = get_trees_pos(pos);
  Trees(i, Tree.pos_child(tree_pos, index));
};

/* A deleted child yields its parent. For a root, the next tree shifts into
   its slot, or the previous tree becomes last. Setup survives even when
   the instructor deletes the only tree. */
let pos_after_del_premise = (m: p('a), ~pos): pos =>
  switch (get_trees_pos(pos)) {
  | (index, Value) =>
    let last = List.length(m.trees) - 2;
    last < 0 ? Setup : Trees(min(index, last), Value);
  | (i, pos) => Trees(i, snd(Tree.pos_split_last(pos)))
  };

let pos_after_pop_premise = (~pos): pos =>
  Trees(fst(get_trees_pos(pos)), Value);

let farthest_pos = (pos: pos, editors: p('a)): pos =>
  switch (pos) {
  | Prelude => Prelude
  | Setup => Setup
  | Trees(_) when List.is_empty(editors.trees) => Setup
  | Trees(i, pos) =>
    let i = min(i, List.length(editors.trees) - 1);
    let tree = List.nth_exn(editors.trees, i);
    let farthest =
      Tree.farthest_cond(
        fun
        | Abbr.Abbr(_) => false
        | Just(_) => true,
        tree,
        pos,
      );
    Trees(i, farthest);
  };

let map = (p: p('a), f: 'a => 'b): p('b) => {
  {
    id: p.id,
    title: p.title,
    module_name: p.module_name,
    prompt: p.prompt,
    max_points: p.max_points,
    prelude: p.prelude |> f,
    setup: p.setup |> f,
    rule_set: p.rule_set,
    trees: p.trees |> List.map(~f=Tree.map(Abbr.map_just(map_jdmt(f)))),
  };
};

let map_deductions = (trees: abbr_trees('a), f: (pos, 'a) => 'b) =>
  List.mapi(trees, ~f=i =>
    Tree.mapi(pos => Abbr.map_just(f(Trees(i, pos))))
  );

let is_goal = (~last, i, path: Tree.pos) =>
  switch (path) {
  | Value => i == last
  | Children(_) => false
  };

/* Assign starter positions only when opening a fresh exercise. Insertions
   and copies have no starter. Moves and reloads keep the original one. */
let mapi = (~assign_starters=false, p: p('a), f: (pos, 'a) => 'b): p('b) => {
  let last = List.length(p.trees) - 1;
  let deduction = (pos, d) => {
    let d = map_jdmt(f(pos), d);
    if (assign_starters) {
      let (i, path) = get_trees_pos(pos);
      let starter =
        is_goal(~last, i, path)
          ? None : Some(i == last ? GoalTree(path) : EarlierTree(i, path));
      {
        ...d,
        starter,
      };
    } else {
      d;
    };
  };
  {
    id: p.id,
    title: p.title,
    module_name: p.module_name,
    prompt: p.prompt,
    max_points: p.max_points,
    prelude: p.prelude |> f(Prelude),
    setup: p.setup |> f(Setup),
    rule_set: p.rule_set,
    trees: map_deductions(p.trees, deduction),
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type eds = p(Editor.t);

[@deriving (show({ with_path: false }), sexp, yojson)]
type state = {eds};

let main_editor_of_state = (~selection: pos, eds) =>
  switch (selection) {
  | Prelude => eds.prelude
  | Setup => eds.setup
  | Trees(i, pos) =>
    eds.trees
    |> List.nth_exn(_, i)
    |> Tree.nth(_, pos)
    |> Abbr.get_just
    |> (d => d.jdmt)
  };

let put_main_editor = (~selection: pos, eds: p('a), editor: 'a): p('a) =>
  switch (selection) {
  | Prelude => {
      ...eds,
      prelude: editor,
    }
  | Setup => {
      ...eds,
      setup: editor,
    }
  | Trees(i, pos) =>
    let trees =
      eds.trees
      |> ListUtil.map_nth(
           i,
           Tree.map_nth(Abbr.map_just(map_jdmt(_ => editor)), _, pos),
         );
    {
      ...eds,
      trees,
    };
  };

let update_title = (eds: p('a), title: string): p('a) => {
  ...eds,
  title,
};

let update_module_name = (eds: p('a), module_name: string): p('a) => {
  ...eds,
  module_name,
};

let update_prompt = (eds: p('a), prompt: string): p('a) => {
  ...eds,
  prompt,
};

let editors = (eds: p('a)) =>
  [eds.prelude, eds.setup]
  @ (
    eds.trees
    |> List.concat_map(~f=Tree.flatten)
    |> List.filter_map(~f=Abbr.get_just_opt)
    |> List.map(~f=d => d.jdmt)
  );

let positioned_editors = state =>
  mapi(state, (pos, editor) => (pos, editor)) |> editors;

let transition: transitionary_spec => spec =
  mapi(_, pos => zipper_of_code(_, ~root=root_of_pos(pos)));

/* ---------- stitching ------------------------------------------------------
   A derivation exercise is rendered as three independently editable regions
   (prelude, setup, and the derivation trees), but statics/dynamics need to
   see them as a single program. [stitch_term] produces that combined view
   while remembering which editor each stitched term came from. */

module TermItem = {
  type t = {
    term: Language.Exp.t,
    editor: Editor.t,
  };
};

module StaticsItem = {
  type t = CachedStatics.t;
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type stitched('a) = {
  prelude: 'a, // prelude
  setup: 'a,
  trees: list(Tree.p(option('a))) // prelude + derivation
};

let map_stitched = (f: (pos, 'a) => 'b, s: stitched('a)): stitched('b) => {
  prelude: s.prelude |> f(Prelude),
  setup: s.setup |> f(Setup),
  trees:
    s.trees
    |> List.mapi(~f=i => Tree.mapi(pos => Option.map(~f=f(Trees(i, pos))))),
};

/* `None` when `pos` names no cell: an abbreviation node, or a position the
   trees no longer reach (e.g. a worker result that outlived a tree-shape
   edit). */
let get_stitched_opt = (pos, s: stitched('a)): option('a) =>
  switch (pos) {
  | Prelude => Some(s.prelude)
  | Setup => Some(s.setup)
  | Trees(i, pos) =>
    Option.bind(List.nth(s.trees, i), ~f=tree =>
      Option.join(Tree.nth_opt(tree, pos))
    )
  };

let put_stitched = (pos, s: stitched('a), x: 'a): stitched('a) =>
  switch (pos) {
  | Prelude => {
      ...s,
      prelude: x,
    }
  | Setup => {
      ...s,
      setup: x,
    }
  | Trees(i, pos) => {
      ...s,
      trees:
        s.trees
        |> ListUtil.map_nth(i, Tree.map_nth(Option.map(~f=_ => x), _, pos)),
    }
  };

let wrap = (term, editor: Editor.t): TermItem.t => {
  term,
  editor,
};

let term_of = (editor: Editor.t): Language.Exp.t =>
  MakeTerm.from_zip_for_sem(editor.state.zipper, ~root=editor.root).term;

let stitch_term = (eds: p('a)): stitched(TermItem.t) => {
  let prelude_term = eds.prelude |> term_of;
  let setup_term = EditorUtil.append_exp(prelude_term, eds.setup |> term_of);
  {
    prelude: wrap(prelude_term, eds.prelude),
    setup: wrap(setup_term, eds.setup),
    trees:
      eds.trees
      |> List.map(
           ~f=
             Tree.map(
               fun
               | Abbr.Just(d) =>
                 Some(
                   wrap(
                     EditorUtil.append_exp(setup_term, d.jdmt |> term_of),
                     d.jdmt,
                   ),
                 )
               | Abbr(_) => None,
             ),
         ),
  };
};
/* A stitched term retains its editors. Reuse it for that exact exercise
   while worker results arrive. Rebuilt editors can contain different lazy
   syntax indexes, so compare an identity key before reaching the editors.
   The weak table gives each exercise one key. Only the last eight results
   are kept, even if older exercises are still live. */
let stitch_term = {
  let keys = PhysMemo.create();
  let fresh = Id.minter();
  let recent =
    BoundedMemo.general(
      ~hash=((id, _)) => Id.hash(id),
      ~bound=8,
      ((_, editors)) => stitch_term(editors),
    );
  editors =>
    recent((PhysMemo.find_or_add(keys, editors, ~compute=fresh), editors));
};

let prelude_key = "prelude";
let setup_key = "setup";
let trees_key = (i, pos) => {
  let rec aux = (acc, pos: Tree.pos) =>
    switch (pos) {
    | Value => acc
    | Children(i, pos) => aux(acc ++ "_" ++ string_of_int(i), pos)
    };
  "derivation_" ++ string_of_int(i) ++ aux("", pos);
};

let key_for_statics = (pos: pos): string =>
  switch (pos) {
  | Prelude => prelude_key
  | Setup => setup_key
  | Trees(i, pos) => trees_key(i, pos)
  };

let pos_of_key = (key: string): pos =>
  switch () {
  | _ when String.equal(key, prelude_key) => Prelude
  | _ when String.equal(key, setup_key) => Setup
  | _ when String.is_prefix(key, ~prefix="derivation_") =>
    let rec aux = (key: string): Tree.pos =>
      switch (String.lsplit2(key, ~on='_')) {
      | Some((n, key)) => Children(int_of_string(n), aux(key))
      | None => Children(int_of_string(key), Value)
      };
    let key = String.chop_prefix_exn(key, ~prefix="derivation_");
    switch (String.lsplit2(key, ~on='_')) {
    | Some((n, key)) => Trees(int_of_string(n), aux(key))
    | None => Trees(int_of_string(key), Value)
    };
  | _ => failwith("invalid key")
  };

// // Module Export

let editor_pp = (fmt, editor: Editor.t) => {
  let zipper = editor.state.zipper;
  let serialization = Zipper.show(zipper);
  // let string_literal = "\"" ++ String.escaped(serialization) ++ "\"";
  Format.pp_print_string(fmt, serialization);
};

let export_module = ({ eds, _ }: state) => {
  let prefix = "let exercise: Exercise.t = Derivation ";
  let record = show_p(editor_pp, eds);
  let data = prefix ++ record ++ "\n";
  data;
};

/* Export a derivation doc slide as a `DerivationExercise.spec` value
   (the format consumed by `Init.documentation_drv_slides`). */
let export_doc_slide_module = (eds: eds) => {
  let prefix = "let exercise : DerivationExercise.spec = ";
  let record = show_p(editor_pp, eds);
  prefix ++ record ++ "\n";
};

let transitionary_editor_pp = (fmt, editor: Editor.t) => {
  let zipper = editor.state.zipper;
  let code = PersistentZipper.to_string(zipper);
  Format.pp_print_string(fmt, "\"" ++ String.escaped(code) ++ "\"");
};

let export_transitionary_module = (_module_name, { eds, _ }: state) => {
  let prefix = "let exercise: Exercise.t = Derivation (DerivationExercise.transition(";
  let record = show_p(transitionary_editor_pp, eds);
  let data = prefix ++ record ++ "))\n";
  data;
};

let blank_spec = (~title, ~module_name): spec => {
  let ts: transitionary_spec = {
    id: Id.mk(),
    title,
    module_name,
    prompt: "TODO: prompt",
    max_points: 10,
    prelude: "",
    setup: "",
    rule_set: Language.RuleImage.PropositionalLogic,
    trees: [
      Tree.empty(
        Abbr.Just({
          jdmt: "",
          starter: None,
          rule: None,
        }),
      ),
    ],
  };
  transition(ts);
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type persistent_state = p(PersistentZipper.t);

/* Persistent counterpart of [spec]:
 * serialized zippers with plaintext fallback; the shipped format for
 * example modules. Same shape as the save-state above, so reuse it. */
let of_persistent: persistent_state => spec =
  mapi(_, pos => PersistentZipper.unpersist(_, ~root=root_of_pos(pos)));

let is_editable =
    (~instructor_mode, ~scratch_mode=false, ~trees: list('a), pos: pos): bool =>
  /* In the unified scratch/derivation mode, all positions are freely
     editable (there is no instructor/student distinction, and no goal
     conclusion that should be locked). */
  if (scratch_mode) {
    true;
  } else {
    switch (pos) {
    | Prelude => instructor_mode
    | Setup => true
    | Trees(i, path) =>
      instructor_mode || !is_goal(~last=List.length(trees) - 1, i, path)
    };
  };

/* What is saved of an exercise. What only an instructor can edit is there only
   if it differs from the exercise's own (PersistentZipper.if_changed): the
   title and so on, the prelude, and the goal, which is the judgement at the
   root of the last tree. */
module Saved = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type deduction = {
    starter: option(starter),
    [@sexp.option]
    jdmt: option(PersistentZipper.t),
    rule: option(Language.RuleImage.t),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    [@sexp.option]
    title: option(string),
    [@sexp.option]
    module_name: option(string),
    [@sexp.option]
    prompt: option(string),
    [@sexp.option]
    prelude: option(PersistentZipper.t),
    [@sexp.option]
    setup: option(PersistentZipper.t),
    [@sexp.option]
    rule_set: option(Language.RuleImage.rule_set),
    trees: abbr_trees(deduction),
  };

  /* Verification looks up references among earlier trees. Validate that
     invariant while the reader can still reject this answer by ID. */
  let t_of_sexp = sexp => {
    let saved = t_of_sexp(sexp);
    List.iteri(saved.trees, ~f=(i, tree) =>
      Tree.fold_deep(
        (node, _) =>
          switch (node) {
          | Abbr.Abbr(Some(j)) when j < 0 || j >= i =>
            Sexplib.Conv.of_sexp_error("Invalid derivation reference", sexp)
          | Abbr(_)
          | Just(_) => ()
          },
        tree,
      )
    );
    saved;
  };
};

let own_cell = (spec: spec, ~trees, pos: pos, starter) =>
  switch (pos) {
  | Prelude => Some(spec.prelude)
  | Setup => Some(spec.setup)
  | Trees(_) =>
    /* A submission cannot choose the source of the locked goal. */
    let starter =
      is_editable(~instructor_mode=false, ~trees, pos)
        ? starter : Some(GoalTree(Value));
    let cell = (tree, path) =>
      tree
      |> Option.bind(~f=tree => Tree.nth_opt(tree, path))
      |> Option.bind(~f=Abbr.get_just_opt)
      |> Option.map(~f=d => d.jdmt);
    switch (starter) {
    | None => None
    | Some(GoalTree(path)) => cell(List.last(spec.trees), path)
    | Some(EarlierTree(i, path)) =>
      i >= 0 && i < List.length(spec.trees) - 1
        ? cell(List.nth(spec.trees, i), path) : None
    };
  };

let persist = (eds: eds, ~spec: spec): Saved.t => {
  let changed = (part: p('a) => string, original) =>
    PersistentZipper.if_changed(~equal=String.equal, ~original, part(eds));
  let cell = (~starter=None, pos, editor: Editor.t) => {
    let zipper = editor.state.zipper;
    switch (own_cell(spec, ~trees=eds.trees, pos, starter)) {
    | None => Some(PersistentZipper.persist(zipper))
    | Some(original) =>
      PersistentZipper.persist_changed(
        ~text_only=is_editable(~instructor_mode=false, ~trees=eds.trees, pos),
        ~original,
        zipper,
      )
    };
  };
  {
    title: changed(eds => eds.title, spec.title),
    module_name: changed(eds => eds.module_name, spec.module_name),
    prompt: changed(eds => eds.prompt, spec.prompt),
    prelude: cell(Prelude, eds.prelude),
    setup: cell(Setup, eds.setup),
    rule_set:
      PersistentZipper.if_changed(
        ~equal=Poly.equal,
        ~original=spec.rule_set,
        eds.rule_set,
      ),
    trees:
      map_deductions(
        eds.trees, (pos, { jdmt, rule, starter }: deduction(Editor.t)) =>
        Saved.{
          starter,
          jdmt: cell(~starter, pos, jdmt),
          rule,
        }
      ),
  };
};

/* What a student's export holds of saved work: what a student can edit. All
   else is as the exercise has it. */
let students_part = (saved: Saved.t): Saved.t => {
  title: None,
  module_name: None,
  prompt: None,
  prelude: None,
  setup: saved.setup,
  rule_set: None,
  trees:
    map_deductions(saved.trees, (pos, deduction: Saved.deduction) =>
      is_editable(~instructor_mode=false, ~trees=saved.trees, pos)
        ? deduction
        : {
          ...deduction,
          jdmt: None,
        }
    ),
};

let unpersist = (saved: Saved.t, ~spec: spec): spec => {
  let or_own = (saved, own) => Option.value(saved, ~default=own);
  let cell = (~starter=None, pos, override) =>
    switch (override) {
    | Some(saved) =>
      PersistentZipper.unpersist(saved, ~root=root_of_pos(pos))
    | None =>
      switch (own_cell(spec, ~trees=saved.trees, pos, starter)) {
      | Some(original) => original
      | None => zipper_of_code("", ~root=root_of_pos(pos))
      }
    };
  {
    ...spec,
    title: or_own(saved.title, spec.title),
    module_name: or_own(saved.module_name, spec.module_name),
    prompt: or_own(saved.prompt, spec.prompt),
    prelude: cell(Prelude, saved.prelude),
    setup: cell(Setup, saved.setup),
    rule_set: or_own(saved.rule_set, spec.rule_set),
    trees:
      map_deductions(
        saved.trees, (pos, { jdmt, rule, starter }: Saved.deduction) =>
        {
          starter,
          jdmt: cell(~starter, pos, jdmt),
          rule,
        }
      ),
  };
};

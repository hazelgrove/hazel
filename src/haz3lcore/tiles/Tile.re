open Util;
open Poly;
include Base;

exception Ambiguous_molds;
exception Invalid_mold;
exception Empty_tile;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = tile;

let label = (t: t): FormLabel.t => Form.label_of(t.form);
let mold = (t: t): Mold.t => {
  TypingWork.add(1);
  Form.mold_of(t.form, t.sort);
};
let has_label = (t: t, lbl: FormLabel.t): bool => label(t) == lbl;
let arity = (t: t): int => List.length(label(t));
let token = (t: t, i: int): Token.t => List.nth_exn(label(t), i);
/* The token of a single-token tile */
let single_token = (t: t): option(Token.t) =>
  switch (label(t)) {
  | [tok] => Some(tok)
  | _ => None
  };

/* Form predicates: each label below is spelled by exactly one
 * family, so these are plain form equality. Exception:
 * is_paren_shaped — the ["(",")"] label is shared by the Parens and
 * Ap families, and it covers both. */

let has_label_of = (t: t, fam: Form.family): bool =>
  Form.has_label_of(t.form, fam);

let is_comma = (t: t): bool => t.form == Form.Compound(Comma);

let is_case_rule = (t: t): bool => t.form == Form.Compound(Rule);

let is_case = (t: t): bool => t.form == Form.Compound(Case);

let is_semi = (t: t): bool => t.form == Form.Compound(CellJoin);

let is_dot = (t: t): bool =>
  t.form == Form.Compound(Dot) || t.form == Form.Compound(DoubleDot);

let is_tuple_label_eq = (t: t): bool =>
  t.form == Form.Compound(TupleLabeled);

/* parens AND aps: all forms spelling ["(",")"], deliberately */
let is_paren_shaped = (t: t): bool =>
  t.form == Form.Compound(Parens) || t.form == Form.Compound(Ap);

let is_empty_tuple_shaped = (t: t): bool =>
  t.form == Form.Compound(ApEmpty) || t.form == Form.Tok(Token.empty_tuple);

let is_empty_brackets = (t: t): bool =>
  List.equal(Int.equal, t.shards, [0])
  && (
    switch (single_token(t)) {
    | Some("()" | "[]" | "{}") => true
    | Some(_)
    | None => false
    }
  );

let is_explicit_hole = (t: t): bool =>
  t.form == Form.Tok(Token.explicit_hole);

let is_multidelimiter = (t: t): bool => List.length(label(t)) > 1;

/* Label-shape predicates. These are deliberately label-derived rather
 * than family lists: they cover every form (current or future) whose
 * label has the shape, including Drv twins. Delimiter strings for
 * these shape classes are spelled here and nowhere else. */

/* let/type/module/theorem/filter forms */
let ends_with_in = (t: t): bool =>
  switch (label(t) |> List.rev) {
  | ["in", ..._] => true
  | _ => false
  };

/* case/test/hint-test/proof/of_* operand forms */
let ends_with_end = (t: t): bool =>
  switch (label(t) |> List.rev) {
  | ["end", ..._] => true
  | _ => false
  };

/* definition forms: let/type/theorem/module */
let is_definition_form = (t: t): bool =>
  switch (label(t)) {
  | [_, "=", "in"] => true
  | _ => false
  };

/* binder prefix forms: fun/fix/typfun/poly/forall/rec */
let is_prefix_arrow_form = (t: t): bool =>
  switch (label(t)) {
  | [_, "->"] => true
  | _ => false
  };

/* Shards that introduce the "body" determining a form's value:
 * a tile missing one of these has a hole-like value (body not yet
 * typed). "->" is deliberately excluded. Expects a single-shard
 * tile as produced by missing_shards. */
let is_body_introducing_shard = (shard: t): bool =>
  switch (shard.shards) {
  | [i] =>
    List.nth(label(shard), i)
    |> Option.exists(
         ~f=List.mem(["in", "else", "end"], ~equal=String.equal),
       )
  | _ => false
  };

let is_complete = (t: t) => arity(t) == List.length(t.shards);

let l_shard = t => OptUtil.get_or_raise(Empty_tile, List.hd(t.shards));
let r_shard = t => OptUtil.get_or_raise(Empty_tile, List.last(t.shards));

let has_end = (d: Direction.t, t) =>
  switch (d) {
  | Left => l_shard(t) == 0
  | Right => r_shard(t) == arity(t) - 1
  };

let nibs = (t: t) => {
  let mold = mold(t);
  switch (t.shards) {
  | [index] => Mold.nibs(~index, mold)
  | _ =>
    let (l, _) = Mold.nibs(~index=l_shard(t), mold);
    let (_, r) = Mold.nibs(~index=r_shard(t), mold);
    (l, r);
  };
};

let shapes = (t: t) => {
  let (l, r) = nibs(t);
  (l.shape, r.shape);
};

let to_piece = t => Tile(t);

/* Map a tile's children, keeping the tile itself (the same object) when
   every child comes back as the same object. Segment.map_deep and
   EditIdentity.restore share this rule, so callers can detect change with
   phys_equal. */
let map_children = (f: Base.segment => Base.segment, t: t): t => {
  let children = ListUtil.map_keep(f, t.children);
  phys_equal(children, t.children)
    ? t
    : {
      ...t,
      children,
    };
};

let map_children_sorted = (f: (Sort.t, Base.segment) => Base.segment, t: t): t =>
  switch (t.children) {
  | [] => t
  | _ =>
    let mold = mold(t);
    let rec go = (shards, children) =>
      switch (shards, children) {
      | ([i, ...shards], [c, ...rest]) =>
        let c' = f(Mold.child_sort(mold, i), c);
        let rest' = go(shards, rest);
        phys_equal(c', c) && phys_equal(rest', rest)
          ? children : [c', ...rest'];
      | (_, []) => []
      /* Shards always outnumber children by one in a valid tile. */
      | ([], _) => children
      };
    let children = go(t.shards, t.children);
    phys_equal(children, t.children)
      ? t
      : {
        ...t,
        children,
      };
  };

/* Where a delimiter is missing, a child has the sort of the slot that it
   starts in, as for Segment.remold. */
let sorted_children = (t: t) => {
  let mold = mold(t);
  Aba.mk(t.shards, t.children)
  |> Aba.aba_triples
  |> List.map(~f=((l, child, _)) => (Mold.child_sort(mold, l), child));
};

let contained_children = (t: t): list((t, Base.segment, t)) =>
  Aba.mk(t.shards, t.children)
  |> Aba.aba_triples
  |> List.map(~f=((l, child, r)) => {
       let l = {
         ...t,
         shards: [l],
         children: [],
       };
       let r = {
         ...t,
         shards: [r],
         children: [],
       };
       (l, child, r);
     });

let shard_of = (t: t, i: int): t => {
  ...t,
  shards: [i],
  children: [],
};

let split_shards = (id, form, sort, shards) =>
  shards
  |> List.map(~f=i =>
       {
         id,
         form,
         sort,
         shards: [i],
         children: [],
       }
     );

let left_missing_shards = (t: t): list(t) =>
  List.init(l_shard(t), ~f=Fn.id) |> split_shards(t.id, t.form, t.sort);

let right_missing_shards = (t: t): list(t) =>
  List.init(arity(t) - r_shard(t) - 1, ~f=i => r_shard(t) + i + 1)
  |> split_shards(t.id, t.form, t.sort);

/* Label indices not covered by this tile's shards */
let missing_shard_indices = (t: t): list(int) =>
  List.filter(
    ~f=i => !List.mem(t.shards, i, ~equal=Int.equal),
    List.init(arity(t), ~f=Fn.id),
  );

let missing_shards = (t: t): list(t) =>
  missing_shard_indices(t) |> split_shards(t.id, t.form, t.sort);

/* Index into t.children of the child preceding missing shard m
   (count of present shards < m, minus 1) */
let child_index_before = (t: t, m: int): int =>
  List.count(t.shards, ~f=sh => sh < m) - 1;

let effective_label = (t: t): list(string) =>
  List.map(~f=List.nth_exn(label(t)), t.shards);

// postcond: output segment is nonempty
let disassemble = ({ id, form, sort, shards, children }: t): segment => {
  let shards = split_shards(id, form, sort, shards);
  Aba.mk(shards, children)
  |> Aba.join(s => [to_piece(s)], Fn.id)
  |> List.concat;
};

let reassemble = (match: Aba.t(t, segment)): t => {
  let t = Aba.hd(match);
  let (shards, children) =
    match
    |> Aba.fold_right(
         (t, child, (shards, children)) =>
           (t.shards @ shards, t.children @ [child, ...children]),
         t => (t.shards, t.children),
       );
  // check lengths
  let _ = Aba.mk(shards, children);
  assert(List.sort(~compare=Int.compare, shards) == shards);
  {
    id: t.id,
    // discards forms/sorts on non-hd tiles; if they differ (pending
    // remold), the reassembled tile must be remolded
    form: t.form,
    sort: t.sort,
    shards,
    children,
  };
};

let pop_l = (tile: t): (piece, segment) =>
  disassemble(tile)
  |> ListUtil.split_first_opt
  |> OptUtil.get_or_raise(Empty_tile);
let pop_r = (tile: t): (segment, piece) =>
  disassemble(tile)
  |> ListUtil.split_last_opt
  |> OptUtil.get_or_raise(Empty_tile);

/* A hole stays when an empty pair closes if it carries written spaces
 * (e.g. `( `) or a manual probe. Both settling and virtual completion
 * ask this predicate so running code agrees with Accept All. */
let keeps_empty_pair_hole = (~is_probed: Id.t => bool, g: Grout.t): bool =>
  g.spaces > 0 || is_probed(g.id);

/* Brackets with only a dispensable operand hole between them collapse
 * into their atomic empty-pair token (`()`, `[]`, `{}`). Shared by settling
 * and virtual completion so offers and acceptance agree on `f(` and `let x = (`. */
let close_empty_pair = (~keep_hole: Grout.t => bool, t: t): t =>
  switch (t) {
  | { children: [[Base.Grout(hole)]], sort, _ }
      when
        is_complete(t)
        && Token.is_opening_bracket(token(t, 0))
        && !keep_hole(hole) =>
    let tok = String.concat(label(t));
    let (form, sort) =
      switch (t.form, sort) {
      | (Form.Compound(Ap), (Exp | Pat | MPat | Drv(Exp)) as s) => (
          Form.Compound(ApEmpty),
          s,
        )
      | (
          Form.Compound(Ap),
          Typ | TPat | Rul | Mod | Sig | Hyp | Label | Any |
          Drv(Jdmt | Ctx | Prop | Pat | Typ | TPat),
        ) => (
          Form.Tok(tok),
          Sort.Any,
        )
      /* Non-application brackets (`()`, `[]`, `{}`) classify as atomic tokens;
         never let a missing sort row (such as `TPat` for `type(`) fall back to
         postfix `ApEmpty`. */
      | (Form.Tok(_) | Form.TokInfix(_) | Form.Compound(_), _) =>
        switch (Form.classify_label(sort, [tok])) {
        | (Form.Compound(ApEmpty), _) => (Form.Tok(tok), Sort.Any)
        | fs => fs
        }
      };
    {
      ...t,
      form,
      sort,
      shards: [0],
      children: [],
    };
  /* Incomplete tiles, non-brackets, or brackets with content/spaces stay as-is. */
  | _ => t
  };

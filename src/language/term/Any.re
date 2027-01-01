include TermBase.Any;

let fast_equal = Equality.syntactic.any;
let equal = fast_equal;
let fast_equal_with_annotations = Equality.syntactic_with_annotations.any;

let is_exp: t => option(TermBase.Exp.t) =
  fun
  | Exp(e) => Some(e)
  | _ => None;
let is_pat: t => option(TermBase.Pat.t) =
  fun
  | Pat(p) => Some(p)
  | _ => None;
let is_typ: t => option(TermBase.Typ.t) =
  fun
  | Typ(t) => Some(t)
  | _ => None;
let is_tpat: t => option(TermBase.TPat.t) =
  fun
  | TPat(t) => Some(t)
  /* Only a `TPat` wraps a type pattern. */
  | _ => None;
let is_drv_exp: t => option(DrvTermBase.Exp.t) =
  fun
  | Drv(Exp(e)) => Some(e)
  | _ => None;

let drv_hole = (tms: list(TermBase.Any.t)): DrvTermBase.type_hole =>
  tms
  |> List.filter_map(
       ~f=
         fun
         | Grammar.Drv(exp) => Some(exp)
         | _ => None,
     )
  |> (
    fun
    | [] => DrvGrammar.EmptyHole
    | tms => DrvGrammar.MultiHole(tms)
  );

let is_mod: t => option(TermBase.Mod.t) =
  fun
  | Mod(m) => Some(m)
  | _ => None;

let is_sig: t => option(TermBase.Sig.t) =
  fun
  | Sig(s) => Some(s)
  | _ => None;

let is_hyp: t => option(TermBase.Hyp.t) =
  fun
  | Hyp(h) => Some(h)
  | _ => None;

let is_mpat: t => option(TermBase.MPat.t) =
  fun
  | MPat(x) => Some(x)
  | _ => None;
let is_rul: t => option(TermBase.Rul.t) =
  fun
  | Rul(x) => Some(x)
  | _ => None;
let is_label: t => option(TermBase.Label.t) =
  fun
  | Label(x) => Some(x)
  | _ => None;

/* Whether the term is a module expression (Exp Module) or a signature type
   (Typ Sig), not looking through parens. Unlike is_mod and is_sig, which
   select the module-item and signature-item sorts, this asks about the
   braced forms whose items those sorts are. */
let is_module_or_sig: t => bool =
  fun
  | Exp(e) => Exp.is_module(e)
  | Typ(t) => Typ.written_sig(t)
  | Pat(_)
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | MPat(_)
  | Label(_)
  | Hyp(_)
  | Any () => false;

let rec ids: TermBase.any_t => list(Id.t) =
  fun
  | Exp(tm) => IdTagged.ids(tm)
  | Pat(tm) => IdTagged.ids(tm)
  | Typ(tm) => Typ.ids(tm)
  | TPat(tm) => IdTagged.ids(tm)
  | Rul(tm) => Rul.ids(~any_ids=ids, tm)
  | Drv(tm) => Drv.Any.ids(tm)
  | Mod(tm) => IdTagged.ids(tm)
  | Sig(tm) => IdTagged.ids(tm)
  | MPat(tm) => IdTagged.ids(tm)
  | Label(tm) => IdTagged.ids(tm)
  | Hyp(tm) => IdTagged.ids(tm)
  | Any () => [];

/* The ids of the tiles of any's form, which are drawn together when the caret
   is at one of them: its own, for a tuple also its entries' `=` tiles, and for
   a projection also its label.
   Without repeats, as the `=` of a tuple of one entry is also its own. */
let form_ids = (any: t): list(Id.t) =>
  (
    switch (any) {
    | Exp({ term: Dot(_, label), _ }) => ids(any) @ Label.ids(label)
    | Exp(tm) => Exp.info_ids(tm)
    | Pat(tm) => Pat.info_ids(tm)
    | Typ(tm) =>
      switch (Typ.written_term(tm)) {
      | ProdProjection(_, label)
      | Path(Select(_, _, label)) => ids(any) @ Label.ids(label)
      /* Only projection labels contribute additional ids here. */
      | _ => Typ.info_ids(tm)
      }
    | TPat(_)
    | Rul(_)
    | Drv(_)
    | Mod(_)
    | Sig(_)
    | Hyp(_)
    | MPat(_)
    | Label(_)
    | Any () => ids(any)
    }
  )
  |> List.stable_dedup(~compare=Id.compare);

// Terms may consist of multiple tiles, eg the commas in an n-tuple,
// the rules of a case expression + the surrounding case-end tile,
// the list brackets tile coupled with the elem-separating commas.
// The _representative id_ is the canonical tile id used to identify
// and look up info about a term.
//
// In instances like case expressions and list literals, where a parent
// tile surrounds the other tiles, the representative id is the parent tile's.
// In other instances like n-tuples, where the commas are all siblings,
// the representative id is one of the comma ids, unspecified which one.
// (This would change for n-tuples if we decided parentheses are necessary.)
let rep_id =
  fun
  | (Exp(tm): TermBase.any_t) => Exp.rep_id(tm)
  | Pat(tm) => Pat.rep_id(tm)
  | Typ(tm) => Typ.rep_id(tm)
  | TPat(tm) => TPat.rep_id(tm)
  | Rul(tm) => Rul.rep_id(~any_ids=ids, tm)
  | Drv(tm) => Drv.Any.rep_id(tm)
  | Mod(tm) => IdTagged.rep_id(tm)
  | Sig(tm) => IdTagged.rep_id(tm)
  | MPat(tm) => IdTagged.rep_id(tm)
  | Label(tm) => IdTagged.rep_id(tm)
  | Hyp(tm) => IdTagged.rep_id(tm)
  | Any () => raise(Invalid_argument("Term.rep_id"));

let value_at_label = (id: Id.t, any: t): option(t) =>
  switch (any) {
  | Exp({ term: Tuple(entries) | DeferredAp(_, entries), _ }) =>
    TupleEntry.value_at_label(id, entries)
    |> Option.map(~f=(v): t => Exp(v))
  | Pat({ term: Tuple(entries), _ }) =>
    TupleEntry.value_at_label(id, entries)
    |> Option.map(~f=(v): t => Pat(v))
  | Typ(ty) =>
    switch (Typ.written_term(ty)) {
    | Prod(entries) =>
      TupleEntry.value_at_label(id, entries)
      |> Option.map(~f=(v): t => Typ(v))
    /* Only a product owns labeled tuple entries. */
    | _ => None
    }
  /* No other term has entries */
  | _ => None
  };

let value_at_eq = (id: Id.t, any: t): option(t) =>
  switch (any) {
  | Exp({ term: Tuple(entries) | DeferredAp(_, entries), _ }) =>
    TupleEntry.value_at_eq(id, entries) |> Option.map(~f=(v): t => Exp(v))
  | Pat({ term: Tuple(entries), _ }) =>
    TupleEntry.value_at_eq(id, entries) |> Option.map(~f=(v): t => Pat(v))
  | Typ(ty) =>
    switch (Typ.written_term(ty)) {
    | Prod(entries) =>
      TupleEntry.value_at_eq(id, entries) |> Option.map(~f=(v): t => Typ(v))
    /* Only a product owns tuple entry equals signs. */
    | _ => None
    }
  /* No other term has entries */
  | _ => None
  };

let with_types_cut = (any: t): t =>
  TermBase.map_program(~f_typ=(_, ty) => Typ.cut_to_show(ty), any);

let written_apart = any =>
  WrittenNames.apart(~functions=Exp.get_num_of_functions, any);

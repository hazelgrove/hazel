[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var
  | Param
  | Tuple
  | Parens;

include TermBase.TPat;

let fast_equal = Equality.syntactic.tpat;
let equal = fast_equal;

let rep_id: t => Id.t = IdTagged.rep_id;

let fresh: term => t = IdTagged.fresh;

let type_function = (params: list(t), body: TermBase.Typ.t) => {
  let abstract = tp =>
    IdTagged.FreshGrammar.Typ.typ_abs(~ann=IdTagged.IdTag.temp(), tp, body);
  switch (params) {
  | [] => body
  | [param] => abstract(param)
  | [_, ..._] => abstract(fresh(Tuple(params)))
  };
};

/* The pattern with its variable named `x`; holes are unchanged. */
let rec rename = (x: TyVar.t, tp: t): t => {
  let (term, rewrap) = IdTagged.unwrap(tp);
  switch (term) {
  | Var(_) => (Var(x): term) |> rewrap
  | Parens(inner) => (Parens(rename(x, inner)): term) |> rewrap
  | Param(_)
  | Tuple(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => tp
  };
};

/* The pattern with every type variable restored to its written name. */
let rec to_written = (tp: t): t => {
  let (term, rewrap) = IdTagged.unwrap(tp);
  switch (term) {
  | Var(x) => (Var(TyVar.of_written(TyVar.written(x))): term) |> rewrap
  | Parens(inner) => (Parens(to_written(inner)): term) |> rewrap
  | Tuple(tps) => (Tuple(List.map(~f=to_written, tps)): term) |> rewrap
  | Param(head, params) =>
    (Param(to_written(head), List.map(~f=to_written, params)): term)
    |> rewrap
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => tp
  };
};

let hole = (tms: list(TermBase.Any.t)): TermBase.TPat.term =>
  switch (tms) {
  | [] => EmptyHole
  | [_, ..._] => MultiHole(tms)
  };

let rec cls_of_term: Grammar.tpat_term('a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | Var(_) => Var
  | Param(_) => Param
  | Tuple(_) => Tuple
  /* Mirror the Exp/Pat/Typ convention: a parenthesized tpat reports
     the inner node's cls so the cursor inspector shows the
     underlying binder's info (e.g. "Type binder tuple" on the parens
     around `(a, b)`) instead of a standalone "Parenthesized" label. */
  | Parens(inner) => cls_of_term(inner.term);

let show_cls: cls => string =
  fun
  | Invalid => "Invalid type pattern"
  | MultiHole => "Broken type pattern"
  | EmptyHole => "Type pattern hole"
  | Var => "Type alias"
  | Param => "Parameterized type alias"
  | Tuple => "Type binder tuple"
  | Parens => "Parenthesized type pattern";

let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

let place_of_name = (tp: t): option(Id.t) =>
  IdTagged.place(unwrap_parens(tp));

let declared_name = (tp, x) =>
  TyVar.named_at(x, Option.value(place_of_name(tp), ~default=rep_id(tp)));

let binds_any_number = (tpat: t): bool =>
  switch (binders_of(tpat)) {
  | [tpat] => Option.is_none(tyvar_of_utpat(tpat))
  | []
  | [_, _, ..._] => false
  };

/* The names bound more than once among the single binders [tps] of a
   binder list (`poly a, a -> …`) or alias head (`type E(a, a) = …`). */
let duplicate_binders = (tps: list(t)): list(TyVar.t) => {
  let names = List.filter_map(tps, ~f=tp => tyvar_of_utpat(tp));
  List.filter(names, ~f=x => List.count(names, ~f=TyVar.equal(x)) > 1)
  |> List.dedup_and_sort(~compare=TyVar.compare);
};

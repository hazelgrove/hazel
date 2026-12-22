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

let rec unwrap_parens = (tp: t): t =>
  switch (tp.term) {
  | Parens(inner) => unwrap_parens(inner)
  | Var(_)
  | Param(_, _)
  | Tuple(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => tp
  };

let rec head_name_of = (tpat: t): option(TyVar.t) =>
  switch (tpat.term) {
  | Var(name) => Some(name)
  | Param(head, _) => head_name_of(head)
  | Parens(inner) => head_name_of(inner)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Tuple(_) => None
  };

let head_of = (tpat: t): option((TyVar.t, t, list(t))) => {
  let tpat = unwrap_parens(tpat);
  switch (tpat.term) {
  | Var(written) => Some((written, tpat, []))
  | Param(head, params) =>
    let head = unwrap_parens(head);
    head_name_of(head) |> Option.map(~f=written => (written, head, params));
  | Tuple(_)
  | Parens(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };
};

let rec rename_head = (x: TyVar.t, params: list(t), tp: t): t => {
  let (term, rewrap) = IdTagged.unwrap(tp);
  switch (term) {
  | Parens(inner) => (Parens(rename_head(x, params, inner)): term) |> rewrap
  | Param(head, _) => (Param(rename(x, head), params): term) |> rewrap
  | Var(_)
  | Tuple(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => rename(x, tp)
  };
};

/* When the binder of a `Poly`/`TypFun`/`TypAbs`/`Rec` is a `Tuple`, it
   stands for a comma-separated list of single binders. `binders_of`
   flattens that list into a list of single-binder tpats; non-tuple
   binders return [tpat] as a singleton. `Parens` is transparent. */
let rec binders_of = (tpat: t): list(t) =>
  switch (tpat.term) {
  | Tuple(tps) => tps
  | Parens(inner) => binders_of(inner)
  | Var(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Param(_, _) => [tpat]
  };

let tyvars_of = (tpat: t): list(TyVar.t) =>
  binders_of(tpat) |> List.filter_map(~f=tyvar_of_utpat);

/* The names bound more than once among the single binders [tps] of a
   binder list (`poly a, a -> …`) or alias head (`type E(a, a) = …`). */
let duplicate_binders = (tps: list(t)): list(TyVar.t) => {
  let names = List.filter_map(tps, ~f=tp => tyvar_of_utpat(tp));
  List.filter(names, ~f=x => List.count(names, ~f=TyVar.equal(x)) > 1)
  |> List.dedup_and_sort(~compare=TyVar.compare);
};

[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var
  | Asc;

include TermBase.MPat;

let fast_equal = Equality.syntactic.mpat;
let equal = fast_equal;
let fast_equal_with_annotations = Equality.syntactic_with_annotations.mpat;

let fresh: term => t = IdTagged.fresh;

let rep_id: t => Id.t = IdTagged.rep_id;

let hole = (tms: list(TermBase.Any.t)): TermBase.MPat.term =>
  switch (tms) {
  | [] => EmptyHole
  | [_, ..._] => MultiHole(tms)
  };

let cls_of_term: Grammar.mpat_term('a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | Var(_) => Var
  | Asc(_) => Asc;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid module name"
  | MultiHole => "Broken module name"
  | EmptyHole => "Empty module name hole"
  | Var => "Module name"
  | Asc => "Annotated module name";

/* The module name bound, if the pattern is well formed. */
let rec name = (mp: t): option(Var.t) =>
  switch (mp.term) {
  | Var(x) => Some(x)
  | Asc(inner, _) => name(inner)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

/* Whether the name is a hole, which a module could still be bound by. */
let rec has_hole = (mp: t): bool =>
  switch (mp.term) {
  | EmptyHole
  | MultiHole(_) => true
  | Asc(inner, _) => has_hole(inner)
  | Var(_)
  | Invalid(_) => false
  };

let temp: term => t =
  term => {
    term,
    annotation: IdTagged.IdTag.temp(),
  };

/* The module name pattern as a value pattern, keeping its ids: a module
   binding is a value binding, checked and matched as one. */
let rec to_pat = (mp: t): TermBase.Pat.t => {
  let at = (term: TermBase.Pat.term) =>
    IdTagged.fast_copy(rep_id(mp), IdTagged.fresh(term));
  switch (mp.term) {
  | Var(name) => at(Var(name))
  | Asc(inner, typ) => at(Asc(to_pat(inner), typ))
  | Invalid(token) => at(Invalid(token))
  | EmptyHole => at(EmptyHole)
  | MultiHole(tms) => at(MultiHole(tms))
  };
};
/* The variable an MPat binds, with its annotation if it has one. */
let rec binder = (mp: t): option((Var.t, option(TermBase.Typ.t))) =>
  switch (IdTagged.term_of(mp)) {
  | Var(x) => Some((x, None))
  | Asc(inner, ty) =>
    binder(inner) |> Option.map(~f=((x, _)) => (x, Some(ty)))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

/* The id of the name inside an MPat (the binding site). */
let rec var_id = (mp: t): option(Id.t) =>
  switch (IdTagged.term_of(mp)) {
  | Var(_) => Some(rep_id(mp))
  | Asc(inner, _) => var_id(inner)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

let rec map_typ = (f: TermBase.Typ.t => TermBase.Typ.t, mp: t): t =>
  switch (IdTagged.term_of(mp)) {
  | Asc(inner, ty) => {
      ...mp,
      term: Asc(map_typ(f, inner), f(ty)),
    }
  | Var(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => mp
  };

/* Replace, or add, the annotation of an MPat. */
let with_typ = (mp: t, ty: TermBase.Typ.t): t =>
  switch (IdTagged.term_of(mp)) {
  | Asc(inner, _) => {
      ...mp,
      term: Asc(inner, ty),
    }
  | Var(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => Asc(mp, ty) |> temp
  };

let rec rename = (mp: t, x: Var.t): t =>
  switch (IdTagged.term_of(mp)) {
  | Var(_) => {
      ...mp,
      term: Var(x),
    }
  | Asc(inner, ty) => {
      ...mp,
      term: Asc(rename(inner, x), ty),
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => mp
  };

[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var
  | Asc;

include TermBase.MPat;

let fresh: term => t = IdTagged.fresh;

let rep_id: t => Id.t = IdTagged.rep_id;

type parts = {
  name: option(Var.t),
  name_pat: t,
  typ: option(TermBase.Typ.t),
};

let rec parts = (mp: t): parts =>
  switch (mp.term) {
  | Var(name) => {
      name: Some(name),
      name_pat: mp,
      typ: None,
    }
  | Asc(inner, typ) => {
      ...parts(inner),
      typ: Some(typ),
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => {
      name: None,
      name_pat: mp,
      typ: None,
    }
  };

let name = (mp: t): option(Var.t) => parts(mp).name;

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

let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

/* The module name pattern as a value pattern, keeping its ids: a module
   binding is a value binding, checked and matched as one. */
let module_name_id = Id.derive_implicit(~salt="module-name");
let rec to_pat = (mp: t): TermBase.Pat.t => {
  let at = (term: TermBase.Pat.term) =>
    IdTagged.fast_copy(rep_id(mp), IdTagged.fresh(term));
  switch (mp.term) {
  | Var(name) =>
    let id = rep_id(mp);
    IdTagged.mk_internal(
      [id, module_name_id(id)],
      Var(name): TermBase.Pat.term,
    );
  | Asc(inner, typ) => at(Asc(to_pat(inner), typ))
  | Invalid(token) => at(Invalid(token))
  | EmptyHole => at(EmptyHole)
  | MultiHole(tms) => at(MultiHole(tms))
  };
};

let is_marked = (ids: list(Id.t)): bool =>
  switch (ids) {
  | [id, mark, ..._] => Id.equal(mark, module_name_id(id))
  | [_]
  | [] => false
  };
let names_module = (p: TermBase.Pat.t): bool => is_marked(IdTagged.ids(p));
let renamed_ids = (ids: list(Id.t), id: Id.t): list(Id.t) =>
  is_marked(ids) ? [id, module_name_id(id)] : [id];

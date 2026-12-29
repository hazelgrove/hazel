[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Var
  | Asc;

include TermBase.MPat;

[@for_tests]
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

[@for_tests]
let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

/* A name owns only its first id (Pat.info_ids). The second says how a
   module binds the name. It has no source position, so copies keep the
   same mark even when the name gets a fresh id. */
let module_name_id = Id.derive_implicit(~salt="module-name", Id.invalid);
let member_id = Id.derive_implicit(~salt="module-member", Id.invalid);

let has_mark = (marker, ids: list(Id.t)): bool =>
  switch (ids) {
  | [_, mark, ..._] => Id.equal(mark, marker)
  | _ => false
  };

let renamed_ids = (ids: list(Id.t), id: Id.t): list(Id.t) =>
  switch (ids) {
  | [_, mark, ..._]
      when Id.equal(mark, module_name_id) || Id.equal(mark, member_id) => [
      id,
      mark,
    ]
  | _ => [id]
  };

/* The module name pattern as a value pattern, keeping its ids: a module
   binding is a value binding, checked and matched as one. */
let rec to_pat = (mp: t): TermBase.Pat.t => {
  let at = (term: TermBase.Pat.term) =>
    IdTagged.fast_copy(rep_id(mp), IdTagged.fresh(term));
  switch (mp.term) {
  | Var(name) =>
    let id = rep_id(mp);
    IdTagged.mk_internal(
      [id, module_name_id],
      Var(name): TermBase.Pat.term,
    );
  | Asc(inner, typ) => at(Asc(to_pat(inner), typ))
  | Invalid(token) => at(Invalid(token))
  | EmptyHole => at(EmptyHole)
  | MultiHole(tms) => at(MultiHole(tms))
  };
};

let names_module = (p: TermBase.Pat.t): bool =>
  has_mark(module_name_id, IdTagged.ids(p));

/* A let member can quantify its own type variables, unlike a module name.
   Both name the whole value even when its only field has that name. */
let rec mark_member = (p: TermBase.Pat.t): TermBase.Pat.t => {
  let (term, rewrap) = Pat.unwrap(p);
  switch (term) {
  | Var(_) =>
    let id = IdTagged.rep_id(p);
    {
      ...p,
      annotation: {
        ...p.annotation,
        ids: [id, member_id, ...List.tl_exn(p.annotation.ids)],
      },
    };
  | Parens(inner) => Parens(mark_member(inner)) |> rewrap
  | Projector(data, inner) => Projector(data, mark_member(inner)) |> rewrap
  | Asc(inner, ty) => Asc(mark_member(inner), ty) |> rewrap
  /* A destructuring pattern still takes its value apart. */
  | _ => p
  };
};

let binds_whole = p =>
  names_module(p) || has_mark(member_id, IdTagged.ids(p));

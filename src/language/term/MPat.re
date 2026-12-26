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
  | Arguments(_)
  | TypeParams(_)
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
  | Arguments(inner, _)
  | TypeParams(inner, _)
  | Asc(inner, _) => name(inner)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

/* The id of the name itself, without its annotation. */
let rec name_id = (mp: t): option(Id.t) =>
  switch (mp.term) {
  | Var(_) => Some(rep_id(mp))
  | Arguments(inner, _)
  | TypeParams(inner, _)
  | Asc(inner, _) => name_id(inner)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => None
  };

/* Whether the name is a hole, which a module could still be bound by. */
let rec has_hole = (mp: t): bool =>
  switch (mp.term) {
  | EmptyHole
  | MultiHole(_) => true
  | Arguments(inner, _)
  | TypeParams(inner, _)
  | Asc(inner, _) => has_hole(inner)
  | Var(_)
  | Invalid(_) => false
  };

let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

/* The value pattern that a module's name is elaborated to, as that name. None
   for any other pattern: a `let` binds no capitalized name. */
let rec of_pat = (p: TermBase.Pat.t): option(t) => {
  let at = (term: term) =>
    IdTagged.fast_copy(IdTagged.rep_id(p), IdTagged.fresh(term));
  switch (p.term) {
  | Var(name) when Token.is_ctr(name) => Some(at(Var(name)))
  | Asc(inner, typ) =>
    of_pat(inner) |> Option.map(~f=inner => at(Asc(inner, typ)))
  | Var(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | LabelLit(_)
  | Parens(_)
  | Projector(_)
  | TypeParams(_)
  | Ap(_) => None
  };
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
  | Arguments(inner, p) => at(Ap(to_pat(inner), p))
  | TypeParams(inner, tp) => at(TypeParams(to_pat(inner), tp))
  | Asc(inner, typ) => at(Asc(to_pat(inner), typ))
  | Invalid(token) => at(Invalid(token))
  | EmptyHole => at(EmptyHole)
  | MultiHole(tms) => at(MultiHole(tms))
  };
};

let names_module = (p: TermBase.Pat.t): bool =>
  switch (IdTagged.ids(p)) {
  | [id, mark, ..._] => Id.equal(mark, module_name_id(id))
  | [_]
  | [] => false
  };

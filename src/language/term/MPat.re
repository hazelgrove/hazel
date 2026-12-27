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

/* The module name pattern as a value pattern, keeping its ids: a module
   binding is a value binding, checked and matched as one. */
let module_name_id = Id.derive_implicit(~salt="module-name");
/* In a module parameter slot a name like X in (X : S) binds a module.
   The same token inside a value pattern such as Some(x) is a constructor. */
let rec parameter = (~written=false, p: TermBase.Pat.t): TermBase.Pat.t =>
  switch (p.term) {
  | Asc(inner, t) => {
      ...p,
      term: Asc(parameter(~written, inner), t),
    }
  | Parens(inner) => {
      ...p,
      term: Parens(parameter(~written, inner)),
    }
  | Tuple(entries) => {
      ...p,
      term:
        Tuple(List.map(entries, ~f=TupleEntry.map(parameter(~written)))),
    }
  | Var(x) when written && Token.is_ctr(x) => {
      ...p,
      term: Constructor(x, None),
    }
  | Constructor(x, None) when !written => {
      ...p,
      term: Var(x),
    }
  /* Only bare names in parameter slots change. Inside a constructor
     or another value pattern, capitalized names remain constructors. */
  | _ => p
  };

let names_module = (p: TermBase.Pat.t): bool =>
  switch (IdTagged.ids(p)) {
  | [id, mark, ..._] => Id.equal(mark, module_name_id(id))
  | [_]
  | [] => false
  };

/* The value pattern that a module's name is elaborated to, as that name. None
   for any other pattern: a `let` binds no capitalized name. */
let rec of_pat = (p: TermBase.Pat.t): option(t) => {
  let at = (term: term): t => {
    term,
    annotation: p.annotation,
  };
  switch (p.term) {
  | Var(name) when Token.is_ctr(name) || names_module(p) =>
    Some({
      term: Var(name),
      annotation: {
        ...p.annotation,
        ids: [IdTagged.rep_id(p)],
      },
    })
  | Asc(inner, typ) =>
    Option.map(of_pat(inner), ~f=inner => at(Asc(inner, typ)))
  | TypeParams(inner, tp) =>
    Option.map(of_pat(inner), ~f=inner => at(TypeParams(inner, tp)))
  | Ap(inner, arg) =>
    Option.map(of_pat(inner), ~f=inner =>
      at(Arguments(inner, parameter(~written=true, arg)))
    )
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
  | Projector(_) => None
  };
};

let rec to_pat = (mp: t): TermBase.Pat.t => {
  let at = (term: TermBase.Pat.term) => {
    ...mp,
    term,
  };
  switch (mp.term) {
  | Var(name) =>
    let id = rep_id(mp);
    {
      term: Var(name),
      annotation: {
        ...mp.annotation,
        ids: [id, module_name_id(id)],
      },
    };
  | Arguments(inner, p) => at(Ap(to_pat(inner), parameter(p)))
  | TypeParams(inner, tp) => at(TypeParams(to_pat(inner), tp))
  | Asc(inner, typ) => at(Asc(to_pat(inner), typ))
  | Invalid(token) => at(Invalid(token))
  | EmptyHole => at(EmptyHole)
  | MultiHole(tms) => at(MultiHole(tms))
  };
};

/* For walks over unelaborated syntax that keep the module binding. */
let desugar = (mp, def) => {
  let (p, body) = SugaredLet.desugar(to_pat(mp), def);
  phys_equal(body, def) ? (mp, def) : (Option.value_exn(of_pat(p)), body);
};

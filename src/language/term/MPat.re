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
[@for_tests]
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

[@for_tests]
let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};

/* The module name pattern as a value pattern, keeping its ids: a module
   binding is a value binding, checked and matched as one. */
let module_name_id = IdTagged.module_name_id;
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
  | Projector(data, inner) => {
      ...p,
      term: Projector(data, parameter(~written, inner)),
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
  | _ => p
  };

/* The marker follows the occurrence id and, on a copy, the place
   where the name was written. Only the occurrence owns a tile. */
let is_marked = ids => List.mem(ids, module_name_id, ~equal=Id.equal);
let names_module = (p: TermBase.Pat.t): bool => is_marked(IdTagged.ids(p));
let without_marker = ids =>
  List.filter(ids, ~f=id => !Id.equal(id, module_name_id));
let map_name = (f, p: TermBase.Pat.t): TermBase.Pat.t =>
  if (names_module(p)) {
    let copy: TermBase.Pat.t =
      f({
        ...p,
        annotation: {
          ...p.annotation,
          ids: without_marker(p.annotation.ids),
        },
      });
    {
      ...copy,
      annotation: {
        ...copy.annotation,
        ids: copy.annotation.ids @ [module_name_id],
      },
    };
  } else {
    f(p);
  };

/* The value pattern that a module's name is elaborated to, as that name. None
   for any other pattern: a `let` binds no capitalized name. */
let rec of_pat = (p: TermBase.Pat.t): option(t) => {
  let at = (term: term): t => {
    ...p,
    term,
  };
  switch (p.term) {
  | Var(name) when Token.is_ctr(name) || names_module(p) =>
    Some({
      term: Var(name),
      annotation: {
        ...p.annotation,
        ids: without_marker(IdTagged.ids(p)),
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
  | Qualified(_)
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
  | Var(name) => {
      term: Var(name),
      annotation: {
        ...mp.annotation,
        ids: IdTagged.ids(mp) @ [module_name_id],
      },
    }
  | Arguments(inner, p) => at(Ap(to_pat(inner), parameter(p)))
  | TypeParams(inner, tp) => at(TypeParams(to_pat(inner), tp))
  | Asc(inner, typ) => at(Asc(to_pat(inner), typ))
  | Invalid(token) => at(Invalid(token))
  | EmptyHole => at(EmptyHole)
  | MultiHole(tms) => at(MultiHole(tms))
  };
};

[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Wild
  | Atom(Atom.cls)
  | ListLit
  | Constructor
  | Cons
  | Var
  | LabelLit
  | Tuple
  | Parens
  | Projector
  | ApFunc
  | ApCons
  | Asc;

include TermBase.Pat;

let fast_equal = Equality.syntactic.pat;
let equal = fast_equal;
let fast_equal_with_annotations = Equality.syntactic_with_annotations.pat;

let rep_id = ({ annotation: { ids, _ }, _ }: t) => {
  List.hd_exn(ids);
};

let term_of: t => TermBase.Pat.term = IdTagged.term_of;

let unwrap: t => (term, term => t) = IdTagged.unwrap;

let fresh: term => t = IdTagged.fresh;

/* A cast on a recursive binder has to stay recognizable in a result.
   An implicit id would mark it as an annotation from a module signature,
   whose names statics need not resolve again. */
let keep_inserted_cast = (~original: t, copy: t): t =>
  switch (original.term, copy.term) {
  | (Asc(before, _), Asc(after, _))
      when IdTagged.is_elab_ascription(original, before) =>
    IdTagged.elab_ascription(after, copy.term)
  /* Only a copy of an inserted cast needs a derived id. */
  | _ => copy
  };

let hole = (tms: list(TermBase.Any.t)): TermBase.Pat.term =>
  switch (tms) {
  | [] => EmptyHole
  | [_, ..._] => MultiHole(tms)
  };

/* Parens and Projector are transparent: elaboration keeps both, so code
   that inspects the head or shape of a pattern must look through them.
   Asc is NOT stripped here; whether an ascription is transparent depends on
   the call site. */
let rec strip_wrappers = (p: t): t =>
  switch (p.term) {
  | Parens(p)
  | Projector(_, p) => strip_wrappers(p)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Qualified(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | LabelLit(_)
  | TypeParams(_)
  | Ap(_)
  | Asc(_) => p
  };

let rec ctr_name = (p: Grammar.pat_t('a)): option(Constructor.t) =>
  switch (p.term) {
  | Qualified(_, { term: Label(name), _ })
  | Constructor(name, _) => Some(name)
  | Qualified(_) => None
  | Parens(p)
  | Projector(_, p) => ctr_name(p)
  | Asc(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | LabelLit(_)
  | TypeParams(_)
  | Ap(_) => None
  };

let cls_of_term: Grammar.pat_term('a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | Wild => Wild
  | Atom(c) => Atom(Atom.cls_of_t(c))
  | ListLit(_) => ListLit
  | Qualified(_)
  | Constructor(_) => Constructor
  | Cons(_) => Cons
  | Var(_) => Var
  | LabelLit(_) => LabelLit
  | Tuple(_) => Tuple
  | Parens(_) => Parens
  | Projector(_) => Projector
  | TypeParams(_) => ApFunc
  | Ap(f, _) => Option.is_some(ctr_name(f)) ? ApCons : ApFunc
  | Asc(_) => Asc;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid pattern"
  | MultiHole => "Broken pattern"
  | EmptyHole => "Empty pattern hole"
  | Wild => "Wildcard"
  | Atom(Int) => "Number literal"
  | Atom(Float) => "Float literal"
  | Atom(Bool) => "Boolean literal"
  | Atom(String) => "String literal"
  | Atom(Nat) => "Natural number literal"
  | Atom(SInt) => "System integer literal"
  | ListLit => "List literal"
  | Constructor => "Constructor"
  | Cons => "Cons"
  | Var => "Variable binding"
  | LabelLit => "Label literal"
  | Tuple => "Tuple"
  | Parens => "Parenthesized pattern"
  | Projector => "Projector"
  | ApCons => "Constructor application"
  | ApFunc => "Function definition"
  | Asc => "Annotation";

/* Whether a hole occurs in a binding position of the pattern: one a
   variable could fill. Labels, constructors and annotations are not. */
let rec has_hole_binder = (pat: t): bool =>
  switch (pat.term) {
  | EmptyHole
  | MultiHole(_) => true
  | Parens(pat)
  | Projector(_, pat)
  | Asc(pat, _) => has_hole_binder(pat)
  | TypeParams(p, _) => has_hole_binder(p)
  | Ap(p1, p2) => has_hole_binder(p1) || has_hole_binder(p2)
  | Tuple(entries) =>
    List.exists(entries, ~f=entry =>
      has_hole_binder(TupleEntry.value(entry))
    )
  | ListLit(pats) => List.exists(~f=has_hole_binder, pats)
  | Cons(p1, p2) => has_hole_binder(p1) || has_hole_binder(p2)
  | Invalid(_)
  | Wild
  | Var(_)
  | Atom(_)
  | LabelLit(_)
  | Qualified(_)
  | Constructor(_) => false
  };

/* The pattern itself, including a hole or a non-name where a name
   was required. Keep its id so statics can mark that site. */
let rec unannotated = (pat: t): t => {
  let p = strip_wrappers(pat);
  switch (p.term) {
  | Asc(inner, _) => unannotated(inner)
  | Var(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Cons(_)
  | Tuple(_)
  | LabelLit(_)
  | Qualified(_)
  | Constructor(_)
  | TypeParams(_)
  | Ap(_)
  | Parens(_)
  | Projector(_) => p
  };
};

let is_var = pat =>
  switch (unannotated(pat).term) {
  | Var(v) => Some(v)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Cons(_)
  | Tuple(_)
  | LabelLit(_)
  | Qualified(_)
  | Constructor(_)
  | TypeParams(_)
  | Ap(_)
  | Parens(_)
  | Projector(_)
  | Asc(_) => None
  };

let rec is_tuple_of_vars = (pat: t) =>
  Option.is_some(is_var(pat))
  || (
    switch (pat.term) {
    | Parens(pat)
    | Projector(_, pat)
    | Asc(pat, _) => is_tuple_of_vars(pat)
    | Tuple(pats) =>
      pats
      |> List.for_all(~f=entry =>
           entry |> TupleEntry.value |> is_var |> Option.is_some
         )
    | LabelLit(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Cons(_, _)
    | Var(_)
    | Qualified(_)
    | Constructor(_)
    | TypeParams(_)
    | Ap(_) => false
    }
  );

let rec get_num_of_vars = (pat: t) =>
  switch (is_var(pat)) {
  | Some(_) => Some(1)
  | None =>
    switch (pat.term) {
    | Parens(pat)
    | Projector(_, pat)
    | Asc(pat, _) => get_num_of_vars(pat)
    | Tuple(pats) => is_tuple_of_vars(pat) ? Some(List.length(pats)) : None
    | LabelLit(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Cons(_, _)
    | Var(_)
    | Qualified(_)
    | Constructor(_)
    | TypeParams(_)
    | Ap(_) => None
    }
  };

/* The ids p's statics info is stored under: a tuple also owns its
   entries' `=` tiles, as it owns its commas. A name or `_` is one token; that
   a `module` binds it is told by a marker, which owns nothing
   (MPat.to_pat). A copy also remembers the original binding site. */
let info_ids = (p: t): list(Id.t) =>
  switch (p.term) {
  | Tuple(entries) => IdTagged.ids(p) @ TupleEntry.eq_ids(entries)
  | Var(_)
  | Wild => [IdTagged.rep_id(p)]
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Atom(_)
  | ListLit(_)
  | Qualified(_)
  | Constructor(_)
  | Cons(_)
  | LabelLit(_)
  | Parens(_)
  | Projector(_)
  | TypeParams(_)
  | Ap(_)
  | Asc(_) => IdTagged.ids(p)
  };

/* A slot is reached by its path, even if earlier entries have no names
   (for example an empty tuple). Annotations and parentheses do not select
   a different part of the value. */
[@deriving eq]
type step =
  | Entry(int, option(Label.status))
  | Element(int)
  | Head
  | Tail
  | Nonbinding
  | Payload;

[@deriving eq]
type position = list(step);

let map_slots = (~root, ~descend, ~unnamed, ~f, dp) => {
  let rec walk = (at, dp: t) =>
    switch (dp |> term_of) {
    | EmptyHole
    | MultiHole(_)
    | Wild => unnamed(at)
    /* Even an entry that binds nothing can claim a label that would
       otherwise go to a sibling. Keep it distinct from a wildcard. */
    | Tuple([])
    | ListLit([])
    | Invalid(_)
    | Atom(_)
    | LabelLit(_)
    | Qualified(_)
    | Constructor(_)
    | TypeParams(_) => unnamed(descend(at, Nonbinding))
    | Asc(y, _)
    | Parens(y)
    | Projector(_, y) => walk(at, y)
    | Ap(_, y) => walk(descend(at, Payload), y)
    | Var(name) => [f(at, name, dp)]
    | Tuple(dps) =>
      List.concat_mapi(dps, ~f=(i, entry)
        /* An omitted label can take a name from the value. A written
           `_=` must match an entry without a label. */
        =>
          switch (entry) {
          | Unlabeled(p) => walk(descend(at, Entry(i, None)), p)
          | Labeled(_, l, p) =>
            walk(descend(at, Entry(i, Some(Label.status(l)))), p)
          }
        )
    | Cons(dp1, dp2) =>
      walk(descend(at, Head), dp1) @ walk(descend(at, Tail), dp2)
    | ListLit(dps) =>
      List.concat_mapi(dps, ~f=(i, p) => walk(descend(at, Element(i)), p))
    };
  walk(root, dp);
};

let map_bindings = (dp, ~f) =>
  map_slots(
    ~root=(),
    ~descend=(_, _) => (),
    ~unnamed=_ => [],
    ~f=(_, name, p) => f(name, p),
    dp,
  );

let binding = (name, pat) =>
  Binding.{
    name,
    id: rep_id(pat),
  };

let bindings = dp => map_bindings(dp, ~f=binding);

let binding_slots = dp =>
  map_slots(
    ~root=[],
    ~descend=(at, step) => [step, ...at],
    ~unnamed=at => [(at, None)],
    ~f=(at, name, pat) => (at, Some(binding(name, pat))),
    dp,
  );

let bound_vars = (dp: t): list(Var.t) =>
  map_bindings(dp, ~f=(name, _) => name);

let get_duplicate_bindings = (pat: t) => {
  let bindings = bound_vars(pat);
  List.filter(
    ~f=binding => List.count(bindings, ~f=String.equal(binding)) > 1,
    bindings,
  );
};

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
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | LabelLit(_)
  | TypeParams(_)
  | Ap(_)
  | Asc(_) => p
  };

/* [p] without the types written on it or on the entries of its tuples, and the
   parentheses they stand in. */
let rec without_types = (p: t): t => {
  let (term, rewrap) = IdTagged.unwrap(p);
  switch (term) {
  | Asc(p, _)
  | Parens(p) => without_types(p)
  | Projector(data, p) =>
    (Projector(data, without_types(p)): term) |> rewrap
  | Tuple(ps) =>
    let values = List.map(ps, ~f=TupleEntry.value);
    let values' = List.map(values, ~f=without_types);
    List.for_all2_exn(values, values', ~f=phys_equal)
      ? p : (Tuple(TupleEntry.with_values(ps, values')): term) |> rewrap;
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | LabelLit(_)
  | TypeParams(_)
  | Ap(_) => p
  };
};

let rec ctr_name = (p: Grammar.pat_t('a)): option(Constructor.t) =>
  switch (p.term) {
  | Constructor(name, _) => Some(name)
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
  | Constructor(_) => false
  };

let rec is_var = (pat: t): option(Var.t) => {
  switch (pat.term) {
  | Parens(pat)
  | Projector(_, pat)
  | Asc(pat, _) => is_var(pat)
  | Var(v) => Some(v)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Cons(_, _)
  | Tuple(_)
  | LabelLit(_)
  | Constructor(_)
  | TypeParams(_)
  | Ap(_) => None
  };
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
    | Constructor(_)
    | TypeParams(_)
    | Ap(_) => false
    }
  );

let rec get_var = (pat: t) => {
  switch (pat.term) {
  | Parens(pat)
  | Projector(_, pat) => get_var(pat)
  | Var(x) => Some(x)
  | Asc(x, _) => get_var(x)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Cons(_, _)
  | LabelLit(_)
  | Tuple(_)
  | Constructor(_)
  | TypeParams(_)
  | Ap(_) => None
  };
};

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
    | Constructor(_)
    | TypeParams(_)
    | Ap(_) => None
    }
  };

/* The ids p's statics info is stored under: a tuple also owns its
   entries' `=` tiles, as it owns its commas. A name or `_` is one token; that
   a `module` binds it is told by a second id, which owns nothing
   (MPat.to_pat). */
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
  | Constructor(_)
  | Cons(_)
  | LabelLit(_)
  | Parens(_)
  | Projector(_)
  | TypeParams(_)
  | Ap(_)
  | Asc(_) => IdTagged.ids(p)
  };

let rec bindings = (dp: t): Binding.s =>
  switch (dp |> term_of) {
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Invalid(_)
  | Atom(_)
  | LabelLit(_)
  | Constructor(_) => []
  | Asc(y, _)
  | Parens(y)
  | Projector(_, y) => bindings(y)
  | Var(name) => [
      {
        name,
        id: rep_id(dp),
      },
    ]
  | Tuple(dps) =>
    List.concat_map(~f=entry => bindings(TupleEntry.value(entry)), dps)
  | Cons(dp1, dp2) => bindings(dp1) @ bindings(dp2)
  | ListLit(dps) => List.concat_map(~f=bindings, dps)
  | TypeParams(_) => []
  | Ap(_, dp1) => bindings(dp1)
  };

let bound_vars = (dp: t): list(Var.t) =>
  dp |> bindings |> List.map(~f=(b: Binding.t) => b.name);

/* What a pattern binds, if it is one thing. */
let only_binding = (dp: t): option(Binding.t) =>
  switch (bindings(dp)) {
  | [binding] => Some(binding)
  | []
  | [_, _, ..._] => None
  };

let get_duplicate_bindings = (pat: t) => {
  let bindings = bound_vars(pat);
  List.filter(
    ~f=binding => List.count(bindings, ~f=String.equal(binding)) > 1,
    bindings,
  );
};

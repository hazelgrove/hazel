[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Wild
  | ExplicitNonlabel
  | Atom(Atom.cls)
  | ListLit
  | Constructor
  | Cons
  | Var
  | Label
  | TupLabel
  | Tuple
  | Parens
  | Projector
  | ApFunc
  | ApCons
  | Asc
  | Implicit;

include TermBase.Pat;

let fast_equal = Equality.syntactic.pat;
let equal = fast_equal;
let fast_equal_with_annotations = Equality.syntactic_with_annotations.pat;

let rep_id = ({annotation: {ids, _}, _}: t) => {
  List.hd_exn(ids);
};

let term_of: t => TermBase.Pat.term = IdTagged.term_of;

let unwrap: t => (term, term => t) = IdTagged.unwrap;

let fresh: term => t = IdTagged.fresh;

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
  | ExplicitNonlabel
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | Label(_)
  | TupLabel(_)
  | Ap(_)
  | Implicit(_)
  | Asc(_) => p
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
  | ExplicitNonlabel
  | Atom(_)
  | ListLit(_)
  | Cons(_)
  | Var(_)
  | Tuple(_)
  | Label(_)
  | TupLabel(_)
  | Implicit(_)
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
  | Label(_) => Label
  | ExplicitNonlabel => ExplicitNonlabel
  | TupLabel(_) => TupLabel
  | Tuple(_) => Tuple
  | Parens(_) => Parens
  | Projector(_) => Projector
  | Ap(f, _) => Option.is_some(ctr_name(f)) ? ApCons : ApFunc
  | Asc(_) => Asc
  | Implicit(_) => Implicit;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid pattern"
  | MultiHole => "Broken pattern"
  | EmptyHole => "Empty pattern hole"
  | Wild => "Wildcard"
  | ExplicitNonlabel => "Explicitly unlabeled entry"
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
  | Label => "Label"
  | TupLabel => "Tuple Item"
  | Tuple => "Tuple"
  | Parens => "Parenthesized pattern"
  | Projector => "Projector"
  | ApCons => "Constructor application"
  | ApFunc => "Function definition"
  | Asc => "Annotation"
  | Implicit => "Implicit module binder";

/* Whether a hole occurs in a binding position of the pattern: one a
   variable could fill. Labels, constructors and annotations are not. */
let rec has_hole_binder = (pat: t): bool =>
  switch (pat.term) {
  | EmptyHole
  | MultiHole(_) => true
  | Parens(pat)
  | Projector(_, pat)
  | Asc(pat, _)
  | TupLabel(_, pat)
  | Ap(_, pat) => has_hole_binder(pat)
  | Tuple(pats)
  | ListLit(pats) => List.exists(~f=has_hole_binder, pats)
  | Cons(p1, p2) => has_hole_binder(p1) || has_hole_binder(p2)
  | Invalid(_)
  | Wild
  | Var(_)
  | Atom(_)
  | Label(_)
  | ExplicitNonlabel
  | Implicit(_)
  | Constructor(_) => false
  };

let rec is_var = (pat: t): option(Var.t) => {
  switch (pat.term) {
  | Parens(pat)
  | Projector(_, pat)
  | TupLabel(_, pat)
  | Asc(pat, _) => is_var(pat)
  | Var(v) => Some(v)
  | Implicit(mp) => MPat.name(mp)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Cons(_, _)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | Constructor(_)
  | Ap(_) => None
  };
};

let rec is_tuple_of_vars = (pat: t) =>
  Option.is_some(is_var(pat))
  || (
    switch (pat.term) {
    | Parens(pat)
    | Projector(_, pat)
    | Asc(pat, _)
    | TupLabel(_, pat) => is_tuple_of_vars(pat)
    | Tuple(pats) =>
      pats |> List.for_all(~f=x => x |> is_var |> Option.is_some)
    | Label(_)
    | ExplicitNonlabel
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Cons(_, _)
    | Var(_)
    | Constructor(_)
    | Implicit(_)
    | Ap(_) => false
    }
  );

let rec get_var = (pat: t) => {
  switch (pat.term) {
  | Parens(pat)
  | Projector(_, pat)
  | TupLabel(_, pat) => get_var(pat)
  | Var(x) => Some(x)
  | Asc(x, _) => get_var(x)
  | Implicit(mp) => MPat.name(mp)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Atom(_)
  | ListLit(_)
  | Cons(_, _)
  | Label(_)
  | ExplicitNonlabel
  | Tuple(_)
  | Constructor(_)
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
    | Asc(pat, _)
    | TupLabel(_, pat) => get_num_of_vars(pat)
    | Tuple(pats) => is_tuple_of_vars(pat) ? Some(List.length(pats)) : None
    | Label(_)
    | ExplicitNonlabel
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | Atom(_)
    | ListLit(_)
    | Cons(_, _)
    | Var(_)
    | Constructor(_)
    | Implicit(_)
    | Ap(_) => None
    }
  };

let rec match_tup_label: t => option((LabeledTuple.label, t)) =
  p =>
    switch (p.term) {
    | Parens(p)
    | Projector(_, p) => match_tup_label(p)
    | TupLabel(plab, p') =>
      switch (strip_wrappers(plab).term) {
      | Label(name) => Some((name, p'))
      | _ => None
      }
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | Wild
    | ExplicitNonlabel
    | Atom(_)
    | ListLit(_)
    | Constructor(_)
    | Cons(_)
    | Var(_)
    | Tuple(_)
    | Label(_)
    | Ap(_)
    | Implicit(_)
    | Asc(_) => None
    };

let get_label: t => option(LabeledTuple.label) =
  p => match_tup_label(p) |> Option.map(~f=fst);

let rec bindings = (dp: t): Binding.s =>
  switch (dp |> term_of) {
  | EmptyHole
  | MultiHole(_)
  | Wild
  | Invalid(_)
  | Atom(_)
  | Label(_)
  | ExplicitNonlabel
  | Constructor(_) => []
  | Asc(y, _)
  | Parens(y)
  | Projector(_, y)
  | TupLabel(_, y) => bindings(y)
  | Var(name) => [
      {
        name,
        id: rep_id(dp),
      },
    ]
  | Tuple(dps) => List.concat_map(~f=bindings, dps)
  | Cons(dp1, dp2) => bindings(dp1) @ bindings(dp2)
  | ListLit(dps) => List.concat_map(~f=bindings, dps)
  | Ap(_, dp1) => bindings(dp1)
  | Implicit(mp) =>
    switch (MPat.name(mp), MPat.var_id(mp)) {
    | (Some(name), Some(id)) => [
        {
          name,
          id,
        },
      ]
    | _ => []
    }
  };

/* The function-definition sugar `f(args)`, curried `f(args)(more)` or
   either with `: ret`: the name, the argument pattern of each application
   and the return type. The name may carry an ascription. A nullary `f()`
   carries `Id.nullary_ap_flag` on its argument tuple, replaced by a
   deterministic id so the arguments are a well-formed pattern once they
   become a function's. */
let function_sugar =
    (pat: t): option((t, list(t), option(TermBase.Typ.t))) => {
  let (inner, ret_ty) =
    switch (term_of(pat)) {
    | Asc(inner, ret_ty) => (inner, Some(ret_ty))
    | _ => (pat, None)
    };
  let rec spine = (pat: t, args: list(t)) =>
    switch (term_of(pat)) {
    | Ap(fn, arg) =>
      let arg =
        Id.is_nullary_ap_flag(IdTagged.ids(arg))
          ? (Tuple([]): term) |> IdTagged.fresh_deterministic(rep_id(fn))
          : arg;
      spine(fn, [arg, ...args]);
    | Var(_)
    | Asc({term: Var(_), _}, _) when !List.is_empty(args) =>
      Some((pat, args, ret_ty))
    | _ => None
    };
  spine(inner, []);
};

/* The pattern that names the binding: the function name for the sugar, the
   pattern itself otherwise. */
let binder = (pat: t): t =>
  switch (function_sugar(pat)) {
  | Some((f_name, _, _)) => f_name
  | None => pat
  };

let bound_vars = (dp: t): list(Var.t) =>
  dp |> bindings |> List.map(~f=(b: Binding.t) => b.name);

/* The implicit module binders among a function parameter's components (the
   whole pattern or the items of its tuple), in order, each named by its
   site, as the pattern binds it. */
let implicit_binders = (p: t): list(TyVar.t) => {
  let rec strip = (p: t) =>
    switch (term_of(p)) {
    | Parens(p) => strip(p)
    | _ => p
    };
  let of_component = (p: t) =>
    switch (term_of(strip(p))) {
    | Implicit(mp) =>
      switch (MPat.name(mp), MPat.var_id(mp)) {
      | (Some(x), Some(id)) => [TyVar.at(x, Binder(id))]
      | _ => []
      }
    | _ => []
    };
  switch (term_of(strip(p))) {
  | Tuple(ps) => List.concat_map(~f=of_component, ps)
  | _ => of_component(p)
  };
};

let get_duplicate_bindings = (pat: t) => {
  let bindings = bound_vars(pat);
  List.filter(
    ~f=
      binding => {
        List.length(List.filter(~f=x => String.equal(x, binding), bindings))
        > 1
      },
    bindings,
  );
};

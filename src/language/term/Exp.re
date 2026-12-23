[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | DynamicErrorHole
  | Deferral
  | Undefined
  | Atom(Atom.cls)
  | DrvQuote
  | ListLit
  | Constructor
  | Fun
  | TypFun
  | ExplicitNonlabel
  | Label
  | TupLabel
  | TupleExtension
  | Tuple
  | Dot
  /* A Dot whose left side is a module or a labeled tuple, and the label of
     a module's: classes statics gives, not term forms. */
  | ModuleProjection
  | TupleProjection
  | ModuleMember
  | Var
  | Let
  | Theorem
  | ProofObject
  | Forall
  | FixF
  | TyAlias
  | Use
  | Ap
  | TypAp
  | DeferredAp
  | If
  | Seq
  | Test
  | HintedTest
  | Filter
  | Closure
  | Parens
  | Projector
  | Cons
  | UnOp(Operators.op_un)
  | BinOp(Operators.op_bin)
  | BuiltinFun
  | Match
  | Asc
  | LivelitName
  | LivelitAp
  | ListConcat
  | Module
  | ModuleExp;

include TermBase.Exp;

let fast_equal_eq =
  Equality.(
    equality({
      ...syntactic_settings,
      ignore_parens: true,
      ignore_projectors: true,
    })
  );
let fast_equal = fast_equal_eq.exp;
let equal = fast_equal;

type annotation_entry = IdTagged.annotation_entry;

let annotation_trace = (e: t): list(annotation_entry) =>
  Equality.annotation_trace(Exp(e));

/* fast_equal plus annotation_trace. Recompute/caching gates must use this
   variant, or lexeme-only and completion-only edits serve stale results
   (cf. IncrEval.reuse_check). */
let fast_equal_with_annotations =
  Equality.with_annotations(fast_equal_eq).exp;

let temp: term => t = term => {
  term,
  annotation: IdTagged.IdTag.temp(),
};
let fresh: term => t = IdTagged.fresh;

let hole = (tms: list(TermBase.Any.t)): term =>
  switch (tms) {
  | [] => EmptyHole
  | [_, ..._] => MultiHole(tms)
  };

let rep_id: t => Id.t = IdTagged.rep_id;
let term_of: t => term = IdTagged.term_of;
let unwrap: t => (term, term => t) = IdTagged.unwrap;

let strip_projectors =
  map_term(
    ~f_exp=
      (continue, exp) =>
        switch (term_of(exp)) {
        | Projector(_, e) => continue(e)
        | _ => continue(exp)
        },
    _,
  );

/* Parens and Projector are transparent: elaboration keeps both, so code
   that inspects the head or shape of an expression must look through them.
   Asc is NOT stripped here; whether an ascription is transparent depends on
   the call site. */
let rec split_wrappers = (e: t): (t, t => t) => {
  let under = (inner: t, layer: t => term) => {
    let (core, rewrap) = split_wrappers(inner);
    (
      core,
      replacement => {
        ...e,
        term: layer(rewrap(replacement)),
      },
    );
  };
  switch (e.term) {
  | Parens(inner) => under(inner, x => Parens(x))
  | Projector(data, inner) => under(inner, x => Projector(data, x))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_) => (e, (replacement => replacement))
  };
};

let strip_wrappers = (e: t): t => fst(split_wrappers(e));

let rec cls_of_term: type a. Grammar.exp_term(a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | DynamicErrorHole(_) => DynamicErrorHole
  | Deferral(_) => Deferral
  | Undefined => Undefined
  | Atom(c) => Atom(Atom.cls_of_t(c))
  | DrvQuote(_) => DrvQuote
  | ListLit(_) => ListLit
  | Constructor(_) => Constructor
  | Fun(_) => Fun
  | TypFun(_) => TypFun
  | Tuple(_) => Tuple
  | TupleExtension(_) => TupleExtension
  | Label(_) => Label
  | ExplicitNonlabel => ExplicitNonlabel
  | TupLabel(_, _) => TupLabel
  | Dot(_) => Dot
  | Var(_) => Var
  | Let(_) => Let
  | Theorem(_) => Theorem
  | ProofObject(_) => ProofObject
  | Forall(_) => Forall
  | FixF(_) => FixF
  | TyAlias(_) => TyAlias
  | Use(_) => Use
  | Ap(_, e1, _) =>
    switch (e1.term) {
    | LivelitName(_) => LivelitAp
    | _ => Ap
    }
  | TypAp(_) => TypAp
  | DeferredAp(_) => DeferredAp
  | If(_) => If
  | Seq(_) => Seq
  | Test(_) => Test
  | HintedTest(_) => HintedTest
  | Filter(_) => Filter
  | Closure(_) => Closure
  | Parens(e) => cls_of_term(e.term)
  // We're bypassing projectors from cls because they're breaking cursor inspector messages.
  // Future work could be to specialize projectors in the cursor inspector.
  | Projector(_, e) => cls_of_term(e.term)
  | Cons(_) => Cons
  | ListConcat(_) => ListConcat
  | UnOp(op, _) => UnOp(op)
  | BinOp(op, _, _) => BinOp(op)
  | BuiltinFun(_) => BuiltinFun
  | Match(_) => Match
  | LivelitName(_) => LivelitName
  | Asc(_) => Asc
  | Module(_) => Module
  | ModuleExp(_) => ModuleExp;

let show_cls: cls => string =
  fun
  | Invalid => "Invalid expression"
  | MultiHole => "Broken expression"
  | EmptyHole => "Expression hole"
  | DynamicErrorHole => "Dynamic error hole"
  | Deferral => "Deferral"
  | Undefined => "Undefined expression"
  | Atom(Int) => "Number literal"
  | Atom(Float) => "Float literal"
  | Atom(Bool) => "Boolean literal"
  | Atom(String) => "String literal"
  | Atom(Nat) => "Natural number literal"
  | Atom(SInt) => "System integer literal"
  | DrvQuote => "Derivation-Mode Quotation"
  | ListLit => "List literal"
  | Constructor => "Constructor"
  | Fun => "Function literal"
  | TypFun => "Type Function Literal"
  | Tuple => "Tuple literal"
  | Label => "Label"
  | ExplicitNonlabel => "Explicitly unlabeled entry"
  | TupLabel => "Tuple Item"
  | TupleExtension => "Tuple Extension"
  | Dot => "Dot operator"
  | ModuleProjection => "Module projection"
  | TupleProjection => "Labeled tuple projection"
  | ModuleMember => "Module member"
  | Var => "Variable reference"
  | Let => "Let expression"
  | Theorem => "Theorem expression"
  | ProofObject => "Proof placeholder"
  | Forall => "Forall expression"
  | FixF => "Fixpoint operator"
  | TyAlias => "Type Alias definition"
  | Use => "Specify number format to use"
  | Ap => "Application"
  | TypAp => "Type application"
  | DeferredAp => "Partial Application"
  | If => "If expression"
  | Seq => "Sequence expression"
  | Test => "Test"
  | HintedTest => "Hinted Test"
  | Filter => "Filter"
  | Closure => "Closure"
  | Parens => "Parenthesized expression"
  | Cons => "Cons"
  | ListConcat => "List Concatenation"
  | BinOp(op) => Operators.show_binop(op)
  | UnOp(op) => Operators.show_unop(op)
  | BuiltinFun => "Built-in Function"
  | Match => "Case expression"
  | LivelitName => "Livelit name"
  | LivelitAp => "Livelit application"
  | Projector => "Projector"
  | Asc => "Type ascription expression"
  | Module => "Module expression"
  | ModuleExp => "Module definition";

let rec match_tup_label: t => option((LabeledTuple.label, t)) = e => {
  switch (e.term) {
  | Parens(e)
  | Projector(_, e)
  | Asc(e, _) => match_tup_label(e)
  | TupLabel(elab, e') =>
    switch (strip_wrappers(elab).term) {
    | Label(name) => Some((name, e'))
    | _ => None
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => None
  };
};

/* The entry that `e1.e2` selects when `e1` is a tuple literal. */
let dot_tuple_entry = (e1: t, e2: t): option(t) =>
  switch (strip_wrappers(e1).term, strip_wrappers(e2).term) {
  | (Tuple(ts), Label(name)) =>
    LabeledTuple.find_label(match_tup_label, ts, name)
  | _ => None
  };

let get_label: t => option(LabeledTuple.label) = e =>
  match_tup_label(e) |> Option.map(~f=fst);

// Typfun should be treated as a function here as this is only used to
// determine when to allow for recursive definitions in a let binding.
let rec is_fun = (e: t) => {
  switch (e.term) {
  | Parens(e)
  | Projector(_, e) => is_fun(e)
  | Asc(e, _) => is_fun(e)
  | TypFun(_)
  | Fun(_)
  | BuiltinFun(_) => true
  | TupLabel(_, e) => is_fun(e)
  | Dot(e1, e2) => Option.exists(dot_tuple_entry(e1, e2), ~f=is_fun)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | Label(_)
  | ExplicitNonlabel
  | ListLit(_)
  | Tuple(_)
  | TupleExtension(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Cons(_)
  | ListConcat(_)
  | Closure(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | LivelitName(_)
  | Constructor(_)
  | Module(_)
  | ModuleExp(_) => false
  };
};

/* The items of a module literal, the form a module value takes (not
   looking through parens). */
let module_items = (e: t): option(list(Mod.t)) =>
  switch (e.term) {
  | Module(items) => Some(items)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | Label(_)
  | ExplicitNonlabel
  | ListLit(_)
  | Tuple(_)
  | TupleExtension(_)
  | TupLabel(_)
  | Dot(_)
  | Asc(_)
  | Parens(_)
  | Projector(_)
  | Fun(_)
  | TypFun(_)
  | Closure(_)
  | BuiltinFun(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | LivelitName(_)
  | Constructor(_)
  | ModuleExp(_) => None
  };

/* Whether the term is itself a module (not looking through parens). */
let is_module = (e: t): bool => Option.is_some(module_items(e));

let rec is_tuple_of_functions = (e: t) =>
  is_fun(e)
  || (
    switch (e.term) {
    | Asc(e, _)
    | Parens(e)
    | Projector(_, e)
    | TupLabel(_, e) => is_tuple_of_functions(e)
    | Tuple(es) => es |> List.for_all(~f=is_fun)
    | Dot(e1, e2) =>
      Option.exists(dot_tuple_entry(e1, e2), ~f=is_tuple_of_functions)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | Label(_)
    | ExplicitNonlabel
    | ListLit(_)
    | TupleExtension(_)
    | Fun(_)
    | TypFun(_)
    | Closure(_)
    | BuiltinFun(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | FixF(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | Match(_)
    | LivelitName(_)
    | Constructor(_)
    | Module(_)
    | ModuleExp(_) => false
    }
  );

let rec ctr_name = (e: t): option(Constructor.t) =>
  switch (e.term) {
  | Constructor(name, _) => Some(name)
  | Parens(e)
  | Projector(_, e) => ctr_name(e)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_) => None
  };

let is_deferral = (e: t) => {
  switch (e.term) {
  | Deferral(_) => true
  | _ => false
  };
};

let rec get_num_of_functions = (e: t) =>
  if (is_fun(e)) {
    Some(1);
  } else {
    switch (e.term) {
    | Parens(e)
    | Projector(_, e)
    | TupLabel(_, e)
    | Dot(e, _) => get_num_of_functions(e)
    | Tuple(es) => is_tuple_of_functions(e) ? Some(List.length(es)) : None
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | FixF(_)
    | Closure(_)
    | BuiltinFun(_)
    | Asc(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | Label(_)
    | ExplicitNonlabel
    | ListLit(_)
    | TupleExtension(_)
    | Fun(_)
    | TypFun(_)
    | Var(_)
    | Let(_)
    | Theorem(_)
    | ProofObject(_)
    | Forall(_)
    | Filter(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | Match(_)
    | LivelitName(_)
    | Constructor(_)
    | Module(_)
    | ModuleExp(_)
    | DrvQuote(_) => None
    };
  };

let (replace_all_ids, replace_all_ids_typ) = {
  /* fresh ids; keep the lexeme (hole flavor, unknown-op tokens) so re-idded
     results still display faithfully. Secondary and shard provenance stay
     dropped: display of results is AutoFormat and the tile-id references are
     invalidated. */
  let fresh_annotation = (id, annotation: IdTagged.IdTag.t) => {
    ...IdTagged.IdTag.mk_internal([id]),
    lexeme: annotation.lexeme,
    called: annotation.called,
  };
  let f
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (continue, exp) =>
    {
      ...exp,
      annotation: fresh_annotation(Id.mk(), exp.annotation),
    }
    |> continue;
  /* The ids are the nodes' own: a type variable is named by the site that bound
     it, whatever ids the copies of that binder have. A type object gets new
     ids once, wherever it is. */
  (
    (e: t) =>
      map_term(
        ~f_exp=f,
        ~f_pat=f,
        ~f_typ=TypWalk.once(f),
        ~f_tpat=f,
        ~f_rul=f,
        ~f_mod=f,
        ~f_sig=f,
        ~f_mpat=f,
        e,
      ),
    (ty: Typ.t) =>
      Typ.map_term(
        ~f_exp=f,
        ~f_pat=f,
        ~f_typ=TypWalk.once(f),
        ~f_tpat=f,
        ~f_rul=f,
        ~f_mod=f,
        ~f_sig=f,
        ~f_mpat=f,
        ty,
      ),
  );
};

let unfix = (e: t, p: Pat.t) => {
  switch (e.term) {
  | FixF(p1, e1, _) =>
    if (Pat.fast_equal(p, p1)) {
      e1;
    } else {
      e;
    }
  | _ => e
  };
};

/* The constructor that a function stands for: `fun x -> C(x)`, named C, under a
   `typfun` for each of its types. Statics makes these of the constructors that are
   not applied where they stand (StaticsBase.constructor_as_function). They are
   shown as the constructor, and calling one is no step of the program. No
   function that is written is one, as its name is not that of a constructor. */
let as_constructor = (e: t): option(t) => {
  let rec bare = (e: t): t =>
    switch (e.term) {
    | Asc(e, _)
    | Parens(e)
    | Closure(_, e) => bare(e)
    /* Any other form is the term itself. */
    | _ => e
    };
  let rec bare_pat = (p: Pat.t): Pat.t =>
    switch (p.term) {
    | Asc(p, _)
    | Parens(p) => bare_pat(p)
    /* As above. */
    | _ => p
    };
  /* A constructor of this name, at type arguments or not. */
  let rec named = (c, e: t): bool =>
    switch (bare(e).term) {
    | Constructor(name, _) => String.equal(name, c)
    | TypAp(e, _) => named(c, e)
    /* Another term. */
    | _ => false
    };
  let rec stands_for = (c, e: t): bool =>
    switch (bare(e).term) {
    | Fun(p, body, _, Some(name)) when String.equal(name, c) =>
      switch (bare_pat(p).term, bare(body).term) {
      | (Var(x), Ap(_, fn, arg)) =>
        named(c, fn)
        && (
          switch (bare(arg).term) {
          | Var(y) => String.equal(x, y)
          /* It does more than hand on its argument. */
          | _ => false
          }
        )
      | _ => false
      }
    | TypFun(_, body, Some(name)) when String.equal(name, c) =>
      stands_for(c, body) || named(c, body)
    /* No function. */
    | _ => false
    };
  switch (e.term) {
  | Fun(_, _, _, Some(c))
  | TypFun(_, _, Some(c)) when stands_for(c, e) =>
    let (_, rewrap) = unwrap(e);
    Some(Constructor(c, None) |> rewrap);
  /* It has no name, or another. */
  | _ => None
  };
};

let rec get_fn_name = (e: t) => {
  switch (e.term) {
  | Fun(_, _, _, n) => n
  | TypFun(_, _, n) => n
  | FixF(_, e, _)
  | Parens(e)
  | Projector(_, e)
  | Asc(e, _) => get_fn_name(e)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => None
  };
};

/* Rewrite the name of the Fun or TypFun that `e` denotes, looking through
   FixF, Parens, Projector and Asc (as get_fn_name does), so that
   `let f = (fun x -> x) in ...` names its function too. */
let rec map_fn_name = (f: option(Var.t) => option(Var.t), e: t): t => {
  let (term, rewrap) = unwrap(e);
  switch (term) {
  /* The name says that it is a constructor. */
  | Fun(_)
  | TypFun(_) when Option.is_some(as_constructor(e)) => e
  | Fun(p, body, t, name) => Fun(p, body, t, f(name)) |> rewrap
  | TypFun(tpat, body, name) => TypFun(tpat, body, f(name)) |> rewrap
  | Parens(e) => Parens(map_fn_name(f, e)) |> rewrap
  | Projector(pr, e) => Projector(pr, map_fn_name(f, e)) |> rewrap
  | Asc(e, ty) => Asc(map_fn_name(f, e), ty) |> rewrap
  | FixF(p, e, env) => FixF(p, map_fn_name(f, e), env) |> rewrap
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => e
  };
};

/* Get the definition-site ID of a function expression.
 * Used to enable jump-to-definition from the closure cursor bar
 * even when the app_id comes from built-in internal code. */
let rec get_fn_def_id = (e: t) =>
  switch (e.term) {
  | Fun(_)
  | TypFun(_) => Some(rep_id(e))
  | FixF(_, e, _)
  | Parens(e) => get_fn_def_id(e)
  | _ => None
  };

let to_tuple = (es: list(t)): t => TempGrammar.Exp.(tuple(es));

let find_by_id = (id: Id.t, exp: t): option(t) => {
  module M = {
    exception Found(t);
  };
  switch (
    map_term(
      ~f_exp=
        (cont, exp) =>
          if (Id.equal(rep_id(exp), id)) {
            raise(M.Found(exp));
          } else {
            cont(exp);
          },
      exp,
    )
  ) {
  | exception (M.Found(x)) => Some(x)
  | _ => None
  };
};

/* Inject a function name into a Fun or TypFun expression. */
let add_name = (name: option(string), exp: t): t => {
  map_fn_name(_ => name, exp);
};

/* The type variable an expression binds, scoping over all of it (more
   than its scope, for a type alias's definition: printing only needs a
   scope no smaller than the real one). */
let tpat_binder = (exp: t): option(TPat.t) =>
  switch (exp.term) {
  | TypFun(tp, _, _)
  | TyAlias(tp, _, _) => Some(tp)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Fun(_)
  | Tuple(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Parens(_)
  | Projector(_)
  | Module(_)
  | ModuleExp(_) => None
  };

/* The expression with the type variables in its types printed apart (see
   Typ.written_apart_by). */
let written_apart =
  Typ.written_apart_by(
    ~exp_binder=tpat_binder, (~f_exp, ~f_typ, ~f_tpat, exp) =>
    map_term(~f_exp, ~f_typ, ~f_tpat, exp)
  );

/* [e] with [acc] in its body hole, if the hole is down the binding-form
   spine; [rebuilt] sees each rebuilt node, innermost first. how per-item
   elaborations compose (DefStatics), and the eval worker recomposes them */
let graft_spine =
    (~rebuilt=(e: t) => e, hole_id: Id.t, acc: t, e: t): option(t) => {
  let rec spine = (e: t): option(t) =>
    if (List.mem(e.annotation.ids, hole_id, ~equal=Id.equal)) {
      Some(acc);
    } else {
      let re = (term: term) =>
        rebuilt({
          ...e,
          term,
        });
      switch (e.term) {
      | Let(p, d, b) => spine(b) |> Option.map(~f=b => re(Let(p, d, b)))
      | Theorem(p, d, b) =>
        spine(b) |> Option.map(~f=b => re(Theorem(p, d, b)))
      | Use(t, b) => spine(b) |> Option.map(~f=b => re(Use(t, b)))
      | Seq(a, b) => spine(b) |> Option.map(~f=b => re(Seq(a, b)))
      | TyAlias(tp, ty, b) =>
        spine(b) |> Option.map(~f=b => re(TyAlias(tp, ty, b)))
      | ModuleExp(mp, d, b) =>
        spine(b) |> Option.map(~f=b => re(ModuleExp(mp, d, b)))
      | Filter(f, b) => spine(b) |> Option.map(~f=b => re(Filter(f, b)))
      | Parens(b) => spine(b) |> Option.map(~f=b => re(Parens(b)))
      /* not a spine form: no body continues the program. Listed so that
         a new body-carrying form is placed here, not missed */
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_)
      | Deferral(_)
      | Undefined
      | Atom(_)
      | DrvQuote(_)
      | ListLit(_)
      | Constructor(_)
      | Fun(_)
      | TypFun(_)
      | Tuple(_)
      | Label(_)
      | ExplicitNonlabel
      | TupLabel(_)
      | Dot(_)
      | LivelitName(_)
      | Var(_)
      | ProofObject(_)
      | Forall(_)
      | FixF(_)
      | Ap(_)
      | TypAp(_)
      | DeferredAp(_)
      | If(_)
      | Test(_)
      | HintedTest(_)
      | Closure(_)
      | Projector(_)
      | Cons(_)
      | ListConcat(_)
      | UnOp(_)
      | BinOp(_)
      | BuiltinFun(_)
      | Match(_)
      | TupleExtension(_)
      | Asc(_)
      | Module(_) => None
      };
    };
  spine(e);
};

/* The names free in `e`, sorted and without duplicates, in one walk.
 *
 * Binding structure follows the statics: a `let`'s binder scopes over its
 * body only (a recursive definition is elaborated to a `FixF`, which binds
 * the name itself), and a theorem's name scopes over its body. As in the
 * statics, `Closure(env, body)` and `FixF(p, body, Some(env))` look only at
 * the body: expanding `env` would inline the whole environment.
 *
 * Non-binding forms fall through to `map_term`'s generic traversal,
 * which also walks expressions nested inside patterns (`Asc`) under the
 * enclosing scope. An item of a module binds over the items after it, but
 * for an evaluated one, whose value is already put into them. */
let free_vars = (e: t): list(Var.t) => {
  let found = ref([]);
  let rec f_exp = (bound: list(Var.t), cont, e: t): t => {
    let under = (bound', es) => List.iter(~f=go(bound'), es);
    switch (e |> term_of) {
    | Var(x) =>
      if (!List.mem(bound, x, ~equal=String.equal)) {
        found := [x, ...found^];
      }
    | Fun(p, body, t, _) =>
      Option.iter(~f=go_typ(bound), t);
      go_pat(bound, p);
      under(Pat.bound_vars(p) @ bound, [body]);
    | FixF(p, body, _) =>
      go_pat(bound, p);
      under(Pat.bound_vars(p) @ bound, [body]);
    | Let(p, def, body) =>
      go_pat(bound, p);
      go(bound, def);
      under(Pat.bound_vars(p) @ bound, [body]);
    | Theorem(p, stmt, body) =>
      go_pat(bound, p);
      go(bound, stmt);
      under(Pat.bound_vars(p) @ bound, [body]);
    | Forall(p, body) =>
      go_pat(bound, p);
      under(Pat.bound_vars(p) @ bound, [body]);
    | Match(scrut, cases) =>
      go(bound, scrut);
      List.iter(
        ~f=
          ((p, body)) => {
            go_pat(bound, p);
            under(Pat.bound_vars(p) @ bound, [body]);
          },
        cases,
      );
    | Module(items) =>
      List.fold(
        items,
        ~init=bound,
        ~f=(bound, item: Mod.t) => {
          ignore(TermBase.Mod.map_term(~f_exp=f_exp(bound), item));
          switch (item.term) {
          | ModVal(_, _) => bound
          | ModLet(_)
          | ModRenamed(_)
          | ModuleMod(_)
          | ModType(_)
          | ModExp(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => Mod.bound_names(item) @ bound
          };
        },
      )
      |> ignore
    // Only the body, as above: names in the env's values aren't seen.
    | Closure(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | TypFun(_)
    | Tuple(_)
    | Label(_)
    | ExplicitNonlabel
    | TupLabel(_)
    | Dot(_)
    | LivelitName(_)
    | ProofObject(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Filter(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | TupleExtension(_)
    | Asc(_)
    | ModuleExp(_) => ignore(cont(e))
    };
    e;
  }
  and go = (bound, e) => ignore(map_term(~f_exp=f_exp(bound), e))
  and go_pat = (bound, p) => ignore(Pat.map_term(~f_exp=f_exp(bound), p))
  and go_typ = (bound, t) => ignore(Typ.map_term(~f_exp=f_exp(bound), t));
  go([], e);
  List.dedup_and_sort(~compare=String.compare, found^);
};

/* The items of a module as `let`, `module` and `type` items that read as they
   mean: a renamed binder shows its label, and so does an evaluated binding
   whose name a later item uses for something else. */
let module_items_as_written = (items: list(Mod.t)): list(Mod.t) => {
  let rec go = (items: list(Mod.t)) =>
    switch (items) {
    | [] => []
    | [{ term: ModRenamed(labels, p, e), _ } as item, ...rest] => [
        {
          ...item,
          term: Mod.renamed_as_written(labels, p, e),
        },
        ...go(rest),
      ]
    | [{ term: ModVal(x, e), _ } as item, ...[_, ..._] as rest] =>
      let used = free_vars(fresh(Module(rest)));
      let is_used = x => List.mem(used, x, ~equal=String.equal);
      let rec unused = x => is_used(x) ? unused(Var.next_name(x)) : x;
      [
        is_used(x)
          ? {
            let x' = unused(x);
            {
              ...item,
              term:
                Mod.renamed_as_written([(x', x)], Pat.fresh(Var(x')), e),
            };
          }
          : item,
        ...go(rest),
      ];
    | [item, ...rest] => [item, ...go(rest)]
    };
  go(items);
};

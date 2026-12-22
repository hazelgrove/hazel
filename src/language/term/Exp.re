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
let rec strip_wrappers = (e: t): t =>
  switch (e.term) {
  | Parens(e)
  | Projector(_, e) => strip_wrappers(e)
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
  | ModuleExp(_) => e
  };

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
  let keep
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (continue, x) =>
    continue(x);
  /* A mention names its binder by the binder's id: a type pattern's
     (Typ.named_at), or, for the root of a path like `m.T`, the value
     binder's, a pattern's, a module item's or a signature item's
     (Typ.bind_var). Each binder of the term gets a fresh id too, and the
     mentions in the term that name it move with it, so the copies
     substitution makes each have their own binders, still linked to their
     mentions. A mention of a binder outside the term keeps its site.

     Evaluation can copy a value that holds binders (a module used twice,
     `(m, m)`), and a type substitution can copy a type that does (a
     signature put in for each mention of a type variable), so one binder
     id can occur more than once, copies sharing all their ids. Each
     occurrence gets its own fresh id, and a mention takes the occurrence
     whose path from the root shares the longest prefix with its own: the
     one in its own copy. A path names each node by when the walk reaches
     it, which tells copies apart where ids don't. Both passes walk the
     same tree with map_term, so they reach the nodes in the same order;
     paths are only compared when an id occurs more than once. */
  /* One pass's walk: how many nodes it has reached, and the path to the
     current node, innermost first. Each pass starts its own. */
  module Walk = {
    type t = {
      mutable visited: int,
      mutable path: list(int),
    };
    let start = (): t => {
      visited: 0,
      path: [],
    };
  };
  let around
      :
          'a.
          (
            Walk.t,
            (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
            IdTagged.t('a),
            IdTagged.t('a) => IdTagged.t('a),
            IdTagged.t('a)
          ) =>
          IdTagged.t('a)
         =
      (walk, f, continue, x) => {
    let outer = walk.path;
    walk.visited = walk.visited + 1;
    walk.path = [walk.visited, ...outer];
    let x = f(continue, x);
    walk.path = outer;
    x;
  };
  /* Each binder id's occurrences: the path to each, innermost first, and
     the occurrence's fresh id. Paths are only compared, root first, when
     an id occurs more than once. */
  let collect = (walk: Walk.t, rep_id, binders, continue, x) => {
    let occurrence = (walk.path, Id.mk());
    binders :=
      Id.Map.update(binders^, rep_id(x), ~f=occurrences =>
        [occurrence, ...Option.value(occurrences, ~default=[])]
      );
    continue(x);
  };
  let rec shared = (xs: list(int), ys: list(int)): int =>
    switch (xs, ys) {
    | ([x, ...xs], [y, ...ys]) when Int.equal(x, y) => 1 + shared(xs, ys)
    | ([], _)
    | (_, [])
    | ([_, ..._], [_, ..._]) => 0
    };
  /* The fresh id of the occurrence of binder [id] nearest the current
     path, if the term binds it. */
  let fresh_for = (walk: Walk.t, binders, id: Id.t): option(Id.t) =>
    switch (Id.Map.find(binders, id)) {
    | None => None
    | Some([(_, fresh)]) => Some(fresh)
    | Some(occurrences) =>
      let here = List.rev(walk.path);
      List.max_elt(
        List.map(occurrences, ~f=((at, fresh)) =>
          (shared(List.rev(at), here), fresh)
        ),
        ~compare=((n, _), (m, _)) =>
        Int.compare(n, m)
      )
      |> Option.map(~f=snd);
    };
  let rebind
      :
          'a.
          (
            Walk.t,
            IdTagged.t('a) => Id.t,
            Id.Map.t(list((list(int), Id.t))),
            IdTagged.t('a) => IdTagged.t('a),
            IdTagged.t('a)
          ) =>
          IdTagged.t('a)
         =
      (walk, rep_id, binders, continue, x) =>
    continue({
      ...x,
      annotation:
        fresh_annotation(
          Option.value_exn(fresh_for(walk, binders, rep_id(x))),
          x.annotation,
        ),
    });
  let moved = (walk, binders, x: TyVar.t): TyVar.t =>
    switch (TyVar.site(x)) {
    | Some(Binder(id)) =>
      switch (fresh_for(walk, binders, id)) {
      | Some(id') => TyVar.at(TyVar.written(x), Binder(id'))
      | None => x
      }
    | Some(Builtin | Opened(_))
    | None => x
    };
  let f_tpat = (walk, binders, continue, tp: TPat.t) => {
    let term: TPat.term =
      switch (tp.term) {
      | Var(x) => Var(moved(walk, binders, x))
      | (Invalid(_) | EmptyHole | MultiHole(_)) as term => term
      };
    continue({
      Annotated.term,
      annotation:
        fresh_annotation(
          Option.value_exn(fresh_for(walk, binders, TPat.rep_id(tp))),
          tp.annotation,
        ),
    });
  };
  let f_typ = (walk, binders, continue, ty: Typ.t) => {
    let term: Typ.term =
      switch (ty.term) {
      | Var(x) => Var(moved(walk, binders, x))
      | (
          Unknown(_) | Atom(_) | DrvQuoteTy(_) | List(_) | Arrow(_) | Sum(_) |
          Prod(_) |
          ExplicitNonlabel |
          Label(_) |
          TupLabel(_) |
          Parens(_) |
          Projector(_) |
          Rec(_) |
          Poly(_) |
          ProofOf(_) |
          ProdProjection(_) |
          ProdExtension(_) |
          Sig(_)
        ) as term => term
      };
    f(
      continue,
      {
        ...ty,
        term,
      },
    );
  };
  let replace_all_ids = (e: t): t => {
    let walk = Walk.start();
    let binders = ref(Id.Map.empty);
    ignore(
      map_term(
        ~f_exp=around(walk, keep),
        ~f_pat=around(walk, collect(walk, Pat.rep_id, binders)),
        ~f_typ=around(walk, keep),
        ~f_tpat=around(walk, collect(walk, TPat.rep_id, binders)),
        ~f_rul=around(walk, keep),
        ~f_mod=around(walk, collect(walk, Mod.rep_id, binders)),
        ~f_sig=around(walk, collect(walk, Sig.rep_id, binders)),
        ~f_mpat=around(walk, keep),
        e,
      ),
    );
    /* The second pass reaches the nodes in the same order. */
    let walk = Walk.start();
    map_term(
      ~f_exp=around(walk, f),
      ~f_pat=around(walk, rebind(walk, Pat.rep_id, binders^)),
      ~f_typ=around(walk, f_typ(walk, binders^)),
      ~f_tpat=around(walk, f_tpat(walk, binders^)),
      ~f_rul=around(walk, f),
      ~f_mod=around(walk, rebind(walk, Mod.rep_id, binders^)),
      ~f_sig=around(walk, rebind(walk, Sig.rep_id, binders^)),
      ~f_mpat=around(walk, f),
      e,
    );
  };
  let replace_all_ids_typ = (ty: Typ.t): Typ.t => {
    let walk = Walk.start();
    let binders = ref(Id.Map.empty);
    ignore(
      Typ.map_term(
        ~f_exp=around(walk, keep),
        ~f_pat=around(walk, collect(walk, Pat.rep_id, binders)),
        ~f_typ=around(walk, keep),
        ~f_tpat=around(walk, collect(walk, TPat.rep_id, binders)),
        ~f_rul=around(walk, keep),
        ~f_mod=around(walk, collect(walk, Mod.rep_id, binders)),
        ~f_sig=around(walk, collect(walk, Sig.rep_id, binders)),
        ~f_mpat=around(walk, keep),
        ty,
      ),
    );
    /* The second pass reaches the nodes in the same order. */
    let walk = Walk.start();
    Typ.map_term(
      ~f_exp=around(walk, f),
      ~f_pat=around(walk, rebind(walk, Pat.rep_id, binders^)),
      ~f_typ=around(walk, f_typ(walk, binders^)),
      ~f_tpat=around(walk, f_tpat(walk, binders^)),
      ~f_rul=around(walk, f),
      ~f_mod=around(walk, rebind(walk, Mod.rep_id, binders^)),
      ~f_sig=around(walk, rebind(walk, Sig.rep_id, binders^)),
      ~f_mpat=around(walk, f),
      ty,
    );
  };
  (replace_all_ids, replace_all_ids_typ);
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
 * enclosing scope. Forms whose binders aren't tracked here (type binders,
 * module items) fall through too, which can only report a bound name as
 * free. */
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
    | Module(_)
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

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
  | LabelLit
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

/* The page must notice where a parenthesis or projector is, as well as
   changes to lexemes and completion. A probe there can have a new value. */
let fast_equal_with_annotations = Equality.syntactic_with_annotations.exp;

/* Whether two terms are the same term, one of them perhaps reached at
   runtime: a list built along another path carries a different element
   type, which is not part of the term. */
let fast_equal_ignoring_list_types =
  Equality.(
    equality({
      ...syntactic_settings,
      ignore_parens: true,
      ignore_projectors: true,
      ignore_list_types: true,
    })
  ).
    exp;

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

/* [f] on the ids of each expression and module item in [root], outermost
   first, and with [~patterns] on those of each pattern too.

   A program is as deep as it is long: the rest of it is the body of a `let`.
   A frame for each on the way down is more than a browser's stack has at a
   thousand of them, so what map_term would go into next waits in a list. */
let iter_ids =
    (~patterns=false, ~skip_exp=_ => false, ~f: list(Id.t) => unit, root: t)
    : unit => {
  let inside = ref([]);
  let later = (continue, tagged) => {
    let visit = () => {
      f(IdTagged.ids(tagged));
      ignore(continue(tagged));
    };
    inside := [visit, ...inside^];
    tagged;
  };
  let exp = (continue, e) => skip_exp(e) ? e : later(continue, e);
  let now = (continue, tagged) => {
    if (patterns) {
      f(IdTagged.ids(tagged));
    };
    continue(tagged);
  };
  let rec go = waiting =>
    switch (waiting) {
    | [] => ()
    | [visit, ...waiting] =>
      inside := [];
      visit();
      go(List.rev_append(inside^, waiting));
    };
  go([
    () =>
      ignore(
        map_term(~f_exp=exp, ~f_mod=later, ~f_pat=now, ~f_mpat=now, root),
      ),
  ]);
};

/* A probe strips ascriptions before projectors. Do both in one walk.
   As in strip_projectors, remove one projector at a position. Ascriptions
   can be nested on either side of it and on patterns. */
let strip = (~ascriptions, ~projectors, e) => {
  let rec pat = (p: TermBase.Pat.t) =>
    switch (p.term) {
    | Asc(inner, _) when ascriptions => pat(inner)
    | _ => p
    };
  let rec exp = (projectors, e: t) =>
    switch (e.term) {
    | Asc(inner, _) when ascriptions => exp(projectors, inner)
    | Projector(_, inner) when projectors => exp(false, inner)
    | _ => e
    };
  map_term(
    ~f_pat=(continue, p) => continue(pat(p)),
    ~f_exp=(continue, e) => continue(exp(projectors, e)),
    e,
  );
};
let strip_ascriptions = strip(~ascriptions=true, ~projectors=false);
let strip_projectors = strip(~ascriptions=false, ~projectors=true);
let strip_for_probe = strip(~ascriptions=true, ~projectors=true);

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
  | LabelLit(_)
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
  | LabelLit(_) => LabelLit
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
  | LabelLit => "Label literal"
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

/* The ids e's statics info is stored under: a tuple also owns its
   entries' `=` tiles, as it owns its commas, and a partial application its
   arguments' */
let info_ids = (e: t): list(Id.t) =>
  switch (e.term) {
  | Tuple(entries)
  | DeferredAp(_, entries) => IdTagged.ids(e) @ TupleEntry.eq_ids(entries)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | LabelLit(_)
  | ListLit(_)
  | TupleExtension(_)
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
  | ModuleExp(_) => IdTagged.ids(e)
  };

/* The entry of tuple e named by the label l */
let dot_entry = (e: t, l: TermBase.Label.t): option(t) =>
  switch (strip_wrappers(e).term) {
  | Tuple(entries) =>
    Option.bind(Label.name(l), ~f=name => TupleEntry.find(name, entries))
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | LabelLit(_)
  | ListLit(_)
  | TupleExtension(_)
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
  | Module(_)
  | ModuleExp(_) => None
  };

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
  | Dot(e, l) => Option.exists(dot_entry(e, l), ~f=is_fun)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | LabelLit(_)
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
  | LabelLit(_)
  | ListLit(_)
  | Tuple(_)
  | TupleExtension(_)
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
    | Projector(_, e) => is_tuple_of_functions(e)
    | Tuple(es) =>
      es |> List.for_all(~f=entry => is_fun(TupleEntry.value(entry)))
    | Dot(e, l) => Option.exists(dot_entry(e, l), ~f=is_tuple_of_functions)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | LabelLit(_)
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
  | LabelLit(_)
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

let deferral_number = (e: t): option(int) =>
  switch (e.term) {
  | Deferral(InApNth(n)) => Some(n)
  /* no numbered deferral */
  | _ => None
  };

let number_deferrals =
    (args: list(TupleEntry.t(t))): list(TupleEntry.t(t)) =>
  List.folding_map(args, ~init=0, ~f=(n, arg) =>
    switch (TupleEntry.value(arg).term) {
    | Deferral(InAp) => (
        n + 1,
        TupleEntry.map(
          (e: t) =>
            {
              ...e,
              term: (Deferral(InApNth(n)): term),
            },
          arg,
        ),
      )
    /* It has a number, or is an argument. So is a stray `_` (OutsideAp), which
       elaborates to a hole. */
    | _ => (n, arg)
    }
  );

let rec get_num_of_functions = (e: t) =>
  if (is_fun(e)) {
    Some(1);
  } else {
    switch (e.term) {
    | Parens(e)
    | Projector(_, e) => get_num_of_functions(e)
    /* the functions of the projected entry, as is_tuple_of_functions
       looks through it */
    | Dot(e, l) =>
      switch (dot_entry(e, l)) {
      | Some(exp) => get_num_of_functions(exp)
      | None => None
      }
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
    | LabelLit(_)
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

let (replace_all_ids, replace_all_ids_typ, derive_all_ids) = {
  /* fresh ids, implicit nodes staying implicit (Id.derive_implicit);
     keep the lexeme (hole flavor, unknown-op tokens) and a type's names,
     so re-idded results still display faithfully. Secondary and
     shard provenance stay dropped: display of results is
     AutoFormat and the tile-id references are invalidated. */
  let retag = (next_id, tag: IdTagged.IdTag.t): IdTagged.IdTag.t => {
    let id = next_id(tag.ids);
    {
      ...IdTagged.IdTag.mk_internal([id]),
      lexeme: tag.lexeme,
      called: tag.called,
    };
  };
  let fresh =
    retag(
      fun
      | [id, ..._] when Id.is_implicit(id) => Id.mk_implicit()
      | [_, ..._]
      | [] => Id.mk(),
    );
  let derive = (~salt) =>
    retag(
      fun
      | [id, ..._] when Id.is_implicit(id) => Id.derive_implicit(~salt, id)
      | [id, ..._] => Id.derive(~salt, id)
      | [] => Id.mk(),
    );
  let walk = (tag_fn, e) => {
    let f
        :
            'a.
            (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
            IdTagged.t('a)
           =
        (continue, exp) =>
      {
        ...exp,
        annotation: tag_fn(exp.annotation),
      }
      |> continue;
    let fresh_pat = (continue, original) =>
      Pat.keep_inserted_cast(~original, f(continue, original));
    map_term(
      ~f_exp=f,
      ~f_pat=fresh_pat,
      ~f_typ=TypWalk.once_in_term(f),
      ~f_tpat=f,
      ~f_rul=f,
      ~f_mod=f,
      ~f_sig=f,
      ~f_mpat=f,
      ~f_label=f,
      ~f_eq=tag_fn,
      e,
    );
  };
  let f_fresh
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (continue, exp) =>
    {
      ...exp,
      annotation: fresh(exp.annotation),
    }
    |> continue;
  let fresh_pat = (continue, original) =>
    Pat.keep_inserted_cast(~original, f_fresh(continue, original));
  /* A type object gets new ids once, wherever it is. The ids are the nodes'
     own: a type variable is named by the site that bound it, whatever ids the
     copies of that binder have. */
  (
    walk(fresh),
    ty =>
      Typ.map_term(
        ~f_exp=f_fresh,
        ~f_pat=fresh_pat,
        ~f_typ=TypWalk.once(f_fresh),
        ~f_tpat=f_fresh,
        ~f_rul=f_fresh,
        ~f_mod=f_fresh,
        ~f_sig=f_fresh,
        ~f_mpat=f_fresh,
        ~f_label=f_fresh,
        ~f_eq=fresh,
        ty,
      ),
    (~salt, e) => walk(derive(~salt), e),
  );
};

/* `e` and the expressions inside it that its value comes from as it is, but for
   a cast: through FixF, Parens, Projector and Asc. Outermost first. */
let rec value_path = (e: t): list(t) => [
  e,
  ...switch (e.term) {
     | FixF(_, e, _)
     | Parens(e)
     | Projector(_, e)
     | Asc(e, _) => value_path(e)
     | Fun(_)
     | TypFun(_)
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
     | LabelLit(_)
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
     | ModuleExp(_) => []
     },
];

let get_fn_name = (e: t): option(Var.t) =>
  List.find_map(value_path(e), ~f=e =>
    switch (e.term) {
    | Fun(_, _, _, name)
    | TypFun(_, _, name) => name
    /* value_path ends at the function */
    | _ => None
    }
  );

/* Rewrite the name of the Fun or TypFun that `e` denotes, looking through
   what value_path does, so that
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
  | LabelLit(_)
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

let to_tuple = (es: list(TupleEntry.t(t))): t =>
  switch (es) {
  | [Unlabeled(e)] =>
    TempGrammar.Exp.tuple_entries([
      Labeled(IdTagged.IdTag.temp(), Label.temp(ExplicitNonlabel), e),
    ])
  | []
  | [Labeled(_)]
  | [_, _, ..._] => TempGrammar.Exp.tuple_entries(es)
  };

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
  | LabelLit(_)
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
let free_vars_with = (~include_builtins: bool, e: t): list(Var.t) => {
  let found = ref([]);
  let find = (bound, x) =>
    if (!List.mem(bound, x, ~equal=String.equal)) {
      found := [x, ...found^];
    };
  let rec f_exp = (bound: list(Var.t), cont, e: t): t => {
    let under = (bound', es) => List.iter(~f=go(bound'), es);
    switch (e |> term_of) {
    | Var(x) => find(bound, x)
    /* A derivation term reads the names that it quotes. */
    | DrvQuote(drv, _) =>
      List.iter(DrvTermBase.Any.quoted_names(drv), ~f=find(bound))
    | BuiltinFun(x) =>
      if (include_builtins) {
        find(bound, x);
      }
    | Fun(p, body, t, _) =>
      Option.iter(~f=go_typ(bound), t);
      go_pat(bound, p);
      under(Pat.bound_vars(p) @ bound, [body]);
    | FixF(p, body, _) =>
      go_pat(bound, p);
      under(Pat.bound_vars(p) @ bound, [body]);
    | Let(p, def, body) =>
      let (p, def) = SugaredLet.desugar(p, def);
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
    | Constructor(_)
    | ListLit(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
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

let free_vars = free_vars_with(~include_builtins=false);

/* The items of a module as `let`, `module` and `type` items that read as they
   mean: a renamed binder shows its label, and so does an evaluated binding
   whose name a later item, or its own function, uses for something else
   (including a builtin, which prints as its bare name). A single right-to-left pass keeps the cost linear
   in the number of items. */
let module_items_as_written = (items: list(Mod.t)): list(Mod.t) => {
  let (out, _) =
    List.fold(
      List.rev(items),
      ~init=([], String.Set.empty),
      ~f=((acc, used_after), item: Mod.t) => {
        let used_here =
          free_vars_with(~include_builtins=true, fresh(Module([item])));
        /* A function's own name in it would be the function. */
        let used_in_or_after = (x, e) =>
          Set.mem(used_after, x)
          || is_fun(e)
          && List.mem(used_here, x, ~equal=String.equal);
        let item' =
          switch (item.term) {
          | ModRenamed(labels, p, e) => {
              ...item,
              term: Mod.renamed_as_written(labels, p, e),
            }
          | ModVal(x, e) when used_in_or_after(x, e) =>
            let rec unused = x =>
              Set.mem(used_after, x)
              || List.mem(used_here, x, ~equal=String.equal)
                ? unused(Var.next_name(x)) : x;
            let x' = unused(Var.next_name(x));
            {
              ...item,
              term:
                Mod.renamed_as_written([(x', x)], Pat.fresh(Var(x')), e),
            };
          | ModVal(_)
          | ModLet(_)
          | ModuleMod(_)
          | ModType(_)
          | ModExp(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => item
          };
        let used_after =
          switch (item.term) {
          | ModVal(_, _) => used_after
          | ModLet(_)
          | ModRenamed(_)
          | ModuleMod(_)
          | ModType(_)
          | ModExp(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) =>
            List.fold(Mod.bound_names(item), ~init=used_after, ~f=Set.remove)
          };
        let used_after = List.fold(used_here, ~init=used_after, ~f=Set.add);
        ([Mod.module_item_as_written(item'), ...acc], used_after);
      },
    );
  out;
};

/* Where the items of a definition live. An ascription still checks
   the whole definition, but does not introduce a new item. */
let rec definition_body = (e: t): t =>
  switch (strip_wrappers(e)) {
  | { term: Asc(inner, _), _ } => definition_body(inner)
  | body => body
  };

let item_rest = (e: t) =>
  switch (e.term) {
  | Let(_, _, body)
  | ModuleExp(_, _, body)
  | Theorem(_, _, body)
  | TyAlias(_, _, body)
  | Seq(_, body)
  | Use(_, body)
  | Filter(_, body) => Some(body)
  | Module(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | ListLit(_)
  | Fun(_)
  | TypFun(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Test(_)
  | HintedTest(_)
  | Parens(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | TupleExtension(_)
  | Asc(_)
  | Var(_)
  | Constructor(_)
  | Closure(_)
  | DrvQuote(_)
  | LivelitName(_) => None
  };

/* Written out by form, as map_term leaves out a constructor's type, a closure's
   environment and a derivation's terms. */
let each_tag = (note: IdTagged.IdTag.t => unit, e: t): unit => {
  let f
      :
          'a.
          (IdTagged.t('a) => IdTagged.t('a), IdTagged.t('a)) =>
          IdTagged.t('a)
         =
      (continue, node) => {
    note(node.annotation);
    continue(node);
  };
  /* A sum's constructors are walked as types of their own tags. */
  let f_typ = TypWalk.once(f);
  /* The `=` of a labeled entry, which is no node. */
  let f_eq = tag => {
    note(tag);
    tag;
  };
  let drv = d => ignore(DrvGrammar.map_any_annotation(note, d));
  /* This is a visit, so we can ignore the result of continue. Resume
     item chains from a work list, even inside module members. */
  let pending = ref([]);
  let rec f_exp = (continue, e: t): t => {
    switch (e.term) {
    | Constructor(_, Some(Some(ty))) => typ(ty)
    | Closure(env, _) => Environment.fold(((_, e), ()) => exp(e), (), env)
    | DrvQuote(d, _) => drv(d)
    | Constructor(_, None | Some(None))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | LivelitName(_)
    | ListLit(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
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
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_)
    | ModuleExp(_) => ()
    };
    switch (item_rest(e)) {
    | Some(_) =>
      note(e.annotation);
      pending := [(() => ignore(continue(e))), ...pending^];
      e;
    | None => f(continue, e)
    };
  }
  and f_pat = (continue, p: Pat.t): Pat.t => {
    switch (p.term) {
    | Constructor(_, Some(Some(ty))) => typ(ty)
    | Constructor(_, None | Some(None))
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
    | Parens(_)
    | Projector(_)
    | Ap(_)
    | Asc(_) => ()
    };
    f(continue, p);
  }
  and f_any = (continue, any: TermBase.Any.t): TermBase.Any.t => {
    switch (any) {
    | Drv(d) => drv(d)
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Mod(_)
    | Sig(_)
    | MPat(_)
    | Label(_)
    | Any () => ()
    };
    continue(any);
  }
  /* The spines of programs and the leaves of simple bindings need no
     rebuilt nodes. A compound pattern or another form goes through
     map_term with the same visitors. */
  and f_mod = (continue, item: TermBase.Mod.t) =>
    switch (item.term) {
    | ModLet({ term: Var(_) | Wild, annotation }, def)
    | ModRenamed(_, { term: Var(_) | Wild, annotation }, def) =>
      note(item.annotation);
      note(annotation);
      exp(def);
      item;
    /* The general visit, which is right for every item. */
    | _ => f(continue, item)
    }
  and exp = (e: t) =>
    switch (e.term) {
    | Atom(_)
    | Var(_)
    | EmptyHole
    | Undefined
    | Invalid(_) => note(e.annotation)
    | Let({ term: Var(_) | Wild, annotation }, def, scope)
    | Theorem({ term: Var(_) | Wild, annotation }, def, scope) =>
      note(e.annotation);
      note(annotation);
      exp(def);
      exp(scope);
    | _ =>
      ignore(
        map_term(
          ~f_exp,
          ~f_pat,
          ~f_typ,
          ~f_tpat=f,
          ~f_rul=f,
          ~f_mod,
          ~f_sig=f,
          ~f_mpat=f,
          ~f_label=f,
          ~f_eq,
          ~f_any,
          e,
        ),
      )
    }
  and typ = ty =>
    ignore(
      Typ.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat=f,
        ~f_rul=f,
        ~f_mod,
        ~f_sig=f,
        ~f_mpat=f,
        ~f_label=f,
        ~f_eq,
        ~f_any,
        ty,
      ),
    );
  exp(e);
  let rec drain = () =>
    switch (pending^) {
    | [] => ()
    | [resume, ...rest] =>
      pending := rest;
      resume();
      drain();
    };
  drain();
};

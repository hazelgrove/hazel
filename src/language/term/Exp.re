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
  | TypAp(e, _)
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

let (replace_all_ids, replace_all_ids_typ) = {
  /* fresh ids, implicit nodes staying implicit (Id.derive_implicit);
     keep the lexeme (hole flavor, unknown-op tokens) and a type's names,
     so re-idded results still display faithfully. Secondary and
     shard provenance stay dropped: display of results is
     AutoFormat and the tile-id references are invalidated. */
  let fresh = (tag: IdTagged.IdTag.t): IdTagged.IdTag.t => {
    let id =
      switch (tag.ids) {
      | [id, ..._] when Id.is_implicit(id) => Id.mk_implicit()
      | [_, ..._]
      | [] => Id.mk()
      };
    {
      ...IdTagged.IdTag.mk_internal(MPat.renamed_ids(tag.ids, id)),
      lexeme: tag.lexeme,
      quoted: tag.quoted,
      called: tag.called,
    };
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
      annotation: fresh(exp.annotation),
    }
    |> continue;
  let fresh_pat = (continue, original) =>
    Pat.keep_inserted_cast(~original, f(continue, original));
  /* A cast can rely on two holes being copies of the same written
     item. As for an inserted binder, keep its place beside its new id,
     even if the two copies are made in different steps. */
  let fresh_item = (continue, item: Sig.t) =>
    switch (Sig.is_hole(item) ? IdTagged.place(item) : None) {
    | None => f(continue, item)
    | Some(place) =>
      let annotation = {
        ...IdTagged.IdTag.mk_internal([Id.mk_implicit(), place]),
        lexeme: item.annotation.lexeme,
      };
      continue({
        ...item,
        annotation,
      });
    };
  /* A type object gets new ids once, wherever it is. The ids are the nodes'
     own: a type variable is named by the site that bound it, whatever ids the
     copies of that binder have. */
  (
    e =>
      map_term(
        ~f_exp=f,
        ~f_pat=fresh_pat,
        ~f_typ=TypWalk.once_in_term(f),
        ~f_tpat=f,
        ~f_rul=f,
        ~f_mod=f,
        ~f_sig=fresh_item,
        ~f_mpat=f,
        ~f_label=f,
        ~f_eq=fresh,
        e,
      ),
    ty =>
      Typ.map_term(
        ~f_exp=f,
        ~f_pat=fresh_pat,
        ~f_typ=TypWalk.once(f),
        ~f_tpat=f,
        ~f_rul=f,
        ~f_mod=f,
        ~f_sig=f,
        ~f_mpat=f,
        ~f_label=f,
        ~f_eq=fresh,
        ty,
      ),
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

/* The type stored on a constructor, which `Exp.map_term` does not visit:
   [f_typ] does not see it, so callers that rewrite types must handle it. */
let map_constructor_typ = (f: Typ.t => Typ.t, exp: t): t =>
  switch (exp.term) {
  | Constructor(c, Some(Some(ty))) =>
    let changed = f(ty);
    phys_equal(changed, ty)
      ? exp
      : {
        ...exp,
        term: Constructor(c, Some(Some(changed))),
      };
  /* Any other expression stores no constructor type for [f] to rewrite: its
     embedded types, if any, are reached by [f_typ], and its subterms by the
     traversal that calls this helper on each of them. */
  | _ => exp
  };

/* The same for the type stored on a constructor in a pattern. */
let map_constructor_pat_typ = (f: Typ.t => Typ.t, pat: Pat.t): Pat.t =>
  switch (Pat.term_of(pat)) {
  | Constructor(c, Some(Some(ty))) =>
    let changed = f(ty);
    phys_equal(changed, ty)
      ? pat
      : {
        ...pat,
        term: Constructor(c, Some(Some(changed))),
      };
  /* As in [map_constructor_typ]. */
  | _ => pat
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
let free_vars_with =
    (~include_builtins: bool, ~visit=(_, _, _) => (), e: t): list(Var.t) => {
  let found = ref([]);
  let find = (bound, x) =>
    if (!List.exists(bound, ~f=(b: Binding.t) => String.equal(b.name, x))) {
      found := [x, ...found^];
    };
  let rec f_exp = (bound: Binding.s, cont, e: t): t => {
    let under = (bound', es) => List.iter(~f=go(bound'), es);
    switch (e |> term_of) {
    | Var(x) =>
      visit(bound, e, x);
      find(bound, x);
    /* A derivation term reads the names that it quotes. */
    | DrvQuote(drv, _) =>
      List.iter(DrvTermBase.Any.quoted_names(drv), ~f=find(bound))
    | BuiltinFun(x) =>
      if (include_builtins) {
        find(bound, x);
      }
    | Constructor(_, Some(Some(ty))) when Typ.has_proof(ty) =>
      go_typ(bound, ty)
    | Fun(p, body, t, _) =>
      Option.iter(~f=go_typ(bound), t);
      go_pat(bound, p);
      under(Pat.bindings(p) @ bound, [body]);
    | FixF(p, body, _) =>
      go_pat(bound, p);
      under(Pat.bindings(p) @ bound, [body]);
    | Let(p, def, body) =>
      let (p, def) = SugaredLet.desugar(p, def);
      go_pat(bound, p);
      go(bound, def);
      under(Pat.bindings(p) @ bound, [body]);
    | ModuleExp(mp, def, body) =>
      ignore(
        TermBase.MPat.map_term(
          ~f_exp=f_exp(bound),
          ~f_typ=f_typ(bound),
          mp,
        ),
      );
      go(bound, def);
      under(Pat.bindings(MPat.to_pat(mp)) @ bound, [body]);
    | Theorem(p, stmt, body) =>
      go_pat(bound, p);
      go(bound, stmt);
      under(Pat.bindings(p) @ bound, [body]);
    | Forall(p, body) =>
      go_pat(bound, p);
      under(Pat.bindings(p) @ bound, [body]);
    | Match(scrut, cases) =>
      go(bound, scrut);
      List.iter(
        ~f=
          ((p, body)) => {
            go_pat(bound, p);
            under(Pat.bindings(p) @ bound, [body]);
          },
        cases,
      );
    | Module(items) =>
      List.fold(
        items,
        ~init=bound,
        ~f=(bound, item: Mod.t) => {
          let item = SugaredLet.desugar_item(item);
          ignore(
            TermBase.Mod.map_term(
              ~f_exp=f_exp(bound),
              ~f_pat=f_pat(bound),
              ~f_typ=f_typ(bound),
              item,
            ),
          );
          switch (item.term) {
          | ModVal(_, _) => bound
          | ModLet(_)
          | ModRenamed(_)
          | ModuleMod(_)
          | ModType(_)
          | ModExp(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) =>
            Option.value_map(Mod.binder(item), ~default=bound, ~f=p =>
              Pat.bindings(p) @ bound
            )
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
    | Asc(_) => ignore(cont(e))
    };
    e;
  }
  and go = (bound, e) =>
    ignore(map_term(~f_exp=f_exp(bound), ~f_typ=f_typ(bound), e))
  and f_pat = (bound, cont, p: Pat.t) => {
    switch (p.term) {
    | Constructor(_, Some(Some(ty))) when Typ.has_proof(ty) =>
      go_typ(bound, ty)
    | _ => ()
    };
    cont(p);
  }
  and go_pat = (bound, p) =>
    ignore(
      Pat.map_term(
        ~f_exp=f_exp(bound),
        ~f_pat=f_pat(bound),
        ~f_typ=f_typ(bound),
        p,
      ),
    )
  and go_typ = (bound, t) => ignore(f_typ(bound, Fn.id, t))
  and f_typ = (bound, _, t) =>
    Typ.map_values(
      ~bind=
        (bound, x) =>
          [
            {
              Binding.name: x,
              id: Id.invalid,
            },
            ...bound,
          ],
      ~root=
        (bound, x) => {
          find(bound, x);
          x;
        },
      ~expression=
        (bound, e) => {
          go(bound, e);
          e;
        },
      bound,
      t,
    );
  go([], e);
  List.dedup_and_sort(~compare=String.compare, found^);
};

let free_vars = e => free_vars_with(~include_builtins=false, e);

/* A type alias can put a quoted value under another binder of the
   same name. Its occurrence still identifies the original binder.
   Before evaluation switches to ordinary substitution, give that
   binder and all its uses a name that is free of the intervening ones. */
let protect_quoted = (~binding, e: t) => {
  let source = (e: t, x) =>
    switch (e.annotation.quoted) {
    | Some(FreeName(n) | HoleInput(n, _)) =>
      switch (TyVar.site(n)) {
      | Some(Binder(id)) => Some(id)
      | _ => None
      }
    /* A checked module path can have several names. Ask which
       binder the quotation used before the alias was expanded. */
    | Some(ModulePath(_))
    | None => binding(rep_id(e), x)
    };
  let captured = ref([]);
  let visit = (bound: Binding.s, e: t, x) =>
    if (Option.is_some(e.annotation.quoted)) {
      switch (source(e, x)) {
      | Some(site) =>
        let same = (b: Binding.t) => String.equal(x, b.name);
        switch (List.find(bound, ~f=same)) {
        | Some({ id, _ }) when !Id.equal(site, id) =>
          if (List.exists(bound, ~f=b => Id.equal(b.id, site))) {
            captured := [(site, x), ...captured^];
          } else {
            /* A quotation may already have lost its binding, as
               when it names a sibling in a signature (ProofEscapes).
               That binder cannot be renamed here. Keep substitution
               from supplying any unrelated value of the same name. */
            List.iter(bound, ~f=b =>
              if (same(b) && !Id.equal(b.id, Id.invalid)) {
                captured := [(b.id, x), ...captured^];
              }
            );
          }
        | _ => ()
        };
      | None => ()
      };
    };
  let free = free_vars_with(~include_builtins=true, ~visit, e);
  if (List.is_empty(captured^)) {
    ([], e);
  } else {
    let avoid = ref(String.Set.of_list(free));
    let f_pat = (continue, p: Pat.t) =>
      switch (p.term) {
      | Var(x) =>
        avoid := Set.add(avoid^, x);
        p;
      | _ => continue(p)
      };
    let f_typ = () =>
      TypWalk.once_in_term((continue, ty) =>
        Typ.has_proof(ty) ? continue(ty) : ty
      );
    /* Neither walk can skip the type stored on a constructor. A
       quotation there can mention the binder we are renaming. */
    let walk = (~f_exp=(continue, e) => continue(e), ~f_pat, ~f_mod=?, e) => {
      let f_typ = f_typ();
      let stored = ty => Typ.map_term(~f_exp, ~f_pat, ~f_typ, ty);
      map_term(
        ~f_exp=
          (continue, e) => f_exp(continue, map_constructor_typ(stored, e)),
        ~f_pat=
          (continue, p) =>
            f_pat(continue, map_constructor_pat_typ(stored, p)),
        ~f_mod?,
        ~f_typ,
        e,
      );
    };
    ignore(walk(~f_pat, e));
    let rec fresh = x => Set.mem(avoid^, x) ? fresh(Var.next_name(x)) : x;
    let changed = ref([]);
    let names =
      List.fold(captured^, ~init=Id.Map.empty, ~f=(names, (id, x)) =>
        if (Id.Map.mem(names, id)) {
          names;
        } else {
          let name = fresh(x);
          avoid := Set.add(avoid^, name);
          changed :=
            [
              {
                Binding.id,
                name,
              },
              {
                Binding.id,
                name: x,
              },
              ...changed^,
            ];
          Id.Map.set(names, ~key=id, ~data=name);
        }
      );
    let f_exp = (continue, e: t) =>
      switch (e.term) {
      | Var(x) =>
        let rename = Option.bind(source(e, x), ~f=Id.Map.find(names));
        Option.value_map(rename, ~default=e, ~f=y =>
          {
            ...e,
            term: Var(y),
          }
        );
      | _ => continue(e)
      };
    let f_pat = (continue, p: Pat.t) =>
      switch (p.term) {
      | Var(_) =>
        Option.value_map(Id.Map.find(names, Pat.rep_id(p)), ~default=p, ~f=y =>
          {
            ...p,
            term: Var(y),
          }
        )
      | _ => continue(p)
      };
    /* A module exports the original labels, as for substitution. */
    let f_mod = (continue, m: Mod.t) => {
      let changed: Mod.t = continue(m);
      switch (changed.term) {
      | ModLet(p, def)
      | ModRenamed(_, p, def) =>
        let labels =
          List.map2_exn(
            Mod.bound_names(m),
            Mod.bound_names(changed),
            ~f=(x, y) => {
              let label = Mod.label(m, x);
              Option.some_if(!String.equal(y, label), (y, label));
            },
          )
          |> List.filter_opt;
        List.is_empty(labels)
          ? changed
          : {
            ...changed,
            term: ModRenamed(labels, p, def),
          };
      | _ => changed
      };
    };
    (changed^, walk(~f_exp, ~f_pat, ~f_mod, e));
  };
};

/* The items of a module as `let`, `module` and `type` items that read as they
   mean: a renamed binder shows its label, and so does an evaluated binding
   whose name a later item, or its own function, uses for something else
   (including a builtin, which prints as its bare name). A single right-to-left pass keeps the cost linear
   in the number of items. */
let module_items_as_written = (items: list(Mod.t)): list(Mod.t) => {
  /* Only an evaluated binding consults the free names. While printing
     source, collecting them here revisits every nested module. */
  let needs_names = List.exists(items, ~f=Mod.has_run);
  let (out, _) =
    List.fold(
      List.rev(items),
      ~init=([], String.Set.empty),
      ~f=((acc, used_after), item: Mod.t) => {
        let used_here =
          needs_names
            ? free_vars_with(~include_builtins=true, fresh(Module([item])))
            : [];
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

/* Written out by form, as map_term leaves out a constructor's type, a closure's
   environment and a derivation's terms. */
let each_tag =
    (
      ~on_typ=_ => (),
      ~on_statement=_ => (),
      note: IdTagged.IdTag.t => unit,
      e: t,
    )
    : unit => {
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
  let f_typ =
    TypWalk.once((continue, ty) => {
      on_typ(ty);
      f(continue, ty);
    });
  /* The `=` of a labeled entry, which is no node. */
  let f_eq = tag => {
    note(tag);
    tag;
  };
  let drv = d => ignore(DrvGrammar.map_any_annotation(note, d));
  let rec f_exp = (continue, e: t): t => {
    switch (e.term) {
    | Constructor(_, Some(Some(ty))) => typ(ty)
    | Closure(env, _) => Environment.fold(((_, e), ()) => exp(e), (), env)
    | DrvQuote(d, _) => drv(d)
    | Theorem(_, statement, _)
    | ProofObject(statement) => on_statement(statement)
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
    f(continue, e);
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
  and exp = e =>
    ignore(
      map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat=f,
        ~f_rul=f,
        ~f_mod=f,
        ~f_sig=f,
        ~f_mpat=f,
        ~f_label=f,
        ~f_eq,
        ~f_any,
        e,
      ),
    )
  and typ = ty =>
    ignore(
      Typ.map_term(
        ~f_exp,
        ~f_pat,
        ~f_typ,
        ~f_tpat=f,
        ~f_rul=f,
        ~f_mod=f,
        ~f_sig=f,
        ~f_mpat=f,
        ~f_label=f,
        ~f_eq,
        ~f_any,
        ty,
      ),
    );
  exp(e);
};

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
   The caller chooses whether to look through closures and filters
   (~value) and through ascriptions (~casts). */
let rec split_layers = (~value, ~casts, e: t): (t, t => t) => {
  let under = (inner: t, layer: t => term) => {
    let (core, rewrap) = split_layers(~value, ~casts, inner);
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
  | Closure(env, inner) when value => under(inner, x => Closure(env, x))
  | Filter(filter, inner) when value => under(inner, x => Filter(filter, x))
  | Asc(inner, ty) when casts => under(inner, x => Asc(x, ty))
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

let split_wrappers = e => split_layers(~value=false, ~casts=false, e);
let strip_value_layers = (~casts, e) =>
  fst(split_layers(~value=true, ~casts, e));
let strip_value_wrappers = e => strip_value_layers(~casts=true, e);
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

let (replace_all_ids, replace_all_ids_typ, freshen_pattern) = {
  /* fresh ids, implicit nodes staying implicit (Id.derive_implicit);
     keep the lexeme (hole flavor, unknown-op tokens) and a type's names,
     so re-idded results still display faithfully. Secondary and
     shard provenance stay dropped: display of results is
     AutoFormat and the tile-id references are invalidated. */
  let new_id = (tag: IdTagged.IdTag.t) =>
    switch (tag.ids) {
    | [id, ..._] when Id.is_implicit(id) => Id.mk_implicit()
    | [_, ..._]
    | [] => Id.mk()
    };
  let copy = (tag: IdTagged.IdTag.t, ids): IdTagged.IdTag.t => {
    ...IdTagged.IdTag.mk_internal(ids),
    lexeme: tag.lexeme,
    checked: tag.checked,
    called: tag.called,
  };
  let fresh = tag => copy(tag, [new_id(tag)]);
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
  /* A selection in a copied function still names the original
     parameter. A cast can likewise rely on two holes being copies
     of one written item. As for an inserted binder, keep that
     place beside the new occurrence id. */
  let at_place = (continue, original) => {
    let ids =
      switch (IdTagged.place(original)) {
      | None => [new_id(original.annotation)]
      | Some(place) => [Id.mk_implicit(), place]
      };
    let ids = MPat.renamed_ids(IdTagged.ids(original), ids);
    continue({
      ...original,
      annotation: copy(original.annotation, ids),
    });
  };
  let fresh_pat = (continue, original: Pat.t) =>
    switch (original.term) {
    | Var(_) => at_place(continue, original)
    | _ => Pat.keep_inserted_cast(~original, f(continue, original))
    };
  let fresh_mpat = (continue, original: MPat.t) =>
    switch (original.term) {
    | Var(_) => at_place(continue, original)
    | _ => f(continue, original)
    };
  let fresh_mod = (continue, item: Mod.t) =>
    switch (item.term) {
    | ModVal(_) => at_place(continue, item)
    | ModType({ term: Var(_), _ } as binder, _) =>
      /* A type member's label stays literal. Its uses in annotations
         still refer to the place where that label was declared. */
      let copied = f(continue, item);
      switch (copied.term) {
      | ModType(_, def) => {
          ...copied,
          term: ModType(at_place(Fn.id, binder), def),
        }
      /* Refreshing annotations preserves the outer constructor, so a
         copy of a ModType cannot be any other kind of item. */
      | _ => assert(false)
      };
    | ModType(
        {
          term:
            Invalid(_) | EmptyHole | MultiHole(_) | Param(_) | Tuple(_) |
            Parens(_),
          _,
        },
        _,
      )
    | ModLet(_)
    | ModExp(_)
    | ModuleMod(_)
    | ModRenamed(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => f(continue, item)
    };
  let fresh_item = (continue, item: Sig.t) =>
    Sig.is_hole(item) ? at_place(continue, item) : f(continue, item);
  /* A misplaced pattern and its theorem name share the same tiles. Keep
     that link when freshening each occurrence of the result. */
  let fresh_hyp = (continue, h: Hyp.t) => {
    let copy: Hyp.t = continue(h);
    switch (h.term, copy.term) {
    | (MultiHole([Pat(p)]), MultiHole([Pat(q)]))
        when Id.equal(Hyp.rep_id(h), Pat.rep_id(p)) =>
      IdTagged.fast_copy(Pat.rep_id(q), copy)
    | _ => {
        ...copy,
        annotation: fresh(h.annotation),
      }
    };
  };
  /* A type object gets new ids once, wherever it is. The ids are the nodes'
     own: a type variable is named by the site that bound it, whatever ids the
     copies of that binder have. */
  let freshen = (~f_typ, ~f_mod, ~f_sig, any) =>
    TermBase.map_program(
      ~f_exp=f,
      ~f_pat=fresh_pat,
      ~f_typ,
      ~f_tpat=f,
      ~f_rul=f,
      ~f_mod,
      ~f_sig,
      ~f_mpat=fresh_mpat,
      ~f_label=f,
      ~f_hyp=fresh_hyp,
      ~f_eq=fresh,
      any,
    );
  (
    e =>
      switch (
        freshen(
          ~f_typ=TypWalk.once_in_term(f),
          ~f_mod=fresh_mod,
          ~f_sig=fresh_item,
          Exp(e),
        )
      ) {
      | Exp(e) => e
      /* map_program rewrites children and ids within the supplied Exp tag. */
      | _ => assert(false)
      },
    ty =>
      switch (
        freshen(~f_typ=TypWalk.once(f), ~f_mod=fresh_mod, ~f_sig=f, Typ(ty))
      ) {
      | Typ(ty) => ty
      /* map_program rewrites children and ids within the supplied Typ tag. */
      | _ => assert(false)
      },
    pat => Pat.map_term(~f_pat=fresh_pat, ~f_typ=(_, ty) => ty, pat),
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

let find_subterm = (~f: t => bool, exp: t): option(t) => {
  /* Proof occurrences are numbered in map_term order. Save the children
     of a line in that order, ahead of its remaining siblings. */
  let children = ref([]);
  let defer = (cont, e) => {
    children := [(cont, e), ...children^];
    e;
  };
  let rec search = pending =>
    switch (pending) {
    | [] => None
    | [(_, e), ..._] when f(e) => Some(e)
    | [(cont, e), ...rest] =>
      children := [];
      ignore(cont(e): t);
      search(List.rev_append(children^, rest));
    };
  ignore(map_term(~f_exp=defer, exp));
  search(children^);
};

let find_by_id = (id: Id.t): (t => option(t)) =>
  find_subterm(~f=exp => Id.equal(rep_id(exp), id));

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

let functions_bound = (p: Pat.t, def: t): option(int) =>
  switch (Pat.get_num_of_vars(p), get_num_of_functions(def)) {
  | (Some(vars), Some(functions)) when vars != 0 && vars == functions =>
    Some(vars)
  | (Some(_), Some(_))
  | (None, _)
  | (_, None) => None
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
 * the name itself), and a theorem's name binds no variable. As in the
 * statics, `Closure(env, body)` and `FixF(p, body, Some(env))` look only at
 * the body: expanding `env` would inline the whole environment.
 *
 * Non-binding forms fall through to `map_term`'s generic traversal,
 * which also walks expressions nested inside patterns (`Asc`) under the
 * enclosing scope. An item of a module binds over the items after it, but
 * for an evaluated one, whose value is already put into them. */
let free_vars = (e: t): list(Var.t) => {
  let found = ref([]);
  let find = (bound, x) =>
    if (!List.exists(bound, ~f=(b: Binding.t) => String.equal(b.name, x))) {
      found := [x, ...found^];
    };
  let rec f_exp = (bound, cont, e) =>
    program(~enter, ~f_exp=ordinary, ~f_typ, ~f_rul, bound, cont, e)
  and enter = (bound, e: t) => {
    let bind = (p, def) => {
      let (p, def) = SugaredLet.desugar(p, def);
      go_pat(bound, p);
      go(bound, def);
      Some((Pat.bindings(p) @ bound, _ => e));
    };
    switch (e.term) {
    | Let(p, def, _) => bind(p, def)
    | ModuleExp(mp, def, _) => bind(MPat.to_pat(mp), def)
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
    | Theorem(_)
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
    | Module(_) => None
    };
  }
  and ordinary = (bound: Binding.s, cont, e: t): t => {
    let under = (bound', es) => List.iter(~f=go(bound'), es);
    switch (e |> term_of) {
    | Var(x) => find(bound, x)
    /* A derivation term reads the names that it quotes. */
    | DrvQuote(drv, _) =>
      List.iter(DrvTermBase.Any.quoted_names(drv), ~f=find(bound))
    | BuiltinFun(_) => ()
    | Fun(p, body, t, _) =>
      Option.iter(~f=go_typ(bound), t);
      go_pat(bound, p);
      under(Pat.bindings(p) @ bound, [body]);
    | FixF(p, body, _) =>
      go_pat(bound, p);
      under(Pat.bindings(p) @ bound, [body]);
    | Let(_)
    | ModuleExp(_) => assert(false)
    | Forall(p, body) =>
      go_pat(bound, p);
      under(Pat.bindings(p) @ bound, [body]);
    | Match(scrut, cases) => rules(bound, scrut, cases)
    | Module(items) =>
      List.fold(
        items,
        ~init=bound,
        ~f=(bound, item: Mod.t) => {
          let item = SugaredLet.desugar_item(item);
          ignore(
            TermBase.Mod.map_term(
              ~f_exp=f_exp(bound),
              ~f_typ=f_typ(bound),
              ~f_rul=f_rul(bound),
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
    /* A broken fact name can itself contain expressions. */
    | Theorem(_)
    | Asc(_) => ignore(cont(e))
    };
    e;
  }
  and go = (bound, e) =>
    ignore(
      map_term(
        ~f_exp=f_exp(bound),
        ~f_typ=f_typ(bound),
        ~f_rul=f_rul(bound),
        e,
      ),
    )
  and go_pat = (bound, p) =>
    ignore(
      Pat.map_term(
        ~f_exp=f_exp(bound),
        ~f_typ=f_typ(bound),
        ~f_rul=f_rul(bound),
        p,
      ),
    )
  and rules = (bound, scrut, cases) => {
    go(bound, scrut);
    List.iter(
      cases,
      ~f=((p, body)) => {
        go_pat(bound, p);
        go(Pat.bindings(p) @ bound, body);
      },
    );
  }
  /* The rules of a `case` can also stand in a hole. */
  and f_rul = (bound, cont, r: TermBase.Rul.t) =>
    switch (r.term) {
    | Rules(scrut, cases) =>
      rules(bound, scrut, cases);
      r;
    | Invalid(_)
    | MultiHole(_) => cont(r)
    }
  and go_typ = (bound, t) => ignore(f_typ(bound, Fn.id, t))
  and f_typ = (bound, _, t) =>
    Typ.map_values(
      ~rule=f_rul,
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

/* A read-only map_term visitor can return the node immediately. Run
   the saved continuations outside the calls that encountered them. */
let pending_lines = () => {
  let pending = ref([]);
  let visit = (continue, e: t) =>
    switch (Grammar.program_body(e)) {
    | None => continue(e)
    | Some(_) =>
      pending := [(() => ignore(continue(e): t)), ...pending^];
      e;
    };
  let rec finish = () =>
    switch (pending^) {
    | [] => ()
    | [next, ...rest] =>
      pending := rest;
      next();
      finish();
    };
  (visit, finish);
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
  let (visit, finish) = pending_lines();
  let drv = d => ignore(DrvGrammar.map_any_annotation(note, d));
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
    note(e.annotation);
    visit(continue, e);
  }
  and f_pat = (continue, p: Pat.t): Pat.t => {
    switch (p.term) {
    | Constructor(_, Some(Some(ty))) => typ(ty)
    | Qualified(_)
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
    | TypeParams(_)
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
    | Hyp(_)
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
        ~f_hyp=f,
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
        ~f_hyp=f,
        ~f_label=f,
        ~f_eq,
        ~f_any,
        ty,
      ),
    );
  exp(e);
  finish();
};

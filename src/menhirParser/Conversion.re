/* Parens exist in the menhir AST only as explicit ParenExp/ParenPat/
   ParenTyp nodes, and conversion neither invents nor drops them —
   MakeTerm parity depends on it (a bare tuple/sum/poly stays bare;
   f(a, b) has a bare arg tuple, f((a, b)) a parenthesized one). */

module IndicatedG =
  Language.Grammar.Factory({
    type t = bool;
    let default_value = () => false;
  });
module FilterAction = {
  open Language.FilterAction;
  let of_menhir_ast = (a: AST.filter_action): t => {
    switch (a) {
    | Eval => (Eval, All)
    | Pause => (Step, One)
    | Debug => (Step, All)
    | Hide => (Eval, One)
    };
  };

  let of_core = (a: t): AST.filter_action => {
    switch (a) {
    | (Eval, All) => Eval
    | (Step, One) => Pause
    | (Step, All) => Debug
    | (Eval, One) => Hide
    };
  };
};

module Operators = {
  open Language.Operators;

  let op_un_int_of_menhir_ast = (op: AST.op_un_int): op_un_num => {
    switch (op) {
    | Minus => Minus
    };
  };

  let op_un_bool_of_menhir_ast = (op: AST.op_un_bool): op_un_bool => {
    switch (op) {
    | Not => Not
    };
  };

  let op_un_of_menhir_ast = (op: AST.op_un): op_un => {
    switch (op) {
    | Int(i) => Int(op_un_int_of_menhir_ast(i))
    | Bool(b) => Bool(op_un_bool_of_menhir_ast(b))
    };
  };

  let of_core_op_bin = (op: op_bin): AST.bin_op => {
    switch (op) {
    | Nat(op_int)
    | SInt(op_int)
    | Int(op_int) =>
      IntOp(
        switch (op_int) {
        | Plus => Plus
        | Minus => Minus
        | Times => Times
        | Power => Power
        | Divide => Divide
        | LessThan => LessThan
        | LessThanOrEqual => LessThanOrEqual
        | GreaterThan => GreaterThan
        | GreaterThanOrEqual => GreaterThanOrEqual
        },
      )
    | Float(op_float) =>
      FloatOp(
        switch (op_float) {
        | Plus => Plus
        | Minus => Minus
        | Times => Times
        | Power => Power
        | Divide => Divide
        | LessThan => LessThan
        | LessThanOrEqual => LessThanOrEqual
        | GreaterThan => GreaterThan
        | GreaterThanOrEqual => GreaterThanOrEqual
        | Equals => Equals
        | NotEquals => NotEquals
        },
      )
    | Bool(op_bool) =>
      BoolOp(
        switch (op_bool) {
        | And => And
        | Or => Or
        },
      )
    | String(op_string) =>
      StringOp(
        switch (op_string) {
        | Concat => Concat
        },
      )
    | Poly(op_poly) =>
      PolyOp(
        switch (op_poly) {
        | Equals => Equals
        | NotEquals => NotEquals
        },
      )
    };
  };

  let of_core_op_un = (op: op_un): AST.op_un => {
    switch (op) {
    | Nat(i)
    | Float(i)
    | SInt(i)
    | Int(i) =>
      Int(
        switch (i) {
        | Minus => Minus
        },
      )
    | Bool(b) =>
      Bool(
        switch (b) {
        | Not => Not
        },
      )
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  let float_op_of_menhir_ast = (op: AST.op_bin_float): op_bin_float => {
    switch (op) {
    | Plus => Plus
    | Minus => Minus
    | Times => Times
    | Power => Power
    | Divide => Divide
    | LessThan => LessThan
    | LessThanOrEqual => LessThanOrEqual
    | GreaterThan => GreaterThan
    | GreaterThanOrEqual => GreaterThanOrEqual
    | Equals => Equals
    | NotEquals => NotEquals
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  let string_op_of_menhir_ast = (op: AST.op_bin_string): op_bin_string => {
    switch (op) {
    | Concat => Concat
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  let poly_op_of_menhir_ast = (op: AST.op_bin_poly): op_bin_poly => {
    switch (op) {
    | Equals => Equals
    | NotEquals => NotEquals
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  let bool_op_of_menhir_ast = (op: AST.op_bin_bool): op_bin_bool => {
    switch (op) {
    | And => And
    | Or => Or
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  let int_op_of_menhir_ast = (op: AST.op_bin_int): op_bin_num => {
    switch (op) {
    | Plus => Plus
    | Minus => Minus
    | Times => Times
    | Power => Power
    | Divide => Divide
    | LessThan => LessThan
    | LessThanOrEqual => LessThanOrEqual
    | GreaterThan => GreaterThan
    | GreaterThanOrEqual => GreaterThanOrEqual
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  let of_menhir_ast = (op: AST.bin_op): op_bin => {
    switch (op) {
    | IntOp(op_int) => Int(int_op_of_menhir_ast(op_int))
    | FloatOp(op_float) => Float(float_op_of_menhir_ast(op_float))
    | BoolOp(op_bool) => Bool(bool_op_of_menhir_ast(op_bool))
    | StringOp(op_string) => String(string_op_of_menhir_ast(op_string))
    | PolyOp(op_poly) => Poly(poly_op_of_menhir_ast(op_poly))
    };
  };
};

/* Concave grout (the `⧖` operator-hole marker). Menhir parses a chain
   `a ⧖ b ⧖ c` left-nested; the term has ONE flat MultiHole (MakeTerm
   parity: `1 ⧖ 2 ⧖ 3` zips to a single hole), so conversion flattens
   the chain, and a MultiHole whose items are all of one sort prints
   back as a chain. Mixed-sort MultiHoles have no textual spelling, so
   converting one raises. One helper per direction, shared by every
   sort. */
module BinHoleChain = {
  /* left-nested AST chain -> its converted operands, in order */
  let flatten =
      (
        ~split: 'ast => option(('ast, 'ast)),
        ~conv: 'ast => 'term,
        ast: 'ast,
      )
      : list('term) => {
    let rec go = (ast, acc) =>
      switch (split(ast)) {
      | Some((l, r)) => go(l, [conv(r), ...acc])
      | None => [conv(ast), ...acc]
      };
    go(ast, []);
  };

  /* An item of one sort, for [project] below */
  let exp_item:
    Language.Grammar.any_t('a) => option(Language.Grammar.exp_t('a)) =
    fun
    | Exp(e) => Some(e)
    | Pat(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Drv(_)
    | Mod(_)
    | Sig(_)
    | Hyp(_)
    | MPat(_)
    | Label(_)
    | Any(_) => None;
  let pat_item:
    Language.Grammar.any_t('a) => option(Language.Grammar.pat_t('a)) =
    fun
    | Pat(p) => Some(p)
    | Exp(_)
    | Typ(_)
    | TPat(_)
    | Rul(_)
    | Drv(_)
    | Mod(_)
    | Sig(_)
    | Hyp(_)
    | MPat(_)
    | Label(_)
    | Any(_) => None;
  let tpat_item:
    Language.Grammar.any_t('a) => option(Language.Grammar.tpat_t('a)) =
    fun
    | TPat(t) => Some(t)
    | Exp(_)
    | Pat(_)
    | Typ(_)
    | Rul(_)
    | Drv(_)
    | Mod(_)
    | Sig(_)
    | Hyp(_)
    | MPat(_)
    | Label(_)
    | Any(_) => None;
  let typ_item:
    Language.Grammar.any_t('a) => option(Language.Grammar.typ_t('a)) =
    fun
    | Typ(t) => Some(t)
    | Exp(_)
    | Pat(_)
    | TPat(_)
    | Rul(_)
    | Drv(_)
    | Mod(_)
    | Sig(_)
    | Hyp(_)
    | MPat(_)
    | Label(_)
    | Any(_) => None;

  /* MultiHole items, all of the sort [project] accepts -> left-nested
     AST chain; None if they aren't at least two items of that sort */
  let of_items =
      (
        ~project: Language.Grammar.any_t('a) => option('term),
        ~conv: 'term => 'ast,
        ~mk: ('ast, 'ast) => 'ast,
        items: list(Language.Grammar.any_t('a)),
      )
      : option('ast) =>
    switch (Option.all(List.map(~f=project, items))) {
    | Some([x1, x2, ...rest]) =>
      Some(
        List.fold_left(
          ~f=(acc, x) => mk(acc, conv(x)),
          ~init=mk(conv(x1), conv(x2)),
          rest,
        ),
      )
    | None
    | Some([])
    | Some([_]) => None
    };

  let unsupported = () => raise(Failure("MultiHole not supported"));
};

/* Error wrappers don't print. When a replacement takes their place,
   keep an indication on any wrapper or on the expression itself. */
let rec unmarked = (e: IndicatedG.exp): IndicatedG.exp =>
  switch (e.term) {
  | Language.Grammar.DynamicErrorHole(inner, _) =>
    unmarked({
      ...inner,
      annotation: e.annotation || inner.annotation,
    })
  /* Any other form prints. */
  | _ => e
  };

module rec Exp: {
  let of_menhir_ast: AST.exp => IndicatedG.exp;
  let of_core: IndicatedG.exp => AST.exp;
  let get_indicated_ids:
    IndicatedG.exp => (Language.Exp.t, list(Language.Id.t));
} = {
  open IndicatedG.Exp;
  /* A prefix and its continuation are siblings in the editor, even
     though Menhir gives us the latter as the former's last operand. */
  let body_of_ast = (e: AST.exp) =>
    switch (e) {
    | Let(_, _, body)
    | Theorem(_, _, body)
    | TyAlias(_, _, body)
    | Use(_, body)
    | ModuleExp(_, _, body)
    | Filter(_, _, body)
    | Seq(_, body) => Some(body)
    | ParenExp(_)
    | Atom(_)
    | Var(_)
    | LivelitName(_)
    | Constructor(_)
    | ListExp(_)
    | TupleExp(_)
    | BinExp(_)
    | UnOp(_)
    | Fun(_)
    | ForallExp(_)
    | CaseExp(_)
    | Label(_)
    | ExplicitNonlabel
    | TupLabel(_)
    | Dot(_)
    | ApExp(_)
    | PipelineExp(_)
    | FixF(_)
    | Asc(_)
    | EmptyHole
    | BinHole(_)
    | BuiltinFun(_)
    | Undefined
    | Test(_)
    | HintedTest(_)
    | Deferral
    | TypFun(_)
    | Cons(_)
    | ListConcat(_)
    | If(_)
    | InvalidExp(_)
    | TypAp(_)
    | DynamicErrorHole(_)
    | IndicationExp(_)
    | TupleExtension(_)
    | Module(_) => None
    };
  let rec of_menhir_ast = (exp: AST.exp): IndicatedG.exp =>
    Language.Grammar.map_program(
      ~body_of=body_of_ast,
      of_menhir_ast_node,
      exp,
    )
  and of_menhir_ast_node = (map_body, exp: AST.exp): IndicatedG.exp => {
    switch (exp) {
    | InvalidExp(s) => invalid(s)
    | Atom(c) => basic(c)
    | Var(x) => var(x)
    /* Grammar stores the name caret-less (MakeTerm parity) */
    | LivelitName(l) =>
      livelit_name(String.sub(l, ~pos=1, ~len=String.length(l) - 1))
    | Constructor(x, ty) =>
      constructor(x, Option.map(~f=Option.map(~f=Typ.of_menhir_ast), ty))
    /* An application places its own (see ApExp) */
    | Deferral => deferral(OutsideAp)
    | ListExp(l) =>
      list_lit(
        ~ty=IndicatedG.Typ.unknown(SynSwitch),
        List.map(~f=of_menhir_ast, l),
      )
    | ParenExp(e) => parens(of_menhir_ast(e))
    | TupleExp([]) => tuple([])
    /* singleton labeled tuple `(a=1,)` stays a tuple */
    | TupleExp([TupLabel(_) as tl]) =>
      tuple_entries([entry_of_menhir_ast(tl)])
    | TupleExp([e]) => of_menhir_ast(e)
    | TupleExp(e) => tuple_entries(List.map(~f=entry_of_menhir_ast, e))
    | TupleExtension(e1, e2) =>
      tuple_extension(of_menhir_ast(e1), of_menhir_ast(e2))
    | Label(s) => label_lit(s)
    /* a lone `_` is a deferral, as MakeTerm reads it */
    | ExplicitNonlabel => deferral(OutsideAp)
    | TupLabel(_) as tl => tuple_entries([entry_of_menhir_ast(tl)])
    | Dot(e1, e2) => dot(of_menhir_ast(e1), label_of_menhir_ast(e2))
    | Let(p, e1, e2) =>
      let_(Pat.of_menhir_ast(p), of_menhir_ast(e1), map_body(e2))
    | Theorem(p, e1, e2) =>
      theorem(Hyp.of_menhir_ast(p), of_menhir_ast(e1), map_body(e2))
    | ForallExp(p, e) => forall(Pat.of_menhir_ast(p), of_menhir_ast(e))
    | FixF(p, e) => fix_f(Pat.of_menhir_ast(p), of_menhir_ast(e), None)
    | TypFun(t, e) =>
      typ_fun(TPat.of_menhir_ast(t), of_menhir_ast(e), None)
    | Undefined => undefined()
    | TyAlias(tp, ty, e) =>
      ty_alias(TPat.of_menhir_ast(tp), Typ.of_menhir_ast(ty), map_body(e))
    | Use(t, e) => use(Typ.of_menhir_ast(t), map_body(e))
    | BuiltinFun(s) => builtin_fun(s)
    | Fun(p, e, name_opt) =>
      switch (name_opt) {
      | Some(name_str) =>
        fn(Pat.of_menhir_ast(p), of_menhir_ast(e), None, Some(name_str))
      | None => fn(Pat.of_menhir_ast(p), of_menhir_ast(e), None, None)
      }
    | PipelineExp(e1, e2) =>
      /* e1 |> e2 reads as applying e2 to e1 (MakeTerm: Ap(Reverse, r, l)) */
      ap(Language.Operators.Reverse, of_menhir_ast(e2), of_menhir_ast(e1))
    | ApExp(e1, args) =>
      /* As MakeTerm reads it: a `_` argument, labeled or not, makes the
         application partial, and each such `_` is an InAp deferral. An error
         mark around it doesn't print. */
      let f = of_menhir_ast(e1);
      let arg = of_menhir_ast(args);
      let deferral_annotation = (e: IndicatedG.exp) => {
        let bare = unmarked(e);
        switch (bare.term) {
        | Language.Grammar.Deferral(_) => Some(bare.annotation)
        | DynamicErrorHole(_)
        | Tuple(_)
        | EmptyHole
        | Invalid(_)
        | MultiHole(_)
        | DeferredAp(_)
        | Undefined
        | Var(_)
        | Let(_)
        | Theorem(_)
        | Forall(_)
        | FixF(_)
        | TyAlias(_)
        | TypAp(_)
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
        | TupleExtension(_)
        | Match(_)
        | Dot(_)
        | LivelitName(_)
        | Fun(_)
        | TypFun(_)
        | Use(_)
        | BuiltinFun(_)
        | Parens(_)
        | Projector(_)
        | Asc(_)
        | Atom(_)
        | DrvQuote(_)
        | LabelLit(_)
        | ListLit(_)
        | Constructor(_)
        | Ap(_)
        | Module(_)
        | ModuleExp(_) => None
        };
      };
      let in_ap = (e: IndicatedG.exp) =>
        switch (deferral_annotation(e)) {
        | Some(ann) => deferral(~ann, InAp)
        | None => e
        };
      let entry_is_deferral = (
        fun
        | Language.Grammar.Labeled(_, _, e)
        | Unlabeled(e) => Option.is_some(deferral_annotation(e))
      );
      let entry_in_ap = (
        fun
        | Language.Grammar.Labeled(eq, l, e) =>
          Language.Grammar.Labeled(eq, l, in_ap(e))
        | Unlabeled(e) => Unlabeled(in_ap(e))
      );
      let bare = unmarked(arg);
      switch (bare.term) {
      | Language.Grammar.Deferral(_) => deferred_ap(f, [in_ap(bare)])
      /* The tuple disappears, so the application carries its indication. */
      | Tuple(entries) when List.exists(entries, ~f=entry_is_deferral) => {
          term: DeferredAp(f, List.map(entries, ~f=entry_in_ap)),
          annotation: bare.annotation,
        }
      | Tuple(_)
      | EmptyHole
      | Invalid(_)
      | MultiHole(_)
      | DynamicErrorHole(_)
      | DeferredAp(_)
      | Undefined
      | Var(_)
      | Let(_)
      | Theorem(_)
      | Forall(_)
      | FixF(_)
      | TyAlias(_)
      | TypAp(_)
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
      | TupleExtension(_)
      | Match(_)
      | Dot(_)
      | LivelitName(_)
      | Fun(_)
      | TypFun(_)
      | Use(_)
      | BuiltinFun(_)
      | Parens(_)
      | Projector(_)
      | Asc(_)
      | Atom(_)
      | DrvQuote(_)
      | LabelLit(_)
      | ListLit(_)
      | Constructor(_)
      | Ap(_)
      | Module(_)
      | ModuleExp(_) => ap(Language.Operators.Forward, f, arg)
      };
    | BinExp(e1, op, e2) =>
      bin_op(
        Operators.of_menhir_ast(op),
        of_menhir_ast(e1),
        of_menhir_ast(e2),
      )

    | If(e1, e2, e3) =>
      if_(of_menhir_ast(e1), of_menhir_ast(e2), of_menhir_ast(e3))
    | CaseExp(e, l) =>
      let d_scrut = of_menhir_ast(e);
      let d_rules =
        List.map(
          ~f=((pat, exp)) => (Pat.of_menhir_ast(pat), of_menhir_ast(exp)),
          l,
        );
      match(d_scrut, d_rules);
    | Asc(e, t) => asc(of_menhir_ast(e), Typ.of_menhir_ast(t))
    | EmptyHole => empty_hole()
    | BinHole(_) => bin_hole_items(exp) |> multi_hole
    | Seq(e1, e2) => seq(of_menhir_ast(e1), map_body(e2))
    | Test(e) => test(of_menhir_ast(e))
    | HintedTest(e, hint) =>
      hinted_test(of_menhir_ast(e), of_menhir_ast(hint))
    | Cons(e1, e2) =>
      cons(
        ~ty=IndicatedG.Typ.unknown(SynSwitch),
        of_menhir_ast(e1),
        of_menhir_ast(e2),
      )
    | ListConcat(e1, e2) =>
      list_concat(
        ~ty=IndicatedG.Typ.unknown(SynSwitch),
        of_menhir_ast(e1),
        of_menhir_ast(e2),
      )
    | Filter(a, cond, body) =>
      let dcond = of_menhir_ast(cond);
      let dbody = map_body(body);
      let act = FilterAction.of_menhir_ast(a);
      filter(
        Filter({
          pat: dcond,
          act,
        }),
        dbody,
      );
    | TypAp(e, ty) => typ_ap(of_menhir_ast(e), Typ.of_menhir_ast(ty))
    | UnOp(op, e) =>
      un_op(Operators.op_un_of_menhir_ast(op), of_menhir_ast(e))
    | DynamicErrorHole(e, s) =>
      dynamic_error_hole(
        of_menhir_ast(e),
        Language.InvalidOperationError.t_of_sexp(Sexplib.Sexp.of_string(s)),
      )
    | IndicationExp(e) => {
        annotation: true,
        term: of_menhir_ast(e).term,
      }
    | Module(items) => module_(List.map(~f=ModItem.of_menhir_ast, items))
    | ModuleExp(mp, e1, e2) =>
      module_exp(MPat.of_menhir_ast(mp), of_menhir_ast(e1), map_body(e2))
    };
  }
  and entry_of_menhir_ast =
      (exp: AST.exp): Language.Grammar.tuple_entry(bool, IndicatedG.exp) =>
    switch (exp) {
    /* an indicated labeled entry is indicated at its = */
    | IndicationExp(inner) =>
      switch (entry_of_menhir_ast(inner)) {
      | Labeled(_, l, v) => Labeled(true, l, v)
      | Unlabeled(v) =>
        Unlabeled({
          ...v,
          annotation: true,
        })
      }
    | TupLabel(l, e) => labeled'(label_of_menhir_ast(l), of_menhir_ast(e))
    | ParenExp(_)
    | Atom(_)
    | Var(_)
    | LivelitName(_)
    | Constructor(_)
    | ListExp(_)
    | TupleExp(_)
    | BinExp(_)
    | UnOp(_)
    | Let(_)
    | Theorem(_)
    | Fun(_)
    | ForallExp(_)
    | CaseExp(_)
    | Label(_)
    | ExplicitNonlabel
    | Dot(_)
    | ApExp(_)
    | PipelineExp(_)
    | FixF(_)
    | Asc(_)
    | EmptyHole
    | BinHole(_)
    | Filter(_)
    | BuiltinFun(_)
    | Undefined
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | Deferral
    | TypFun(_)
    | Cons(_)
    | ListConcat(_)
    | If(_)
    | InvalidExp(_)
    | TypAp(_)
    | DynamicErrorHole(_)
    | TyAlias(_)
    | Use(_)
    | TupleExtension(_)
    | Module(_)
    | ModuleExp(_) => Unlabeled(of_menhir_ast(exp))
    }
  /* The operands of a hole chain `a ⧖ b ⧖ c`, in order */
  and bin_hole_items = (exp: AST.exp): list(Language.Grammar.any_t(bool)) =>
    BinHoleChain.flatten(
      ~split=
        fun
        | AST.BinHole(l, r) => Some((l, r))
        | _ => None,
      ~conv=e => Language.Grammar.Exp(of_menhir_ast(e)),
      exp,
    )
  /* As MakeTerm reads the token in label position */
  and label_of_menhir_ast =
      (~error=?, exp: AST.exp): Language.Grammar.label_t(bool) =>
    switch (exp) {
    | Var(s)
    | Label(s)
    | Constructor(s, None) => IndicatedG.Label.label(s)
    | EmptyHole => IndicatedG.Label.empty_hole()
    /* A lone entry stands for itself. A TupLabel still converts to a tuple. */
    | TupleExp([e]) => label_of_menhir_ast(~error?, e)
    | IndicationExp(l) =>
      let label = label_of_menhir_ast(~error?, l);
      switch (label.term) {
      /* An indication inside an ill-sorted mark stays on its contents. */
      | MultiHole(_) when Option.is_some(error) => label
      | Label(_)
      | EmptyHole
      | MultiHole(_)
      | ExplicitNonlabel
      | Invalid(_) => {
          ...label,
          annotation: true,
        }
      };
    | DynamicErrorHole(inner, _) =>
      label_of_menhir_ast(~error=Option.value(error, ~default=exp), inner)
    /* Only a name or a hole can carry an error mark. Keep every other
       marked form whole, converting the outermost mark just once. */
    | _ when Option.is_some(error) =>
      IndicatedG.Label.multi_hole([
        Exp(of_menhir_ast(Option.value_exn(error))),
      ])
    | ExplicitNonlabel
    | Deferral => IndicatedG.Label.explicit_non_label()
    | InvalidExp(s)
    | LivelitName(s) => IndicatedG.Label.invalid(s)
    /* a literal is one token, which MakeTerm keeps as an invalid label */
    | Atom(c) => IndicatedG.Label.invalid(Language.Atom.to_literal(c))
    | Undefined => IndicatedG.Label.invalid(Language.Token.undefined)
    | TupleExp([]) => IndicatedG.Label.invalid("()")
    | ListExp([]) => IndicatedG.Label.invalid("[]")
    | Module([]) => IndicatedG.Label.invalid("{}")
    | ParenExp(_)
    | Constructor(_, Some(_))
    | ListExp(_)
    | TupleExp(_)
    | BinExp(_)
    | UnOp(_)
    | Let(_)
    | Theorem(_)
    | Fun(_)
    | ForallExp(_)
    | CaseExp(_)
    | TupLabel(_)
    | Dot(_)
    | ApExp(_)
    | PipelineExp(_)
    | FixF(_)
    | Asc(_)
    | Filter(_)
    | BuiltinFun(_)
    | Seq(_)
    | Test(_)
    | HintedTest(_)
    | TypFun(_)
    | Cons(_)
    | ListConcat(_)
    | If(_)
    | TypAp(_)
    | TyAlias(_)
    | Use(_)
    | TupleExtension(_)
    | Module(_)
    | ModuleExp(_) => IndicatedG.Label.multi_hole([Exp(of_menhir_ast(exp))])
    /* several terms, as MakeTerm keeps them: one item each */
    | BinHole(_) => IndicatedG.Label.multi_hole(bin_hole_items(exp))
    };

  let rec of_core = (exp: IndicatedG.exp): AST.exp =>
    Language.Grammar.map_program(
      ~body_of=Language.Grammar.program_body,
      of_core_node,
      exp,
    )
  and of_core_node = (map_body, exp: IndicatedG.exp): AST.exp => {
    switch (exp.term) {
    /* Keep the payload: the printer emits it verbatim, and shrinking converts
       through here via `~rev`. */
    | Invalid(s) => InvalidExp(s)
    | Atom(c) => Atom(c)
    | Var(x) => Var(x)
    | LivelitName(s) => LivelitName("^" ++ s)
    | Deferral(InAp | InApNth(_)) => Deferral
    | ListLit((l, _)) => ListExp(List.map(~f=of_core, l))
    | Tuple(l) => TupleExp(List.map(~f=entry_of_core, l))
    | TupleExtension(e1, e2) => TupleExtension(of_core(e1), of_core(e2))
    | Let(p, e1, e2) => Let(Pat.of_core(p), of_core(e1), map_body(e2))
    | Theorem(h, e1, e2) =>
      Theorem(Hyp.of_core(h), of_core(e1), map_body(e2))
    | Forall(p, e) => ForallExp(Pat.of_core(p), Exp.of_core(e))
    | FixF(p, e, _) => FixF(Pat.of_core(p), of_core(e))
    | TypFun(tp, e, _) => TypFun(TPat.of_core(tp), of_core(e))
    | Undefined => Undefined
    | TyAlias(tp, ty, e) =>
      TyAlias(TPat.of_core(tp), Typ.of_core(ty), map_body(e))
    | Use(ty, e) => Use(Typ.of_core(ty), map_body(e))
    | BuiltinFun(s) => BuiltinFun(s)
    | Ap(Forward, e1, e2) => ApExp(of_core(e1), of_core(e2))
    | BinOp(op, e1, e2) =>
      BinExp(of_core(e1), Operators.of_core_op_bin(op), of_core(e2))
    | If(e1, e2, e3) => If(of_core(e1), of_core(e2), of_core(e3))
    | Match(e, l) =>
      CaseExp(
        of_core(e),
        List.map(~f=((p, e)) => (Pat.of_core(p), of_core(e)), l),
      )
    | Asc(e, t) => Asc(of_core(e), Typ.of_core(t))
    | EmptyHole => EmptyHole
    | Seq(e1, e2) => Seq(of_core(e1), map_body(e2))
    | Test(e) => Test(of_core(e))
    | HintedTest(e, hint) => HintedTest(of_core(e), of_core(hint))
    | Cons(e1, e2, _) => Cons(of_core(e1), of_core(e2))
    | ListConcat(e1, e2, _) => ListConcat(of_core(e1), of_core(e2))
    | Filter(Filter({ pat, act }), body) =>
      Filter(FilterAction.of_core(act), of_core(pat), map_body(body))
    | TypAp(e, ty) => TypAp(of_core(e), Typ.of_core(ty))
    | UnOp(op, e) => UnOp(Operators.of_core_op_un(op), of_core(e))
    | DynamicErrorHole(e, s) =>
      DynamicErrorHole(
        of_core(e),
        Sexplib.Sexp.to_string(Language.InvalidOperationError.sexp_of_t(s)),
      )
    | Deferral(_) => Deferral
    | Filter(Residue(_), _) => raise(Failure("Residue not supported"))
    | MultiHole([Exp(e)]) => of_core(e) // unwrap single exp multi-holes. just used for label parse failure
    | MultiHole(es) =>
      BinHoleChain.of_items(
        ~project=BinHoleChain.exp_item,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHole(l, r),
        es,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    | Closure(_) => raise(Failure("Closure not supported"))
    | Parens(e) => ParenExp(of_core(e))
    | Constructor(s, typ) =>
      Constructor(s, Option.map(~f=Option.map(~f=Typ.of_core), typ))
    /* `f(_)` as the parser reads it, with its argument bare. */
    | DeferredAp(e, [Unlabeled(arg)]) => ApExp(of_core(e), of_core(arg))
    | DeferredAp(e, es) =>
      ApExp(of_core(e), TupleExp(List.map(~f=entry_of_core, es)))
    | Fun(p, e, _, name_opt) => Fun(Pat.of_core(p), of_core(e), name_opt)
    | LabelLit(s) => Label(s)
    | Dot(e, l) => Dot(of_core(e), label_of_core(l))
    | Ap(Reverse, f, arg) => PipelineExp(of_core(arg), of_core(f))
    /* The menhir parser grammar has no syntax for derivation terms, so
       converting core DrvQuote values back to the menhir AST is not
       meaningful. */
    | DrvQuote(_) => raise(Failure("DrvQuote not supported"))
    | Projector(_, e) => of_core(e)
    | Module(items) => Module(List.map(~f=ModItem.of_core, items))
    | ModuleExp(mp, def, body) =>
      ModuleExp(MPat.of_core(mp), of_core(def), map_body(body))
    };
  }
  and entry_of_core =
      (entry: Language.Grammar.tuple_entry(bool, IndicatedG.exp)): AST.exp =>
    switch (entry) {
    | Labeled(_, l, e) => TupLabel(label_of_core(l), of_core(e))
    | Unlabeled(e) => of_core(e)
    }
  and label_of_core = (l: Language.Grammar.label_t(bool)): AST.exp =>
    switch (l.term) {
    | Label(s) => Label(s)
    | ExplicitNonlabel => ExplicitNonlabel
    | EmptyHole => EmptyHole
    | Invalid(s) => InvalidExp(s)
    | MultiHole([Exp(e)]) => of_core(e)
    /* several terms where a label belongs print back as a chain; terms of
       another sort have no spelling here, as elsewhere (BinHoleChain) */
    | MultiHole(es) =>
      BinHoleChain.of_items(
        ~project=BinHoleChain.exp_item,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHole(l, r),
        es,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    };

  let get_indicated_ids =
      (indicated_exp: IndicatedG.exp): (Language.Exp.t, list(Language.Id.t)) => {
    open Language;
    // mutable array to gather indicated IDs when generating expressions
    let indicated_ids = Dynarray.create();
    let e =
      Grammar.map_exp_annotation(
        (indicated): IdTagged.IdTag.t => {
          let id = Id.mk();
          if (indicated) {
            Dynarray.add_last(indicated_ids, id);
          };
          IdTagged.IdTag.mk_internal([id]);
        },
        indicated_exp,
      );
    let e =
      Exp.map_term(
        ~f_mod=
          (cont, item) => {
            let item = cont(item);
            switch (item.term) {
            | ModExp(e) => Mod.of_exp(e)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_)
            | ModLet(_)
            | ModRenamed(_)
            | ModType(_)
            | ModuleMod(_)
            | ModVal(_) => item
            };
          },
        e,
      );
    let ids = Dynarray.to_list(indicated_ids);
    (e, ids);
  };
}
and Typ: {
  let of_menhir_ast: AST.typ => IndicatedG.typ;
  let of_core: IndicatedG.typ => AST.typ;
} = {
  open IndicatedG.Typ;
  let rec of_menhir_ast = (typ: AST.typ): IndicatedG.typ => {
    switch (typ) {
    | InvalidTyp(s) => unknown(Hole(Invalid(s)))
    | IntType => int()
    | SIntType => sint()
    | FloatType => float()
    | BoolType => bool()
    | StringType => string()
    | NatType => nat()
    | VoidType => sum([])
    | UnknownType(p) =>
      switch (p) {
      | Internal => unknown(Internal)
      | EmptyHole => unknown(Hole(EmptyHole))
      }
    /* The lexer gives derivation type names the same token as any
       other capitalized name. Read them as MakeTerm does. */
    | TypVar(s) =>
      switch (Language.BaseAtom.typ_term_of(s)) {
      | Some(term) =>
        Language.Grammar.map_typ_annotation(
          _ => false,
          Language.Typ.temp(term),
        )
      | None => var(s)
      }
    | ParenTyp(t) => parens(of_menhir_ast(t))
    | TupleType([]) => prod([])
    | TupleType([TupLabelType(_) as tl]) =>
      prod_entries([entry_of_menhir_ast(tl)])
    | TupleType([t]) => of_menhir_ast(t)
    | TupleType(ts) => prod_entries(List.map(~f=entry_of_menhir_ast, ts))
    | LabelType(s) => label(s)
    /* a lone `_` is an invalid type, as MakeTerm reads it */
    | ExplicitNonlabelType => unknown(Hole(Invalid("_")))
    | TupLabelType(_) => prod_entries([entry_of_menhir_ast(typ)])
    | ArrayType(t) => list(of_menhir_ast(t))
    | ArrowType(t1, t2) => arrow(of_menhir_ast(t1), of_menhir_ast(t2))
    | PathLiteral(a) =>
      Language.Grammar.typ({
        term: Path(Literal(a)),
        annotation: false,
      })
    | PathInst(p, t) =>
      Language.Grammar.typ({
        term: Path(Instantiate(of_menhir_ast(p), of_menhir_ast(t))),
        annotation: false,
      })
    | PathAsc(p, t) =>
      parens(
        Language.Grammar.typ({
          term: Path(Narrow(of_menhir_ast(p), of_menhir_ast(t))),
          annotation: false,
        }),
      )
    | TypParamAp(t1, t2) =>
      typ_param_ap(of_menhir_ast(t1), typ_args(~slot=param_slot, t2))
    | TypTuple(_) => typ_args(~slot=of_menhir_ast, typ)
    | BinHoleTyp(_) => unknown(Hole(MultiHole(bin_hole_items(typ))))
    | ModuleProjection(t1, t2) =>
      Language.Grammar.typ({
        term:
          Path(
            Select(of_menhir_ast(t1), TypeStep, label_of_menhir_ast(t2)),
          ),
        annotation: false,
      })
    | ProdProjection(t1, t2) =>
      prod_projection(of_menhir_ast(t1), label_of_menhir_ast(t2))
    | ProdExtension(t1, t2) =>
      prod_extension(of_menhir_ast(t1), of_menhir_ast(t2))
    | SumTyp(sumterms) =>
      open Language;
      let converted_terms: list(ConstructorMap.variant(IndicatedG.typ)) =
        List.map(
          ~f=
            (sumterm: AST.sumterm): ConstructorMap.variant(IndicatedG.typ) =>
              switch (sumterm) {
              | Variant(name, typ) =>
                Variant(
                  name,
                  ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
                  Option.map(~f=of_menhir_ast, typ),
                )
              | BadEntry(typ) => BadEntry(of_menhir_ast(typ))
              },
          sumterms,
        );
      sum(converted_terms);
    | PolyType(tp, t) => poly(TPat.of_menhir_ast(tp), of_menhir_ast(t))
    | TypAbsType(tp, t) =>
      typ_abs(TPat.of_menhir_ast(tp), of_menhir_ast(t))
    | RecType(tp, t) => rec_(TPat.of_menhir_ast(tp), of_menhir_ast(t))
    | Sig(items) =>
      Language.Grammar.typ({
        annotation: false,
        term: Sig(Open(List.map(~f=SigItem.of_menhir_ast, items))),
      })
    | IndicationTyp(t) =>
      Language.Grammar.typ({
        annotation: true,
        term: Language.Grammar.written(of_menhir_ast(t)).term,
      })
    };
  }
  /* The arguments of an application, each a type of its own: a labeled one is
     a tuple of one label, as MakeTerm reads it. */
  and typ_args = (~slot: AST.typ => IndicatedG.typ, args: AST.typ) =>
    switch (args) {
    | TypTuple(ts) => typ_tuple(List.map(~f=slot, ts))
    /* Only a `TypTuple` groups arguments; any other type is one by itself. */
    | t => slot(t)
    }
  /* An argument of `T(…)`, which a bare `_` defers. An error mark around it
     doesn't print. */
  and param_slot = (arg: AST.typ): IndicatedG.typ =>
    switch (arg) {
    | ExplicitNonlabelType => deferral()
    | TupleType([t]) => param_slot(t)
    | IndicationTyp(t) =>
      Language.Grammar.typ({
        ...Language.Grammar.written(param_slot(t)),
        annotation: true,
      })
    /* Parentheses, unlike indications, end the slot. */
    | t => of_menhir_ast(t)
    }
  and entry_of_menhir_ast =
      (typ: AST.typ): Language.Grammar.tuple_entry(bool, IndicatedG.typ) =>
    switch (typ) {
    /* an indicated labeled entry is indicated at its = */
    | IndicationTyp(inner) =>
      switch (entry_of_menhir_ast(inner)) {
      | Labeled(_, l, v) => Labeled(true, l, v)
      | Unlabeled(v) =>
        Unlabeled(
          Language.Grammar.typ({
            ...Language.Grammar.written(v),
            annotation: true,
          }),
        )
      }
    | TupLabelType(l, t) =>
      labeled'(label_of_menhir_ast(l), of_menhir_ast(t))
    | ParenTyp(_)
    | IntType
    | SIntType
    | StringType
    | FloatType
    | BoolType
    | NatType
    | VoidType
    | SumTyp(_)
    | UnknownType(_)
    | TupleType(_)
    | ArrayType(_)
    | ArrowType(_)
    | BinHoleTyp(_)
    | TypVar(_)
    | InvalidTyp(_)
    | PathLiteral(_)
    | PathAsc(_)
    | PathInst(_)
    | TypParamAp(_)
    | TypTuple(_)
    | PolyType(_)
    | TypAbsType(_)
    | RecType(_)
    | LabelType(_)
    | ExplicitNonlabelType
    | ModuleProjection(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => Unlabeled(of_menhir_ast(typ))
    }
  /* The operands of a hole chain `a ⧖ b ⧖ c`, in order */
  and bin_hole_items = (typ: AST.typ): list(Language.Grammar.any_t(bool)) =>
    BinHoleChain.flatten(
      ~split=
        fun
        | AST.BinHoleTyp(l, r) => Some((l, r))
        | _ => None,
      ~conv=t => Language.Grammar.Typ(of_menhir_ast(t)),
      typ,
    )
  /* As MakeTerm reads the token in label position */
  and label_of_menhir_ast = (typ: AST.typ): Language.Grammar.label_t(bool) =>
    switch (typ) {
    | LabelType(s) => IndicatedG.Label.label(s)
    | TypVar(_)
    | IntType
    | SIntType
    | StringType
    | FloatType
    | BoolType
    | NatType
    | VoidType =>
      IndicatedG.Label.label(Option.value_exn(AST.name_of_typ(typ)))
    | ExplicitNonlabelType => IndicatedG.Label.explicit_non_label()
    | UnknownType(EmptyHole) => IndicatedG.Label.empty_hole()
    | InvalidTyp(s) => IndicatedG.Label.invalid(s)
    | TupleType([]) => IndicatedG.Label.invalid("()")
    | Sig([]) => IndicatedG.Label.invalid("{}")
    /* As for expression labels, a lone labeled entry stays a product. */
    | TupleType([t]) => label_of_menhir_ast(t)
    | IndicationTyp(l) => {
        ...label_of_menhir_ast(l),
        annotation: true,
      }
    | ParenTyp(_)
    | SumTyp(_)
    | UnknownType(Internal)
    | TupleType(_)
    | ArrayType(_)
    | ArrowType(_)
    | PathLiteral(_)
    | PathAsc(_)
    | PathInst(_)
    | TypParamAp(_)
    | TypTuple(_)
    | PolyType(_)
    | TypAbsType(_)
    | RecType(_)
    | TupLabelType(_)
    | ModuleProjection(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) => IndicatedG.Label.multi_hole([Typ(of_menhir_ast(typ))])
    /* several terms, as MakeTerm keeps them: one item each */
    | BinHoleTyp(_) => IndicatedG.Label.multi_hole(bin_hole_items(typ))
    };

  let rec of_core = (typ: IndicatedG.typ): AST.typ => {
    switch (Language.Grammar.written(typ).term) {
    | Path(Literal(a)) => PathLiteral(a)
    /* Neither is written. */
    | Path(Hidden({ name, _ })) => TypVar(Language.TyVar.written(name))
    | Path(This) => raise(Failure("no type is written so"))
    | Path(Instantiate(p, t)) => PathInst(of_core(p), of_core(t))
    /* PathAsc supplies its own parentheses. Keep any further grouping. */
    | Path(Narrow(p, t)) => PathAsc(of_core(p), of_core(t))
    | Atom(Int) => IntType
    | Atom(SInt) => SIntType
    | Atom(Float) => FloatType
    | Atom(String) => StringType
    | Atom(Bool) => BoolType
    | Atom(Nat) => NatType
    | Deferral => ExplicitNonlabelType
    | Var(x) => TypVar(Language.TyVar.written(x))
    /* The syntax has no form for it: it reads as in the signature. */
    | TypeMember({ root: ValueRoot(root) | TypeRoot(root), _ }) =>
      AST.TypVar(root)
    | Prod(ts) => TupleType(List.map(~f=entry_of_core, ts))
    | List(t) => ArrayType(of_core(t))
    | Arrow(t1, t2) => ArrowType(of_core(t1), of_core(t2))
    | Path(Call(t1, t2))
    | TypParamAp(t1, t2) => TypParamAp(of_core(t1), of_core(t2))
    /* `TypTuple` is the multi-argument bundle in a type-level
       application like `Either(a, b)`; round-trip it as the matching
       Menhir AST node. */
    | TypTuple(ts) => TypTuple(List.map(~f=of_core, ts))
    | Unknown(Hole(MultiHole(ts))) =>
      BinHoleChain.of_items(
        ~project=BinHoleChain.typ_item,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHoleTyp(l, r),
        ts,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    /* Otherwise Menhir's AST has only Internal and EmptyHole unknowns (both
       print as `?`), plus InvalidTyp for invalid tokens. */
    | Unknown(Hole(Invalid(s))) => InvalidTyp(s)
    | Unknown(Dynamic) => TypVar(Language.BaseAtom.dynamic_token)
    | Unknown(Erased(_) | Internal) => UnknownType(Internal)
    | Unknown(Hole(EmptyHole) | SynSwitch) => UnknownType(EmptyHole)
    | Poly(tp, t) => PolyType(TPat.of_core(tp), of_core(t))
    | TypAbs(tp, t) => TypAbsType(TPat.of_core(tp), of_core(t))
    | Rec(tp, t) => RecType(TPat.of_core(tp), of_core(t))
    | Parens(t) =>
      switch (Language.Grammar.written(t).term) {
      | Path(Narrow(p, t)) => PathAsc(of_core(p), of_core(t))
      /* Only a path ascription has a dedicated parenthesized form. */
      | _ => ParenTyp(of_core(t))
      }
    | Label(s) => LabelType(s)
    | Path(Select(t, _, l)) =>
      ModuleProjection(of_core(t), label_of_core(l))
    | ProdProjection(t, l) => ProdProjection(of_core(t), label_of_core(l))
    | ProdExtension(t1, t2) => ProdExtension(of_core(t1), of_core(t2))
    | Sum([]) => VoidType
    | Sum(constructors) =>
      let sumterms =
        List.map(
          ~f=
            (variant: Language.ConstructorMap.variant(IndicatedG.typ)): AST.sumterm => {
              switch (variant) {
              | Variant(name, _, None) => Variant(name, None)
              | Variant(name, _, Some(t)) =>
                Variant(name, Some(of_core(t)))
              | BadEntry(t) => BadEntry(of_core(t))
              }
            },
          constructors,
        );
      SumTyp(sumterms);
    | DrvQuoteTy(sort) => TypVar(Language.DrvSort.to_string(sort))
    | Projector(_, t) => of_core(t)
    | Sig(Open(items)) => Sig(List.map(~f=SigItem.of_core, items))
    | Sig(Closed(items)) =>
      Sig(List.map(~f=SigItem.of_core, Language.ClosedSig.items(items)))
    };
  }
  and entry_of_core =
      (entry: Language.Grammar.tuple_entry(bool, IndicatedG.typ)): AST.typ =>
    switch (entry) {
    | Labeled(_, l, t) => TupLabelType(label_of_core(l), of_core(t))
    | Unlabeled(t) => of_core(t)
    }
  and label_of_core = (l: Language.Grammar.label_t(bool)): AST.typ =>
    switch (l.term) {
    | Label(s) => LabelType(s)
    | ExplicitNonlabel => ExplicitNonlabelType
    | EmptyHole => UnknownType(EmptyHole)
    | Invalid(s) => InvalidTyp(s)
    | MultiHole([Typ(t)]) => of_core(t)
    /* as Exp.label_of_core */
    | MultiHole(ts) =>
      BinHoleChain.of_items(
        ~project=BinHoleChain.typ_item,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHoleTyp(l, r),
        ts,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    };
}
and TPat: {
  let of_menhir_ast: AST.tpat => IndicatedG.tpat;
  let of_core: IndicatedG.tpat => AST.tpat;
} = {
  open IndicatedG.TPat;
  let rec of_menhir_ast = (tpat: AST.tpat): IndicatedG.tpat => {
    switch (tpat) {
    | InvalidTPat(s) => invalid(s)
    | EmptyHoleTPat => empty_hole()
    | BinHoleTPat(_) as t =>
      BinHoleChain.flatten(
        ~split=
          fun
          | AST.BinHoleTPat(l, r) => Some((l, r))
          | _ => None,
        ~conv=t => Language.Grammar.TPat(of_menhir_ast(t)),
        t,
      )
      |> multi_hole
    | VarTPat(s) => var(s)
    | NonrecTPat(tp) => {
        term: Nonrec(of_menhir_ast(tp)),
        annotation: false,
      }
    | ParamTPat(name, params) =>
      param(var(name), List.map(~f=of_menhir_ast, params))
    | TupleTPat(tps) => tuple(List.map(~f=of_menhir_ast, tps))
    | ParenTPat(tp) => parens(of_menhir_ast(tp))
    };
  };

  /* The name of a parameterized head, looking through parens and inner
     parameters as `TPat.head_name_of` does. */
  let rec head_name = (head: IndicatedG.tpat): string =>
    switch (head.term) {
    | Var(x) => Language.TyVar.written(x)
    | Invalid(s) => s
    | Nonrec(inner)
    | Parens(inner)
    /* The Menhir AST has no curried heads, so a `Param` head's own
       parameters are dropped. */
    | Param(inner, _) => head_name(inner)
    | EmptyHole
    | MultiHole(_)
    | Tuple(_) => "?"
    };

  let rec of_core = (tpat: IndicatedG.tpat): AST.tpat => {
    switch (tpat.term) {
    | EmptyHole => EmptyHoleTPat
    | Var(x) => VarTPat(Language.TyVar.written(x))
    | Param(head, params) =>
      ParamTPat(head_name(head), List.map(~f=of_core, params))
    | Tuple(tps) => TupleTPat(List.map(~f=of_core, tps))
    | Nonrec(inner) => NonrecTPat(of_core(inner))
    | Parens(inner) => ParenTPat(of_core(inner))
    | Invalid(i) => InvalidTPat(i)
    | MultiHole(ts) =>
      BinHoleChain.of_items(
        ~project=BinHoleChain.tpat_item,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHoleTPat(l, r),
        ts,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    };
  };
}
and MPat: {
  let of_menhir_ast: AST.mpat => Language.Grammar.mpat_t(bool);
  let of_core: Language.Grammar.mpat_t(bool) => AST.mpat;
} = {
  open IndicatedG.MPat;
  let rec of_menhir_ast = (mp: AST.mpat): Language.Grammar.mpat_t(bool) => {
    switch (mp) {
    | InvalidMPat(s) => invalid(s)
    | EmptyHoleMPat => empty_hole()
    | VarMPat(x) => var(x)
    | ArgumentsMPat(mp, p) => {
        annotation: false,
        term: Arguments(of_menhir_ast(mp), Pat.of_menhir_ast(p)),
      }
    | TypeParamsMPat(mp, tp) => {
        annotation: false,
        term: TypeParams(of_menhir_ast(mp), TPat.of_menhir_ast(tp)),
      }
    | AscMPat(mp, t) =>
      let mp = of_menhir_ast(mp);
      let t = Typ.of_menhir_ast(t);
      /* The editor molds the operands after a gap as types, but the
         colon binds first. M : T ⧖ y is a hole holding M : T and y. */
      switch (Language.Grammar.written(t).term) {
      | Unknown(Hole(MultiHole([Typ(head), ...rest]))) =>
        multi_hole([MPat(asc(mp, head)), ...rest])
      | _ => asc(mp, t)
      };
    };
  };

  let rec of_core = (mp: Language.Grammar.mpat_t(bool)): AST.mpat => {
    switch (mp.term) {
    | Invalid(s) => InvalidMPat(s)
    | EmptyHole => EmptyHoleMPat
    | Var(x) => VarMPat(x)
    | Arguments(mp, p) => ArgumentsMPat(of_core(mp), Pat.of_core(p))
    | TypeParams(mp, tp) => TypeParamsMPat(of_core(mp), TPat.of_core(tp))
    | Asc(mp, t) => AscMPat(of_core(mp), Typ.of_core(t))
    | MultiHole([MPat({ term: Asc(mp, head), _ }), ...rest]) =>
      let t =
        IndicatedG.Typ.unknown(Hole(MultiHole([Typ(head), ...rest])));
      AscMPat(of_core(mp), Typ.of_core(t));
    | MultiHole(_) => raise(Failure("MultiHole not supported"))
    };
  };
}
and Pat: {
  let of_menhir_ast: AST.pat => IndicatedG.pat;
  let of_core: IndicatedG.pat => AST.pat;
} = {
  open IndicatedG.Pat;
  let rec of_menhir_ast = (pat: AST.pat): IndicatedG.pat => {
    switch (pat) {
    | InvalidPat(s) => invalid(s)
    | BinHolePat(_) => bin_hole_items(pat) |> multi_hole
    | AtomPat(c) => basic(c)
    | AscPat(p, t) => asc(of_menhir_ast(p), Typ.of_menhir_ast(t))
    | VarPat(x) => var(x)
    | QualifiedPat(e, l) => {
        annotation: false,
        term: Qualified(Exp.of_menhir_ast(e), label_of_menhir_ast(l)),
      }
    | ConstructorPat(x, ty) =>
      constructor(x, Option.map(~f=Option.map(~f=Typ.of_menhir_ast), ty))
    | TuplePat(pats) =>
      tuple_entries(List.map(~f=entry_of_menhir_ast, pats))
    | ParenPat(p) => parens(of_menhir_ast(p))
    | TypeParamsPat(p, tp) => {
        annotation: false,
        term: TypeParams(of_menhir_ast(p), TPat.of_menhir_ast(tp)),
      }
    | ApPat(pat1, pat2) => ap(of_menhir_ast(pat1), of_menhir_ast(pat2))
    | ConsPat(p1, p2) => cons(of_menhir_ast(p1), of_menhir_ast(p2))
    | EmptyHolePat => empty_hole()
    | WildPat => wild()
    | LabelPat(s) => label_lit(s)
    | TupLabelPat(_) => tuple_entries([entry_of_menhir_ast(pat)])
    | ListPat(l) => list_lit(List.map(~f=of_menhir_ast, l))
    | IndicationPat(p) => {
        annotation: true,
        term: of_menhir_ast(p).term,
      }
    /* a lone `_` is a wildcard, as MakeTerm reads it */
    | ExplicitNonlabelPat => wild()
    };
  }
  and entry_of_menhir_ast =
      (pat: AST.pat): Language.Grammar.tuple_entry(bool, IndicatedG.pat) =>
    switch (pat) {
    /* an indicated labeled entry is indicated at its = */
    | IndicationPat(inner) =>
      switch (entry_of_menhir_ast(inner)) {
      | Labeled(_, l, v) => Labeled(true, l, v)
      | Unlabeled(v) =>
        Unlabeled({
          ...v,
          annotation: true,
        })
      }
    | TupLabelPat(l, p) =>
      labeled'(label_of_menhir_ast(l), of_menhir_ast(p))
    | ParenPat(_)
    | AscPat(_)
    | EmptyHolePat
    | BinHolePat(_)
    | WildPat
    | AtomPat(_)
    | VarPat(_)
    | QualifiedPat(_)
    | ConstructorPat(_)
    | TuplePat(_)
    | ConsPat(_)
    | ListPat(_)
    | TypeParamsPat(_)
    | ApPat(_)
    | InvalidPat(_)
    | LabelPat(_)
    | ExplicitNonlabelPat => Unlabeled(of_menhir_ast(pat))
    }
  /* The operands of a hole chain `a ⧖ b ⧖ c`, in order */
  and bin_hole_items = (pat: AST.pat): list(Language.Grammar.any_t(bool)) =>
    BinHoleChain.flatten(
      ~split=
        fun
        | AST.BinHolePat(l, r) => Some((l, r))
        | _ => None,
      ~conv=p => Language.Grammar.Pat(of_menhir_ast(p)),
      pat,
    )
  /* As MakeTerm reads the token in label position */
  and label_of_menhir_ast = (pat: AST.pat): Language.Grammar.label_t(bool) =>
    switch (pat) {
    | VarPat(s)
    | LabelPat(s)
    | ConstructorPat(s, None) => IndicatedG.Label.label(s)
    | ExplicitNonlabelPat
    | WildPat => IndicatedG.Label.explicit_non_label()
    | EmptyHolePat => IndicatedG.Label.empty_hole()
    | InvalidPat(s) => IndicatedG.Label.invalid(s)
    | IndicationPat(l) => {
        ...label_of_menhir_ast(l),
        annotation: true,
      }
    /* a literal is one token, which MakeTerm keeps as an invalid label */
    | AtomPat(c) => IndicatedG.Label.invalid(Language.Atom.to_literal(c))
    | ParenPat(_)
    | AscPat(_)
    | QualifiedPat(_)
    | ConstructorPat(_, Some(_))
    | TuplePat(_)
    | ConsPat(_)
    | ListPat(_)
    | TypeParamsPat(_)
    | ApPat(_)
    | TupLabelPat(_) =>
      IndicatedG.Label.multi_hole([Pat(of_menhir_ast(pat))])
    /* several terms, as MakeTerm keeps them: one item each */
    | BinHolePat(_) => IndicatedG.Label.multi_hole(bin_hole_items(pat))
    };
  let rec of_core = (pat: IndicatedG.pat): AST.pat => {
    switch (pat.term) {
    /* Keep the payload — see Exp.of_core's Invalid case. */
    | Invalid(s) => InvalidPat(s)
    | Atom(c) => AtomPat(c)
    | Var(x) => VarPat(x)
    | Qualified(e, l) => QualifiedPat(Exp.of_core(e), label_of_core(l))
    | Constructor(x, ty) =>
      ConstructorPat(x, Option.map(~f=Option.map(~f=Typ.of_core), ty))
    | Tuple(l) => TuplePat(List.map(~f=entry_of_core, l))
    | Cons(p1, p2) => ConsPat(of_core(p1), of_core(p2))
    | ListLit(l) => ListPat(List.map(~f=of_core, l))
    | TypeParams(p, tp) => TypeParamsPat(of_core(p), TPat.of_core(tp))
    | Ap(p1, p2) => ApPat(of_core(p1), of_core(p2))
    | EmptyHole => EmptyHolePat
    | Wild => WildPat
    | MultiHole(ps) =>
      BinHoleChain.of_items(
        ~project=BinHoleChain.pat_item,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHolePat(l, r),
        ps,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    | Asc(p, t) => AscPat(of_core(p), Typ.of_core(t))
    | Parens(p) => ParenPat(of_core(p))
    | LabelLit(s) => LabelPat(s)
    | Projector(_, p) => of_core(p)
    };
  }
  and entry_of_core =
      (entry: Language.Grammar.tuple_entry(bool, IndicatedG.pat)): AST.pat =>
    switch (entry) {
    | Labeled(_, l, p) => TupLabelPat(label_of_core(l), of_core(p))
    | Unlabeled(p) => of_core(p)
    }
  and label_of_core = (l: Language.Grammar.label_t(bool)): AST.pat =>
    switch (l.term) {
    | Label(s) => LabelPat(s)
    | ExplicitNonlabel => ExplicitNonlabelPat
    | EmptyHole => EmptyHolePat
    | Invalid(s) => InvalidPat(s)
    | MultiHole([Pat(p)]) => of_core(p)
    /* as Exp.label_of_core */
    | MultiHole(ps) =>
      BinHoleChain.of_items(
        ~project=BinHoleChain.pat_item,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHolePat(l, r),
        ps,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    };
}
/* The menhir grammar reads a fact's name as a pattern. Anything but a
   name, a hole or an invalid token goes whole into a multi-hole. */
and Hyp: {
  let of_menhir_ast: AST.pat => IndicatedG.hyp;
  let of_core: IndicatedG.hyp => AST.pat;
} = {
  open IndicatedG.Hyp;
  let rec of_menhir_ast = (pat: AST.pat): IndicatedG.hyp =>
    switch (pat) {
    | VarPat(x) => var(x)
    | EmptyHolePat => empty_hole()
    | InvalidPat(s) => invalid(s)
    | IndicationPat(p) => {
        ...of_menhir_ast(p),
        annotation: true,
      }
    | ParenPat(_)
    | AscPat(_)
    | BinHolePat(_)
    | WildPat
    | AtomPat(_)
    | ConstructorPat(_)
    | TuplePat(_)
    | ConsPat(_)
    | ListPat(_)
    | ApPat(_)
    | TypeParamsPat(_)
    | QualifiedPat(_)
    | TupLabelPat(_)
    | LabelPat(_)
    | ExplicitNonlabelPat => multi_hole([Pat(Pat.of_menhir_ast(pat))])
    };
  let of_core = (h: IndicatedG.hyp): AST.pat =>
    switch (h.term) {
    | Var(x) => VarPat(x)
    | EmptyHole => EmptyHolePat
    | Invalid(s) => InvalidPat(s)
    | MultiHole([Pat(p)]) => Pat.of_core(p)
    | MultiHole(items) =>
      BinHoleChain.of_items(
        ~project=BinHoleChain.pat_item,
        ~conv=Pat.of_core,
        ~mk=(l, r) => AST.BinHolePat(l, r),
        items,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    };
}
and ModItem: {
  let of_menhir_ast: AST.mod_item => IndicatedG.mod_;
  let of_core: IndicatedG.mod_ => AST.mod_item;
} = {
  open IndicatedG.Mod;
  let of_menhir_ast = (item: AST.mod_item): IndicatedG.mod_ => {
    switch (item) {
    | ModItemLet(p, e) =>
      mod_let(Pat.of_menhir_ast(p), Exp.of_menhir_ast(e))
    | ModItemType(tp, t) =>
      mod_type(TPat.of_menhir_ast(tp), Typ.of_menhir_ast(t))
    | ModItemExp(e) =>
      /* MakeTerm reads a module item that is a `?` or an invalid token as a
         Mod-sorted hole, not an expression. */
      let e = Exp.of_menhir_ast(e);
      let bare = unmarked(e);
      switch (bare.term) {
      | EmptyHole => empty_hole(~ann=bare.annotation, ())
      | Invalid(s) => invalid(~ann=bare.annotation, s)
      /* Any other expression is a member as it is. */
      | _ => mod_exp(e)
      };
    | ModItemModule(mp, e) =>
      module_mod(MPat.of_menhir_ast(mp), Exp.of_menhir_ast(e))
    };
  };

  let of_core = (mod_: IndicatedG.mod_): AST.mod_item => {
    switch (mod_.term) {
    | ModLet(p, e)
    | ModRenamed(_, p, e) => ModItemLet(Pat.of_core(p), Exp.of_core(e))
    | ModType(tp, t) => ModItemType(TPat.of_core(tp), Typ.of_core(t))
    | ModExp(e) => ModItemExp(Exp.of_core(e))
    | ModuleMod(mp, e) => ModItemModule(MPat.of_core(mp), Exp.of_core(e))
    | ModVal(x, e) =>
      ModItemLet(Pat.of_core(IndicatedG.Pat.var(x)), Exp.of_core(e))
    | Invalid(s) => ModItemExp(InvalidExp(s))
    | EmptyHole
    | MultiHole(_) => ModItemExp(EmptyHole)
    };
  };
}
and SigItem: {
  let of_menhir_ast: AST.sig_item => Language.Grammar.sig_t(bool);
  let of_core: Language.Grammar.sig_t(bool) => AST.sig_item;
} = {
  open IndicatedG.Sig;
  let of_menhir_ast = (item: AST.sig_item): Language.Grammar.sig_t(bool) => {
    switch (item) {
    | SigItemHole => empty_hole()
    | SigItemLet(p) => sig_let(Pat.of_menhir_ast(p))
    | SigItemTypeAbstract(tp) => {
        term: SigType(TPat.of_menhir_ast(tp), None),
        annotation: false,
      }
    | SigItemType(tp, t) =>
      sig_type(TPat.of_menhir_ast(tp), Typ.of_menhir_ast(t))
    | SigItemModule(mp) => sig_module(MPat.of_menhir_ast(mp))
    };
  };

  let of_core = (sig_: Language.Grammar.sig_t(bool)): AST.sig_item => {
    switch (sig_.term) {
    | SigLet(p) => SigItemLet(Pat.of_core(p))
    | SigType(tp, None) => SigItemTypeAbstract(TPat.of_core(tp))
    | SigType(tp, Some(t)) => SigItemType(TPat.of_core(tp), Typ.of_core(t))
    | SigModule(mp) => SigItemModule(MPat.of_core(mp))
    | Invalid(_)
    | EmptyHole
    | SigHole(_)
    | MultiHole(_) => SigItemHole
    };
  };
};

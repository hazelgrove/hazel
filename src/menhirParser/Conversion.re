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
        | Implies => Implies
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

  [@deriving (show({with_path: false}), sexp, yojson)]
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

  [@deriving (show({with_path: false}), sexp, yojson)]
  let string_op_of_menhir_ast = (op: AST.op_bin_string): op_bin_string => {
    switch (op) {
    | Concat => Concat
    };
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  let poly_op_of_menhir_ast = (op: AST.op_bin_poly): op_bin_poly => {
    switch (op) {
    | Equals => Equals
    | NotEquals => NotEquals
    };
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  let bool_op_of_menhir_ast = (op: AST.op_bin_bool): op_bin_bool => {
    switch (op) {
    | And => And
    | Or => Or
    | Implies => Implies
    };
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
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

  [@deriving (show({with_path: false}), sexp, yojson)]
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

/* Convert an indicated Pat to an indicated MPat for module name position */
let rec mpat_of_pat = (p: IndicatedG.pat): Language.Grammar.mpat_t(bool) => {
  switch (p.term) {
  | Var(name) => IndicatedG.MPat.var(name)
  | Asc(inner, typ) => IndicatedG.MPat.asc(mpat_of_pat(inner), typ)
  | Parens(inner) => mpat_of_pat(inner)
  | _ => IndicatedG.MPat.empty_hole()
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
    | _ => None
    };

  let unsupported = () => raise(Failure("MultiHole not supported"));
};

module rec Exp: {
  let of_menhir_ast: AST.exp => IndicatedG.exp;
  let of_core: IndicatedG.exp => AST.exp;
  let pat_of_mpat: Language.Grammar.mpat_t(bool) => AST.pat;
  let get_indicated_ids:
    IndicatedG.exp => (Language.Exp.t, list(Language.Id.t));
} = {
  open IndicatedG.Exp;
  let rec of_menhir_ast = (exp: AST.exp): IndicatedG.exp => {
    switch (exp) {
    | InvalidExp(s) => invalid(s)
    | Atom(c) => basic(c)
    | Var(x) => var(x)
    /* Grammar stores the name caret-less (MakeTerm parity) */
    | LivelitName(l) =>
      livelit_name(String.sub(l, ~pos=1, ~len=String.length(l) - 1))
    | Constructor(x, ty) =>
      constructor(x, Option.map(~f=Option.map(~f=Typ.of_menhir_ast), ty))
    | Deferral => deferral(InAp)
    | Wildcard(AnyExp) => wildcard(AnyExp)
    | Wildcard(AnyValue) => wildcard(AnyValue)
    | ListExp(l) => list_lit(List.map(~f=of_menhir_ast, l))
    | ParenExp(TupleExp([TupLabel(_) as tl])) =>
      parens(tuple([of_menhir_ast(tl)]))
    | ParenExp(e) => parens(of_menhir_ast(e))
    | TupleExp([]) => tuple([])
    /* singleton labeled tuple `(a=1,)`: MakeTerm reads Tuple([TupLabel]),
       so pre-empt the singleton unwrap below (which would yield a bare
       TupLabel and diverge — MenhirParser cases 53/87 pin this) */
    | TupleExp([TupLabel(_) as tl]) => tuple([of_menhir_ast(tl)])
    | TupleExp([e]) => of_menhir_ast(e)
    | TupleExp(e) => tuple(List.map(~f=of_menhir_ast, e))
    | TupleExtension(e1, e2) =>
      tuple_extension(of_menhir_ast(e1), of_menhir_ast(e2))
    | Label(s) => label(s)
    | ExplicitNonlabel => explicit_non_label()
    | TupLabel(e1, e2) => tup_label(of_menhir_ast(e1), of_menhir_ast(e2))
    | Dot(e1, e2) =>
      switch (e2) {
      | Var(s)
      | Label(s)
      | Constructor(s, None) => dot(of_menhir_ast(e1), label(s))
      | EmptyHole => dot(of_menhir_ast(e1), empty_hole())
      | _ => dot(of_menhir_ast(e1), multi_hole([Exp(of_menhir_ast(e2))]))
      }
    | Let(p, e1, e2) =>
      let_(Pat.of_menhir_ast(p), of_menhir_ast(e1), of_menhir_ast(e2))
    | Theorem(p, e1, pf, e2) =>
      theorem(
        Hyp.of_menhir_ast(p),
        of_menhir_ast(e1),
        Proof.of_menhir_ast(pf),
        of_menhir_ast(e2),
      )
    | ForallExp(p, e) => forall(Pat.of_menhir_ast(p), of_menhir_ast(e))
    | ExistsExp(p, e) => exists(Pat.of_menhir_ast(p), of_menhir_ast(e))
    | FixF(p, e) => fix_f(Pat.of_menhir_ast(p), of_menhir_ast(e), None)
    | TypFun(t, e) =>
      typ_fun(TPat.of_menhir_ast(t), of_menhir_ast(e), None)
    | Undefined => undefined()
    | TyAlias(tp, ty, e) =>
      ty_alias(
        TPat.of_menhir_ast(tp),
        Typ.of_menhir_ast(ty),
        of_menhir_ast(e),
      )
    | Use(t, e) => use(Typ.of_menhir_ast(t), of_menhir_ast(e))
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
      switch (args) {
      | TupleExp(l) =>
        List.mem(l, AST.Deferral, ~equal=Poly.equal)
          ? deferred_ap(of_menhir_ast(e1), List.map(~f=of_menhir_ast, l))
          : ap(
              Language.Operators.Forward,
              of_menhir_ast(e1),
              of_menhir_ast(args),
            )
      | Deferral => deferred_ap(of_menhir_ast(e1), [args |> of_menhir_ast])

      | _ =>
        ap(
          Language.Operators.Forward,
          of_menhir_ast(e1),
          of_menhir_ast(args),
        )
      }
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
    | BinHole(_) as e =>
      BinHoleChain.flatten(
        ~split=
          fun
          | AST.BinHole(l, r) => Some((l, r))
          | _ => None,
        ~conv=e => Language.Grammar.Exp(of_menhir_ast(e)),
        e,
      )
      |> multi_hole
    | Seq(e1, e2) => seq(of_menhir_ast(e1), of_menhir_ast(e2))
    | Test(e) => test(of_menhir_ast(e))
    | Explore(e, pf) =>
      explore(
        of_menhir_ast(e),
        switch (pf) {
        | Some(pf) => Proof.of_menhir_ast(pf)
        | None => Proof.of_menhir_ast(EmptyHoleProof)
        },
      )
    | HintedTest(e, hint) =>
      hinted_test(of_menhir_ast(e), of_menhir_ast(hint))
    | Cons(e1, e2) => cons(of_menhir_ast(e1), of_menhir_ast(e2))
    | ListConcat(e1, e2) =>
      list_concat(of_menhir_ast(e1), of_menhir_ast(e2))
    | Filter(a, cond, body) =>
      let dcond = of_menhir_ast(cond);
      let dbody = of_menhir_ast(body);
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
    | Standard(e) => standard(of_menhir_ast(e))
    | DynamicErrorHole(e, s) =>
      dynamic_error_hole(
        of_menhir_ast(e),
        Language.InvalidOperationError.t_of_sexp(sexp_of_string(s)),
      )
    | IndicationExp(e) => {
        annotation: true,
        term: of_menhir_ast(e).term,
      }
    | Module(items) => module_(List.map(~f=ModItem.of_menhir_ast, items))
    | ModuleExp(p, e1, e2) =>
      let mp = mpat_of_pat(Pat.of_menhir_ast(p));
      module_exp(mp, of_menhir_ast(e1), of_menhir_ast(e2));
    };
  };

  let rec pat_of_mpat = (mp: Language.Grammar.mpat_t(bool)): AST.pat => {
    switch (mp.term) {
    | Var(name) => VarPat(name)
    | Asc(inner, typ) => AscPat(pat_of_mpat(inner), Typ.of_core(typ))
    | _ => WildPat
    };
  };

  let rec of_core = (exp: IndicatedG.exp): AST.exp => {
    switch (exp.term) {
    | Invalid(_) => InvalidExp("Invalid")
    | Atom(c) => Atom(c)
    | Var(x) => Var(x)
    | LivelitName(s) => LivelitName("^" ++ s)
    | Deferral(InAp) => Deferral
    | ListLit(l) => ListExp(List.map(~f=of_core, l))
    | Tuple(l) => TupleExp(List.map(~f=of_core, l))
    | TupleExtension(e1, e2) => TupleExp([of_core(e1), of_core(e2)])
    | Let(p, e1, e2) => Let(Pat.of_core(p), of_core(e1), of_core(e2))
    | Theorem(h, e1, pf, e2) =>
      Theorem(Hyp.of_core(h), of_core(e1), Proof.of_core(pf), of_core(e2))
    | Forall(p, e) => ForallExp(Pat.of_core(p), Exp.of_core(e))
    | Exists(p, e) => ExistsExp(Pat.of_core(p), Exp.of_core(e))
    | FixF(p, e, _) => FixF(Pat.of_core(p), of_core(e))
    | TypFun(tp, e, _) => TypFun(TPat.of_core(tp), of_core(e))
    | Undefined => Undefined
    | TyAlias(tp, ty, e) =>
      TyAlias(TPat.of_core(tp), Typ.of_core(ty), of_core(e))
    | Use(ty, e) => Use(Typ.of_core(ty), of_core(e))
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
    | Seq(e1, e2) => Seq(of_core(e1), of_core(e2))
    | Test(e) => Test(of_core(e))
    | Explore(e, {term: EmptyHole, _}) => Explore(of_core(e), None)
    | Explore(e, pf) => Explore(of_core(e), Some(Proof.of_core(pf)))
    | HintedTest(e, hint) => HintedTest(of_core(e), of_core(hint))
    | Cons(e1, e2) => Cons(of_core(e1), of_core(e2))
    | ListConcat(e1, e2) => ListConcat(of_core(e1), of_core(e2))
    | Filter(Filter({pat, act}), body) =>
      Filter(FilterAction.of_core(act), of_core(pat), of_core(body))
    | TypAp(e, ty) => TypAp(of_core(e), Typ.of_core(ty))
    | UnOp(op, e) => UnOp(Operators.of_core_op_un(op), of_core(e))
    | Standard(e) => Standard(of_core(e))
    | DynamicErrorHole(e, s) =>
      DynamicErrorHole(
        of_core(e),
        Sexplib.Sexp.to_string(Language.InvalidOperationError.sexp_of_t(s)),
      )
    | Deferral(_) => Deferral
    | Wildcard(AnyExp) => Wildcard(AnyExp)
    | Wildcard(AnyValue) => Wildcard(AnyValue)
    | Filter(Residue(_), _) => raise(Failure("Residue not supported"))
    | MultiHole([Exp(e)]) => of_core(e) // unwrap single exp multi-holes. just used for label parse failure
    | MultiHole(es) =>
      BinHoleChain.of_items(
        ~project=
          fun
          | Language.Grammar.Exp(e) => Some(e)
          | _ => None,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHole(l, r),
        es,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    | Closure(_) => raise(Failure("Closure not supported"))
    | Parens(e) => ParenExp(of_core(e))
    | Constructor(s, typ) =>
      Constructor(s, Option.map(~f=Option.map(~f=Typ.of_core), typ))
    | DeferredAp(e, es) =>
      ApExp(of_core(e), TupleExp(List.map(~f=of_core, es)))
    | Fun(p, e, _, name_opt) => Fun(Pat.of_core(p), of_core(e), name_opt)
    | Label(s) => Label(s)
    | ExplicitNonlabel => ExplicitNonlabel
    | TupLabel(e1, e2) => TupLabel(of_core(e1), of_core(e2))
    | Dot(e1, e2) => Dot(of_core(e1), of_core(e2))
    | Ap(Reverse, f, arg) => PipelineExp(of_core(arg), of_core(f))
    /* The menhir parser grammar has no syntax for derivation terms, so
       converting core DrvQuote values back to the menhir AST is not
       meaningful. */
    | DrvQuote(_) => raise(Failure("DrvQuote not supported"))
    | Projector(_, e) => of_core(e)
    | Module(items) => Module(List.map(~f=ModItem.of_core, items))
    | ModuleExp(mp, def, body) =>
      ModuleExp(pat_of_mpat(mp), of_core(def), of_core(body))
    };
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
          {
            ids: [id],
            secondary: IdTagged.IdTag.empty_secondary,
            incomplete: [],
            lexeme: None,
          };
        },
        indicated_exp,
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
    | TypVar(s) => var(s)
    | ParenTyp(t) => parens(of_menhir_ast(t))
    | TupleType([]) => prod([])
    | TupleType([TupLabelType(_) as tl]) => prod([of_menhir_ast(tl)])
    | TupleType([t]) => of_menhir_ast(t)
    | TupleType(ts) => prod(List.map(~f=of_menhir_ast, ts))
    | LabelType(s) => label(s)
    | ExplicitNonlabel => explicit_non_label()
    | TupLabelType(t1, t2) =>
      tup_label(of_menhir_ast(t1), of_menhir_ast(t2))
    | ArrayType(t) => list(of_menhir_ast(t))
    | ArrowType(t1, t2) => arrow(of_menhir_ast(t1), of_menhir_ast(t2))
    | BinHoleTyp(_) as t =>
      unknown(
        Hole(
          MultiHole(
            BinHoleChain.flatten(
              ~split=
                fun
                | AST.BinHoleTyp(l, r) => Some((l, r))
                | _ => None,
              ~conv=t => Language.Grammar.Typ(of_menhir_ast(t)),
              t,
            ),
          ),
        ),
      )
    | ProdProjection(t1, t2) =>
      let t2 =
        switch (t2) {
        | TypVar(s) => label(s)
        | LabelType(s) => label(s)
        | _ => of_menhir_ast(t2)
        };
      prod_projection(of_menhir_ast(t1), t2);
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
    | RecType(tp, t) => rec_(TPat.of_menhir_ast(tp), of_menhir_ast(t))
    | Sig(items) => {
        annotation: false,
        term: Sig(List.map(~f=SigItem.of_menhir_ast, items)),
      }
    | IndicationTyp(t) => {
        annotation: true,
        term: of_menhir_ast(t).term,
      }
    };
  };

  let rec of_core = (typ: IndicatedG.typ): AST.typ => {
    switch (typ.term) {
    | Atom(Int) => IntType
    | Atom(SInt) => SIntType
    | Atom(Float) => FloatType
    | Atom(String) => StringType
    | Atom(Bool) => BoolType
    | Atom(Nat) => NatType
    | Var(x) => TypVar(Language.TyVar.written(x))
    | Prod(ts) => TupleType(List.map(~f=of_core, ts))
    | List(t) => ArrayType(of_core(t))
    | Arrow(t1, t2) => ArrowType(of_core(t1), of_core(t2))
    | Unknown(Hole(MultiHole(ts))) =>
      BinHoleChain.of_items(
        ~project=
          fun
          | Language.Grammar.Typ(t) => Some(t)
          | _ => None,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHoleTyp(l, r),
        ts,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    /* Otherwise Menhir's AST has only Internal and EmptyHole unknowns (both
       print as `?`), plus InvalidTyp for invalid tokens. */
    | Unknown(Hole(Invalid(s))) => InvalidTyp(s)
    | Unknown(Internal) => UnknownType(Internal)
    | Unknown(Hole(EmptyHole) | SynSwitch) => UnknownType(EmptyHole)
    | Poly(tp, t) => PolyType(TPat.of_core(tp), of_core(t))
    | Rec(tp, t) => RecType(TPat.of_core(tp), of_core(t))
    | Parens(t) => ParenTyp(of_core(t))
    | Label(s) => LabelType(s)
    | ExplicitNonlabel => (ExplicitNonlabel: AST.typ)
    | TupLabel(t1, t2) => TupLabelType(of_core(t1), of_core(t2))
    | ProdProjection(t1, t2) => ProdProjection(of_core(t1), of_core(t2))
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
    /* Same as DrvQuote in the Exp case: no menhir syntax for Drv types. */
    | DrvQuoteTy(_) => raise(Failure("DrvQuoteTy not supported"))
    | Projector(_, t) => of_core(t)
    | Sig(items) => Sig(List.map(~f=SigItem.of_core, items))
    };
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
    };
  };

  let rec of_core = (tpat: IndicatedG.tpat): AST.tpat => {
    switch (tpat.term) {
    | EmptyHole => EmptyHoleTPat
    | Var(x) => VarTPat(Language.TyVar.written(x))
    | Invalid(i) => InvalidTPat(i)
    | MultiHole(ts) =>
      BinHoleChain.of_items(
        ~project=
          fun
          | Language.Grammar.TPat(t) => Some(t)
          | _ => None,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHoleTPat(l, r),
        ts,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    };
  };
}
and Proof: {
  let of_menhir_ast: AST.proof => IndicatedG.proof;
  let of_core: IndicatedG.proof => AST.proof;
} = {
  open IndicatedG.Proof;
  let rec of_menhir_ast = (pf: AST.proof): IndicatedG.proof => {
    let inst = (v, i) => (Exp.of_menhir_ast(v), Exp.of_menhir_ast(i));
    let axiom = (direction, ~instantiation=?, eq) =>
      axiom_step(
        ~direction,
        ~equality=Exp.of_menhir_ast(eq),
        ~instantiation,
        (),
      );
    let cases =
      List.map(~f=((p, body)) =>
        (Pat.of_menhir_ast(p), of_menhir_ast(body))
      );
    switch (pf) {
    | EmptyHoleProof => empty_hole()
    | ProofSeq(p1, p2) => seq(of_menhir_ast(p1), of_menhir_ast(p2))
    | ParenProof(p) => parens(of_menhir_ast(p))
    | ProofForall(p, body) =>
      forall(Pat.of_menhir_ast(p), of_menhir_ast(body))
    | ProofAssumeNamed(x, e, body) =>
      assume(
        Hyp.of_menhir_ast(x),
        Exp.of_menhir_ast(e),
        of_menhir_ast(body),
      )
    | ProofAlias(x, e, body) =>
      alias(
        Hyp.of_menhir_ast(x),
        Exp.of_menhir_ast(e),
        of_menhir_ast(body),
      )
    | ProofGeneralize(e, body) =>
      generalize(Exp.of_menhir_ast(e), of_menhir_ast(body))
    | ProofWitness(e, body) =>
      witness(Exp.of_menhir_ast(e), of_menhir_ast(body))
    | ProofObtain(x, h, e, body) =>
      obtain(
        Pat.of_menhir_ast(x),
        Hyp.of_menhir_ast(h),
        Exp.of_menhir_ast(e),
        of_menhir_ast(body),
      )
    | ProofRevert(e, body) =>
      revert(Exp.of_menhir_ast(e), of_menhir_ast(body))
    | ProofHaveNamed(x, e, sub, body) =>
      have(
        ~name=Hyp.of_menhir_ast(x),
        Exp.of_menhir_ast(e),
        of_menhir_ast(sub),
        of_menhir_ast(body),
      )
    | ProofRevertWith(e, v, i, body) =>
      revert(
        ~instantiation=Some(inst(v, i)),
        Exp.of_menhir_ast(e),
        of_menhir_ast(body),
      )
    | ProofAxiom(eq) => axiom(Util.Direction.Right, eq)
    | ProofAxiomRev(eq) => axiom(Util.Direction.Left, eq)
    | ProofAxiomWith(eq, v, i) =>
      axiom(Util.Direction.Right, ~instantiation=inst(v, i), eq)
    | ProofAxiomRevWith(eq, v, i) =>
      axiom(Util.Direction.Left, ~instantiation=inst(v, i), eq)
    | ProofAlgebrite(e) => algebrite_step(Exp.of_menhir_ast(e))
    | ProofEval => eval_step()
    | ProofEvaluate => evaluate()
    | ProofFocus(index, selector, body) =>
      focus(~index, Exp.of_menhir_ast(selector), of_menhir_ast(body))
    | ProofCases(scrut, cs) =>
      IndicatedG.Proof.cases(Exp.of_menhir_ast(scrut), cases(cs))
    | ProofInduction(scrut, cs) =>
      induction(Exp.of_menhir_ast(scrut), cases(cs))
    };
  };

  let rec of_core = (pf: IndicatedG.proof): AST.proof => {
    switch (pf.term) {
    | EmptyHole => EmptyHoleProof
    /* No menhir syntax for a broken proof term; the empty hole is the
       closest well-formed stand-in. */
    | Invalid(_)
    | MultiHole(_) => EmptyHoleProof
    | Seq(p1, p2) => ProofSeq(of_core(p1), of_core(p2))
    | Parens(p) => ParenProof(of_core(p))
    | Forall(p, body) => ProofForall(Pat.of_core(p), of_core(body))
    | Assume(e, x, body) =>
      ProofAssumeNamed(Hyp.of_core(x), Exp.of_core(e), of_core(body))
    | Alias(x, e, body) =>
      ProofAlias(Hyp.of_core(x), Exp.of_core(e), of_core(body))
    | Generalize(e, body) => ProofGeneralize(Exp.of_core(e), of_core(body))
    | Witness(e, body) => ProofWitness(Exp.of_core(e), of_core(body))
    | Obtain(x, h, e, body) =>
      ProofObtain(
        Pat.of_core(x),
        Hyp.of_core(h),
        Exp.of_core(e),
        of_core(body),
      )
    | Have(e, x, sub, body) =>
      ProofHaveNamed(
        Hyp.of_core(x),
        Exp.of_core(e),
        of_core(sub),
        of_core(body),
      )
    | Revert(e, None, body) => ProofRevert(Exp.of_core(e), of_core(body))
    | Revert(e, Some((v, i)), body) =>
      ProofRevertWith(
        Exp.of_core(e),
        Exp.of_core(v),
        Exp.of_core(i),
        of_core(body),
      )
    | AxiomStep({direction, equality, instantiation}) =>
      /* `rewrite` applies the equality left-to-right, `rewriteleft`
         right-to-left; a `with` clause picks the -With variants. */
      let eq = Exp.of_core(equality);
      switch (direction, instantiation) {
      | (Right, None) => AST.ProofAxiom(eq)
      | (Left, None) => AST.ProofAxiomRev(eq)
      | (Right, Some((v, i))) =>
        AST.ProofAxiomWith(eq, Exp.of_core(v), Exp.of_core(i))
      | (Left, Some((v, i))) =>
        AST.ProofAxiomRevWith(eq, Exp.of_core(v), Exp.of_core(i))
      };
    | AlgebriteStep(e) => ProofAlgebrite(Exp.of_core(e))
    | EvalStep => ProofEval
    | Evaluate => ProofEvaluate
    | Focus({index, selector, body}) =>
      ProofFocus(
        Option.map(~f=Language.Annotated.term_of, index),
        Exp.of_core(selector),
        of_core(body),
      )
    | Cases(scrut, cases) =>
      ProofCases(
        Exp.of_core(scrut),
        List.map(
          ~f=((p, body)) => (Pat.of_core(p), of_core(body)),
          cases,
        ),
      )
    | Induction(scrut, cases) =>
      ProofInduction(
        Exp.of_core(scrut),
        List.map(
          ~f=((p, body)) => (Pat.of_core(p), of_core(body)),
          cases,
        ),
      )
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
    | BinHolePat(_) as p =>
      BinHoleChain.flatten(
        ~split=
          fun
          | AST.BinHolePat(l, r) => Some((l, r))
          | _ => None,
        ~conv=p => Language.Grammar.Pat(of_menhir_ast(p)),
        p,
      )
      |> multi_hole
    | AtomPat(c) => basic(c)
    | AscPat(p, t) => asc(of_menhir_ast(p), Typ.of_menhir_ast(t))
    | StandardPat(p, h) => standard(of_menhir_ast(p), of_menhir_ast(h))
    | VarPat(x) => var(x)
    | ConstructorPat(x, ty) =>
      constructor(x, Option.map(~f=Option.map(~f=Typ.of_menhir_ast), ty))
    | TuplePat(pats) => tuple(List.map(~f=of_menhir_ast, pats))
    | ParenPat(p) => parens(of_menhir_ast(p))
    | ApPat(pat1, pat2) => ap(of_menhir_ast(pat1), of_menhir_ast(pat2))
    | ConsPat(p1, p2) => cons(of_menhir_ast(p1), of_menhir_ast(p2))
    | AddPat(p1, p2) => add(of_menhir_ast(p1), of_menhir_ast(p2))
    | EmptyHolePat => empty_hole()
    | WildPat => wild()
    | LabelPat(s) => label(s)
    | TupLabelPat(p1, p2) =>
      tup_label(of_menhir_ast(p1), of_menhir_ast(p2))
    | ListPat(l) => list_lit(List.map(~f=of_menhir_ast, l))
    | IndicationPat(p) => {
        annotation: true,
        term: of_menhir_ast(p).term,
      }
    | ExplicitNonlabel => explicit_non_label()
    };
  };
  let rec of_core = (pat: IndicatedG.pat): AST.pat => {
    switch (pat.term) {
    | Invalid(_) => InvalidPat("Invalid")
    | Atom(c) => AtomPat(c)
    | Var(x) => VarPat(x)
    | Constructor(x, ty) =>
      ConstructorPat(x, Option.map(~f=Option.map(~f=Typ.of_core), ty))
    | Tuple(l) => TuplePat(List.map(~f=of_core, l))
    | Cons(p1, p2) => ConsPat(of_core(p1), of_core(p2))
    | Add(p1, p2) => AddPat(of_core(p1), of_core(p2))
    | ListLit(l) => ListPat(List.map(~f=of_core, l))
    | Ap(p1, p2) => ApPat(of_core(p1), of_core(p2))
    | EmptyHole => EmptyHolePat
    | Wild => WildPat
    | MultiHole(ps) =>
      BinHoleChain.of_items(
        ~project=
          fun
          | Language.Grammar.Pat(p) => Some(p)
          | _ => None,
        ~conv=of_core,
        ~mk=(l, r) => AST.BinHolePat(l, r),
        ps,
      )
      |> Option.value_or_thunk(~default=BinHoleChain.unsupported)
    | Asc(p, t) => AscPat(of_core(p), Typ.of_core(t))
    | Standard(p, h) => StandardPat(of_core(p), of_core(h))
    | Parens(p) => ParenPat(of_core(p))
    | Label(s) => LabelPat(s)
    | ExplicitNonlabel => ExplicitNonlabel
    | TupLabel(p1, p2) => TupLabelPat(of_core(p1), of_core(p2))
    | Projector(_, p) => of_core(p)
    };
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
    | AddPat(_)
    | StandardPat(_)
    | ListPat(_)
    | ApPat(_)
    | TupLabelPat(_)
    | LabelPat(_)
    | ExplicitNonlabel => multi_hole([Pat(Pat.of_menhir_ast(pat))])
    };
  let of_core = (h: IndicatedG.hyp): AST.pat =>
    switch (h.term) {
    | Var(x) => VarPat(x)
    | EmptyHole => EmptyHolePat
    | Invalid(s) => InvalidPat(s)
    | MultiHole(items) =>
      BinHoleChain.of_items(
        ~project=
          fun
          | Language.Grammar.Pat(p) => Some(p)
          | _ => None,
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
    /* a bare hole in member position is a member hole, as the editor
       reads it */
    | ModItemExp(EmptyHole) => empty_hole()
    | ModItemExp(e) => mod_exp(Exp.of_menhir_ast(e))
    | ModItemModule(p, e) =>
      let mp = mpat_of_pat(Pat.of_menhir_ast(p));
      module_mod(mp, Exp.of_menhir_ast(e));
    };
  };

  let of_core = (mod_: IndicatedG.mod_): AST.mod_item => {
    switch (mod_.term) {
    | ModLet(p, e) => ModItemLet(Pat.of_core(p), Exp.of_core(e))
    | ModType(tp, t) => ModItemType(TPat.of_core(tp), Typ.of_core(t))
    | ModExp(e) => ModItemExp(Exp.of_core(e))
    | ModuleMod(mp, e) =>
      ModItemModule(Exp.pat_of_mpat(mp), Exp.of_core(e))
    | Invalid(_)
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
    | SigItemLet(p) => sig_let(Pat.of_menhir_ast(p))
    | SigItemType(tp, t) =>
      sig_type(TPat.of_menhir_ast(tp), Typ.of_menhir_ast(t))
    };
  };

  let of_core = (sig_: Language.Grammar.sig_t(bool)): AST.sig_item => {
    switch (sig_.term) {
    | SigLet(p) => SigItemLet(Pat.of_core(p))
    | SigType(tp, t) => SigItemType(TPat.of_core(tp), Typ.of_core(t))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => SigItemLet(EmptyHolePat)
    };
  };
};

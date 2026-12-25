open Util;
open Language;
open OptUtil.Syntax;

let has_hole = (e: Exp.t): bool => {
  let found = ref(false);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (Exp.term_of(e)) {
          | EmptyHole
          | MultiHole(_)
          | Invalid(_) =>
            found := true;
            e;
          /* These have a hole only if one of their parts has, and `continue`
             looks into them all. */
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
          | TupleExtension(_)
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
          | Parens(_)
          | Projector(_)
          | Cons(_)
          | ListConcat(_)
          | UnOp(_)
          | BinOp(_)
          | BuiltinFun(_)
          | Match(_)
          | Asc(_)
          | Module(_)
          | ModuleExp(_) => continue(e)
          },
      ~f_pat=
        (continue, p) =>
          switch (Pat.term_of(p)) {
          | EmptyHole
          | MultiHole(_)
          | Invalid(_) =>
            found := true;
            p;
          /* As for expressions. */
          | Wild
          | Atom(_)
          | ListLit(_)
          | Constructor(_)
          | Cons(_)
          | Var(_)
          | Tuple(_)
          | LabelLit(_)
          | Parens(_)
          | Projector(_)
          | Ap(_)
          | Asc(_) => continue(p)
          },
      ~f_typ=
        (continue, t) =>
          switch (Typ.term_of(t)) {
          | Unknown(Hole(EmptyHole | MultiHole(_) | Invalid(_))) =>
            found := true;
            t;
          | Unknown(SynSwitch | Internal)
          | Atom(_)
          | DrvQuoteTy(_)
          | Var(_)
          | List(_)
          | Arrow(_)
          | Sum(_)
          | Prod(_)
          | Label(_)
          | Parens(_)
          | Projector(_)
          | Rec(_)
          | Poly(_)
          | ProofOf(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Sig(_) => continue(t)
          },
      ~f_tpat=
        (continue, tp) =>
          switch (tp.term) {
          | EmptyHole
          | MultiHole(_)
          | Invalid(_) =>
            found := true;
            tp;
          | Var(_) => continue(tp)
          },
      ~f_label=
        (continue, l) =>
          switch (l.term) {
          | EmptyHole
          | MultiHole(_)
          | Invalid(_) =>
            found := true;
            l;
          | Label(_)
          | ExplicitNonlabel => continue(l)
          },
      e,
    );
  found^;
};

/* The type of an expression by itself, when it agrees with what its context
   expects; None when it clashes, since Statics settles `elab_syn_ty` on
   `ana` there. */
let typ_of = (info_map: Statics.Map.t, e: Exp.t): option(Typ.t) => {
  let* info = Statics.Map.lookup_exp(Exp.rep_id(e), info_map);
  Typ.is_consistent(info.ctx, info.syn_ty, info.ana)
    ? Some(Typ.normalize(info.ctx, info.elab_syn_ty)) : None;
};

/* Drops the ascriptions that do nothing, as the two sides of a rewrite were
   elaborated apart. The others can fail, so they stay. */
let rec strip_idle_ascriptions = (info_map: Statics.Map.t, e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (Exp.term_of(e)) {
        | Asc(e', ty) =>
          switch (typ_of(info_map, e')) {
          | Some(ty')
              when !Typ.contains_unknown(ty') && Typ.fast_equal(ty, ty') =>
            strip_idle_ascriptions(info_map, e')
          | Some(_)
          | None => continue(e)
          }
        /* Any other form is kept, with the ascriptions in it stripped. */
        | _ => continue(e)
        },
    e,
  );

/* Numbers the operands, so that equal ones get the same number. */
let numbering = (): (Exp.t => int) => {
  let seen = ref([]);
  e =>
    switch (ListUtil.assoc_opt_by(Equality.semantic.exp, e, seen^)) {
    | Some(n) => n
    | None =>
      let n = List.length(seen^);
      seen := [(e, n), ...seen^];
      n;
    };
};

type side = {
  polynomial: Polynomial.t,
  /* The operands that may have no value. They are all evaluated, also where
     they cancel out: `0 * f(x)` has a value only if `f(x)` has one. */
  partial: Int.Set.t,
};

/* `is_value(e, x)` is whether the variable `x`, at its occurrence `e`, stands
   for a value. */
let read_side =
    (
      ~info_map: Statics.Map.t,
      ~cls: Atom.cls,
      ~is_value: (Exp.t, Var.t) => bool,
      ~number: Exp.t => int,
      e: Exp.t,
    )
    : option(side) => {
  let partial = ref(Int.Set.empty);
  let is_number = (e: Exp.t): bool =>
    typ_of(info_map, e)
    |> Option.exists(~f=ty =>
         switch (Typ.term_of(ty)) {
         | Atom(cls') => Atom.equal_cls(cls, cls')
         /* Whatever the form, it is not the type asked for. */
         | _ => false
         }
       );
  let opaque = (e: Exp.t): option(Polynomial.t) =>
    if (has_hole(e)) {
      None;
    } else {
      let n = number(strip_idle_ascriptions(info_map, e));
      partial := Set.add(partial^, n);
      Some(Polynomial.unknown(n));
    };
  let rec read = (e: Exp.t): option(Polynomial.t) =>
    if (!is_number(e)) {
      None;
    } else {
      switch (Exp.term_of(e)) {
      | Atom(Int(n) | Nat(n)) => Some(Polynomial.const(n))
      | Atom(SInt(n)) => Some(Polynomial.const(Bigint.of_int(n)))
      | Var(x) when is_value(e, x) => Some(Polynomial.unknown(number(e)))
      | Parens(e)
      | Projector(_, e) => read(e)
      | Asc(e, _) when is_number(e) => read(e)
      | UnOp(Int(Minus) | SInt(Minus), e) =>
        let+ p = read(e);
        Polynomial.neg(p);
      | BinOp(Int(Plus) | SInt(Plus) | Nat(Plus), a, b) =>
        let* p = read(a);
        let+ q = read(b);
        Polynomial.add(p, q);
      | BinOp(Int(Minus) | SInt(Minus), a, b) =>
        let* p = read(a);
        let+ q = read(b);
        Polynomial.sub(p, q);
      | BinOp(Int(Times) | SInt(Times) | Nat(Times), a, b) =>
        let* p = read(a);
        let* q = read(b);
        Polynomial.mul(p, q);
      | BinOp(Int(Power) | SInt(Power) | Nat(Power), a, b) =>
        let* p = read(a);
        let* q = read(b);
        switch (Polynomial.to_const(q)) {
        | Some(n) when Bigint.(n >= zero) => Polynomial.pow(p, n)
        /* Not a polynomial, or always a failure. */
        | Some(_)
        | None => opaque(e)
        };
      /* Sound for any form, also one added later: an opaque operand is equal
         only to itself, and may have no value. */
      | _ => opaque(e)
      };
    };
  let+ polynomial = read(e);
  {
    polynomial,
    partial: partial^,
  };
};

let check_rewrite =
    (~ctx: SemanticCtx.t, ~goal: Exp.t, ~from_: Exp.t, ~to_: Exp.t): bool => {
  let statics = (ctx, e) => Statics.mk(CoreSettings.on, ctx, e) |> fst;
  let goal_ctx = SemanticCtx.get_ctx(ctx);
  let accepted = {
    /* The scope `from_` is in, where `to_` will be too. */
    let* scope =
      Statics.Map.ctx_of(Exp.rep_id(from_), statics(goal_ctx, goal));
    /* A variable bound inside the goal, by a `fun` say, need not stand for a
       value: evaluation goes on past an argument that failed. */
    let is_value = (info_map, e, x) => {
      let binder = ctx =>
        Ctx.lookup_var(ctx, x) |> Option.map(~f=(v: Ctx.var_entry) => v.id);
      let binder_here =
        Statics.Map.ctx_of(Exp.rep_id(e), info_map)
        |> Option.bind(~f=binder);
      Option.is_some(binder_here)
      && Option.equal(Id.equal, binder_here, binder(goal_ctx));
    };
    let number = numbering();
    let read = (cls, e) => {
      /* The body of a function unrolled twice has the same ids twice. */
      let e = Exp.replace_all_ids(e);
      let info_map = statics(scope, e);
      read_side(~info_map, ~cls, ~is_value=is_value(info_map), ~number, e);
    };
    List.find_map([Int, SInt, Nat]: list(Atom.cls), ~f=cls =>
      Option.both(read(cls, from_), read(cls, to_))
    );
  };
  switch (accepted) {
  | Some((from_, to_)) =>
    Polynomial.equal(from_.polynomial, to_.polynomial)
    && Set.equal(from_.partial, to_.partial)
  | None => false
  };
};

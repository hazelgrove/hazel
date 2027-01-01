open Util;
open Language;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type refusal =
  | UnknownType
  | Float
  | HasHole
  | TooLarge
  | NotEqual;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type result =
  | Valid
  | Refused(refusal);

let refusal_message =
  fun
  | UnknownType => "Add a type annotation such as : Int to the untyped operand"
  | Float => "Algebra does not support Float (floating-point arithmetic rounds)"
  | HasHole => "Algebra cannot rewrite expressions with holes"
  | TooLarge => "Expression is too large for algebra to expand"
  | NotEqual => "Algebra can't show that these are equal";

/* Statics visits the whole operand, including the patterns, annotations
   and module members inside opaque terms. Holes need not be errors. */
let is_hole = (info: Info.t) =>
  switch (Info.cls_of(info)) {
  | Exp(EmptyHole | Invalid | MultiHole)
  | Pat(EmptyHole | Invalid | MultiHole)
  | Typ(EmptyHole | Invalid | MultiHole)
  | TPat(EmptyHole | Invalid | MultiHole)
  | MPat(EmptyHole | Invalid | MultiHole)
  | Mod(EmptyHole | Invalid | MultiHole)
  | Sig(EmptyHole | Invalid | MultiHole)
  | Label(EmptyHole | Invalid | MultiHole)
  | Hyp(EmptyHole | Invalid | MultiHole)
  /* Quoted expressions and types also have explicit holes, written
     _ and ? respectively, distinct from the editor's empty slots. */
  | Drv(Exp(Hole(_) | ExpHole) | Typ(Hole(_) | TypHole))
  | Drv(Pat(Hole(_)) | TPat(Hole(_))) => true
  | Exp(DynamicErrorHole | Deferral | Undefined | Atom(_))
  | Exp(DrvQuote | ListLit | Constructor | Fun | TypFun)
  | Exp(LabelLit | TupleExtension | Tuple | Dot)
  | Exp(ModuleProjection | TupleProjection | ModuleMember | Var)
  | Exp(Let | Theorem | Forall | FixF | TyAlias | Use | Ap)
  | Exp(TypAp | DeferredAp | If | Seq | Test | HintedTest)
  | Exp(Filter | Closure | Parens | Projector | Cons | UnOp(_))
  | Exp(BinOp(_) | BuiltinFun | Match | Asc | LivelitName)
  | Exp(LivelitAp | ListConcat | Module | ModuleExp)
  | Pat(Wild | Atom(_) | ListLit | Constructor | Cons | Var)
  | Pat(LabelLit | Tuple | Parens | Projector | ApFunc | ApCons)
  | Pat(Asc)
  | Typ(Atom(_) | DynamicType | DrvQuoteTy | SynSwitch | Internal | Arrow)
  | Typ(Prod | Label | Sum | List | Var | Constructor | Deferral)
  | Typ(ModuleRef | ModuleProjection | ModuleMember | Parens)
  | Typ(Projector | Rec | Poly | TypAbs | TypParamAp | TypTuple)
  | Typ(ProdProjection | ProdExtension | Sig | TypeMember)
  | TPat(Var | Param | Tuple | Parens)
  | MPat(Var | Asc)
  | Mod(ModLet | ModType | ModExp | ModuleMod | ModVal)
  | Sig(SigLet | SigTypeAbstract | SigType | SigModule)
  | Label(Label | ExplicitNonlabel)
  | Hyp(Var)
  | Rul(_)
  | Drv(Exp(Var | Quote | Parens | Tuple | Val | Eval | Entail | Consistent))
  | Drv(Exp(MatchedArrow | MatchedProd | MatchedSum | Ctx | Cons | Concat))
  | Drv(Exp(Type | HasType | Syn | Ana | And | Or | Impl | Truth | Falsity))
  | Drv(Exp(NumLit | Neg | BinOp(_) | True | False | If | Let | Fix | Fun))
  | Drv(Exp(Ap | Pair | Triv | PrjL | PrjR))
  | Drv(Exp(InjL | InjR | Case | Roll | Unroll))
  | Drv(Pat(Quote | Var | Cast | InjL | InjR | Ap | Pair | Parens))
  | Drv(Typ(Quote | Var | Parens | Num | Bool | Unit))
  | Drv(Typ(Arrow | Prod | Sum | Rec))
  | Drv(TPat(Quote | Var))
  | Secondary(_) => false
  };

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

let ( let* ) = (r, f) => Result.bind(r, ~f);
let (let+) = (r, f) => Result.map(r, ~f);
let bounded = p => Result.of_option(p, ~error=TooLarge);

/* Use the operand's own type. The type statics settles on after an
   inconsistent use (a Float in x - x) can be the expected Int. */
let number_type = (info_map, e) =>
  switch (Statics.Map.lookup_exp(Exp.rep_id(e), info_map)) {
  | None => Error(NotEqual)
  | Some(info) =>
    switch (Typ.view(info.ctx, info.syn_ty)) {
    | Atom((Int | SInt | Nat) as cls) => Ok(cls)
    | Atom(Float) => Error(Float)
    | Unknown(_) => Error(UnknownType)
    /* No other type supports these polynomial laws. */
    | _ => Error(NotEqual)
    }
  };

/* A binder inside the goal, e.g. a function parameter, can stand for
   a failed computation. Only the goal's variables range over values. */
let is_value = (goal_ctx, scope, x) => {
  let binder = ctx =>
    Ctx.lookup_var(ctx, x) |> Option.map(~f=(v: Ctx.var_entry) => v.id);
  let here = binder(scope);
  Option.is_some(here) && Option.equal(Id.equal, here, binder(goal_ctx));
};

let read_side = (~scope, ~goal_ctx, ~number, e) => {
  /* Unrolling a function can give two occurrences the same id. */
  let e = Exp.replace_all_ids(e);
  let (info_map, _) = Statics.mk(CoreSettings.on, scope, e);
  let* () =
    if (Id.Map.exists(info_map, ~f=is_hole)) {
      Error(HasHole);
    } else if (Id.Map.exists(info_map, ~f=Info.is_error)) {
      Error(NotEqual);
    } else {
      Ok();
    };
  let* cls = number_type(info_map, e);
  let partial = ref(Int.Set.empty);
  let opaque = e => {
    let n = number(e);
    partial := Set.add(partial^, n);
    Ok(Polynomial.unknown(n));
  };
  let rec read = (e: Exp.t): Stdlib.result(Polynomial.t, refusal) => {
    let* actual = number_type(info_map, e);
    let* () = Atom.equal_cls(cls, actual) ? Ok() : Error(NotEqual);
    switch (Exp.term_of(e)) {
    | Atom(Int(n) | Nat(n)) => Ok(Polynomial.const(n))
    | Atom(SInt(n)) => Ok(Polynomial.const(Bigint.of_int(n)))
    | Var(x) when is_value(goal_ctx, scope, x) =>
      Ok(Polynomial.unknown(number(e)))
    | Parens(e)
    | Projector(_, e)
    | Asc(e, _) => read(e)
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
      bounded(Polynomial.mul(p, q));
    | BinOp(Int(Power) | SInt(Power) | Nat(Power), a, b) =>
      let* p = read(a);
      let* q = read(b);
      switch (Polynomial.to_const(q)) {
      | Some(n) when Bigint.(n >= zero) => bounded(Polynomial.pow(p, n))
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
  (
    cls,
    {
      polynomial,
      partial: partial^,
    },
  );
};

let check_rewrite =
    (~ctx: SemanticCtx.t, ~goal: Exp.t, ~from_: Exp.t, ~to_: Exp.t): result => {
  /* These are elaborated terms. Never choose their operators again. */
  let goal_ctx = Ctx.set_use_mode(SemanticCtx.get_ctx(ctx), None);
  let (info_map, _) = Statics.mk(CoreSettings.on, goal_ctx, goal);
  let check = {
    let* scope =
      Result.of_option(
        Statics.Map.ctx_of(Exp.rep_id(from_), info_map),
        ~error=NotEqual,
      );
    let read = read_side(~scope, ~goal_ctx, ~number=numbering());
    let* (l, a) = read(from_);
    let+ (r, b) = read(to_);
    Atom.equal_cls(l, r)
    && Polynomial.equal(a.polynomial, b.polynomial)
    && Set.equal(a.partial, b.partial);
  };
  switch (check) {
  | Ok(true) => Valid
  | Ok(false) => Refused(NotEqual)
  | Error(reason) => Refused(reason)
  };
};

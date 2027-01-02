open Alcotest;
open Language;

/* `Statics.mk` memoizes on polymorphic compare, which takes 0.0 and -0.0 as
   equal, so its key also carries the bits of every float literal: in the
   expression, the expected type and the ctx. Each test runs statics twice on
   the same expression (same ids), changing only a signed zero in a type hole
   (same ids too), and checks the second run's info shows the new zero rather
   than the cached first run's. */

let bits_testable = testable(Fmt.int64, Int64.equal);

/* `type_hole(x)`, with the same ids for every `x`. */
let type_hole: float => Typ.t = {
  let typ_tag = IdTagged.IdTag.fresh();
  let exp_tag = IdTagged.IdTag.fresh();
  x =>
    IdTagged.FreshGrammar.(
      Typ.unknown(
        ~ann=typ_tag,
        Hole(MultiHole([Exp(Exp.float(~ann=exp_tag, x))])),
      )
    );
};

/* The bits of the literal in `type_hole(x)`. */
let hole_bits = (t: Typ.t): int64 =>
  switch (t.term) {
  | Unknown(Hole(MultiHole([Exp({ term: Atom(Float(x)), _ })]))) =>
    Util.FloatUtil.bits(x)
  /* Intentionally fails on any other shape: every type handed in here is
     the `type_hole(x)` this fixture built (or its copy in the statics info),
     so any other shape means statics rewrote it, which is itself a bug the
     test should report rather than read past. */
  | _ =>
    fail("expected a type hole holding a float literal, got " ++ Typ.show(t))
  };

let root_info = ((m, _): (Statics.Map.t, Exp.t), e: Exp.t): Info.exp =>
  switch (Statics.Map.lookup_exp(IdTagged.rep_id(e), m)) {
  | Some(info) => info
  | None => fail("no expression info at the root")
  };

let ctx_init = () => Builtins.ctx_init(Some(Int));

let ana_signed_zero = (~from, ~to_) =>
  test_case(
    Printf.sprintf("expected type type_hole(%h) -> type_hole(%h)", from, to_),
    `Quick,
    () => {
      let e = IdTagged.FreshGrammar.Exp.empty_hole();
      let run = x =>
        root_info(
          Statics.mk(~ana=type_hole(x), CoreSettings.on, ctx_init(), e),
          e,
        ).
          ana;
      check(
        bits_testable,
        "first run",
        Util.FloatUtil.bits(from),
        hole_bits(run(from)),
      );
      check(
        bits_testable,
        "second run",
        Util.FloatUtil.bits(to_),
        hole_bits(run(to_)),
      );
    },
  );

let ctx_signed_zero = (~from, ~to_) =>
  test_case(
    Printf.sprintf(
      "ctx binding y : type_hole(%h) -> type_hole(%h)",
      from,
      to_,
    ),
    `Quick,
    () => {
      let e = IdTagged.FreshGrammar.Exp.var("y");
      let id = Id.mk();
      let ctx = x =>
        Ctx.extend(
          ctx_init(),
          VarEntry({
            name: TyVar.of_written("y"),
            id,
            typ: type_hole(x),
            custom_statics: None,
            known: Known.nothing,
          }),
        );
      let run = x => {
        let info = root_info(Statics.mk(CoreSettings.on, ctx(x), e), e);
        switch (Ctx.lookup_var(info.ctx, "y")) {
        | Some({ typ, _ }) => hole_bits(typ)
        | None => fail("y is unbound in the root's ctx")
        };
      };
      check(
        bits_testable,
        "first run",
        Util.FloatUtil.bits(from),
        run(from),
      );
      check(
        bits_testable,
        "second run",
        Util.FloatUtil.bits(to_),
        run(to_),
      );
    },
  );

/* `FloatLitBits.of_key` walks each shared environment node once. A closure
   bound in an environment usually closes over that environment's earlier
   suffix, so walking every closure's environment in full would re-walk the
   shared suffixes: 2^n float visits for the chain below, against n + 1. */

let float_bits = x => Util.FloatUtil.bits(x);

let key_bits = e =>
  FloatLitBits.of_key(
    ~ana=IdTagged.FreshGrammar.Typ.unknown(Internal),
    ~ctx=Ctx.empty,
    e,
  );

let has_zero = e => FloatLitBits.has_signed_zero(key_bits(e));

let has_signed_zero_predicate =
  test_case(
    "has_signed_zero: false on zero-free keys, true on 0.0 and -0.0",
    `Quick,
    () => {
      module E = IdTagged.FreshGrammar.Exp;
      check(bool, "int", false, has_zero(E.int(3)));
      check(bool, "nonzero float", false, has_zero(E.float(1.5)));
      check(bool, "negative float", false, has_zero(E.float(-2.5)));
      check(bool, "nan", false, has_zero(E.float(Float.nan)));
      check(bool, "empty key", false, has_zero(E.empty_hole()));
      check(bool, "0.0", true, has_zero(E.float(0.0)));
      check(bool, "-0.0", true, has_zero(E.float(-0.0)));
      check(
        bool,
        "nested -0.0",
        true,
        has_zero(E.tuple([E.int(1), E.float(-0.0)])),
      );
    },
  );

/* The type forms of parameterized types, and the patterns that bind their
   parameters, each holding a -0.0 the key has to reach. */
let signed_zero_in_binders =
  test_case(
    "has_signed_zero: inside parameterized types and binder patterns",
    `Quick,
    () => {
      module E = IdTagged.FreshGrammar.Exp;
      let ty = (term: Typ.term) => Typ.fresh(term);
      let tp = (term: TPat.term) => TPat.fresh(term);
      let zero = type_hole(-0.0);
      let int_ = ty(Atom(Int));
      let a = tp(Var(TyVar.of_written("a")));
      let zero_tp = tp(MultiHole([Typ(zero)]));
      let in_typ = (t: Typ.t) => has_zero(E.asc(E.empty_hole(), t));
      let in_binder = p => in_typ(ty(TypAbs(p, int_)));
      check(bool, "TypParamAp", true, in_typ(ty(TypParamAp(int_, zero))));
      check(bool, "TypTuple", true, in_typ(ty(TypTuple([int_, zero]))));
      check(bool, "TypAbs", true, in_typ(ty(TypAbs(a, zero))));
      check(bool, "Parens pattern", true, in_binder(tp(Parens(zero_tp))));
      check(
        bool,
        "Param pattern",
        true,
        in_binder(tp(Param(a, [zero_tp]))),
      );
      check(
        bool,
        "Tuple pattern",
        true,
        in_binder(tp(Tuple([a, zero_tp]))),
      );
    },
  );

/* `closure(env_n, body)`, where env_0 is empty and env_(i+1) extends env_i
   with a closure over env_i whose body is the literal `lit(i)`. */
let closure_chain = (~n, ~body: float, ~lit: int => float): Exp.t => {
  let rec go = (i, env) =>
    i == n
      ? env
      : go(
          i + 1,
          Environment.extend(
            env,
            (
              "f" ++ string_of_int(i),
              IdTagged.FreshGrammar.Exp.(closure(env, float(lit(i)))),
            ),
          ),
        );
  IdTagged.FreshGrammar.Exp.(
    closure(go(0, Environment.empty), float(body))
  );
};

let closure_chain_linear = n =>
  test_case(
    Printf.sprintf("chain of %d closures over shared envs is linear", n),
    `Quick,
    () => {
      let { FloatLitBits.bits, envs } =
        key_bits(closure_chain(~n, ~body=0.5, ~lit=Float.of_int));
      check(int, "one entry per float literal", n + 1, List.length(bits));
      check(
        list(bits_testable),
        "each literal's bits, once",
        List.sort(
          ~compare=Int64.compare,
          [
            float_bits(0.5),
            ...List.init(n, ~f=i => float_bits(Float.of_int(i))),
          ],
        ),
        List.sort(~compare=Int64.compare, bits),
      );
      /* n env nodes walked from the root closure, then one hit on a walked
         node for each of the n - 1 closures over a nonempty env. */
      check(
        int,
        "one entry per env node reached",
        2 * n - 1,
        List.length(envs),
      );
    },
  );

/* Deduplication must not hide a float: flipping the sign of a zero deep in
   the chain still changes the key. */
let closure_chain_signed_zero =
  test_case(
    "signed zero deep in a closure chain changes the key",
    `Quick,
    () => {
      let chain = z =>
        key_bits(closure_chain(~n=20, ~body=1.0, ~lit=i => i == 0 ? z : 1.0)).
          bits;
      check(
        bool,
        "0.0 vs -0.0",
        false,
        List.equal(Int64.equal, chain(0.0), chain(-0.0)),
      );
    },
  );

/* FloatLitBits uses physical sharing. Give the copies the same
   id deliberately, as in the reuse-index test below. */
let same_id_copy_walked =
  test_case(
    "an env copy reusing ids is still walked",
    `Quick,
    () => {
      let id = Id.mk();
      let node = x =>
        Environment.extend(
          ~id,
          Environment.empty,
          ("x", IdTagged.FreshGrammar.Exp.float(x)),
        );
      let env = node(0.0);
      let copy = node(-0.0);
      let { FloatLitBits.bits, envs: _ } =
        key_bits(
          IdTagged.FreshGrammar.Exp.(
            tuple([closure(env, empty_hole()), closure(copy, empty_hole())])
          ),
        );
      check(
        list(bits_testable),
        "both zeros",
        List.sort(
          ~compare=Int64.compare,
          [float_bits(0.0), float_bits(-0.0)],
        ),
        List.sort(~compare=Int64.compare, bits),
      );
    },
  );

/* Keys that differ only in sharing get different `envs`, so the shorter
   `bits` of the shared one can't alias the other's. */
let sharing_recorded =
  test_case(
    "sharing vs an unshared copy gives different envs",
    `Quick,
    () => {
      let env =
        Environment.extend(
          Environment.empty,
          ("x", IdTagged.FreshGrammar.Exp.float(0.0)),
        );
      let pair = env2 =>
        key_bits(
          IdTagged.FreshGrammar.Exp.(
            tuple([closure(env, empty_hole()), closure(env2, empty_hole())])
          ),
        );
      let shared = pair(env);
      let copied = pair(Environment.map(Fn.id, env));
      check(int, "shared: walked once", 1, List.length(shared.bits));
      check(int, "copied: walked twice", 2, List.length(copied.bits));
      check(
        bool,
        "envs differ",
        false,
        List.equal(Int.equal, shared.envs, copied.envs),
      );
    },
  );

/* Closures over [A,B,A] and [A,B,B]: three closures in a tuple, over the env
   nodes A, B and then a reuse of A (first key) or of B (second). A and B
   share one id and hold opposite signed zeros, and both keys walk exactly
   A and B, so only the index each reuse records tells the keys apart; a
   reuse recorded as index 0 for both would let them alias. */
let reuse_index_distinguished =
  test_case(
    "closures over [A,B,A] vs [A,B,B] record distinct reuse indices",
    `Quick,
    () => {
      let id = Id.mk();
      let node = x =>
        Environment.extend(
          ~id,
          Environment.empty,
          ("v", IdTagged.FreshGrammar.Exp.float(x)),
        );
      let a = node(0.0);
      let b = node(-0.0);
      let key = third =>
        key_bits(
          IdTagged.FreshGrammar.Exp.(
            tuple([
              closure(a, empty_hole()),
              closure(b, empty_hole()),
              closure(third, empty_hole()),
            ])
          ),
        );
      let aba = key(a);
      let abb = key(b);
      check(list(bits_testable), "same float bits", aba.bits, abb.bits);
      check(int, "A, B walked once each", 2, List.length(aba.bits));
      check(list(int), "[A,B,A] reuses walk 0", [0, (-1), (-1)], aba.envs);
      check(list(int), "[A,B,B] reuses walk 1", [1, (-1), (-1)], abb.envs);
    },
  );

/* The same [A,B,A] / [A,B,B] keys through `Statics.mk` itself: the keys are
   compare-equal (same ids throughout, and 0.0 = -0.0), so only the cache's
   environment comparison stops the second call reusing the first's result. */
let reuse_index_through_mk =
  test_case(
    "Statics.mk recomputes for [A,B,B] after [A,B,A]",
    `Quick,
    () => {
      module E = IdTagged.FreshGrammar.Exp;
      let id = Id.mk();
      let float_tag = IdTagged.IdTag.fresh();
      let node = x =>
        Environment.extend(
          ~id,
          Environment.empty,
          ("v", E.float(~ann=float_tag, x)),
        );
      let a = node(0.0);
      let b = node(-0.0);
      let tuple_tag = IdTagged.IdTag.fresh();
      let first = E.closure(a, E.empty_hole());
      let second = E.closure(b, E.empty_hole());
      let c3_tag = IdTagged.IdTag.fresh();
      let body = E.empty_hole();
      let key = third =>
        E.tuple(
          ~ann=tuple_tag,
          [first, second, E.closure(~ann=c3_tag, third, body)],
        );
      let run = e => {
        let (_, elab) = Statics.mk(CoreSettings.on, ctx_init(), e);
        key_bits(elab).envs;
      };
      let aba = key(a);
      let abb = key(b);
      check(int, "same polymorphic key", 0, Poly.compare(aba, abb));
      check(list(int), "[A,B,A] reuses walk 0", [0, (-1), (-1)], run(aba));
      check(list(int), "[A,B,B] reuses walk 1", [1, (-1), (-1)], run(abb));
    },
  );

let call_projection = x => {
  let fn = Typ.temp(Var(TyVar.of_written("f")));
  let arg = Typ.temp(Path(Literal(Float(x))));
  Typ.project(Typ.temp(Path(Call(fn, arg))), ["T"]);
};

let path_argument =
  test_case(
    "the key keeps a signed zero inside a value path",
    `Quick,
    () => {
      let bits = x => {
        let ana = call_projection(x);
        FloatLitBits.of_key(~ana, ~ctx=Ctx.empty, Exp.fresh(EmptyHole)).bits;
      };
      List.iter([0.0, (-0.0)], ~f=x =>
        check(
          list(bits_testable),
          "argument bits",
          [float_bits(x)],
          bits(x),
        )
      );
    },
  );

/* Every edit of a large program makes a new one, and what is kept of each is
   large, so those of long ago are let go. Asked by whether the result is the
   very same object. */
let few_large_ones_kept =
  test_case(
    "A few large programs are remembered, beside many small ones",
    `Quick,
    () => {
      /* Just over the 500 that Statics.by_key takes for large. */
      let large = 510;
      let program = size =>
        IdTagged.FreshGrammar.Exp.(tuple(List.init(size, ~f=n => int(n))));
      let run = e => fst(Statics.mk(CoreSettings.on, ctx_init(), e));
      let kept = e => {
        let result = run(e);
        () => phys_equal(run(e), result);
      };
      let first = kept(program(large));
      for (_ in 1 to 100) {
        ignore(run(program(2)));
      };
      let small = kept(program(2));
      let second = kept(program(large));
      for (_ in 1 to 14) {
        ignore(run(program(large)));
      };
      check(bool, "after 15 others", true, first());
      /* After the second came these 14, the first again, and now one more. */
      ignore(run(program(large)));
      check(bool, "after 16 others", false, second());
      check(bool, "a small one, after them", true, small());
      for (_ in 1 to 63) {
        ignore(run(program(2)));
      };
      check(bool, "after 63 small ones", true, small());
      for (_ in 1 to 64) {
        ignore(run(program(2)));
      };
      check(bool, "after 64 small ones", false, small());
    },
  );

/* Keep every id fixed across calls so that only the exported type can
   distinguish the two keys. */
let checked_export = () => {
  let mod_tag = IdTagged.IdTag.fresh();
  let item = Mod.fresh(ModVal("x", Exp.fresh(EmptyHole)));
  let mk_mod = (ty): Exp.t => {
    term: Module([Mod.with_exports([("x", ty)], item)]),
    annotation: mod_tag,
  };
  let read = e => {
    let (_, elab) = Statics.mk(CoreSettings.on, ctx_init(), e);
    switch (elab.term) {
    | Module([item]) =>
      switch (Mod.exported(item)) {
      | [("x", ty)] => ty
      /* The fixture exports only x. Losing it or adding another name
         would change the signature whose cached type we are testing. */
      | _ => fail("expected exported type for x")
      }
    /* Only the original one-item module lets us read back the checked
       annotation on that same item after elaboration. */
    | _ => fail("expected Module")
    };
  };
  (mk_mod, read);
};

let checked_export_signed_zero =
  test_case(
    "the key keeps a signed zero inside a module item's checked exports",
    `Quick,
    () => {
      let (mk_mod, read) = checked_export();
      let bits = x => key_bits(mk_mod(type_hole(x))).bits;
      List.iter([0.0, (-0.0)], ~f=x =>
        check(
          list(bits_testable),
          "checked export bits",
          [float_bits(x)],
          bits(x),
        )
      );
      let run = x => hole_bits(read(mk_mod(type_hole(x))));
      check(bits_testable, "first +0.0", float_bits(0.0), run(0.0));
      check(bits_testable, "then -0.0", float_bits(-0.0), run(-0.0));
    },
  );

/* As for the closures in reuse_index_through_mk, both walks see A and B.
   The sign of the third entry depends on which of the two it shares. */
let hidden_export_sharing =
  test_case(
    "a checked export remembers which known part supplied a signed zero",
    `Quick,
    () => {
      let (mk_mod, read) = checked_export();
      let part = x =>
        Known.elements(Known.at(Typ.temp(Path(Literal(Float(x))))));
      let a = part(0.0);
      let b = part(-0.0);
      let name = TyVar.of_written("p");
      let entry =
        Grammar.Unlabeled(Typ.temp(List(Typ.temp(Atom(Float)))));
      let typ = Typ.temp(Prod([entry, entry, entry]));
      let fn = Typ.temp(Var(TyVar.of_written("f")));
      let key = third => {
        let known = Known.entries([a, b, third]);
        let arg =
          Typ.temp(
            Path(
              Hidden({
                name,
                thing: One(name),
                typ,
                known,
              }),
            ),
          );
        mk_mod(Typ.project(Typ.temp(Path(Call(fn, arg))), ["T"]));
      };
      let aba = key(a);
      let abb = key(b);
      check(int, "same polymorphic key", 0, Poly.compare(aba, abb));
      let third = e => {
        let h = List.hd_exn(TypWalk.hidden_in(read(e)));
        switch (Known.element_of(Known.entry(h.known, 2)).at) {
        | Some({ term: Path(Literal(Float(x))), _ }) => float_bits(x)
        /* The third list has a known float literal in both inputs.
           Any other shape loses the value whose sign is being checked. */
        | _ => fail("expected a known float")
        };
      };
      check(bits_testable, "third A", float_bits(0.0), third(aba));
      check(bits_testable, "third B", float_bits(-0.0), third(abb));
    },
  );

/* A selection keeps its projected type only while its recorded owner
   agrees with the current receiver, including the signs of literal arguments. */
let selection_owner =
  test_case(
    "a cached selection checks the sign of zero in its recorded owner",
    `Quick,
    () => {
      let (ctx, _) =
        Test_Statics_Naming.last(
          "fun (f:Float -> {type T; let v:T}) -> let m = f(0.0) in let it = 0 in it",
        );
      let fn =
        Typ.temp(Var(Option.value_exn(Ctx.lookup_var(ctx, "f")).name));
      let receiver = Exp.fresh(Var("m"));
      let label = IdTagged.IdTag.fresh();
      let dot = IdTagged.IdTag.fresh();
      let selection = (x): Exp.t => {
        let owner =
          Typ.temp(Path(Call(fn, Typ.temp(Path(Literal(Float(x)))))));
        let member =
          IdTagged.FreshGrammar.Label.label(
            ~ann={
              ...label,
              checked: SelectedAt(owner),
            },
            "v",
          );
        {
          term: Dot(receiver, member),
          annotation: dot,
        };
      };
      let projected = e =>
        Typ.has_projection(
          root_info(Statics.mk(CoreSettings.on, ctx, e), e).elab_syn_ty,
        );
      let a = selection(0.0);
      let b = selection(-0.0);
      check(int, "same polymorphic key", 0, Poly.compare(a, b));
      check(
        bool,
        "different owner, fresh",
        false,
        projected(Exp.fresh(b.term)),
      );
      check(bool, "same owner", true, projected(a));
      check(bool, "different owner, cached", false, projected(b));
    },
  );

/* For type Tag(a) = Int, the literal in [Tag(f(-0.0).T)] occurs only
   in the recorded name of the list element. */
let named_export =
  test_case(
    "a checked export keeps the sign of zero in a type alias argument",
    `Quick,
    () => {
      let name = Typ.temp(Var(TyVar.of_written("Tag")));
      let make = x => {
        let called: IdTagged.IdTag.called = {
          name,
          args: [call_projection(x)],
        };
        Typ.temp(
          List(IdTagged.with_called([called], Typ.temp(Atom(Int)))),
        );
      };
      let verify = wrap => {
        let (mk_mod, read) = checked_export();
        let a = wrap(make(0.0));
        let b = wrap(make(-0.0));
        check(
          int,
          "same polymorphic key",
          0,
          Poly.compare(mk_mod(a), mk_mod(b)),
        );
        let same = Typ.equal_with_annotations;
        check(bool, "different arguments", false, same(a, b));
        check(bool, "first +0.0", true, same(a, read(mk_mod(a))));
        check(bool, "then -0.0", true, same(b, read(mk_mod(b))));
      };
      verify(Fn.id);
      /* Erasing m.T keeps the application for rechecking, including
         the name of the element in its argument. */
      let (ctx, _) =
        Test_Statics_Naming.last("fun (m:{type T(a)}) -> let it = 0 in it");
      let family = Test_Statics_Naming.read(ctx, "m.T");
      let erased = arg =>
        Typ.erase_hidden(ctx, Typ.temp(TypParamAp(family, arg)));
      verify(erased);
      /* The enclosing list must not prune the search before it reaches
         the erased application. */
      verify(arg => Typ.temp(List(erased(arg))));
    },
  );

let tests = (
  "Statics.MemoKey",
  [
    named_export,
    selection_owner,
    checked_export_signed_zero,
    hidden_export_sharing,
    few_large_ones_kept,
    path_argument,
    closure_chain_linear(20),
    closure_chain_linear(2000),
    closure_chain_signed_zero,
    same_id_copy_walked,
    has_signed_zero_predicate,
    signed_zero_in_binders,
    sharing_recorded,
    reuse_index_distinguished,
    reuse_index_through_mk,
    ana_signed_zero(~from=0.0, ~to_=-0.0),
    ana_signed_zero(~from=-0.0, ~to_=0.0),
    ctx_signed_zero(~from=0.0, ~to_=-0.0),
    ctx_signed_zero(~from=-0.0, ~to_=0.0),
  ],
);

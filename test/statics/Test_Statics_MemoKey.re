open Alcotest;
open Language;

/* `Statics.mk` memoizes on polymorphic compare, which takes 0.0 and -0.0 as
   equal, so its key also carries the bits of every float literal: in the
   expression, the expected type and the ctx. Each test runs statics twice on
   the same expression (same ids), changing only a signed zero in a proof type
   (same ids too), and checks the second run's info shows the new zero rather
   than the cached first run's. */

let bits_testable = testable(Fmt.int64, Int64.equal);

/* `ProofOf(x)`, with the same ids for every `x`. */
let proof_of: float => Typ.t = {
  let typ_tag = IdTagged.IdTag.fresh();
  let exp_tag = IdTagged.IdTag.fresh();
  x =>
    IdTagged.FreshGrammar.(
      Typ.proof_of(~ann=typ_tag, Exp.float(~ann=exp_tag, x))
    );
};

/* The bits of the literal in `proof_of(x)`. */
let proof_bits = (t: Typ.t): int64 =>
  switch (t.term) {
  | ProofOf({ term: Atom(Float(x)), _ }) => Util.FloatUtil.bits(x)
  /* Intentionally fails on any other shape: every type handed in here is
     the `proof_of(x)` this fixture built (or its copy in the statics info),
     so any other shape means statics rewrote it, which is itself a bug the
     test should report rather than read past. */
  | _ => fail("expected a ProofOf a float literal, got " ++ Typ.show(t))
  };

let root_info = ((m, _): (Statics.Map.t, Exp.t), e: Exp.t): Info.exp =>
  switch (Statics.Map.lookup_exp(IdTagged.rep_id(e), m)) {
  | Some(info) => info
  | None => fail("no expression info at the root")
  };

let ctx_init = () => Builtins.ctx_init(Some(Int));

let ana_signed_zero = (~from, ~to_) =>
  test_case(
    Printf.sprintf("expected type ProofOf(%h) -> ProofOf(%h)", from, to_),
    `Quick,
    () => {
      let e = IdTagged.FreshGrammar.Exp.empty_hole();
      let run = x =>
        root_info(
          Statics.mk(~ana=proof_of(x), CoreSettings.on, ctx_init(), e),
          e,
        ).
          ana;
      check(
        bits_testable,
        "first run",
        Util.FloatUtil.bits(from),
        proof_bits(run(from)),
      );
      check(
        bits_testable,
        "second run",
        Util.FloatUtil.bits(to_),
        proof_bits(run(to_)),
      );
    },
  );

/* A context must still contribute its literal after a walk where the
   expected type already supplied that same object, both alone and when
   extending an inert suffix like the builtins context. */
let ctx_after_shared_type =
  test_case(
    "context keeps its signed zero after sharing with the expected type",
    `Quick,
    () => {
      let ty = proof_of(-0.0);
      let entry =
        Ctx.VarEntry({
          name: "y",
          id: Id.mk(),
          typ: ty,
          custom_statics: None,
        });
      let e = IdTagged.FreshGrammar.Exp.empty_hole();
      let expected = [Util.FloatUtil.bits(-0.0)];
      List.iter(
        [("empty base", Ctx.empty), ("builtins base", ctx_init())],
        ~f=((label, base)) => {
          let ctx = Ctx.extend(base, entry);
          let walk = ana => FloatLitBits.of_key(~ana, ~ctx, e).bits;
          check(
            list(bits_testable),
            label ++ ": shared",
            expected,
            walk(ty),
          );
          check(
            list(bits_testable),
            label ++ ": context alone",
            expected,
            walk(IdTagged.FreshGrammar.Typ.unknown(Internal)),
          );
        },
      );
    },
  );

/* Reusing or extending a context after walking it under any incoming sharing
   state must give the exact same float bits and sharing trace as walking a
   freshly copied list of the same entries from scratch. */
let ctx_reuse_matches_fresh_walk = {
  module E = IdTagged.FreshGrammar.Exp;
  module T = IdTagged.FreshGrammar.Typ;
  let shared_zero = proof_of(-0.0);
  let shared_pos_zero = proof_of(0.0);
  let shared_env =
    Environment.extend(Environment.empty, ("e", E.float(-0.0)));
  let shared_closure_ty = T.proof_of(E.closure(shared_env, E.empty_hole()));
  let gen_entry =
    QCheck.Gen.(
      oneof([
        return(
          Ctx.VarEntry({
            name: "i",
            id: Id.mk(),
            typ: T.int(),
            custom_statics: None,
          }),
        ),
        return(
          Ctx.ConstructorEntry({
            name: "C",
            id: Id.mk(),
            typ: T.arrow(T.int(), T.float()),
            custom_statics: None,
          }),
        ),
        return(
          Ctx.TVarEntry({
            name: TyVar.of_written("A"),
            in_term: TyVar.of_written("A"),
            id: Id.mk(),
            written_at: None,
            kind: Abstract,
            typ_kind: TypKind.Type,
          }),
        ),
        return(
          Ctx.TVarEntry({
            name: TyVar.of_written("B"),
            in_term: TyVar.of_written("B"),
            id: Id.mk(),
            written_at: None,
            kind: Singleton(T.float()),
            typ_kind: TypKind.Type,
          }),
        ),
        return(
          Ctx.VarEntry({
            name: "z",
            id: Id.mk(),
            typ: shared_zero,
            custom_statics: None,
          }),
        ),
        return(
          Ctx.VarEntry({
            name: "p",
            id: Id.mk(),
            typ: shared_pos_zero,
            custom_statics: None,
          }),
        ),
        return(
          Ctx.TVarEntry({
            name: TyVar.of_written("Z"),
            in_term: TyVar.of_written("Z"),
            id: Id.mk(),
            written_at: None,
            kind: Singleton(proof_of(-0.0)),
            typ_kind: TypKind.Type,
          }),
        ),
        return(
          Ctx.VarEntry({
            name: "c",
            id: Id.mk(),
            typ: shared_closure_ty,
            custom_statics: None,
          }),
        ),
      ])
    );
  let gen_ana =
    QCheck.Gen.(
      oneof([
        return(T.unknown(Internal)),
        return(T.int()),
        return(shared_zero),
        return(shared_pos_zero),
        return(shared_closure_ty),
      ])
    );
  let gen_exp =
    QCheck.Gen.(
      oneof([
        return(E.empty_hole()),
        return(E.float(0.0)),
        return(E.float(-0.0)),
        return(E.closure(shared_env, E.float(1.0))),
      ])
    );
  let gen =
    QCheck.Gen.(
      let* use_builtins = bool;
      let* base_entries = list_size(int_range(0, 10), gen_entry);
      let* extra_entries = list_size(int_range(0, 4), gen_entry);
      let* ana1 = gen_ana;
      let* e1 = gen_exp;
      let* ana2 = gen_ana;
      let* e2 = gen_exp;
      return((use_builtins, base_entries, extra_entries, ana1, e1, ana2, e2))
    );
  let fresh_copy = (ctx: Ctx.t): Ctx.t =>
    Ctx.of_entries(~use_mode=ctx.use_mode, List.map(ctx.entries, ~f=Fn.id));
  let keys_equal = (a: FloatLitBits.t, b: FloatLitBits.t) =>
    List.equal(Int64.equal, a.bits, b.bits)
    && List.equal(Int.equal, a.envs, b.envs);
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="reused and extended contexts match a fresh float-key walk",
      ~count=200,
      QCheck.make(gen),
      ((use_builtins, base_entries, extra_entries, ana1, e1, ana2, e2)) => {
        let root = use_builtins ? ctx_init() : Ctx.empty;
        let base = List.fold(base_entries, ~init=root, ~f=Ctx.extend);
        let extended = List.fold(extra_entries, ~init=base, ~f=Ctx.extend);
        /* Warm the cache under a different sharing state on both base and
           extended before checking against fresh unshared lists. */
        ignore(FloatLitBits.of_key(~ana=ana1, ~ctx=base, e1));
        ignore(FloatLitBits.of_key(~ana=ana1, ~ctx=extended, e1));
        let base_reused = FloatLitBits.of_key(~ana=ana2, ~ctx=base, e2);
        let base_fresh =
          FloatLitBits.of_key(~ana=ana2, ~ctx=fresh_copy(base), e2);
        let ext_reused = FloatLitBits.of_key(~ana=ana2, ~ctx=extended, e2);
        let ext_fresh =
          FloatLitBits.of_key(~ana=ana2, ~ctx=fresh_copy(extended), e2);
        keys_equal(base_reused, base_fresh)
        && keys_equal(ext_reused, ext_fresh);
      },
    ),
  );
};

let ctx_signed_zero = (~from, ~to_) =>
  test_case(
    Printf.sprintf("ctx binding y : ProofOf(%h) -> ProofOf(%h)", from, to_),
    `Quick,
    () => {
      let e = IdTagged.FreshGrammar.Exp.var("y");
      let id = Id.mk();
      let ctx = x =>
        Ctx.extend(
          ctx_init(),
          VarEntry({
            name: "y",
            id,
            typ: proof_of(x),
            custom_statics: None,
          }),
        );
      let run = x => {
        let info = root_info(Statics.mk(CoreSettings.on, ctx(x), e), e);
        switch (Ctx.lookup_var(info.ctx, "y")) {
        | Some({ typ, _ }) => proof_bits(typ)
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
      let zero = ty(ProofOf(E.float(-0.0)));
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

/* Sharing is by physical identity, not by env id: `Environment.map` keeps
   ids, so a mapped copy with a different float is still walked. */
let same_id_copy_walked =
  test_case(
    "an env copy reusing ids is still walked",
    `Quick,
    () => {
      let env =
        Environment.extend(
          Environment.empty,
          ("x", IdTagged.FreshGrammar.Exp.float(0.0)),
        );
      let copy =
        Environment.map(_ => IdTagged.FreshGrammar.Exp.float(-0.0), env);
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

let tests = (
  "Statics.MemoKey",
  [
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
    ctx_after_shared_type,
    ctx_reuse_matches_fresh_walk,
    ctx_signed_zero(~from=0.0, ~to_=-0.0),
    ctx_signed_zero(~from=-0.0, ~to_=0.0),
  ],
);

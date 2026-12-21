open Alcotest;
open Language;

/* `Statics.mk` memoizes on polymorphic compare, which takes 0.0 and -0.0 as
   equal, so its key also carries the bits of every float literal: in the
   expression, the expected type and the ctx. Each test runs statics twice on
   the same expression (same ids), changing only a signed zero in a proof type
   (same ids too), and checks the second run's info shows the new zero rather
   than the cached first run's. */

let bits = testable(Fmt.int64, Int64.equal);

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
  | _ => fail("expected a ProofOf a float literal, got " ++ Typ.show(t))
  };

let root_info = ((m, _): (Statics.Map.t, Exp.t), e: Exp.t): Info.exp =>
  switch (Id.Map.find(m, IdTagged.rep_id(e))) {
  | Some(InfoExp(info)) => info
  | _ => fail("no expression info at the root")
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
        bits,
        "first run",
        Util.FloatUtil.bits(from),
        proof_bits(run(from)),
      );
      check(
        bits,
        "second run",
        Util.FloatUtil.bits(to_),
        proof_bits(run(to_)),
      );
    },
  );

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
      check(bits, "first run", Util.FloatUtil.bits(from), run(from));
      check(bits, "second run", Util.FloatUtil.bits(to_), run(to_));
    },
  );

let tests = (
  "Statics.MemoKey",
  [
    ana_signed_zero(~from=0.0, ~to_=-0.0),
    ana_signed_zero(~from=-0.0, ~to_=0.0),
    ctx_signed_zero(~from=0.0, ~to_=-0.0),
    ctx_signed_zero(~from=-0.0, ~to_=0.0),
  ],
);

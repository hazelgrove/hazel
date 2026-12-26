open Alcotest;
open Language;

let long = members => {
  let bindings =
    List.init(4000, ~f=i =>
      (
        Pat.fresh(Var("x" ++ Int.to_string(i))),
        Exp.fresh(Atom(Bool(true))),
      )
    );
  let e =
    members
      ? Exp.fresh(
          Module(
            List.map(bindings, ~f=((p, d)) => Mod.fresh(ModLet(p, d))),
          ),
        )
      : List.fold(
          List.rev(bindings),
          ~init=Exp.fresh(Var("x3999")),
          ~f=(rest, (p, d)) =>
          Exp.fresh(Let(p, d, rest))
        );
  let (m, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);
  check(int, "no errors", 0, List.length(Statics.Map.error_ids(m)));
  List.iter(bindings, ~f=((p, _)) =>
    if (Option.is_none(Statics.Map.lookup_pat(Pat.rep_id(p), m))) {
      fail("missing binder");
    }
  );
};

let tests = (
  "TypesByDefinition",
  [
    test_case("4000 lets", `Slow, () => long(false)),
    test_case("4000 members", `Slow, () => long(true)),
  ],
);

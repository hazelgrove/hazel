open Alcotest;
open Language;
open Test_Statics_Prelude;

/* The type statics gives the pattern [name] in [input] */
let binder_ty = (input, name): Ty.t => {
  let found =
    Id.Map.fold(
      (_id, info: Info.t, acc) =>
        switch (info) {
        | InfoPat({user_term: {term: Var(n), _}, ty, _})
            when String.equal(Language.WrittenVar.to_string(n), name) =>
          Some(ty)
        | _ => acc
        },
      statics(parse_exp(input)),
      None,
    );
  switch (found) {
  | Some(ty) => ty
  | None => fail("no pattern info for " ++ name)
  };
};

let tests = (
  "Statics: proof types",
  [
    test_case(
      "A theorem's proof type holds its proposition elaborated", `Quick, () =>
      switch (binder_ty("use SInt in theorem t = 1 == 1 in t", "t").term) {
      | ProofOf({term: BinOp(_, {term: Atom(lit), _}, _), _}) =>
        check(
          bool,
          "the literal is elaborated in the `use SInt` scope",
          true,
          Atom.equal(lit, SInt(1)),
        )
      | _ => fail("not a proof type of a comparison")
      }
    ),
    test_case(
      "A written proof type is elaborated as the theorem's is", `Quick, () =>
      check(
        int,
        "no errors",
        0,
        List.length(
          errors(
            statics(
              parse_exp(
                "use SInt in theorem t = 1 == 1 in (t : proof_of 1 == 1 end)",
              ),
            ),
          ),
        ),
      )
    ),
  ],
);

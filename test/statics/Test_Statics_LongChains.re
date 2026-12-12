open Alcotest;
open Language;

/* A long chain of bindings must not cost statics a stack frame per binding
   (#2611). Analyzing each binding's body by recursion made the depth of the
   stack grow with the length of the program: in the browser, whose stack is
   about 1 MB, a chain of 200 lets overflowed it ("Exception during
   Calculate: Stack overflow"). The chain is now a loop.

   The tests run with an 8 MB stack (run_node.sh), on which the recursive
   statics managed about 750 lets in a dev build (about 10 KB of stack a
   let). This chain is several times that, so a binding form whose body goes
   back to recursion fails here, with a stack overflow, rather than in a
   browser on a long program. Measured with node's default stack of 984 KB,
   the browser's size: 19 lets before, over 20,000 after. */

let n_bindings = 4000;

let int = (i: int): Exp.t => Exp.fresh(Atom(Int(Bigint.of_int(i))));
let plus = (a: Exp.t, b: Exp.t): Exp.t =>
  Exp.fresh(BinOp(Int(Plus), a, b));
let var = (x: string): Exp.t => Exp.fresh(Var(x));
let x = (i: int) => "x" ++ Int.to_string(i);

/* The chain the binding forms make, in turn:

     let x0 = 0 in
     type T1 = Int in
     let f2(y) = y + 1 in
     let x3 = f2(x0) in
     type T4 = Int in
     ...
     x<last>

   built from the inside out, so building it takes no stack. Returns the
   chain and its innermost expression. */
let chain = (n: int): (Exp.t, Exp.t) => {
  /* the last x bound before binding i */
  let last_x = i => i / 3 * 3;
  let last = var(x(last_x(n - 1)));
  let rec build = (i, body) =>
    if (i < 0) {
      body;
    } else {
      let binding =
        switch (i % 3) {
        | 0 =>
          let def =
            i == 0
              ? int(0)
              : Exp.fresh(
                  Ap(
                    Forward,
                    var("f" ++ Int.to_string(i - 1)),
                    var(x(last_x(i - 1))),
                  ),
                );
          Exp.fresh(Let(Pat.fresh(Var(x(i))), def, body));
        | 1 =>
          Exp.fresh(
            TyAlias(
              TPat.fresh(Var(TyVar.of_written("T" ++ Int.to_string(i)))),
              Typ.fresh(Atom(Int)),
              body,
            ),
          )
        | _ =>
          /* function sugar: let f(y) = y + 1 in body */
          Exp.fresh(
            Let(
              Pat.fresh(
                Ap(
                  Pat.fresh(Var("f" ++ Int.to_string(i))),
                  Pat.fresh(Var("y")),
                ),
              ),
              plus(var("y"), int(1)),
              body,
            ),
          )
        };
      build(i - 1, binding);
    };
  (build(n - 1, last), last);
};

let long_chain = () => {
  let (e, last) = chain(n_bindings);
  let (m, _) =
    try(Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e)) {
    | Stack_overflow =>
      failf(
        "statics overflowed the stack on a chain of %d bindings: a binding form analyzes its body by recursion again (#2611)",
        n_bindings,
      )
    };
  let syn_ty = id =>
    Statics.Map.lookup_exp(id, m)
    |> Option.map(~f=(info: Info.exp) => info.elab_syn_ty);
  let int_ty = Some(Typ.fresh(Atom(Int)));
  let typ = option(Test_Statics_Prelude.testable_typ);
  /* the innermost expression sees every binding around it ... */
  check(
    typ,
    "the innermost variable is an Int",
    int_ty,
    syn_ty(Exp.rep_id(last)),
  );
  /* ... and the chain's type comes out of all of them */
  check(typ, "the chain is an Int", int_ty, syn_ty(Exp.rep_id(e)));
};

let tests = (
  "Statics.LongChains",
  [test_case("a chain of 4000 bindings", `Quick, long_chain)],
);

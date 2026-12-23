open Alcotest;
open Language;

/* 2254/F200. A type embedded in an elaborated term means the same in the
   empty context, where evaluation reads it (StaticsBase.embedded_typ). */

let parse_exp = Test_Evaluator_Prelude.parse_exp;

/* The names free in the types [exp] embeds that no `typfun` around them
   binds: evaluation substitutes for those and can resolve no others. */
let unresolved = (exp: Exp.t): list(string) => {
  let found = ref([]);
  let rec go = (~bound, exp: Exp.t): Exp.t => {
    let within =
      switch (exp.term) {
      | TypFun(tp, _, _) => TPat.tyvars_of(tp) @ bound
      /* No other form binds a type variable once elaborated. */
      | _ => bound
      };
    let at_root = ref(true);
    TermBase.Exp.map_term(
      ~f_exp=
        (continue, e) =>
          if (at_root^) {
            at_root := false;
            continue(e);
          } else {
            go(~bound=within, e);
          },
      ~f_typ=
        (_, ty) => {
          found :=
            List.filter(Typ.free_vars(ty), ~f=x =>
              !List.mem(bound, x, ~equal=TyVar.equal)
            )
            @ found^;
          ty;
        },
      exp,
    );
  };
  ignore(go(~bound=[], exp): Exp.t);
  List.map(found^, ~f=TyVar.written)
  |> List.dedup_and_sort(~compare=String.compare);
};

let elaboration_resolves = (name, exp) => {
  let (_, elab) = StandaloneProgram.statics_and_elab(exp);
  check(list(string), name ++ ": unresolved names", [], unresolved(elab));
};

let evaluates_to = (name, value, program) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(program);
      let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
      check(
        list(string),
        "no static errors",
        [],
        Haz3lcore.ErrorPrint.all(info_map),
      );
      elaboration_resolves(name, exp);
      Test_Evaluator_Prelude.evaluation_test(
        "its value",
        parse_exp(value),
        elab,
      );
    },
  );

let tests = (
  "Statics.EmbeddedTypes",
  [
    evaluates_to(
      "if, at the predefined Option",
      "4",
      "type I = Int in let x : Option(I) = None in case (if true then Some(3) else x) | Some(n) => n + 1 | None => 0 end",
    ),
    evaluates_to(
      "case branches",
      "4",
      "type I = Int in let x : Option(I) = None in case (case 1 | 1 => Some(3) | _ => x end) | Some(n) => n + 1 | None => 0 end",
    ),
    evaluates_to(
      "a recursive sum as the argument",
      "3",
      "type E = + Num(Int) + Add(E, E) in let x : Option(E) = None in case (if true then Some(Num(2)) else x) | Some(Num(n)) => n + 1 | Some(_) => 2 | None => 3 end",
    ),
    evaluates_to(
      "list items, with an alias in the family's payload",
      "3",
      "type Id = Int in type User(a) = + U(Id, a) in let v : User(Bool) = U(1, true) in case [U(2, false), v] | [U(i, _), _] => i + 1 | _ => 0 end",
    ),
    evaluates_to(
      "the tail of a ::",
      "2",
      "type I = Int in let x : I = 1 in let y : [?] = [1] in case x :: y | [_, n] => n + 1 | _ => 0 end",
    ),
    evaluates_to(
      "a family that calls itself at a growing argument",
      "2",
      "type I = Int in type P(a) = + E(I) + F(P((a, a))) in let w : P(Int) = E(1) in case [E(1), w] | [E(n), _] => n + 1 | _ => 0 end",
    ),
    evaluates_to(
      "an alias met with ?",
      "2",
      "type I = Int in let y : ? = 1 in let x : I = 2 in (if true then y else x) + 1",
    ),
    evaluates_to(
      "a predefined type, which evaluation does not know either",
      "3",
      "let y : ? = Int(2) in let x : JSON = Null in case (if true then y else x) | Int(n) => n + 1 | _ => 0 end",
    ),
    evaluates_to(
      "the parameter type a function records",
      "2",
      "type I = Int in type F = I -> I in let f : F = fun x -> x in f(1) + 1",
    ),
    evaluates_to(
      "the type of a fixpoint",
      "1",
      "type I = Int in (fix (f : I -> I) -> fun n -> if n < 1 then n else f(n - 1))(3) + 1",
    ),
    evaluates_to(
      "under a typfun, only its variables are left",
      "4",
      "type I = Int in let f : poly a -> (a, Option((a, I))) -> I = typfun a -> fun (x, y) -> case (if true then Some((x, 3)) else y) | Some((_, n)) => n + 1 | None => 0 end in f@<Bool>(true, None)",
    ),
    test_case("the documentation's programs", `Quick, ()
      /* mega and bench are composed from the others, and slow */
      =>
        List.concat_map(
          Test_MenhirCorpus.corpus_roots,
          ~f=ParsedCorpus.find_hz(~skip=["mega", "bench"]),
        )
        |> List.iter(~f=path =>
             ParsedCorpus.to_segment(~root=Exp, In_channel.read_all(path))
             |> Option.iter(~f=seg =>
                  elaboration_resolves(path, Haz3lcore.MakeTerm.go(seg).term)
                )
           )
      ),
  ],
);

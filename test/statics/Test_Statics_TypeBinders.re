/* What binds a type name in the types statics records, so that a type shown
   to the user can point back at where its names were bound. */

open Alcotest;
open Language;
open Test_Statics_Prelude;

/* The (rec binder, alias binder) id pairs the alias [name] has in the
   contexts statics recorded for [code]. */
let rec_binder_ids = (name: string, code: string): list((Id.t, Id.t)) => {
  Id.Map.fold(
    statics(parse_exp(code)),
    ~init=[],
    ~f=(~key as _, ~data as info: Info.t, pairs) => {
      let ctx = Info.ctx_of(info);
      /* the binding the written name means in ctx */
      let x =
        Typ.var_of(
          Typ.resolve_vars(ctx, Var(TyVar.of_written(name)) |> Typ.temp),
        )
        |> Option.value(~default=TyVar.of_written(name));
      switch (Ctx.lookup_alias(ctx, x), Ctx.lookup_tvar_id(ctx, x)) {
      | (Some({ term: Rec(tp, _), _ }), Some(id)) => [
          (TPat.rep_id(tp), id),
          ...pairs,
        ]
      | _ => pairs
      };
    },
  );
};

/* The names statics marks as unbound in [code]. */
let unbound_names = (code: string): list(string) =>
  Id.Map.fold(
    statics(parse_exp(code)),
    ~init=[],
    ~f=(~key as _, ~data as info: Info.t, names) =>
    List.filter_map(Info.marks_of(info), ~f=mark =>
      switch (mark) {
      | Mark.TypFreeTypeVariable(name) => Some(name)
      | _ => None
      }
    )
    @ names
  );

let tests = (
  "Statics.TypeBinders",
  [
    test_case(
      "an alias is in scope in its definition where its recursion is not seen",
      `Quick,
      () =>
      check(
        list(string),
        "unbound names",
        [],
        /* The second T's definition names it inside a hole, which
           recursive_def does not look into, so it is not recursive; the
           T there still means the alias being defined. */
        unbound_names("type T = Int in type T = T T in 1"),
      )
    ),
    test_case(
      "a recursive alias's rec type is bound by the alias's own pattern",
      `Quick,
      () => {
        let pairs =
          rec_binder_ids("E", "type E = Int -> E in fun (g : E) -> g");
        check(
          bool,
          "the alias is in some context",
          false,
          List.is_empty(pairs),
        );
        List.iter(pairs, ~f=((rec_binder, alias)) =>
          check(
            string,
            "the rec binder's id",
            Id.to_string(alias),
            Id.to_string(rec_binder),
          )
        );
      },
    ),
    test_case(
      "a parameterized recursive alias's rec type is bound by the alias's head pattern",
      `Quick,
      () => {
        let pairs =
          rec_binder_ids(
            "L",
            "type L(a) = + Nil + Cons(a, L(a)) in fun (xs : L(Int)) -> xs",
          );
        check(
          bool,
          "the parameterized alias is in some context",
          false,
          List.is_empty(pairs),
        );
        List.iter(pairs, ~f=((rec_binder, alias)) =>
          check(
            string,
            "the rec binder's id",
            Id.to_string(alias),
            Id.to_string(rec_binder),
          )
        );
      },
    ),
    /* Under the `typfun`, `f@<Int>` is a `rec T` with the id of the alias T's
       and another definition. Taken for the alias, its T would be the one that
       U stands for. */
    test_case(
      "a recursive type is not the alias of its name once its definition has changed",
      `Quick,
      () => {
        let errors = (first, second) =>
          Printf.sprintf(
            "let f = typfun a -> fun n : Int -> type T = + N + C(a, T) in type U = T in let l = [%s, %s] in (N : T) in f",
            first,
            second,
          )
          |> Test_Statics_FamilyMeet.errors
          |> List.length;
        let (at_int, written) = (
          "f@<Int>(n)",
          "(N : (rec X -> + N + C(Int, U)))",
        );
        check(int, "errors", 1, errors(at_int, written));
        check(int, "errors, swapped", 1, errors(written, at_int));
        check(
          int,
          "errors, without U",
          0,
          errors(at_int, "(N : (rec X -> + N + C(Int, X)))"),
        );
      },
    ),
  ],
);

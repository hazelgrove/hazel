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
        Ctx.lookup_in_term(ctx, TyVar.of_written(name))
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

/* [exp] below a declaration it does not mention, `type name = Int in`, its ids
   kept, as an edit above it leaves them. */
let below_alias = (name: string, exp: Exp.t): Exp.t =>
  TyAlias(
    Var(TyVar.of_written(name)) |> TPat.fresh,
    Atom(Int) |> Typ.fresh,
    exp,
  )
  |> Exp.fresh;

/* The types statics records for the nodes of [exp], and the elaborated term,
   with the names their type variables have there: neither is compared up to
   renaming. */
let same_names = (~what: string, exp: Exp.t, edited: Exp.t) => {
  let mk = Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)));
  let (before, elab) = mk(exp);
  let (after, elab') = mk(edited);
  let types = (info: Info.t): list(Typ.t) =>
    switch (info) {
    | InfoExp({ ana, elab_syn_ty, syn_ty, _ }) => [ana, elab_syn_ty, syn_ty]
    | InfoPat({ ana, ty, _ }) => [ana, ty]
    | InfoTyp({ user_term, _ }) => [user_term]
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | InfoDrv(_)
    | Secondary(_) => []
    };
  let exactly = testable(Fmt.using(Typ.show, Fmt.string), Typ.equal);
  Id.Map.iteri(before, ~f=(~key as id, ~data as info) =>
    check(
      list(exactly),
      what,
      types(info),
      types(Id.Map.find_exn(after, id)),
    )
  );
  let body =
    switch (elab'.term) {
    | TyAlias(_, _, body) => body
    /* Elaboration drops an alias. */
    | _ => elab'
    };
  check(
    bool,
    what ++ ": elaborated term",
    true,
    Equality.syntactic.exp(elab, body),
  );
};

let below_any_alias = [
  "let id = typfun a -> fun (x : a) -> x in id@<Int>(3)",
  "typfun a -> fun (x : a) -> typfun b -> fun (y : b) -> (x, y)",
  "let map : poly a, b -> (a -> b, [a]) -> [b] = typfun a, b -> fun (f, xs) -> case xs | [] => [] | h :: t => f(h) :: map@<a, b>(f, t) end in map",
  "typfun a -> type T = + N + C(a, T) in fun (x : T) -> C(?, x)",
  "type Tree(a) = + Leaf + Node(Tree(a), a, Tree(a)) in typfun b -> fun (t : Tree(b)) -> Node(t, ?, Leaf)",
];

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
    test_case(
      "a type declared above a program renames no type variable in it",
      `Quick,
      () =>
      List.iter(below_any_alias, ~f=src =>
        List.iter(
          ["a", "b", "T", "Tree", "Unrelated"],
          ~f=name => {
            let exp = parse_exp(src);
            same_names(
              ~what="type " ++ name ++ " above " ++ src,
              exp,
              below_alias(name, exp),
            );
          },
        )
      )
    ),
    /* Checked again, as a step does, an elaborated term has the names statics
       gave its binders, and a proof type in it what was written. */
    test_case(
      "a proof type in an elaborated term still means the variable it names",
      `Quick,
      () => {
        let errors_of = exp =>
          Test_Statics_Prelude.errors(statics(exp))
          |> List.concat_map(~f=snd)
          |> List.map(~f=Mark.show);
        let exp =
          parse_exp(
            "typfun a -> fun (p : proof_of (fun (x : a) -> true)(?) end) -> p",
          );
        let (_, elab) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        check(list(string), "as written", [], errors_of(exp));
        check(list(string), "elaborated", [], errors_of(elab));
      },
    ),
    /* [statics] fails on a type that is not resolved. */
    test_case(
      "the type of a theorem and of a proof names the types above it",
      `Quick,
      () =>
      List.iter(
        [
          "type T = Int in theorem p = (1 : T) == 1 in p",
          "type T = Int in proof_object (1 : T) == 1 end",
        ],
        ~f=src =>
        check(
          list(string),
          src,
          [],
          Test_Statics_Prelude.errors(statics(parse_exp(src)))
          |> List.concat_map(~f=snd)
          |> List.map(~f=Mark.show),
        )
      )
    ),
    test_case(
      "a module in a proof_of shadows an outer type of its name",
      `Quick,
      () => {
        let errors_of = src =>
          Test_Statics_Prelude.errors(statics(parse_exp(src)))
          |> List.concat_map(~f=snd)
          |> List.map(~f=Mark.show);
        List.iter(
          [
            "type M = Int in let p : proof_of module M = { type T = Bool; let x = true } in (M.x : M.T) == true end = ? in p",
            "type M = Int in let p : proof_of { module M = { type T = Bool; let x = true }; let y : M.T = M.x }.y == true end = ? in p",
            "type m = Int in let p : proof_of let m = { type T = Bool; let x = true } in (m.x : m.T) == true end = ? in p",
            "type m = Int in let p : proof_of let (x=m) = { type T = Bool; let x = true } in (true : m.T) == true end = ? in p",
            "type m = Int in let p : proof_of let f(m) = { type T = Bool; let x = (m : Int) } in f(1).x == 1 end = ? in p",
            "type m = Int in let p : proof_of let m(x) = { type T = Bool; let y = x } in (1 : m) == 1 end = ? in p",
            "type M = Int in let p : proof_of module M = { let x = 1 } in (M.x : M) == 1 end = ? in p",
            "type M = Int in let p : proof_of module M = { type T = Bool } in module N = M in module M = N in (true : M.T) == true end = ? in p",
            "type M = Int in let p : proof_of module M = { module I = { type T = Bool } } in (true : M.I.T) == true end = ? in p",
            "module M = { type T = Bool } in type N = Int in let p : proof_of module N = M in (true : N.T) == true end = ? in p",
          ],
          ~f=src =>
          check(list(string), src, [], errors_of(src))
        );
      },
    ),
    /* The definition of `n` gives it no type in each of these, so `z` has the
       type `n` that is declared above, and the two propositions differ. */
    test_case(
      "a name in a proof_of is a module's type only where statics gives it one",
      `Quick,
      () => {
        let mismatches = (~above="", binding) => {
          let p = "proof_of " ++ binding ++ " in (fun (z : n) -> true)(?) end";
          above
          ++ "type n = Int in let p : "
          ++ p
          ++ " = ? in type n = Bool in (p : "
          ++ p
          ++ ")"
          |> parse_exp
          |> statics
          |> Test_Statics_Prelude.errors
          |> List.length;
        };
        let check_each = (what, expected) =>
          List.iter(~f=((above, binding)) =>
            check(
              int,
              what ++ ": " ++ above ++ binding,
              expected,
              mismatches(~above, binding),
            )
          );
        check_each(
          "a value alone",
          1,
          [
            ("", "let n = 1"),
            /* M is a constructor there. */
            (
              "module M = { type T = Int } in type S = + M + B in ",
              "let n = M",
            ),
            (
              "",
              "module M = { type T = Int } in type S = + M + B in let n = M",
            ),
            (
              "type S = + M + B in ",
              "module M = { type T = Int } in type U = S in let n = M",
            ),
            /* The module is under a `typfun`. */
            (
              "",
              "let n : (x=(a -> a)) = { type T = Bool; let x = fun y -> y }",
            ),
            (
              "",
              "let n : poly a -> (x=(a -> a)) = { type T = Bool; let x = fun y -> y }",
            ),
          ],
        );
        check_each(
          "a type too",
          0,
          [
            ("", "let n = { type T = Bool; let x = 1 }"),
            (
              "type S = + M + B in ",
              "module M = { type T = Bool } in let n = M",
            ),
            (
              "",
              "let n : { let x : a -> a } = { type T = Bool; let x = fun y -> y }",
            ),
          ],
        );
      },
    ),
  ],
);

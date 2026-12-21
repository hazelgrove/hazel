/* Implicit type application (#1271, Instantiation): a call to a `poly`
   function that writes no type arguments gets them from its arguments.
   The programs are those of docs/design/implicit-type-application.md. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

let atom = (c: Atom.cls): Typ.t => Typ.temp(Atom(c));

let id = "let id : a -> a = fun x -> x in ";
let pair = "let pair : (a, a) -> [a] = fun (x, y) -> [x, y] in ";
let map = "let map : (a -> b, [a]) -> [b] = fun (f, xs) -> case xs | [] => [] | h :: t => f(h) :: map(f, t) end in ";

let marks = (src: string): list(Mark.t) =>
  statics(parse_exp(src)) |> errors |> List.concat_map(~f=snd);

let typ_of = (src: string): string => {
  let exp = parse_exp(src);
  switch (type_of(~static_map=statics(exp), exp)) {
  | Some(ty) => Typ.pretty_print(ty)
  | None => "no type"
  };
};

let checks_at = (src: string, expected: string) => {
  check(
    list(testable_issue),
    src,
    [],
    List.map(~f=m => Marks([m]), marks(src)),
  );
  check(string, src ++ " has type", expected, typ_of(src));
};

let has_marks = (src: string, expected: list(Mark.t)) =>
  check(
    list(testable_issue),
    src,
    List.map(~f=m => Marks([m]), expected),
    List.map(~f=m => Marks([m]), marks(src)),
  );

/* The type arguments inserted in the elaboration. */
let inserted = (src: string): list(string) => {
  let (_, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(src),
    );
  let found = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | TypAp(_, ty) when ImplicitQuantification.is_implicit_typap(e) =>
            found := [Typ.pretty_print(ty), ...found^]
          /* only inserted type applications are of interest */
          | _ => ()
          };
          continue(e);
        },
      elab,
    );
  List.rev(found^);
};

let inserts = (src: string, expected: list(string)) =>
  check(list(string), src ++ " inserts", expected, inserted(src));

/* What the inspector says about each binder at the callees named [f]. */
let instances = (f: string, src: string): list(list(string)) => {
  let show = ((name, arg)) =>
    switch (arg) {
    | Message.Solved(ty) => name ++ " = " ++ Typ.pretty_print(ty)
    | Undetermined => name ++ " undetermined"
    | Conflict(tys) =>
      name
      ++ " conflicts: "
      ++ String.concat(~sep=", ", List.map(tys, ~f=Typ.pretty_print))
    };
  Id.Map.fold(
    statics(parse_exp(src)), ~init=[], ~f=(~key as id, ~data as info, acc) =>
    switch (info) {
    | Info.InfoExp({
        message: Exp(Instance({args, _})),
        user_term: {term: Var(x), _},
        _,
      })
        when String.equal(x, f) && Id.equal(id, Info.id_of(info)) => [
        List.map(args, ~f=show),
        ...acc,
      ]
    /* anything but the callees asked for */
    | _ => acc
    }
  );
};

let tests = (
  "Statics.Instantiation",
  [
    test_case(
      "the argument fixes the instance, per call",
      `Quick,
      () => {
        checks_at(id ++ "id(1)", "Int");
        checks_at(
          id ++ {|(id(1), id(true), id("s"))|},
          "(Int, Bool, String)",
        );
        inserts(id ++ "(id(1), id(true))", ["Int", "Bool"]);
        checks_at(id ++ "1 |> id", "Int");
        checks_at(id ++ "(if true then id else id)(1)", "Int");
        checks_at(id ++ "id(id(id(1)))", "Int");
        checks_at(id ++ "id((1, true))", "(Int, Bool)");
        /* a `poly` is a type argument like any other */
        checks_at(id ++ "id(id)(1)", "Int");
      },
    ),
    test_case(
      "nested calls analyze each argument once",
      `Quick,
      () => {
        /* Twice per level would be 2^60 analyses. */
        let nest = (n, f, e) =>
          Fn.apply_n_times(~n, e => f ++ "(" ++ e ++ ")", e);
        checks_at(id ++ nest(60, "id", "1"), "Int");
        let app = "let app : (a -> b, a) -> b = fun (f, x) -> f(x) in ";
        checks_at(
          app
          ++ Fn.apply_n_times(
               ~n=30,
               e => "app(fun x -> " ++ e ++ ", 1)",
               "true",
             ),
          "Bool",
        );
      },
    ),
    test_case(
      "written type arguments are left alone",
      `Quick,
      () => {
        checks_at(id ++ "id@<Int>(1)", "Int");
        inserts(id ++ "id@<Int>(1)", []);
      },
    ),
    test_case(
      "a call elaborates as the explicit one does",
      `Quick,
      () => {
        let elab = src =>
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            parse_exp(src),
          )
          |> snd;
        check(
          testable(Fmt.using(Exp.show, Fmt.string), Exp.fast_equal),
          "elaborations",
          elab(map ++ "map@<Int, String>(string_of_int, [1])"),
          elab(map ++ "map(string_of_int, [1])"),
        );
      },
    ),
    test_case(
      "recursive calls instantiate at the rigid variables",
      `Quick,
      () => {
        checks_at(map ++ "map(string_of_int, [1, 2, 3])", "[String]");
        /* and the call in its body at `map`'s own a and b */
        inserts(
          map ++ "map(string_of_int, [1, 2, 3])",
          ["Int, String", "a, b"],
        );
      },
    ),
    test_case(
      "function literals are checked last",
      `Quick,
      () => {
        checks_at(map ++ "map(fun x -> x + 1, [1, 2, 3])", "[Int]");
        /* so the mistake is found inside the function */
        has_marks(
          map ++ {|map(fun x -> x ++ "!", [1, 2, 3])|},
          [
            ExpectationMismatch({
              ana: atom(String),
              syn: atom(Int),
            }),
          ],
        );
      },
    ),
    test_case(
      "an empty hole is told what the other arguments found",
      `Quick,
      () => {
        let expected =
          Id.Map.fold(
            statics(parse_exp(pair ++ "pair(?, 1)")),
            ~init=[],
            ~f=(~key as _, ~data as info, acc) =>
            switch (info) {
            | Info.InfoExp({user_term: {term: EmptyHole, _}, ana, _}) => [
                Typ.pretty_print(ana),
                ...acc,
              ]
            /* anything but the hole */
            | _ => acc
            }
          );
        check(list(string), "expected at the hole", ["Int"], expected);
      },
    ),
    test_case(
      "uses that do not meet leave `?` and mark the callee",
      `Quick,
      () => {
        has_marks(
          pair ++ "pair(1, true)",
          [InstantiationConflict([("a", [atom(Int), atom(Bool)])])],
        );
        check(string, "its type", "[?]", typ_of(pair ++ "pair(1, true)"));
        inserts(pair ++ "pair(1, true)", ["?"]);
        /* Only the variable in conflict is given up. */
        let three = "let three : (a, a, b) -> b = fun (_, _, z) -> z in ";
        check(string, "b", "Int", typ_of(three ++ "three(1, true, 2)"));
      },
    ),
    test_case("the result does not decide the instance", `Quick, () => {
      /* a = Int from the argument; the mismatch is the call's */
      has_marks(
        id ++ {|id(1) ++ "s"|},
        [
          ExpectationMismatch({
            ana: atom(String),
            syn: atom(Int),
          }),
        ],
      )
    }),
    test_case(
      "an unknown says nothing",
      `Quick,
      () => {
        checks_at(id ++ "id(?)", "?");
        checks_at(id ++ "let u : ? = true in id(u)", "?");
        checks_at("let empty : () -> [a] = fun () -> [] in empty()", "[?]");
        checks_at(
          "let empty : () -> [a] = fun () -> [] in 1 :: empty()",
          "[Int]",
        );
        checks_at(pair ++ "let u : ? = true in pair(1, u)", "[Int]");
      },
    ),
    test_case(
      "the callee says what was found",
      `Quick,
      () => {
        check(
          list(list(string)),
          "solved",
          [["a = Int"]],
          instances("id", id ++ "id(1)"),
        );
        check(
          list(list(string)),
          "undetermined",
          [["a undetermined"]],
          instances("id", id ++ "id(?)"),
        );
        check(
          list(list(string)),
          "conflict",
          [["a conflicts: Int, Bool"]],
          instances("pair", pair ++ "pair(1, true)"),
        );
      },
    ),
    test_case(
      "partial application",
      `Quick,
      () => {
        checks_at(map ++ "map(string_of_int, _)", "[Int] -> [String]");
        checks_at(map ++ "[1, 2] |> map(string_of_int, _)", "[String]");
      },
    ),
    test_case(
      "curried binder lists each get a type application",
      `Quick,
      () => {
        let const = "let const : poly a -> poly b -> a -> b -> a = typfun a -> typfun b -> fun x -> fun y -> x in ";
        /* b is not used by the first argument, so it is `?` */
        checks_at(const ++ "const(3)(true)", "Int");
      },
    ),
    test_case(
      "parameterized types are looked into",
      `Quick,
      () => {
        checks_at(
          {|type L(a) = + Nil + Cons(a, L(a)) in
let hd : (L(a), a) -> a = fun (l, d) -> case l | Nil => d | Cons(x, _) => x end in
let l : L(String) = Nil in hd(l, ?)|},
          "String",
        );
        checks_at(
          {|let get : Option(a) -> [a] = fun o -> [] in let o : Option(Int) = None in get(o)|},
          "[Int]",
        );
      },
    ),
    test_case(
      "labeled arguments",
      `Quick,
      () => {
        let r = "let r : (n=a, m=b) -> a = fun (n=x, m=y) -> x in ";
        checks_at(r ++ "r(n=1, m=true)", "Int");
      },
    ),
    test_case("a mismatch under a binder is not lost", `Quick, () => {
      /* `a` is Int from the second argument; the first uses it at Bool
         under `c`, which matching does not look into. */
      check(
        bool,
        "marked",
        true,
        !
          List.is_empty(
            marks(
              {|let hr : (poly c -> c -> a -> c, a) -> a = fun (f, x) -> x in
let f = typfun c -> fun (z : c) -> fun (w : Bool) -> z in hr(f, 1)|},
            ),
          ),
      )
    }),
    test_case(
      "a `poly` that is not a function is still not one",
      `Quick,
      () => {
        check(
          bool,
          "marked",
          true,
          !List.is_empty(marks("let c : poly a -> [a] = [] in c(1)")),
        );
        check(
          bool,
          "not a function until a is one",
          true,
          !List.is_empty(marks("let x : a = ? in x(1)")),
        );
        check(
          bool,
          "endless poly",
          true,
          !List.is_empty(marks("let x : rec t -> poly a -> t = ? in x(1)")),
        );
      },
    ),
  ],
);

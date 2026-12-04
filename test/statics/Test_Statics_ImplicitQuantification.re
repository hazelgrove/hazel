/* Implicit quantification (#1270, ImplicitQuantification): a lowercase
   type variable that nothing binds is quantified at the nearest annotated
   binding, and a term checked against a `poly` gets an implicit `typfun`. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

let marks = (src: string): list(Mark.t) =>
  statics(parse_exp(src)) |> errors |> List.concat_map(~f=snd);

/* The program's type, printed, with the implicit quantifiers shown. */
let typ_of = (src: string): string => {
  let exp = parse_exp(src);
  switch (type_of(~static_map=statics(exp), exp)) {
  | Some(ty) => Typ.pretty_print(ty)
  | None => "no type"
  };
};

/* The same, as the display shows it with the setting off. */
let shown_typ_of = (src: string): string => {
  let exp = parse_exp(src);
  switch (type_of(~static_map=statics(exp), exp)) {
  | Some(ty) => Typ.pretty_print(ImplicitQuantification.strip_typ(ty))
  | None => "no type"
  };
};

/* Whether the program's type is an implicit `poly`. */
let implicit_poly = (src: string): bool => {
  let exp = parse_exp(src);
  switch (type_of(~static_map=statics(exp), exp)) {
  | Some(ty) =>
    Option.is_some(ImplicitQuantification.split_implicit_poly(ty))
  | None => false
  };
};

let no_errors = (src: string) =>
  check(
    list(testable_issue),
    src,
    [],
    List.map(~f=m => Marks([m]), marks(src)),
  );

let has_error = (src: string) =>
  check(bool, src ++ " has an error", true, !List.is_empty(marks(src)));

let free_tvar = (name: string): Mark.t => TypFreeTypeVariable(name);

/* The type abstractions and `poly` types in the elaboration: their binder
   names, and whether implicit quantification inserted them. */
let elab_binders =
    (src: string): (list((string, bool)), list((string, bool))) => {
  let (_, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(src),
    );
  let typfuns = ref([]);
  let polys = ref([]);
  let entry = (tp: TPat.t) => (
    Typ.pretty_print_tvar(tp),
    ImplicitQuantification.is_implicit_tpat(tp),
  );
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | TypFun(tp, _, _) => typfuns := [entry(tp), ...typfuns^]
          | _ => ()
          };
          continue(e);
        },
      ~f_typ=
        (continue, t) => {
          switch (t.term) {
          | Poly(tp, _) => polys := [entry(tp), ...polys^]
          | _ => ()
          };
          continue(t);
        },
      elab,
    );
  (List.rev(typfuns^), List.rev(polys^));
};

let binders = list(pair(string, bool));

let tests = (
  "Statics.ImplicitQuantification",
  [
    test_case(
      "a let annotation is quantified",
      `Quick,
      () => {
        let src = {|let id : a -> a = fun x -> x in id|};
        no_errors(src);
        check(string, "type", "poly a -> a -> a", typ_of(src));
        check(bool, "implicit", true, implicit_poly(src));
        check(string, "shown as written", "a -> a", shown_typ_of(src));
      },
    ),
    test_case(
      "a let annotation elaborates to typfun and poly",
      `Quick,
      () => {
        let (typfuns, polys) =
          elab_binders({|let id : a -> a = fun x -> x in id|});
        check(binders, "typfun inserted", [("a", true)], typfuns);
        check(
          bool,
          "poly ascription inserted",
          true,
          List.mem(polys, ("a", true), ~equal=Poly.equal),
        );
      },
    ),
    test_case(
      "a function literal's annotations are quantified",
      `Quick,
      () => {
        let src = {|let swap = fun (p : (a, b)) -> case p | (x, y) => (y, x) end in swap|};
        no_errors(src);
        /* (pretty_print keeps the annotation's parentheses) */
        check(
          string,
          "type",
          "poly a, b -> ((a, b)) -> (b, a)",
          typ_of(src),
        );
        check(
          binders,
          "typfun",
          [("a, b", true)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "the function sugar's return annotation counts",
      `Quick,
      () => {
        let src = {|let k(x : a)(y : b) : c = ? in k|};
        no_errors(src);
        check(
          string,
          "one quantifier",
          "poly a, b, c -> a -> b -> c",
          typ_of(src),
        );
      },
    ),
    test_case(
      "variables are ordered by first occurrence",
      `Quick,
      () => {
        let src = {|let p : (b, a) -> a = fun (x, y) -> y in p|};
        no_errors(src);
        check(string, "type", "poly b, a -> ((b, a)) -> a", typ_of(src));
        check(bool, "implicit", true, implicit_poly(src));
      },
    ),
    test_case(
      "an inner annotation refers to the outer variable",
      `Quick,
      () => {
        /* If the inner `a` were quantified again, `g` would be polymorphic
           and `g(x)` an error. */
        let src = {|let f : a -> a = fun x -> let g : a -> a = fun y -> x in g(x) in f|};
        no_errors(src);
        check(
          binders,
          "one typfun",
          [("a", true)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "a parameter annotation under a let annotation",
      `Quick,
      () => {
        let src = {|let f : a -> a = fun (x : a) -> x in f|};
        no_errors(src);
        check(
          binders,
          "one typfun",
          [("a", true)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "an explicit typfun scopes over annotations",
      `Quick,
      () => {
        let src = {|typfun a -> let f : a -> a = fun x -> x in f|};
        no_errors(src);
        check(
          string,
          "not quantified again",
          "poly a -> a -> a",
          typ_of(src),
        );
        check(
          binders,
          "no implicit typfun",
          [("a", false)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "an explicit poly shadows locally",
      `Quick,
      () => {
        /* The inner `a` is the explicit poly's; only the outer is free. */
        let src = {|let s : a -> (poly a -> a -> a) -> a = fun x -> fun f -> f@<a>(x) in s|};
        no_errors(src);
        check(
          string,
          "type",
          "poly a -> a -> (poly a -> a -> a) -> a",
          typ_of(src),
        );
      },
    ),
    test_case(
      "an explicit poly annotation binds its variable",
      `Quick,
      () => {
        let src = {|let g : poly a -> a -> a = typfun a -> fun x -> x in g|};
        no_errors(src);
        check(bool, "not implicit", false, implicit_poly(src));
      },
    ),
    test_case(
      "uppercase and misspelled built-in names stay unbound",
      `Quick,
      () => {
        check(
          list(testable_issue),
          "T",
          [Marks([free_tvar("T")]), Marks([free_tvar("T")])],
          List.map(
            ~f=m => Marks([m]),
            marks({|let f : T -> T = fun x -> x in f|}),
          ),
        );
        check(
          list(testable_issue),
          "int",
          [Marks([free_tvar("int")])],
          List.map(~f=m => Marks([m]), marks({|let f : int = 1 in f|})),
        );
      },
    ),
    test_case(
      "a rigid variable is not its instance",
      `Quick,
      () => {
        has_error({|let bad : a -> a = fun x -> x + 1 in bad|});
        has_error({|let x : a = 3 in x|});
      },
    ),
    test_case(
      "typfun can be left out against a poly",
      `Quick,
      () => {
        let src = {|let id : poly a -> a -> a = fun x -> x in id|};
        no_errors(src);
        check(
          binders,
          "implicit typfun",
          [("a", true)],
          fst(elab_binders(src)),
        );
        check(
          bool,
          "the annotation stays explicit",
          false,
          implicit_poly(src),
        );
        check(string, "shown", "poly a -> a -> a", shown_typ_of(src));
      },
    ),
    test_case(
      "left-out typfuns: curried, multi-binder, in an argument",
      `Quick,
      () => {
        no_errors(
          {|let k : poly a -> poly b -> a -> b -> a = fun x -> fun y -> x in k|},
        );
        no_errors(
          {|let k : poly a, b -> (a, b) -> a = fun (x, y) -> x in k|},
        );
        no_errors(
          {|let twice = fun (f : poly c -> c -> c) -> (f@<Int>(1), f@<Bool>(true)) in twice(fun x -> x)|},
        );
        no_errors({|let e : poly a -> [a] = [] in e|});
      },
    ),
    test_case(
      "a variable of poly type is not wrapped",
      `Quick,
      () => {
        let src = {|let id : a -> a = fun x -> x in let id2 : poly b -> b -> b = id in id2|};
        no_errors(src);
        check(
          binders,
          "only id's typfun",
          [("a", true)],
          fst(elab_binders(src)),
        );
      },
    ),
    test_case(
      "an unknown expected type inserts nothing",
      `Quick,
      () => {
        let src = {|let u : ? = fun x -> x in u|};
        no_errors(src);
        check(binders, "no typfun", [], fst(elab_binders(src)));
        check(
          binders,
          "no typfun (arrow)",
          [],
          fst(elab_binders({|let u : ? -> ? = fun x -> x in u|})),
        );
        /* `(fun x -> x)@<Int>`: the callee's expected type is a `poly` with a
           hole binder, which inserts nothing. */
        has_error({|(fun x -> x)@<Int>|});
      },
    ),
    test_case(
      "a function literal against a known arrow is not quantified", `Quick, () => {
      check(
        list(testable_issue),
        "a stays unbound",
        [Marks([free_tvar("a")])],
        List.map(
          ~f=m => Marks([m]),
          marks({|let f : Int -> Int = fun (x : a) -> x in f|}),
        ),
      )
    }),
    test_case(
      "parameterized types",
      `Quick,
      () => {
        let src = {|type List(a) = + Nil + Cons(a, List(a)) in
let len : List(a) -> Int = fun xs -> case xs | Nil => 0 | Cons(_, t) => 1 + len@<a>(t) end in
len|};
        no_errors(src);
        check(bool, "implicit", true, implicit_poly(src));
        check(binders, "typfun", [("a", true)], fst(elab_binders(src)));
      },
    ),
    test_case(
      "parameter names in a type alias are not value annotations", `Quick, () => {
      /* `a` is bound by the alias only in its body. */
      no_errors(
        {|type Pair(a) = (a, a) in let p : Pair(Int) = (1, 2) in p|},
      )
    }),
  ],
);

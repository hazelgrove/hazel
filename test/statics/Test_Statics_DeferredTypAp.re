/* Deferred type arguments: `_` in an argument slot of a type application
   (`Result(String, _)`) makes the application a type function of the
   deferred slots, as `f(1, _)` does at the value level. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

let parse_menhir_exp = Test_Statics_ParameterizedTypes.parse_menhir_exp;

let parse_make_term = AtOnce.exp;

let errors_of = (exp: Exp.t): list(Mark.t) =>
  statics(exp) |> errors |> List.map(~f=snd) |> List.concat;

let type_to_type = TypKind.Arrow([TypKind.Type], TypKind.Type);
let pair_to_type = TypKind.Arrow([TypKind.Type, TypKind.Type], TypKind.Type);

let kind_mismatch = (actual: TypKind.t): Mark.t =>
  TypKindMismatch({
    expected: TypKind.Type,
    actual,
  });

/* The marks of [src], parsed by both Menhir and MakeTerm. */
let check_marks = (name, expected: list(Mark.t), src) => {
  let marks = (exp: Exp.t) => List.map(~f=m => Marks([m]), errors_of(exp));
  let expected = List.map(~f=m => Marks([m]), expected);
  check(
    list(testable_issue),
    name ++ " (Menhir)",
    expected,
    marks(parse_menhir_exp(src)),
  );
  check(
    list(testable_issue),
    name ++ " (MakeTerm)",
    expected,
    marks(parse_make_term(src)),
  );
};

let no_errors = (name, src) => check_marks(name, [], src);

let has_errors = (name, src) =>
  check(
    bool,
    name,
    true,
    !List.is_empty(errors_of(parse_menhir_exp(src))),
  );

let result_abs = "type Result = abs err, ok -> + Error(err) + Ok(ok) in ";
let result_param = "type Result(err, ok) = + Error(err) + Ok(ok) in ";
let triple = "type Triple(a, b, c) = (a, b, c) in ";
let pair = "type Pair(a, b) = (a, b) in ";

/* The type infos of [src] (MakeTerm) satisfying [pred]. */
let typ_infos = (src: string, pred: Info.typ => bool): list(Info.typ) => {
  let info_map = statics(parse_make_term(src));
  Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
    switch (info) {
    | InfoTyp(info)
        when Id.equal(id, Typ.rep_id(info.user_term)) && pred(info) => [
        info,
        ...acc,
      ]
    /* Only type infos are collected. */
    | _ => acc
    }
  );
};

let the_info = (src, pred): Info.typ =>
  switch (typ_infos(src, pred)) {
  | [info] => info
  /* None or several matches mean the predicate does not pick out one type. */
  | infos =>
    failf("expected 1 matching info in %s, got %d", src, List.length(infos))
  };

let is_deferred_ap = (info: Info.typ) =>
  switch (Grammar.written(info.user_term).term) {
  | TypParamAp(_, arg) => TypDeferral.has_deferral(arg)
  /* Only an application has arguments to defer. */
  | _ => false
  };

let is_deferral_slot = (info: Info.typ) =>
  switch (Grammar.written(info.user_term).term) {
  | Deferral => true
  /* Only the `_` node itself matches. */
  | _ => false
  };

let testable_kind =
  testable(Fmt.using(TypKind.to_string, Fmt.string), TypKind.equal);

/* Types built directly, for the type-level operations. */
let t = (term: Typ.term): Typ.t => Typ.temp(term);
let var = (name: string): Typ.t => t(Var(TyVar.of_written(name)));
let tvar = (x: TyVar.t): Typ.t => t(Var(x));
let deferred = t(Deferral);
let ap = (fn: Typ.t, args: list(Typ.t)): Typ.t =>
  t(
    TypParamAp(
      fn,
      switch (args) {
      | [arg] => arg
      /* Any other number of arguments is bundled into one `TypTuple`. */
      | _ => t(TypTuple(args))
      },
    ),
  );
let abs = (name: string, body: Typ.t): Typ.t =>
  t(
    TypAbs(
      {
        term: Var(TyVar.of_written(name)),
        annotation: IdTagged.IdTag.temp(),
      },
      body,
    ),
  );
let int_t = t(Atom(Int));
let bool_t = t(Atom(Bool));
let string_t = t(Atom(String));

let testable_typ_pp =
  testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal);

/* Recursive types for the deferred applications below (2254/F65). */
let tree = "type Tree(a, b) = + Leaf(a) + Node(Tree(a, b), b) in ";
/* The recursive occurrence is itself a deferred application. */
let tree_deferred = "type Tree(a, b) = + Leaf(a) + Node(Tree(a, _)(b), b) in ";
let either = "type Either(a, b) = + L(a) + R(b) in ";
/* A recursive alias defined by a deferred application:
   `T(b) = Either(T(Int), b)`. */
let either_rec = either ++ "type T = Either(T(Int), _) in ";
/* Declares `L` and `R` again, so the expected type must pick them. */
let other = "type Other(a) = + L(a) + R(a) in ";

let mismatch = (ana: Typ.t, syn: Typ.t): Mark.t =>
  ExpectationMismatch({
    ana,
    syn,
    written_size: None,
    is_undecided: false,
  });

/* The marks on the types of [src] (MakeTerm), each with the type it is
   on, printed; sorted, so the order statics visits them in is moot. */
let typ_marks = (src: string): list(string) =>
  typ_infos(src, (info: Info.typ) => !List.is_empty(info.marks))
  |> List.concat_map(~f=(info: Info.typ) =>
       List.map(info.marks, ~f=m =>
         Typ.pretty_print(info.user_term)
         ++ ": "
         ++ (Mark.show(m) |> String.split_lines |> String.concat(~sep=" "))
       )
     )
  |> List.sort(~compare=String.compare);

/* As [check_typ_marks], parsed by MakeTerm only (see
   [check_marks_make_term]). */
let check_typ_marks_make_term =
    (name, expected: list((string, Mark.t)), src) => {
  check(
    int,
    name ++ ": mark count (MakeTerm)",
    List.length(expected),
    List.length(errors_of(parse_make_term(src))),
  );
  check(
    list(string),
    name ++ ": marked types",
    List.map(expected, ~f=((ty, m)) =>
      ty
      ++ ": "
      ++ (Mark.show(m) |> String.split_lines |> String.concat(~sep=" "))
    )
    |> List.sort(~compare=String.compare),
    typ_marks(src),
  );
};

/* [src]'s marks are on its types only, as [expected], each "type: mark". */
let check_typ_marks = (name, expected: list((string, Mark.t)), src) => {
  check(
    int,
    name ++ ": mark count",
    List.length(expected),
    List.length(errors_of(parse_menhir_exp(src))),
  );
  check_typ_marks_make_term(name, expected, src);
};

/* The marks of [src], parsed by MakeTerm only: the Menhir parser has
   no projectors, so a folded (`^^fold(…)`) type is the editor's alone. */
let check_marks_make_term = (name, expected: list(Mark.t), src) =>
  check(
    list(testable_issue),
    name,
    List.map(~f=m => Marks([m]), expected),
    List.map(~f=m => Marks([m]), errors_of(parse_make_term(src))),
  );

let tests = (
  "Statics.DeferredTypAp",
  [
    /* Cyrus's examples on #2254. */
    test_case("deferred slot of an abs alias", `Quick, () =>
      no_errors(
        "no errors",
        result_abs
        ++ "type StringResult = Result(String, _) in let r : StringResult(Int) = Ok(1) in r",
      )
    ),
    test_case("deferred slot of a parameterized alias", `Quick, () =>
      no_errors(
        "no errors",
        result_param
        ++ "type StringResult = Result(String, _) in let r : StringResult(Int) = Error(\"bad\") in r",
      )
    ),
    test_case("deferred application applied inline", `Quick, () =>
      no_errors(
        "no errors",
        result_param ++ "let r : Result(String, _)(Int) = Error(\"bad\") in r",
      )
    ),
    test_case("deferring the first slot", `Quick, () =>
      no_errors(
        "no errors",
        result_param
        ++ "type IntOk = Result(_, Int) in let r : IntOk(Bool) = Error(true) in r",
      )
    ),
    test_case("several deferred slots", `Quick, () =>
      no_errors(
        "no errors",
        triple
        ++ "type T = Triple(_, Int, _) in let t : T(Bool, String) = (true, 1, \"s\") in t",
      )
    ),
    test_case("the single slot deferred", `Quick, () =>
      no_errors(
        "no errors",
        "type Box(a) = [a] in type B = Box(_) in let b : B(Int) = [1] in b",
      )
    ),
    test_case("chained partial applications", `Quick, () =>
      no_errors(
        "no errors",
        triple
        ++ "type Step1 = Triple(Int, _, _) in type Step2 = Step1(_, String) in let x : Step2(Bool) = (1, true, \"s\") in x",
      )
    ),
    test_case(
      "a deferred application checks its result",
      `Quick,
      () => {
        has_errors(
          "wrong payload",
          result_param
          ++ "type StringResult = Result(String, _) in let r : StringResult(Int) = Ok(\"no\") in r",
        );
        has_errors(
          "wrong slot order",
          triple
          ++ "type T = Triple(_, Int, _) in let t : T(Bool, String) = (\"s\", 1, true) in t",
        );
        has_errors(
          "wrong chained slot",
          triple
          ++ "type Step1 = Triple(Int, _, _) in type Step2 = Step1(_, String) in let x : Step2(Bool) = (1, \"s\", true) in x",
        );
      },
    ),
    /* The deferred slot's binder is fresh for the supplied arguments:
       `abs a -> Pair(a, _)` at `Int` takes the next argument second, not
       in place of `a`. */
    test_case(
      "deferral under a type function avoids capture",
      `Quick,
      () => {
        no_errors(
          "no errors",
          pair
          ++ "type G = abs a -> Pair(a, _) in let x : G(Int)(Bool) = (1, true) in x",
        );
        no_errors(
          "binder named like the expansion's",
          pair
          ++ "type G = abs d -> Pair(d, _) in let x : G(Int)(Bool) = (1, true) in x",
        );
        has_errors(
          "arguments not swapped",
          pair
          ++ "type G = abs a -> Pair(a, _) in let x : G(Int)(Bool) = (true, 1) in x",
        );
      },
    ),
    test_case(
      "an unapplied deferred application is a kind error",
      `Quick,
      () => {
        check_marks(
          "kind mismatch, once",
          [kind_mismatch(type_to_type)],
          result_param ++ "let x : Result(String, _) = Ok(1) in x",
        );
        check_marks(
          "kind mismatch with two slots",
          [kind_mismatch(pair_to_type)],
          triple ++ "let x : Triple(_, Int, _) = ? in x",
        );
      },
    ),
    test_case(
      "deferred slots count toward the arity",
      `Quick,
      () => {
        check_marks(
          "too few",
          [
            TypParamApplyArityMismatch({
              callee: Var(TyVar.of_written("Result")) |> Typ.temp,
              callee_kind: pair_to_type,
              expected: 2,
              actual: 1,
            }),
          ],
          result_param ++ "type R = Result(_) in 1",
        );
        check_marks(
          "too many",
          [
            TypParamApplyArityMismatch({
              callee: Var(TyVar.of_written("Result")) |> Typ.temp,
              callee_kind: pair_to_type,
              expected: 2,
              actual: 3,
            }),
          ],
          result_param ++ "type R = Result(String, _, _) in 1",
        );
      },
    ),
    test_case(
      "only a type function has slots to defer",
      `Quick,
      () => {
        check_marks(
          "Int",
          [TypParamApplyNonArrowKind(TypKind.Type)],
          "type I = Int(_) in 1",
        );
        check_marks(
          "poly",
          [TypParamApplyNonArrowKind(TypKind.Type)],
          "type P = (poly a -> a)(_) in 1",
        );
      },
    ),
    test_case(
      "a hole applied with a deferred slot is gradual",
      `Quick,
      () => {
        no_errors("hole callee", "let x : ?(Int, _) = 1 in x");
        no_errors(
          "recursive hole callee",
          "let x : (rec R -> ?)(_) = 1 in x",
        );
        check_marks(
          "free callee: only the free variable",
          [TypFreeTypeVariable("L")],
          "type M = L(_) in 1",
        );
      },
    ),
    /* Menhir parses `_` as a type only in an argument slot (bare or
       labeled); the editor reads it anywhere, and statics marks it. */
    test_case(
      "`_` outside an argument slot is still marked",
      `Quick,
      () => {
        let make_term_marks = (name, src) =>
          check(
            bool,
            name,
            true,
            List.exists(errors_of(parse_make_term(src)), ~f=m =>
              equal_mark(m, BadToken("_"))
            ),
          );
        make_term_marks("bare", "let x : _ = 1 in x");
        make_term_marks("list element", "let x : [_] = [1] in x");
        make_term_marks("arrow", "let f : _ -> Int = fun x -> 1 in f");
        make_term_marks(
          "parenthesized slot",
          result_param ++ "type R = Result(String, (_)) in 1",
        );
        make_term_marks("tuple element", "let x : (Int, _) = (1, 2) in x");
        check(
          bool,
          "tuple element (Menhir)",
          true,
          List.exists(
            errors_of(parse_menhir_exp("let x : (Int, _) = (1, 2) in x")),
            ~f=m =>
            equal_mark(m, BadToken("_"))
          ),
        );
      },
    ),
    test_case(
      "explicitly unlabeled tuple items are unchanged",
      `Quick,
      () => {
        no_errors(
          "labeled tuple type",
          "let x : (_ = Int, a = Bool) = (1, a = true) in x",
        );
        no_errors(
          "unlabeled item in an argument group",
          pair ++ "let x : Pair(_ = Int, Bool) = ((_ = 1), true) in x",
        );
      },
    ),
    test_case(
      "constructors of a deferred application",
      `Quick,
      () => {
        no_errors(
          "both constructors",
          result_param
          ++ "type StringResult = Result(String, _) in let a : StringResult(Int) = Ok(1) in let b : StringResult(Int) = Error(\"e\") in (a, b)",
        );
        no_errors(
          "explicit instantiation",
          result_param
          ++ "type StringResult = Result(String, _) in let r : StringResult(Int) = Ok@<String, Int>(1) in r",
        );
      },
    ),
    test_case(
      "Explicit type arguments select the constructor in the expected module type",
      `Quick,
      () => {
        let box = "module M = { type Box(a) = + Box(a) } in ";
        let result = "module M = { type Res(e, a) = + Err(e) + Ok(a) } in ";
        no_errors(
          "a payload",
          box ++ "let x : M.Box(Int) = Box@<Int>(5) in x",
        );
        no_errors(
          "no payload",
          "module M = { type Opt(a) = + Empty + Full(a) } in let x : M.Opt(Int) = Empty@<Int> in x",
        );
        no_errors(
          "also declared outside",
          "type U = + Box(Bool) in "
          ++ box
          ++ "let f : Int -> M.Box(Int) = Box@<Int> in f(1)",
        );
        no_errors(
          "implicit label",
          box ++ "let x : (a=M.Box(Int)) = Box@<Int>(5) in x.a",
        );
        no_errors(
          "an explicit instantiation in scope at a structural sum",
          "let x : (+Some(Int) + None) = Some@<Int>(1) in x",
        );
        no_errors(
          "through a family alias",
          box
          ++ "type T(a) = M.Box([a]) in let x : T(Int) = Box@<[Int]>([5]) in x",
        );
        no_errors(
          "deferred family",
          result
          ++ "type S = M.Res(String, _) in let x : S(Int) = Ok@<String, Int>(5) in x",
        );
        check_marks(
          "the family takes two arguments",
          [
            TypFunApplyArityMismatch({
              expected: 2,
              actual: 1,
            }),
          ],
          result ++ "let x : M.Res(String, Int) = Ok@<Int>(5) in x",
        );
        check_marks(
          "the payload must fit the explicit argument",
          [mismatch(int_t, bool_t)],
          box ++ "let x : M.Box(Int) = Box@<Int>(true) in x",
        );
        has_errors(
          "the instance must fit the result",
          box ++ "let x : M.Box(Int) = Box@<Bool>(true) in x",
        );
      },
    ),
    test_case(
      "exhaustiveness of a deferred application",
      `Quick,
      () => {
        let src = arms =>
          result_param
          ++ "type StringResult = Result(String, _) in let r : StringResult(Int) = Ok(1) in case r "
          ++ arms
          ++ " end";
        no_errors("both arms", src("| Ok(n) => n | Error(_) => 0"));
        let inexhaustive =
          errors_of(parse_menhir_exp(src("| Ok(n) => n")))
          |> List.exists(~f=(m: Mark.t) =>
               switch (m) {
               | InexhaustiveMatch(_) => true
               /* Only an inexhaustiveness mark is looked for. */
               | _ => false
               }
             );
        check(bool, "one arm is inexhaustive", true, inexhaustive);
      },
    ),
    test_case(
      "cursor info of a deferred application",
      `Quick,
      () => {
        let src = result_param ++ "type StringResult = Result(String, _) in 1";
        let app = the_info(src, is_deferred_ap);
        check(testable_kind, "kind", type_to_type, app.typ_kind);
        check(int, "no marks", 0, List.length(app.marks));
        check(
          bool,
          "a type function message",
          true,
          switch (app.message) {
          | Some(TypOk(TypeFunction(_, kind))) =>
            TypKind.equal(kind, type_to_type)
          /* The message must name a type function, or the check fails. */
          | _ => false
          },
        );
        let slot = the_info(src, is_deferral_slot);
        check(
          bool,
          "slot cls",
          true,
          Poly.equal(slot.cls, Cls.Typ(Deferral)),
        );
        check(int, "slot has no marks", 0, List.length(slot.marks));
        check(testable_kind, "slot kind", TypKind.Type, slot.typ_kind);
        check(
          testable_kind,
          "two deferred slots",
          pair_to_type,
          the_info(
            triple ++ "type T = Triple(_, Int, _) in 1",
            is_deferred_ap,
          ).
            typ_kind,
        );
        let chained =
          triple
          ++ "type Step1 = Triple(Int, _, _) in type Step2 = Step1(_, String) in 1";
        let callee_is = (name, info: Info.typ) =>
          is_deferred_ap(info)
          && (
            switch (Grammar.written(info.user_term).term) {
            | TypParamAp(callee, _) =>
              Option.exists(Language.Typ.var_of(callee), ~f=x =>
                String.equal(TyVar.written(x), name)
              )
            /* Only an application of the named variable is sought. */
            | _ => false
            }
          );
        check(
          testable_kind,
          "first of a chain",
          pair_to_type,
          the_info(chained, callee_is("Triple")).typ_kind,
        );
        check(
          testable_kind,
          "chained",
          type_to_type,
          the_info(chained, callee_is("Step1")).typ_kind,
        );
      },
    ),
    /* A module's parameterized export applied in place: both parsers
       read `M.Box(Int)` as `(M.Box)(Int)`. */
    test_case(
      "a projected type function applies in place",
      `Quick,
      () => {
        let m = "module M = { type Box(a) = (a, a); type Res(e, o) = + Fail(e) + Done(o) } in ";
        no_errors("full", m ++ "let x : M.Box(Int) = (1, 2) in x");
        no_errors(
          "deferred",
          m
          ++ "type IntRes = M.Res(_, Int) in let d : IntRes(String) = Done(3) in d",
        );
        no_errors(
          "deferred, inline",
          m ++ "let d : M.Res(String, _)(Int) = Done(3) in d",
        );
      },
    ),
    /* The reference slides: section E of ADTs documents parameterized
       types (including `Result(String, _)`), and Polymorphism documents
       poly/typfun. ADTs shows five errors on purpose: a mismatched
       constructor, an inexhaustive and a redundant match, an unapplied
       type function, and a type parameter applied as a type function.
       Polymorphism shows none. */
    test_case(
      "the ADTs and Polymorphism slides show only their intended errors",
      `Quick,
      () => {
        let names = List.map(~f=fst, Docslides.Slides.all_slides);
        check(
          bool,
          "both slides are registered",
          true,
          List.mem(names, "ADTs", ~equal=String.equal)
          && List.mem(names, "Polymorphism", ~equal=String.equal),
        );
        let text = name =>
          List.Assoc.find_exn(
            Docslides.Slides.all_slides,
            name,
            ~equal=String.equal,
          ).
            backup_text;
        check(
          bool,
          "ADTs demonstrates a deferred argument",
          true,
          String.is_substring(text("ADTs"), ~substring="Result(String, _)"),
        );
        /* Each term's marks once, though a term with several ids (a
           `case` and its `|`s) is in the map once per id. */
        let error_names = name =>
          Id.Map.fold(
            statics(AtOnce.exp(ParsedCorpus.normalize(text(name)))),
            ~init=Id.Map.empty,
            ~f=(~key as _, ~data as info, acc) =>
            Id.Map.set(
              acc,
              ~key=Info.id_of(info),
              ~data=Info.marks_of(info),
            )
          )
          |> Id.Map.data
          |> List.concat
          |> List.map(~f=Mark.Variants.to_name)
          |> List.sort(~compare=String.compare);
        check(
          list(string),
          "ADTs",
          List.sort(
            ~compare=String.compare,
            [
              "ExpectationMismatch",
              "InexhaustiveMatch",
              "Redundant",
              "TypKindMismatch",
              "TypParamApplyNonArrowKind",
            ],
          ),
          error_names("ADTs"),
        );
        check(
          list(string),
          "Polymorphism",
          [],
          error_names("Polymorphism"),
        );
      },
    ),
    /* Type-level operations on terms built directly. */
    test_case(
      "a deferred application equals its type function",
      `Quick,
      () => {
        let result = var("Result");
        check(
          testable_typ_pp,
          "Result(String, _) = abs ok -> Result(String, ok)",
          abs("ok", ap(result, [string_t, var("ok")])),
          ap(result, [string_t, deferred]),
        );
        check(
          testable_typ_pp,
          "Result(_, Int) = abs e -> Result(e, Int)",
          ap(result, [deferred, int_t]),
          abs("e", ap(result, [var("e"), int_t])),
        );
        check(
          bool,
          "Result(String, _) differs from abs ok -> Result(ok, String)",
          false,
          Typ.fast_equal(
            ap(result, [string_t, deferred]),
            abs("ok", ap(result, [var("ok"), string_t])),
          ),
        );
        check(
          bool,
          "syntactically distinct",
          false,
          Typ.equal(
            ap(result, [string_t, deferred]),
            abs("ok", ap(result, [string_t, var("ok")])),
          ),
        );
      },
    ),
    test_case(
      "expanding a deferral avoids capture",
      `Quick,
      () => {
        /* `F` an abstract type function, so it stays put. */
        let ctx =
          Ctx.extend_tvar(
            Ctx.empty,
            {
              name: TyVar.of_written("F"),
              in_term: TyVar.of_written("F"),
              id: Id.mk(),
              written_at: None,
              kind: Ctx.Abstract,
              typ_kind: pair_to_type,
            },
          );
        let whnf = Typ.head(ctx);
        let f = var("F");
        let applied = (g, args) =>
          whnf(ap(whnf(ap(g, [List.hd_exn(args)])), List.tl_exn(args)));
        check(
          testable_typ_pp,
          "(abs a -> F(a, _))(Int)(Bool)",
          ap(f, [int_t, bool_t]),
          applied(
            abs("a", ap(f, [var("a"), deferred])),
            [int_t, bool_t],
          ),
        );
        check(
          testable_typ_pp,
          "(abs d -> F(d, _))(Int)(Bool)",
          ap(f, [int_t, bool_t]),
          applied(
            abs("d", ap(f, [var("d"), deferred])),
            [int_t, bool_t],
          ),
        );
        /* An argument naming the renaming the expansion would otherwise pick
           stays the supplied argument. */
        let renamed =
          TyVar.fresh(~taken=_ => false, TyVar.of_written("d")) |> tvar;
        check(
          testable_typ_pp,
          "(abs a -> F(a, _))(d1)(Bool)",
          ap(f, [renamed, bool_t]),
          applied(
            abs("a", ap(f, [var("a"), deferred])),
            [renamed, bool_t],
          ),
        );
        check(
          testable_typ_pp,
          "F(d1, _)(Bool)",
          ap(f, [renamed, bool_t]),
          whnf(ap(ap(f, [renamed, deferred]), [bool_t])),
        );
        check(
          testable_typ_pp,
          "F(_, _)(Int, Bool) in slot order",
          ap(f, [int_t, bool_t]),
          whnf(ap(ap(f, [deferred, deferred]), [int_t, bool_t])),
        );
      },
    ),
    /* 2254/F65: recursive types and deferred applications. */
    test_case(
      "a deferred application of a recursive family",
      `Quick,
      () => {
        no_errors(
          "both constructors through an alias",
          tree
          ++ "type IntTree = Tree(Int, _) in let x : IntTree(String) = Leaf(1) in let y : IntTree(String) = Node(Leaf(1), \"hi\") in (x, y)",
        );
        no_errors(
          "nested constructors",
          tree
          ++ "type IntTree = Tree(Int, _) in let y : IntTree(String) = Node(Node(Leaf(1), \"a\"), \"hi\") in y",
        );
        no_errors(
          "applied inline",
          tree ++ "let y : Tree(Int, _)(String) = Node(Leaf(1), \"hi\") in y",
        );
        check_marks(
          "a wrong payload, once",
          [mismatch(string_t, int_t)],
          tree
          ++ "type IntTree = Tree(Int, _) in let y : IntTree(String) = Node(Leaf(1), 2) in y",
        );
      },
    ),
    test_case(
      "a deferred application in a recursive occurrence",
      `Quick,
      () => {
        no_errors(
          "nested constructors",
          tree_deferred
          ++ "let x : Tree(Int, String) = Node(Node(Leaf(1), \"a\"), \"hi\") in x",
        );
        no_errors(
          "through a deferred alias",
          tree_deferred
          ++ "type IntTree = Tree(Int, _) in let x : IntTree(String) = Node(Node(Leaf(1), \"a\"), \"hi\") in x",
        );
        no_errors(
          "non-uniform",
          "type NUList(a, b) = + Nil + Cons(a, NUList(b, _)(a)) in let x : NUList(Int, String) = Cons(1, Cons(\"s\", Cons(2, Nil))) in x",
        );
        no_errors(
          "a single parameter",
          "type T(a) = + Leaf(a) + Node(T(_)(a)) in let x : T(Int) = Node(Node(Leaf(1))) in x",
        );
        check_marks(
          "a wrong non-uniform payload, once",
          [mismatch(string_t, int_t)],
          "type NUList(a, b) = + Nil + Cons(a, NUList(b, _)(a)) in let x : NUList(Int, String) = Cons(1, Cons(2, Nil)) in x",
        );
        check_marks(
          "a wrong nested payload, once",
          [mismatch(string_t, int_t)],
          tree_deferred
          ++ "let x : Tree(Int, String) = Node(Node(Leaf(1), 2), \"hi\") in x",
        );
      },
    ),
    test_case(
      "a recursive alias defined by a deferred application",
      `Quick,
      () => {
        no_errors(
          "the deferred slot's constructor",
          either_rec ++ "let x : T(Bool) = R(true) in x",
        );
        no_errors(
          "the recursive slot",
          either_rec ++ "let x : T(Bool) = L(R(1)) in x",
        );
        no_errors(
          "two unfoldings",
          either_rec ++ "let x : T(Bool) = L(L(R(1))) in x",
        );
        no_errors(
          "through another alias",
          either_rec ++ "type U = T in let x : U(Bool) = L(R(1)) in x",
        );
        no_errors(
          "applied in its own definition",
          either
          ++ "type T(a) = Either(a, _)(T(a)) in let x : T(Int) = R(R(L(3))) in x",
        );
        no_errors(
          "a tuple type",
          "type Pair(a, b) = (a, b) in type Rose = Pair(_, [Rose(Int)]) in let x : Rose(Bool) = (true, [(1, [])]) in x",
        );
        check_marks(
          "the deferred slot is checked",
          [mismatch(bool_t, int_t)],
          either_rec ++ "let x : T(Bool) = R(1) in x",
        );
        check_marks(
          "the recursive slot is checked",
          [mismatch(int_t, bool_t)],
          either_rec ++ "let x : T(Bool) = L(R(true)) in x",
        );
        check_marks(
          "applied in its own definition, checked",
          [mismatch(int_t, bool_t)],
          either
          ++ "type T(a) = Either(a, _)(T(a)) in let x : T(Int) = R(L(true)) in x",
        );
        check_marks(
          "the tuple type is checked",
          [mismatch(int_t, bool_t)],
          "type Pair(a, b) = (a, b) in type Rose = Pair(_, [Rose(Int)]) in let x : Rose(Bool) = (true, [(true, [])]) in x",
        );
      },
    ),
    /* Without a deferral, a recursive alias of another sum type's
       application instantiates that type's constructors the same way. */
    test_case(
      "a recursive alias of an application",
      `Quick,
      () => {
        no_errors(
          "a family",
          either
          ++ "type T(a) = Either(a, T(a)) in let x : T(Int) = R(R(L(3))) in x",
        );
        no_errors(
          "a recursive type",
          either ++ "type T = Either(T, Int) in let x : T = L(L(R(1))) in x",
        );
        check_marks(
          "a family's payload is checked",
          [mismatch(int_t, bool_t)],
          either
          ++ "type T(a) = Either(a, T(a)) in let x : T(Int) = R(L(true)) in x",
        );
        check_marks(
          "a recursive type's payload is checked",
          [mismatch(int_t, bool_t)],
          either ++ "type T = Either(T, Int) in let x : T = L(L(R(true))) in x",
        );
      },
    ),
    test_case(
      "constructors shared by two types",
      `Quick,
      () => {
        no_errors(
          "the expected type's own, declared earlier",
          either_rec ++ other ++ "let x : T(Bool) = L(R(1)) in x",
        );
        no_errors(
          "the expected type's own, declared later",
          either
          ++ other
          ++ "type T = Either(T(Int), _) in let x : T(Bool) = L(R(1)) in x",
        );
        check_marks(
          "checked against the expected type's",
          [mismatch(int_t, bool_t)],
          either_rec ++ other ++ "let x : T(Bool) = L(R(true)) in x",
        );
        no_errors(
          "a deferred recursive occurrence",
          tree_deferred
          ++ "type Other(a) = + Leaf(a) + Node(Other(a)) in type IntTree = Tree(Int, _) in let x : IntTree(String) = Node(Node(Leaf(1), \"a\"), \"hi\") in x",
        );
        no_errors(
          "the shadowing type",
          "type Other(a) = + Leaf(a) + Node(Other(a)) in "
          ++ tree_deferred
          ++ "let x : Other(Int) = Node(Leaf(1)) in x",
        );
      },
    ),
    test_case(
      "matching on recursive deferred types",
      `Quick,
      () => {
        no_errors(
          "exhaustive nested arms",
          tree_deferred
          ++ "let x : Tree(Int, String) = Node(Leaf(1), \"hi\") in case x | Leaf(n) => n | Node(Leaf(n), _) => n | Node(Node(_, _), _) => 0 end",
        );
        no_errors(
          "exhaustive through a deferred alias",
          either_rec
          ++ "let x : T(Bool) = L(L(R(1))) in case x | L(L(_)) => 0 | L(R(n)) => n | R(_) => 1 end",
        );
        let inexhaustive = src =>
          errors_of(parse_menhir_exp(src))
          |> List.exists(~f=(m: Mark.t) =>
               switch (m) {
               | InexhaustiveMatch(_) => true
               /* Only an inexhaustiveness mark is looked for. */
               | _ => false
               }
             );
        check(
          bool,
          "a missing nested arm",
          true,
          inexhaustive(
            either_rec
            ++ "let x : T(Bool) = L(L(R(1))) in case x | L(R(n)) => n | R(_) => 1 end",
          ),
        );
        check_marks(
          "a pattern's payload is checked",
          [mismatch(int_t, bool_t)],
          either_rec
          ++ "let x : T(Bool) = L(L(R(1))) in case x | L(R(true)) => 1 | _ => 1 end",
        );
      },
    ),
    test_case(
      "a deferred application applies as its type function",
      `Quick,
      () => {
        let either = var("Either");
        check(
          option(testable_typ_pp),
          "Either(Int, _) at Bool",
          Some(ap(either, [int_t, bool_t])),
          Typ.beta(ap(either, [int_t, deferred]), bool_t),
        );
        check(
          option(testable_typ_pp),
          "Either(_, _) at Int, Bool",
          Some(ap(either, [int_t, bool_t])),
          Typ.beta(
            ap(either, [deferred, deferred]),
            t(TypTuple([int_t, bool_t])),
          ),
        );
        check(
          option(testable_typ_pp),
          "a stuck callee stays stuck",
          None,
          Typ.beta(ap(either, [int_t, bool_t]), bool_t),
        );
      },
    ),
    /* 2254/F66: an ill-kinded argument is marked once, where it is
       written; its application, a type function all the same, is not
       marked again, nor is anything around it. */
    test_case(
      "an ill-kinded supplied argument does not cascade",
      `Quick,
      () => {
        let at_option = ("Option", kind_mismatch(type_to_type));
        check_typ_marks(
          "applied inline",
          [at_option],
          result_param ++ "let x : Result(Option, _)(Int) = Ok(1) in x",
        );
        check_typ_marks(
          "through an alias",
          [at_option],
          result_param
          ++ "type Bad = Result(Option, _) in let x : Bad(Int) = Ok(1) in x",
        );
        check_typ_marks(
          "through two aliases",
          [at_option],
          result_param
          ++ "type Bad = Result(Option, _) in type Worse = Bad in let x : Worse(Int) = Ok(1) in x",
        );
        check_typ_marks(
          "two deferred slots",
          [at_option],
          triple
          ++ "let x : Triple(Option, _, _)(Int, Bool) = (1, 2, true) in x",
        );
        check_typ_marks(
          "the later argument ill-kinded too",
          [at_option, at_option],
          result_param ++ "let x : Result(Option, _)(Option) = Ok(1) in x",
        );
        check_typ_marks(
          "a curried type function",
          [at_option],
          "type C = abs a -> abs b -> (a, b) in let x : C(Option)(Int) = (1, 2) in x",
        );
        check_typ_marks(
          "an ill-applied argument",
          [
            (
              "Option(Int, Bool)",
              TypParamApplyArityMismatch({
                callee: Var(TyVar.at("Option", Builtin)) |> Typ.temp,
                callee_kind: type_to_type,
                expected: 1,
                actual: 2,
              }),
            ),
          ],
          result_param
          ++ "let x : Result(Option(Int, Bool), _)(Int) = Ok(1) in x",
        );
      },
    ),
    test_case("an unapplied ill-kinded deferred application", `Quick, ()
      /* Two errors, each fixable apart: `Option` is no type, and the
         application is a type function where a type is expected. The
         annotation is erased, so `Ok(1)` is not marked for either. */
      =>
        check_typ_marks(
          "the argument and the application",
          [
            ("Option", kind_mismatch(type_to_type)),
            ("Result(Option, _)", kind_mismatch(type_to_type)),
          ],
          result_param ++ "let x : Result(Option, _) = Ok(1) in x",
        )
      ),
    test_case(
      "an ill-kinded application is erased whole",
      `Quick,
      () => {
        /* `Ok(true)` is not checked against `Int`: the annotation's
           erroneous part is `?`, so the kind mark is the only one. */
        check_typ_marks(
          "inline",
          [("Option", kind_mismatch(type_to_type))],
          result_param ++ "let x : Result(Option, _)(Int) = Ok(true) in x",
        );
        check_typ_marks(
          "an alias",
          [("Option", kind_mismatch(type_to_type))],
          result_param
          ++ "type Bad = Result(Option, _) in let x : Bad(Int) = Ok(true) in x",
        );
      },
    ),
    test_case(
      "an ill-formed deferred application is applied without a cascade",
      `Quick,
      () => {
        check_marks(
          "too few slots",
          [
            TypParamApplyArityMismatch({
              callee: Var(TyVar.of_written("Result")) |> Typ.temp,
              callee_kind: pair_to_type,
              expected: 2,
              actual: 1,
            }),
          ],
          result_param ++ "let x : Result(_)(Int) = Ok(1) in x",
        );
        check_marks(
          "a callee that is no type function",
          [TypParamApplyNonArrowKind(TypKind.Type)],
          "let x : Int(_)(Bool) = 1 in x",
        );
        check_marks(
          "through an alias",
          [TypParamApplyNonArrowKind(TypKind.Type)],
          "type I = Int(_) in let x : I(Bool) = 1 in x",
        );
      },
    ),
    test_case(
      "the kind of an ill-kinded deferred application",
      `Quick,
      () => {
        let src =
          result_param
          ++ "type Bad = Result(Option, _) in let x : Bad(Int) = Ok(1) in x";
        let app = the_info(src, is_deferred_ap);
        check(testable_kind, "a type function", type_to_type, app.typ_kind);
        check(int, "unmarked itself", 0, List.length(app.marks));
        check(
          testable_kind,
          "Kinding agrees",
          type_to_type,
          Kinding.kind_of_typ(app.ctx, app.user_term),
        );
        let is_bad_ap = (info: Info.typ) =>
          switch (Grammar.written(info.user_term).term) {
          | TypParamAp(callee, _) =>
            Option.exists(Language.Typ.var_of(callee), ~f=x =>
              String.equal(TyVar.written(x), "Bad")
            )
          /* Only an application of `Bad` is sought. */
          | _ => false
          };
        let bad_ap = the_info(src, is_bad_ap);
        check(testable_kind, "Bad(Int)", TypKind.Type, bad_ap.typ_kind);
        check(int, "Bad(Int) unmarked", 0, List.length(bad_ap.marks));
        check(
          testable_kind,
          "an ill-formed application has an unknown kind",
          TypKind.Unknown,
          Kinding.kind_of_typ(Ctx.empty, ap(int_t, [deferred])),
        );
      },
    ),
    /* 2254/F67: the arrow results of a recursive function type are
       unrollings of it without end; finding the type a constructor's
       arguments are instantiated at shares one bound across them, so
       analysis terminates, with the mismatch it reported before. */
    test_case(
      "a constructor at a recursive function type terminates",
      `Quick,
      () => {
        /* The constructor is instantiated at `?`, as for any mismatch. */
        let none = ap(var("Option"), [t(Unknown(Internal))]);
        check_marks(
          "an arrow to itself",
          [mismatch(var("T"), none)],
          "type T = Int -> T in let x : T = None in x",
        );
        check_marks(
          "through another alias",
          [mismatch(var("U"), none)],
          "type T = Int -> T in type U = T in let x : U = None in x",
        );
        check_marks(
          "a curried arrow",
          [mismatch(var("T"), none)],
          "type T = Int -> Bool -> T in let x : T = Some(1) in x",
        );
        check_marks(
          "a recursive family",
          [mismatch(ap(var("T"), [int_t]), none)],
          "type T(a) = a -> T(a) in let x : T(Int) = None in x",
        );
        check_marks(
          "through a type function",
          [mismatch(var("T"), none)],
          "type F(a) = Int -> a in type T = F(T) in let x : T = None in x",
        );
        check_marks(
          "through a deferred application",
          [mismatch(var("T"), none)],
          "type F(a, b) = a -> b in type T = F(Int, _)(T) in let x : T = None in x",
        );
        check_marks(
          "a tuple result",
          [mismatch(var("T"), none)],
          "type T = Int -> (T, T) in let x : T = None in x",
        );
        check_marks(
          "a function's body",
          [mismatch(var("T"), none)],
          "type T = Int -> T in let x : T = fun _ -> None in x",
        );
      },
    ),
    /* 2254/F69: a folded type is erased as a parenthesized one is, so
       an ill-kinded argument under a fold is marked once and the
       annotated term not again. */
    test_case(
      "a folded ill-kinded application is erased whole",
      `Quick,
      () => {
        let at_option = ("Option", kind_mismatch(type_to_type));
        check_typ_marks_make_term(
          "a folded deferred callee",
          [at_option],
          result_param
          ++ "let x : ^^fold(Result(Option, _))(Int) = Ok(true) in x",
        );
        check_typ_marks_make_term(
          "parenthesized, the same",
          [at_option],
          result_param ++ "let x : (Result(Option, _))(Int) = Ok(true) in x",
        );
        check_typ_marks_make_term(
          "a folded ill-kinded application",
          [("Option", kind_mismatch(type_to_type))],
          "let x : ^^fold(Option(Option)) = Some(true) in x",
        );
        check_typ_marks_make_term(
          "a folded application in an arrow",
          [at_option],
          result_param
          ++ "let f : Int -> ^^fold(Result(Option, _)(Int)) = fun _ -> Ok(true) in f",
        );
      },
    ),
    test_case(
      "a folded application applies as a parenthesized one",
      `Quick,
      () => {
        check_marks_make_term(
          "a folded deferred callee",
          [],
          result_param
          ++ "let x : ^^fold(Result(String, _))(Int) = Ok(1) in let y : ^^fold(Result(String, _))(Int) = Error(\"e\") in (x, y)",
        );
        check_marks_make_term(
          "a folded deferred callee's payload is checked",
          [mismatch(int_t, bool_t)],
          result_param
          ++ "let x : ^^fold(Result(String, _))(Int) = Ok(true) in x",
        );
        check_marks_make_term(
          "a folded application",
          [],
          "let x : ^^fold(Option(Int)) = Some(1) in x",
        );
        check_marks_make_term(
          "a folded application's payload is checked",
          [mismatch(int_t, bool_t)],
          "let x : ^^fold(Option(Int)) = Some(true) in x",
        );
        check_marks_make_term(
          "a folded sum declares its constructors",
          [],
          "type T = ^^fold(+ A + B(Int)) in let x : T = B(1) in let y : T = A in (x, y)",
        );
        check_marks_make_term(
          "a folded parameterized sum declares its constructors",
          [],
          "type T(a) = ^^fold(+ A + B(a)) in let x : T(Int) = B(1) in x",
        );
        check(
          option(testable_typ_pp),
          "a folded type function steps",
          Some(ap(var("Either"), [int_t, bool_t])),
          Typ.beta(
            t(
              Projector(
                {
                  kind: ProjectorKind.Fold,
                  model: "",
                }: Grammar.projector_data,
                ap(var("Either"), [int_t, deferred]),
              ),
            ),
            bool_t,
          ),
        );
      },
    ),
    /* 2254/F70: a constructor's expected type gives up no more arrow
       results than the constructor has arrows, so a family whose
       argument grows with each arrow is not unrolled further. */
    test_case(
      "a constructor at a growing recursive arrow terminates",
      `Quick,
      () => {
        let unknown = t(Unknown(Internal));
        let at_int = ap(var("T"), [int_t]);
        let grows = "type T(a) = Int -> T((a, a)) in ";
        check_marks(
          "a nullary constructor",
          [mismatch(at_int, ap(var("Option"), [unknown]))],
          grows ++ "let x : T(Int) = None in x",
        );
        check_marks(
          "a unary constructor",
          [mismatch(at_int, ap(var("Option"), [unknown]))],
          grows ++ "let x : T(Int) = Some(1) in x",
        );
        check_marks(
          "two arrows per unfolding",
          [mismatch(at_int, ap(var("Option"), [unknown]))],
          "type T(a) = Int -> Int -> T((a, a)) in let x : T(Int) = Some(1) in x",
        );
      },
    ),
    /* 2254/F73: with a finite arrow type, one arrow too many reaches the
       owner and takes its argument, which the diagnostic then shows. */
    test_case(
      "a constructor takes arguments from no further than its own arrows",
      `Quick,
      () => {
        let option_unknown = ap(var("Option"), [t(Unknown(Internal))]);
        let option_int = ap(var("Option"), [int_t]);
        let one_arrow = t(Arrow(int_t, option_int));
        check_marks(
          "a nullary constructor at an arrow",
          [mismatch(one_arrow, option_unknown)],
          "let x : Int -> Option(Int) = None in x",
        );
        check_marks(
          "a unary constructor at two arrows",
          [mismatch(t(Arrow(int_t, one_arrow)), option_unknown)],
          "let x : Int -> Int -> Option(Int) = Some(1) in x",
        );
        no_errors(
          "a unary constructor at its own arrow",
          "let x : Int -> Option(Int) = Some in x",
        );
      },
    ),
    /* 2254/F72: the statics of the programs the evaluator runs for a
       recursive alias of a recursive family. */
    test_case(
      "a recursive alias of a recursive family selects its constructors",
      `Quick,
      () => {
        let f_rec = "type F(a, b) = + End(b) + More(a, F(a, b)) in type T = F(T(Int), _) in type Other = + End(String) in ";
        no_errors(
          "the family's End, not the later one",
          f_rec
          ++ "let x : T(Bool) = End(true) in case x | End(b) => b | More(_) => false end",
        );
        check_marks(
          "the payload is checked",
          [mismatch(bool_t, string_t)],
          f_rec
          ++ "let x : T(Bool) = End(\"wrong\") in case x | End(b) => b | More(_) => false end",
        );
      },
    ),
  ],
);

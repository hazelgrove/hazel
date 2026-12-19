/* Deferred type arguments: `_` in an argument slot of a type application
   (`Result(String, _)`) makes the application a type function of the
   deferred slots, as `f(1, _)` does at the value level. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

let parse_menhir_exp = Test_Statics_ParameterizedTypes.parse_menhir_exp;

let parse_make_term = (src: string): Exp.t =>
  Haz3lcore.Parser.to_term(src, ~root=Exp) |> Option.value_exn;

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
    | _ => acc
    }
  );
};

let the_info = (src, pred): Info.typ =>
  switch (typ_infos(src, pred)) {
  | [info] => info
  | infos =>
    failf("expected 1 matching info in %s, got %d", src, List.length(infos))
  };

let is_deferred_ap = (info: Info.typ) =>
  switch (info.user_term.term) {
  | TypParamAp(_, arg) => TypDeferral.has_deferral(arg)
  | _ => false
  };

let is_explicit_nonlabel = (info: Info.typ) =>
  switch (info.user_term.term) {
  | ExplicitNonlabel => true
  | _ => false
  };

let testable_kind =
  testable(Fmt.using(TypKind.to_string, Fmt.string), TypKind.equal);

/* Types built directly, for the type-level operations. */
let t = (term: Typ.term): Typ.t => Typ.temp(term);
let var = (name: string): Typ.t => t(Var(TyVar.of_written(name)));
let tvar = (x: TyVar.t): Typ.t => t(Var(x));
let deferred = t(ExplicitNonlabel);
let ap = (fn: Typ.t, args: list(Typ.t)): Typ.t =>
  t(
    TypParamAp(
      fn,
      switch (args) {
      | [arg] => arg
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
          pair ++ "let x : Pair(_ = Int, Bool) = (1, true) in x",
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
          | _ => false
          },
        );
        let slot = the_info(src, is_explicit_nonlabel);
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
            switch (info.user_term.term) {
            | TypParamAp({term: Var(x), _}, _) =>
              String.equal(TyVar.written(x), name)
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
    /* The ADTs documentation slide demonstrates `ResultP(String, _)`. */
    test_case(
      "the ADTs slide checks cleanly",
      `Quick,
      () => {
        let slide =
          List.Assoc.find_exn(
            Docslides.Slides.all_slides,
            "ADTs",
            ~equal=String.equal,
          );
        let text = slide.backup_text;
        check(
          bool,
          "demonstrates a deferred argument",
          true,
          String.is_substring(text, ~substring="ResultP(String, _)"),
        );
        /* The slide exhibits two errors on purpose (a mismatched
           constructor and a redundant pattern); the deferred example
           adds none. */
        let without_example =
          String.split_lines(text)
          |> List.filter(~f=line =>
               !String.is_substring(line, ~substring="StringResult")
             )
          |> String.concat(~sep="\n");
        check(
          int,
          "no static errors from the example",
          List.length(errors_of(parse_make_term(without_example))),
          List.length(errors_of(parse_make_term(text))),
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
              id: Id.mk(),
              kind: Ctx.Abstract,
              typ_kind: pair_to_type,
            },
          );
        let whnf = Typ.weak_head_normalize(ctx);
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
  ],
);

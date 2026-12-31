/* Tests for statics on `debug action(pat) in body` filter expressions.

   The Filter form parses to `Filter(Ap(action, pat), body)` with `action`
   resolving to a `FilterAction`. The Statics handler lifts this into
   `Filter(Filter({act, pat, ids}), body)` for elaboration. While doing so
   it must still write an info entry for the `Ap` wrapper itself —
   otherwise the cursor between `action` and `(pat)` has no info to
   resolve, and ExplainThis falls back to "Whitespace or Comment". */

open Alcotest;
open Test_Statics_Prelude;
open Language;

/* A filter is transparent to typing: `debug act(pat) in body` must have
   exactly the type of `body`. */
let filter_preserves_type = (name, src) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(src);
      let m = statics(exp);
      let body =
        switch (Exp.term_of(exp)) {
        | Filter(_, body) => body
        /* Only a filter supplies the body whose type this test compares. */
        | _ => Alcotest.fail("expected a filter expression")
        };
      switch (
        Statics.Map.ty_of(Exp.rep_id(exp), m),
        Statics.Map.ty_of(Exp.rep_id(body), m),
      ) {
      | (Some(filter_ty), Some(body_ty)) =>
        check(
          testable_typ,
          src ++ " — filter type equals body type",
          body_ty,
          filter_ty,
        )
      | (None, _)
      | (Some(_), None) =>
        Alcotest.fail("missing type info for filter or body")
      };
    },
  );

let elab = src =>
  snd(
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(src),
    ),
  );

/* Every filter node in an elaborated term, outermost first. */
let filters_of = (e: Exp.t): list(TermBase.stepper_filter_kind_t) => {
  let found = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (cont, e) => {
          switch (Exp.term_of(e)) {
          | Filter(kind, _) => found := [kind, ...found^]
          /* Only Filter nodes have filter kinds. All nodes are still
             traversed. */
          | _ => ()
          };
          cont(e);
        },
      e,
    );
  List.rev(found^);
};

let show_kind: TermBase.stepper_filter_kind_t => string =
  fun
  | Unresolved(_) => "unresolved"
  | Filter({ act, _ }) => "resolved " ++ FilterAction.string_of_t(act)
  | Residue(_) => "residue";

/* Statics resolves `debug act(pat) in body` into a resolved filter carrying
   the action; anything else stays unresolved. Checks every filter in the
   elaborated term, outermost first. */
let filters_resolve_to = (name, src, expected) =>
  test_case(name, `Quick, () =>
    check(
      list(string),
      src,
      expected,
      elab(src) |> filters_of |> List.map(~f=show_kind),
    )
  );

let no_static_errors = (name, src) =>
  test_case(name, `Quick, () =>
    check(
      int,
      src ++ " — no static errors",
      0,
      parse_exp(src) |> statics |> errors |> List.length,
    )
  );

let tests = (
  "Statics.Filter",
  [
    no_static_errors(
      "a filtered result keeps its implicit type parameter",
      "let f = fun x -> debug hide($e) in (x : a) in f@<Int>(1)",
    ),
    no_static_errors(
      "a filtered definition keeps its implicit type parameter",
      "let id = debug hide($e) in fun (x : a) -> x in id@<Int>(1)",
    ),
    no_static_errors(
      "a filtered function binds its recursive name",
      "let f = debug hide($e) in fun n -> if n < 1 then 1 else n * f(n-1) in f(3)",
    ),
    no_static_errors(
      "a recursive function projected from a filtered tuple",
      "let f = (debug hide($e) in (a=fun n -> f(n), b=1)).a in 0",
    ),
    no_static_errors(
      "a written signature can hide members through a filter",
      "let w = {let x=1} in ((debug hide($e) in w) : {})",
    ),
    no_static_errors("folded filter call", "debug ^^fold(hide($e)) in 1+2"),
    no_static_errors("folded action name", "debug ^^fold(hide)($e) in 1+2"),
    no_static_errors("folded empty condition", "debug ^^fold(?) in 1"),
    info_map_preserves_ids(
      "folded filter ids",
      "debug ^^fold(^^fold(hide)($e)) in 1+2",
    ),
    test_case(
      "only the wildcard name is marked in a function header", `Quick, () =>
      List.iter(
        ["let $v(x) = x in 0", "let $e(x)(y) = x in 0"],
        ~f=src => {
          let exp = parse_exp(src);
          let name =
            switch (exp.term) {
            | Let(header, _, _) => SugaredLet.binder(header)
            /* This fixture needs a written function header. */
            | _ => fail(src)
            };
          switch (errors(statics(exp))) {
          | [(id, [WildcardOutsidePattern])] =>
            check(bool, src, true, Id.equal(id, Pat.rep_id(name)))
          /* No argument list or other token may get a mark. */
          | _ => fail("expected only the wildcard binder error: " ++ src)
          };
        },
      )
    ),
    test_case("wildcard spellings cannot bind variables", `Quick, () =>
      List.iter(["let $e = 1 in 0", "fun $v -> 0"], ~f=src =>
        check(
          bool,
          src,
          true,
          parse_exp(src)
          |> statics
          |> Haz3lcore.ErrorPrint.all
          |> List.exists(~f=String.is_substring(~substring="variable name")),
        )
      )
    ),
    test_case("an erroneous condition keeps just its own error", `Quick, () =>
      List.iter(
        ["1 2", "unknown", "1 + true"],
        ~f=condition => {
          let marks = src =>
            parse_exp(src) |> statics |> errors |> List.concat_map(~f=snd);
          let before = marks(condition);
          let after = marks("debug " ++ condition ++ " in 3");
          check(
            bool,
            condition ++ " has an error",
            false,
            List.is_empty(before),
          );
          check(
            bool,
            condition,
            true,
            List.equal(equal_mark, before, after),
          );
        },
      )
    ),
    info_map_preserves_ids("hide", "debug hide(1) in 2"),
    info_map_preserves_ids("eval", "debug eval(1) in 2"),
    info_map_preserves_ids("step", "debug step(1) in 2"),
    info_map_preserves_ids("stop", "debug stop(1) in 2"),
    info_map_preserves_ids(
      "hide with wildcard pattern",
      "debug hide($e) in 1 + 2",
    ),
    filters_resolve_to(
      "stop resolves",
      "debug stop($e) in 1",
      ["resolved stop"],
    ),
    filters_resolve_to(
      "step resolves",
      "debug step($e) in 1",
      ["resolved step"],
    ),
    filters_resolve_to(
      "hide resolves",
      "debug hide($e) in 1",
      ["resolved hide"],
    ),
    filters_resolve_to(
      "eval resolves",
      "debug eval($e) in 1",
      ["resolved eval"],
    ),
    filters_resolve_to(
      "nested filters all resolve, outermost first",
      "debug eval($e) in debug step($e * $e) in debug stop($e + $e) in 1",
      ["resolved eval", "resolved step", "resolved stop"],
    ),
    filters_resolve_to(
      "a filter in a subexpression resolves",
      "(2 + 3) + (debug hide($e) in 2 + 3)",
      ["resolved hide"],
    ),
    filters_resolve_to(
      "a filter under a binding resolves",
      "let f = fun n -> n + 1 in debug stop(f($v)) in f(1)",
      ["resolved stop"],
    ),
    filters_resolve_to(
      "a non-action head stays unresolved",
      "debug 1 in 2",
      ["unresolved"],
    ),
    filters_resolve_to(
      "an ordinary function head stays unresolved",
      "let f = fun x -> x in debug f(1) in 2",
      ["unresolved"],
    ),
    test_case("resolved filter keeps the elaborated pattern", `Quick, () =>
      switch (elab("debug stop($e + 1) in 1 + 1") |> filters_of) {
      | [Filter({ pat, _ })] =>
        switch (Exp.term_of(pat)) {
        | BinOp(Int(Plus), lhs, rhs) =>
          check(
            bool,
            "pattern is $e + 1",
            true,
            switch (Exp.term_of(lhs), Exp.term_of(rhs)) {
            | (Wildcard(AnyExp), Atom(Int(n))) =>
              Bigint.equal(n, Bigint.of_int(1))
            /* This fixture specifically demands an expression wildcard
               followed by the integer one. */
            | _ => false
            },
          )
        /* Only integer addition is the operator written by this fixture. */
        | _ => Alcotest.fail("expected the pattern $e + 1")
        }
      /* The source contains exactly one direct call that must resolve. */
      | _ => Alcotest.fail("expected one resolved filter")
      }
    ),
    no_static_errors(
      "the #2331 program has no static errors",
      "debug eval($e) in let fac : Int -> Int = fun n -> if n < 2 then 2 else n * fac(n - 1) in debug stop(fac($v)) in fac(3)",
    ),
    no_static_errors(
      "selectors in arithmetic patterns have no static errors",
      "debug stop($e + $v) in debug hide($v * $e) in (1 + 2) * 3",
    ),
    test_case(
      "$e outside a filter produces WildcardOutsidePattern",
      `Quick,
      () => {
        let errs = parse_exp("1 + $e") |> statics |> errors;
        check(
          bool,
          "reports WildcardOutsidePattern",
          true,
          List.exists(
            ~f=
              ((_, ms)) =>
                List.exists(~f=equal_mark(Mark.WildcardOutsidePattern), ms),
            errs,
          ),
        );
      },
    ),
    test_case(
      "$v outside a filter produces WildcardOutsidePattern",
      `Quick,
      () => {
        let errs = parse_exp("let x = $v in x") |> statics |> errors;
        check(
          bool,
          "reports WildcardOutsidePattern",
          true,
          List.exists(
            ~f=
              ((_, ms)) =>
                List.exists(~f=equal_mark(Mark.WildcardOutsidePattern), ms),
            errs,
          ),
        );
      },
    ),
    test_case(
      "empty-hole debug condition produces no static errors",
      `Quick,
      () => {
        check(
          int,
          "debug ? in 1 has no errors",
          0,
          parse_exp("debug ? in 1") |> statics |> errors |> List.length,
        );
        check(
          int,
          "debug ? in ? has no errors",
          0,
          parse_exp("debug ? in ?") |> statics |> errors |> List.length,
        );
      },
    ),
    test_case(
      "non-action debug condition produces InvalidFilter on condition",
      `Quick,
      () => {
        let e = parse_exp("debug 1 + 2 in 3");
        let info_map = statics(e);
        let cond_id =
          switch (e.term) {
          | Filter(Unresolved(cond), _) => Exp.rep_id(cond)
          /* Only an unresolved filter provides the original condition ID for
             the diagnostic. */
          | _ => Alcotest.fail("expected Unresolved filter")
          };
        let errs = errors(info_map);
        check(
          bool,
          "reports InvalidFilter on condition",
          true,
          List.exists(
            ~f=
              ((id, ms)) =>
                Id.equal(id, cond_id)
                && List.exists(~f=equal_mark(Mark.InvalidFilter), ms),
            errs,
          ),
        );
        check(
          bool,
          "does not report InvalidFilter on outer debug form",
          false,
          List.exists(
            ~f=
              ((id, ms)) =>
                Id.equal(id, Exp.rep_id(e))
                && List.exists(~f=equal_mark(Mark.InvalidFilter), ms),
            errs,
          ),
        );
      },
    ),
    test_case(
      "ordinary function head in debug condition produces InvalidFilter",
      `Quick,
      () => {
        let errs =
          parse_exp("let f = fun x -> x in debug f(1) in 2")
          |> statics
          |> errors;
        check(
          bool,
          "reports InvalidFilter",
          true,
          List.exists(
            ~f=
              ((_, ms)) =>
                List.exists(~f=equal_mark(Mark.InvalidFilter), ms),
            errs,
          ),
        );
      },
    ),
    filter_preserves_type(
      "unresolved filter preserves the body type",
      "debug 1 in true",
    ),
    filter_preserves_type("filter preserves Int", "debug hide(1) in 1 + 1"),
    filter_preserves_type(
      "filter preserves Bool",
      "debug eval($e) in true && false",
    ),
    filter_preserves_type(
      "nested filters preserve the body type",
      "debug hide(1) in debug stop(2) in 3",
    ),
  ],
);

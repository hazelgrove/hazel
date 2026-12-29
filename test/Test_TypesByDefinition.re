/* Independent tests prepared for #3609 on origin/finish/modules-solid.
   Covers long let/module chains, implicit quantification + recursive/sum
   freshening (567585287f), embedded_typ argument-site preservation
   (1b3ce8bdb4), and #3589 inferred-label / shadowing binding-site cases
   (d32cba1152, cc9c9ed122, 25fc869b32). Left out of test/haz3ltest.re until
   #3609 lands. */
open Alcotest;
open Language;
open Haz3lcore;
open Poly;

let settings = CoreSettings.on;
let ctx = Builtins.ctx_init(Some(Int));

let parse_seg_exn = (~root=Sort.Exp, src: string): Segment.t =>
  FastParse.of_text(~root, src)
  |> Option.value_or_thunk(~default=() => fail("failed to parse: " ++ src));

/* Enter through the text loader. Building the AST directly would
   miss stack overflows in conversion, completion and item assembly. */
let long = (~n=200, members) => {
  let lines = List.init(n, ~f=i => "let x" ++ Int.to_string(i) ++ " = true");
  let last = "x" ++ Int.to_string(n - 1);
  let src =
    members
      ? "module M = {\n"
        ++ String.concat(~sep=";\n", lines)
        ++ "\n} in M."
        ++ last
      : String.concat(~sep=" in\n", lines) ++ " in\n" ++ last;
  let seg = parse_seg_exn(~root=Exp, src);
  let z =
    Zipper.unzip(~direction=Left, seg)
    |> Zipper.remold_regrout(Left, ~root=Exp);
  let st =
    CachedStatics.init(
      ~settings,
      ~root=Exp,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      z,
    );
  let (whole, _) = Statics.mk(settings, ctx, st.term);
  check(int, "no errors", 0, List.length(st.error_ids));
  check(int, "all infos", Id.Map.length(whole), Id.Map.length(st.info_map));
  let info =
    Option.value_exn(
      Statics.Map.lookup_exp(Exp.rep_id(st.term), st.info_map),
    );
  check(
    bool,
    "body type",
    true,
    Typ.fast_equal(info.syn_ty, Typ.temp(Atom(Bool))),
  );
};

/* 567585287f: Type functions beside implicit quantification, recursive type
   freshening, and sum freshening preserve fresh-vs-cached statics agreement. */
let quantified = (src: string, ()) => {
  let z =
    Parser.to_zipper(~root=Exp, src)
    |> Option.value_or_thunk(~default=() => fail("failed to parse: " ++ src));
  let st =
    CachedStatics.init(
      ~settings,
      ~root=Exp,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      z,
    );
  let (whole, _) = Statics.mk(settings, ctx, st.term);
  check(
    int,
    "same info map size",
    Id.Map.length(whole),
    Id.Map.length(st.info_map),
  );
};

/* 1b3ce8bdb4: In T(Int) -> T(Int) where T(a) = a, each Int belongs to its
   own side of the arrow even after other types have been embedded. */
let argument_sites = () => {
  let id_typ = testable(Id.pp, Id.equal);
  let var = name => Typ.fresh(Var(TyVar.of_written(name)));
  let alias = (name, ty, c) =>
    Ctx.extend_alias(c, TyVar.of_written(name), Id.invalid, ty);
  let id =
    Typ.fresh(TypAbs(TPat.fresh(Var(TyVar.of_written("a"))), var("a")));
  let c = Ctx.empty |> alias("T", id);
  let many =
    Typ.temp(
      Prod(List.init(60, ~f=_ => Grammar.Unlabeled(Typ.fresh(Prod([]))))),
    );
  ignore(StaticsBase.embedded_typ(c, many));
  let sides = ty =>
    switch (Typ.term_of(ty)) {
    | Arrow(a, b) => [a, b]
    | _ => fail("expected an arrow")
    };
  let site = ty =>
    switch (Typ.term_of(ty)) {
    | TypParamAp(_, arg) => Typ.rep_id(Typ.strip_wrappers(arg))
    | _ => fail("expected an application of T")
    };
  List.iter(
    ["Int", "[Int]", "(a=Int)", "Int -> Int"],
    ~f=arg => {
      let source = Printf.sprintf("T(%s) -> T(%s)", arg, arg);
      let ty = Test_Statics_Prelude.parse_typ(source);
      let actual = StaticsBase.embedded_typ(c, ty);
      check(
        list(id_typ),
        source,
        List.map(sides(ty), ~f=site),
        List.map(sides(actual), ~f=Typ.rep_id),
      );
      check(
        bool,
        "as with fresh types",
        true,
        Poly.equal(Typ.normalize(c, ty), actual),
      );
    },
  );
};

/* d32cba1152, cc9c9ed122, 25fc869b32 (#3589): Inferred labels preserve which
   binding of N an occurrence refers to (including shadowed constructors/modules). */
let lifted_name = (~older=false, name: string, program: string) =>
  test_case(
    name,
    `Quick,
    () => {
      let seg = parse_seg_exn(~root=Exp, program);
      let (infos, _) = Statics.mk(settings, ctx, MakeTerm.go(seg).term);
      let tiles =
        EditingPrelude.find_tiles(t => Tile.has_label(t, ["N"]), seg);
      switch (tiles) {
      | [first, last, use] =>
        let binder = older ? first : last;
        let same_site = info =>
          check(
            bool,
            "every copy of the use points to the chosen N",
            true,
            Option.equal(
              Id.equal,
              Some(binder.id),
              Info.get_binding_site(info),
            ),
          );
        same_site(Option.value_exn(Id.Map.find(infos, use.id)));
        Id.Map.iteri(infos, ~f=(~key, ~data as info) =>
          switch ((info: Info.t)) {
          | InfoExp({ user_term: { term: Constructor("N", _), _ }, _ })
          | InfoPat({ user_term: { term: Constructor("N", _), _ }, _ })
              when !Id.equal(key, use.id) =>
            same_site(info)
          | _ => ()
          }
        );
      | _ => fail("expected three occurrences of N in: " ++ program)
      };
    },
  );

let tests = (
  "TypesByDefinition",
  [
    test_case("200 lets", `Quick, () => long(~n=200, false)),
    test_case("200 module members", `Quick, () => long(~n=200, true)),
    test_case("4000 lets", `Slow, () => long(~n=4000, false)),
    test_case("4000 module members", `Slow, () => long(~n=4000, true)),
    test_case(
      "type function beside implicit quantification",
      `Quick,
      quantified(
        "type T(a) = Either(a, _)(T(a)) in let h : a -> T = fun y -> 1 in let x : T(Int) = ? in x",
      ),
    ),
    test_case(
      "freshening a recursive type (567585287f)",
      `Quick,
      quantified(
        "type T(a) = T(a) in let h : a -> T = ? in let x : T = ? in x",
      ),
    ),
    test_case(
      "freshening in a sum (567585287f)",
      `Quick,
      quantified(
        "type T(a) = + A(a) + B(T(a)) in let h : a -> T = ? in let x : T = ? in x",
      ),
    ),
    test_case(
      "two equal type-app arguments keep their own ids (1b3ce8bdb4)",
      `Quick,
      argument_sites,
    ),
    lifted_name(
      ~older=true,
      "inferred pattern label preserves constructor chosen by T (d32cba1152)",
      "type T = +N in type S = +N in case (? : (a=T)) | N => 1 end",
    ),
    lifted_name(
      "pattern picks constructor after module (d32cba1152)",
      "module N = {} in type T = +N in case (? : (a=T)) | N => 1 end",
    ),
    lifted_name(
      "two inferred labels preserve shadowing module (cc9c9ed122 / 25fc869b32)",
      "type T = +N in module N = {} in let (a=(a=q)) = N in q",
    ),
    lifted_name(
      "three inferred labels preserve shadowing module (cc9c9ed122)",
      "type T = +N in module N = {} in (N : (a=(b=(c={}))))",
    ),
  ],
);

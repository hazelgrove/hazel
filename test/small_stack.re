/* A small stack chosen in test/dune. Long programs must not require
   another nested call for every line. */
open Alcotest;
open Haz3lcore;
open Language;
module F = IdTagged.FreshGrammar;
let lines = 3000;
let print = Printer.of_segment(~holes="?", ~refractors=[]);

let read = text =>
  switch (FastParse.parsed_of_text(~root=Exp, text)) {
  | Error(why) => fail("fast parse failed: " ++ why)
  | Ok({ segment, _ }) =>
    check(string, "exact text", text, print(segment));
    segment;
  };

let bindings = () => {
  let text = EditorWork.let_chain(lines);
  let seg = read(text);
  check(string, "layout", text, print(PrettySegment.prettify(seg)));
  let term = MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Exp).term;
  let ast =
    Grammar.map_exp_annotation(_ => false, term)
    |> MenhirParser.Conversion.Exp.of_core;
  let rec depth = (count, e: MenhirParser.AST.exp) =>
    switch (e) {
    | Let(_, _, body) => depth(count + 1, body)
    | _ => count
    };
  check(int, "every definition", lines, depth(0, ast));
};

let ctx = Builtins.ctx_init(Some(Int));
let check_type = (infos, e, ty, what) => {
  let info: Info.exp =
    Statics.Map.lookup_exp(Exp.rep_id(e), infos) |> Option.value_exn;
  check(Test_Statics_Prelude.testable_typ, what, ty, info.elab_syn_ty);
};

/* #3141. The last x needs both the earlier x and the intervening
   function. Its type must make it all the way back to the first let. */
let mixed = () => {
  let n = 4000;
  let x = i => "x" ++ Int.to_string(i / 3 * 3);
  let f = i => "f" ++ Int.to_string(i);
  let last = F.Exp.var(x(n - 1));
  let rec chain = (i, body) =>
    if (i < 0) {
      body;
    } else {
      let line =
        F.(
          switch (i mod 3) {
          | 0 =>
            let def =
              i == 0
                ? Exp.int(0)
                : Exp.ap(Forward, Exp.var(f(i - 1)), Exp.var(x(i - 1)));
            Exp.let_(Pat.var(x(i)), def, body);
          | 1 =>
            Exp.ty_alias(TPat.var("T" ++ Int.to_string(i)), Typ.int(), body)
          | _ =>
            Exp.let_(
              Pat.ap(Pat.var(f(i)), Pat.var("y")),
              Exp.bin_op(Int(Plus), Exp.var("y"), Exp.int(1)),
              body,
            )
          }
        );
      chain(i - 1, line);
    };
  let e = chain(n - 1, last);
  let (infos, _) = Statics.mk(CoreSettings.on, ctx, e);
  check_type(infos, last, F.Typ.int(), "the innermost variable");
  check_type(infos, e, F.Typ.int(), "the outermost binding");
};

let context = () => {
  let name = TyVar.of_written("T");
  let extend = (ctx, t) => Ctx.extend_alias(ctx, name, Typ.rep_id(t), t);
  let from = extend(Ctx.empty, F.Typ.bool());
  let onto = extend(Ctx.empty, F.Typ.bool());
  let newest = F.Typ.int();
  let extended =
    extend(
      List.fold(List.init(lines, ~f=_ => F.Typ.int()), ~init=from, ~f=extend),
      newest,
    );
  let shadows = ctx =>
    check(
      bool,
      "last declaration wins",
      true,
      Option.exists(
        Ctx.lookup_tvar_id(ctx, name),
        ~f=Id.equal(Typ.rep_id(newest)),
      ),
    );
  shadows(extended);
  let rebased = Ctx.retail(~from, ~onto, extended) |> Option.value_exn;
  shadows(rebased);
  check(
    bool,
    "replaces exactly the old suffix",
    true,
    phys_equal(List.drop(rebased.entries, lines + 1), onto.entries),
  );
};

let members = () => {
  let e =
    F.Exp.module_(
      List.init(lines, ~f=i => F.Mod.mod_let(F.Pat.var("x"), F.Exp.int(i))),
    );
  let st =
    CachedStatics.init_from_term(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      e,
    );
  check(int, "all members check", 0, List.length(st.error_ids));
  switch (st.elaborated.term) {
  | Module(items) => check(int, "member count", lines, List.length(items))
  | _ => fail("expected a module")
  };
};

let other_forms = () => {
  let name = i => "x" ++ Int.to_string(i);
  let program = ref(F.Exp.bool(false));
  for (i in lines - 1 downto 0) {
    let body = program^;
    program :=
      (
        switch (i mod 7) {
        | 0 =>
          F.Exp.let_(
            F.Pat.ap(F.Pat.var(name(i)), F.Pat.var("x")),
            F.Exp.var("x"),
            body,
          )
        | 1 =>
          F.Exp.ty_alias(
            F.TPat.var("T" ++ Int.to_string(i)),
            F.Typ.int(),
            body,
          )
        | 2 =>
          F.Exp.module_exp(
            F.MPat.var("M" ++ Int.to_string(i)),
            F.Exp.module_([]),
            body,
          )
        | 3 => F.Exp.theorem(F.Hyp.var(name(i)), F.Exp.bool(true), body)
        | 4 => F.Exp.use(F.Typ.int(), body)
        | 5 =>
          F.Exp.filter(
            Filter({
              pat: F.Exp.int(i),
              act: (Step, One),
            }),
            body,
          )
        | _ => F.Exp.seq(F.Exp.test(F.Exp.bool(true)), body)
        }
      );
  };
  program^;
};
let condition = () => {
  let program = other_forms();
  let valid = (what, e) => {
    let st =
      CachedStatics.init_from_term(
        ~settings=CoreSettings.on,
        ~is_dynamic_term=false,
        e,
      );
    check(int, what, 0, List.length(st.error_ids));
  };
  /* The free type names of the condition decide where the implicit type
     abstraction for the annotation belongs. */
  let identity = () => F.Exp.fn(F.Pat.var("x"), F.Exp.var("x"), None, None);
  let p =
    F.Pat.asc(
      F.Pat.var("f"),
      F.Typ.arrow(F.Typ.var("a"), F.Typ.var("a")),
    );
  valid(
    "a program in a condition",
    F.Exp.let_(p, F.Exp.if_(program, identity(), identity()), F.Exp.int(0)),
  );
  let ana = Typ.temp(Prod([Typ.labeled_entry("a", F.Typ.bool())]));
  let (info, _, _) =
    Statics.uexp_to_info_map(
      ~ana,
      ~ctx,
      ~ancestors=[],
      program,
      Id.Map.empty,
    );
  check(
    Test_Statics_Prelude.testable_typ,
    "the one labeled field",
    ana,
    info.elab_syn_ty,
  );
};

let display = ExpToSegment.Settings.of_core(~inline=false, CoreSettings.on);
let render = () => {
  let seg = ExpToSegment.exp_to_segment(~ctx,~settings=display,other_forms());
  let text=print(seg);
  check(bool,"the last expression is printed",true,String.is_substring(text,~substring="false"));
  check(bool,"the first binding is printed",true,String.is_substring(text,~substring="x0"));
};
let tests = (
  "Long programs",
  [
    test_case("display the first and last lines",`Slow,render),
    test_case(
      "check a program in a condition and at a labeled type",
      `Slow,
      condition,
    ),
    test_case("check 4000 mixed bindings", `Slow, mixed),
    test_case("index and rebase a context", `Quick, context),
    test_case("check all module members", `Slow, members),
    test_case("read and lay out 3000 bindings", `Slow, bindings),
    test_case("read a semicolon chain", `Slow, () =>
      ignore(
        read(String.concat(~sep="; ", List.init(lines, ~f=Int.to_string))),
      )
    ),
  ],
);

let () =
  Alcotest.run(
    "Small stack",
    [
      tests,
      Test_LongSegments.tests,
      ("Long prints", [Test_ExpToSegment.strip_long]),
    ],
  );

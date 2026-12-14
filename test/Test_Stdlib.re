open Alcotest;
open Haz3lcore;
open Language;
open Poly;

/* The shipped standard library, installed at startup
   (haz3ltest.re). */

let ctx = () => Builtins.ctx_init(Some(Operators.default_mode));

/* [src]'s value, checked against the library first */
let eval = (src: string): Exp.t => {
  let (map, elab) =
    Statics.mk(
      CoreSettings.on,
      ctx(),
      Test_Evaluator_Prelude.parse_exp(src),
    );
  check(
    int,
    "static errors in: " ++ src,
    0,
    List.length(Statics.Map.error_ids(map)),
  );
  Test_Evaluator_Prelude.evaluate(elab);
};

let same = (msg, src, expected) =>
  check(Test_Evaluator_Prelude.dhexp_typ, msg, eval(expected), eval(src));

let tests = (
  "Stdlib",
  [
    test_case(
      "modules are source, primitives come through them",
      `Quick,
      () => {
        same("List", "List.length(List.map([1, 2, 3], fun x -> x + 1))", "3");
        same("String, Int", {|String.length("abc") + Int.mod(7, 3)|}, "4");
        same("Option", "Option.map(Some(2), fun x -> x * 10)", "Some(20)");
      },
    ),
    /* the primitives are the library's: a program's mention is free,
       while the library's own source (ctx_base) reaches them */
    test_case(
      "a program can't name $prim",
      `Quick,
      () => {
        let errors = ctx => {
          let (map, _) =
            Statics.mk(
              CoreSettings.on,
              ctx,
              Test_Evaluator_Prelude.parse_exp(
                {|$prim.string_length("abcd")|},
              ),
            );
          List.length(Statics.Map.error_ids(map));
        };
        check(int, "a program", 1, errors(ctx()));
        check(
          int,
          "the library's source",
          0,
          errors(Builtins.ctx_base(Some(Operators.default_mode))),
        );
        /* nor run it: a program runs past its errors */
        let (_, elab) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_base(Some(Operators.default_mode)),
            Test_Evaluator_Prelude.parse_exp({|$prim.string_length("abcd")|}),
          );
        let run = scope =>
          Evaluator.evaluate(~env=Builtins.env_for(~scope, elab), elab)
          |> fst;
        check(
          bool,
          "a program's run: stuck",
          false,
          run(Edited) == eval("4"),
        );
        check(
          Test_Evaluator_Prelude.dhexp_typ,
          "a world's (the library's items): computed",
          eval("4"),
          run(Source),
        );
      },
    ),
    /* #2685: the OCaml-built list functions resolved each other at the
       call site */
    test_case("a program's own drop doesn't change List.slice", `Quick, () =>
      same(
        "slice",
        "let drop = fun (xs, n) -> xs in List.slice(1, 3, [10, 20, 30, 40])",
        "[20, 30]",
      )
    ),
    /* a module as a value (a sample of `List`, typed on the way to
       `List.map`) once shipped as the library's whole List, every message */
    test_case(
      "a library module shows and ships as its name",
      `Quick,
      () => {
        let env = Builtins.env_init();
        let list = Option.value_exn(Environment.lookup(env, "List"));
        check(
          bool,
          "named",
          true,
          Library.name_modules(list).term == Var("List"),
        );
        check(
          bool,
          "elided in a sample's environment",
          true,
          Sample.Env.elide(env, list) == Opaque,
        );
      },
    ),
    test_case(
      "a program evaluates only the definitions it mentions",
      `Quick,
      () => {
        /* afresh: nothing evaluated yet */
        StdlibBaked.install();
        let (_, elab) =
          Statics.mk(
            CoreSettings.on,
            ctx(),
            Test_Evaluator_Prelude.parse_exp("List.length([1, 2])"),
          );
        let env = Builtins.env_for(elab);
        let evaluated = x =>
          List.Assoc.mem(
            Builtins.library(Edited).modules^,
            x,
            ~equal=Poly.equal,
          );
        check(bool, "List", true, evaluated("List"));
        check(bool, "not Color", false, evaluated("Color"));
        check(
          bool,
          "Color not bound",
          true,
          Option.is_none(Environment.lookup(env, "Color")),
        );
      },
    ),
    /* the shipped library must be clean; an edit applies with its errors,
       as any program with errors runs */
    test_case(
      "a library with static errors: strict refuses, edits apply",
      `Quick,
      () => {
        let src = "module A = { let x = 1 + true };\nlet y = 2";
        check(
          bool,
          "strict: an error",
          true,
          Result.is_error(LibraryBake.of_text(~strict=true, src)),
        );
        switch (LibraryBake.of_text(~strict=false, src)) {
        | Error(msg) => fail("an edit with errors is refused: " ++ msg)
        | Ok((baked, errors, _)) =>
          check(int, "its errors, counted", 1, errors);
          Library.install_baked(baked);
          /* evaluates past the error, as a program's own would */
          same("y", "y + 1", "3");
          /* the shipped library again, for later tests */
          StdlibBaked.install();
        };
      },
    ),
    /* an edit applies in Scratch, Documentation and the World; Exercises,
       Tutorial and grading see the shipped library */
    test_case(
      "an edit is seen only where it applies",
      `Quick,
      () => {
        let errors = src => {
          let (map, _) =
            Statics.mk(
              CoreSettings.on,
              ctx(),
              Test_Evaluator_Prelude.parse_exp(src),
            );
          List.length(Statics.Map.error_ids(map));
        };
        switch (LibraryBake.of_text(~strict=false, "let y = 2;\nlet z = 3")) {
        | Error(msg) => fail(msg)
        | Ok((baked, _, _)) =>
          Fun.protect(
            ~finally=StdlibBaked.install,
            () => {
              Library.install_baked(~edit=true, baked);
              same("the edit", "y + z", "5");
              check(int, "no List in the edit", 1, errors("List.length"));
              Builtins.pinning(() => {
                same("shipped", "List.length([1, 2])", "2");
                check(int, "no y in the shipped one", 1, errors("y"));
              });
              let (_, elab) =
                Statics.mk(
                  CoreSettings.on,
                  Builtins.pinning(() => ctx()),
                  Test_Evaluator_Prelude.parse_exp("List.length([1, 2])"),
                );
              check(
                bool,
                "a worker request pinned to the shipped one",
                true,
                Option.is_some(
                  Environment.lookup(
                    Builtins.env_for(~scope=Shipped, elab),
                    "List",
                  ),
                ),
              );
              check(
                option(Test_Evaluator_Prelude.dhexp_typ),
                "grading",
                Some(eval("2")),
                Web.GradeExercise.evaluate_term(
                  Test_Evaluator_Prelude.parse_exp("List.length([1, 2])"),
                ),
              );
            },
          )
        };
      },
    ),
    /* the stepper closes its program over the library: `List.length`
       brings length, not the whole List */
    test_case(
      "the stepper starts from the member a program uses",
      `Quick,
      () => {
        let (_, elab) =
          Statics.mk(
            CoreSettings.on,
            ctx(),
            Test_Evaluator_Prelude.parse_exp("List.length([1, 2])"),
          );
        let start =
          Web.StepperView.Update.calculate(
            ~settings=Util.Calc.NewValue(CoreSettings.on),
            ~ctx=Util.Calc.NewValue(Web.ProbeSteps.ctx(elab)),
            Util.Calc.NewValue(elab),
            Web.StepperView.Model.init,
          ).
            cached_elab_subst
          |> Util.Calc.get_saved(elab);
        let size = (e: Exp.t) => String.length(Exp.show(e));
        /* 1.4 KB in, 16 KB out; the whole List was 5 MB */
        check(
          bool,
          "a few times the program",
          true,
          size(start) < 20 * size(elab),
        );
      },
    ),
    /* any number of top-level names bakes */
    test_case(
      "a library of one name, or none",
      `Quick,
      () => {
        List.iter(["let a = 1", "module A = { let x = 1 }"], ~f=src =>
          check(
            option(string),
            "bakes: " ++ src,
            None,
            switch (LibraryBake.of_text(~strict=true, src)) {
            | Ok(_) => None
            | Error(msg) => Some(msg)
            },
          )
        );
        check(
          bool,
          "none bakes",
          true,
          Result.is_ok(LibraryBake.of_items(~strict=true, [])),
        );
        switch (LibraryBake.of_text(~strict=true, "let a = 1")) {
        | Ok((baked, _, _)) =>
          Library.install_baked(~edit=true, baked);
          same("a", "a + 1", "2");
          StdlibBaked.install();
        | Error(msg) => fail(msg)
        };
      },
    ),
    /* an edit that can't be baked says why at the program crumb */
    test_case(
      "an unbakeable edit is refused, with its reason",
      `Quick,
      () => {
        module L = Web.LibraryDoc;
        let apply = src =>
          L.apply_segment(src, CorpusUtil.seg_of(~root=Mod, src));
        Fun.protect(
          ~finally=
            () => {
              L.refused := None;
              Web.HazelDB.kv_remove(L.key);
              StdlibBaked.install();
            },
          () => {
            check(
              bool,
              "refused",
              true,
              Result.is_error(apply("let (a, b) = (1, 2);\nlet c = 3")),
            );
            check(bool, "the reason kept", true, Option.is_some(L.refused^));
            check(
              bool,
              "applied",
              true,
              Result.is_ok(apply("let a = 1;\nlet c = 3")),
            );
            check(option(string), "and cleared", None, L.refused^);
          },
        );
      },
    ),
    /* a primitive's value prints as the member a program names it by */
    test_case(
      "a primitive shows as its library name",
      `Quick,
      () => {
        let shown = src =>
          eval(src)
          |> ExpToSegment.exp_to_segment(
               ~settings=
                 ExpToSegment.Settings.of_core(
                   ~inline=true,
                   CoreSettings.off,
                 ),
             )
          |> Printer.of_segment(~holes="?");
        check(
          string,
          "String.length",
          "String.length",
          shown("String.length"),
        );
        check(
          string,
          "through a module value",
          "String.length",
          shown("let m = String in m.length"),
        );
      },
    ),
    /* the app's build knows its blob: a served one from another build
       (a cached copy) would be misread, so it is refused */
    test_case(
      "a served blob from another build is refused",
      `Quick,
      () => {
        let install = (b64: string) => {
          StdlibServed.failure := None;
          StdlibServed.install(Js_of_ocaml.Js.string(b64));
          StdlibServed.failure^;
        };
        check(
          option(string),
          "this build's",
          None,
          install(StdlibBaked.blob),
        );
        /* base64 of "another" */
        check(
          bool,
          "another's",
          true,
          Option.is_some(install("YW5vdGhlcg==")),
        );
        StdlibServed.failure := None;
        StdlibBaked.install();
      },
    ),
    /* a kept edit is a whole library: over a newer shipped one it would
       hide what changed, so it is dropped */
    test_case(
      "a kept edit applies only over the library it was made over",
      `Quick,
      () => {
        module L = Web.LibraryDoc;
        let saved = (
          L.shipped^,
          L.source^,
          L.running_parse^,
          L.installed^,
          L.parsed^,
          L.last_statics^,
        );
        let kept = () => Option.is_some(Web.HazelDB.kv_get(L.key));
        /* a session's start, shipping [text] */
        let boot = text => {
          L.installed := None;
          L.parsed := None;
          L.last_statics := None;
          L.ship(Some(text));
        };
        Fun.protect(
          ~finally=
            () => {
              let (sh, so, rp, i, p, ls) = saved;
              L.shipped := sh;
              L.source := so;
              L.running_parse := rp;
              L.installed := i;
              L.parsed := p;
              L.last_statics := ls;
              Web.HazelDB.kv_remove(L.key);
              StdlibBaked.install();
            },
          () => {
            boot("let a = 1;\nlet b = 2");
            switch (L.apply("let a = 2;\nlet b = 2")) {
            | Ok(changed) => check(bool, "applied", true, changed)
            | Error(msg) => fail(msg)
            };
            check(bool, "kept", true, kept());
            /* the next session, same library: the edit applies */
            boot("let a = 1;\nlet b = 2");
            L.restore();
            check(string, "applied", "let a = 2;\nlet b = 2", L.source^);
            same("a", "a", "2");
            /* the shipped source didn't load: nothing to check it against */
            L.ship(None);
            L.restore();
            check(
              bool,
              "kept while the shipped source is unknown",
              true,
              kept(),
            );
            /* a newer library */
            boot("let a = 1;\nlet b = 3");
            L.restore();
            check(bool, "dropped", false, kept());
            check(
              string,
              "the shipped one",
              "let a = 1;\nlet b = 3",
              L.source^,
            );
            /* kept before edits recorded their library */
            Web.HazelDB.kv_save(L.key, "let a = 2;\nlet b = 2");
            L.restore();
            check(bool, "an unrecorded one, dropped", false, kept());
          },
        );
      },
    ),
    /* an edit applies as statics reads it: an open form in one member
       (`let q = (1 + 2`) closes on its line, so the members after it are
       still the library's, and their names still run */
    test_case(
      "an edit with an open form keeps the members after it",
      `Quick,
      () => {
        let src = "module A = {\n  let q = (1 + 2\n  let y = 3\n};\nlet z = 4";
        switch (
          Web.LibraryDoc.apply_segment(
            src,
            CorpusUtil.seg_of(~root=Mod, src),
          )
        ) {
        | Error(msg) => fail("the edit is refused: " ++ msg)
        | Ok(_) =>
          same("A.y", "A.y + z", "7");
          StdlibBaked.install();
        };
      },
    ),
    /* library code that keeps its editor's ids is probed like the
       program's own; the samples come from the program's calls */
    test_case(
      "a probe in the library samples the program's calls",
      `Quick,
      () => {
        let src = "module L = {\n  let length = fun xs -> case xs | [] => 0 | _ :: xs => 1 + length(xs) end\n};\nlet y = 1";
        let items =
          switch (
            MakeTerm.Incr.term_of_mod(CorpusUtil.seg_of(~root=Mod, src)).term
          ) {
          | Module(items) => items
          | _ => fail("not module items")
          };
        /* the recursive call, `length(xs)`, by its editor id */
        let call = ref(None);
        let _ =
          Exp.map_term(
            ~f_exp=
              (cont, e: Exp.t) => {
                switch (e.term) {
                | Ap(_, {term: Var("length"), _}, _) =>
                  call := Some(Exp.rep_id(e))
                | _ => ()
                };
                cont(e);
              },
            Exp.fresh(Module(items)),
          );
        let call = Option.value_exn(call^);
        switch (LibraryBake.of_items(~strict=true, items)) {
        | Error(msg) => fail(msg)
        | Ok({baked, _}) =>
          Library.install_baked(baked);
          let (_, elab) =
            Statics.mk(
              CoreSettings.on,
              ctx(),
              Test_Evaluator_Prelude.parse_exp("L.length([1, 2, 3])"),
            );
          let (_, state) =
            Evaluator.evaluate(
              ~eval_info=
                EvalInfo.of_targets(
                  Id.Map.singleton(call, Sample.empty_capture_spec),
                ),
              ~env=Builtins.env_for(elab),
              elab,
            );
          let samples =
            Option.value(~default=[], Id.Map.find_opt(call, state.probes));
          check(int, "one per recursive call", 3, List.length(samples));
          StdlibBaked.install();
        };
      },
    ),
    /* examples and tests sit in the library like any program's: checked,
       no export, never run in a slide */
    test_case(
      "the library may hold examples and tests",
      `Quick,
      () => {
        let bake = (~strict, src) =>
          switch (LibraryBake.of_text(~strict, src)) {
          | Ok((baked, errors, _)) => (baked, errors)
          | Error(msg) => fail(msg)
          };
        let (baked, errors) =
          bake(
            ~strict=true,
            "module A = { let x = 1 };\nA.x + 1;\ntest A.x == 1 end;\nlet y = 2",
          );
        check(int, "no errors", 0, errors);
        check(
          list(string),
          "definitions only",
          ["A", "y"],
          Array.to_list(
            Array.map(~f=(d: Library.def) => d.name, baked.defs),
          ),
        );
        let (_, errors) =
          bake(
            ~strict=false,
            "module A = { let x = 1 };\n1 + true;\nlet y = 2",
          );
        check(int, "an example's error counts", 1, errors);
      },
    ),
    test_case(
      "a new starting context re-analyzes every item",
      `Quick,
      () => {
        let term =
          MakeTerm.Incr.term_of(
            CorpusUtil.seg_of("let a = 1 in\nlet b = a + 1 in\nb"),
          );
        let settings = CoreSettings.on;
        let first = DefStatics.calc(~settings, ~ctx_in=ctx(), term);
        let _ = DefStatics.calc(~settings, ~ctx_in=ctx(), ~prev=first, term);
        check(int, "same context: nothing", 0, DefStatics.last_analyzed^);
        let _ =
          DefStatics.calc(
            ~settings,
            ~ctx_in=Builtins.ctx_base(Some(Operators.default_mode)),
            ~prev=first,
            term,
          );
        check(bool, "new context: all", true, DefStatics.last_analyzed^ > 0);
      },
    ),
  ],
);

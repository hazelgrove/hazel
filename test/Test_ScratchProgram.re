open Alcotest;
open Haz3lcore;
open Language;
open Test_Evaluator_Prelude;
module Laws = Test_Evaluator_ModuleLaws;
let root = ScratchProgram.root;
let load = text => PersistentZipper.from_backup_text(text, ~root);
let typed = text => Parser.to_zipper(~root, text) |> Option.value_exn;
let act = (z, a) =>
  switch (
    Perform.go(
      ~settings=CoreSettings.on,
      ~statics=CachedStatics.empty,
      ~syntax=CachedSyntax.init(~root, z),
      ~root,
      a,
      {
        zipper: z,
        col_target: None,
      },
    )
  ) {
  | Ok(z) => z
  | Error(e) => fail(Action.Failure.show(e))
  };
let observe = (~errors, term, own) => {
  let probes = {
    all: false,
    own,
  };
  let (map, elab) = statics_with_probes(~check_entries=false, probes, term);
  let eval_info = eval_info_with_probes(probes, term, map);
  let (_, state) =
    Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab);
  let values =
    List.map(
      own,
      ~f=id => {
        let info = Statics.Map.lookup_exp(id, map) |> Option.value_exn;
        let ty =
          Typ.normalize(info.ctx, info.elab_syn_ty) |> Typ.all_ids_temp;
        let samples =
          Id.Map.find(state.probes, id) |> Option.value(~default=[]);
        (
          ty,
          List.map(samples, ~f=(s: Sample.t) =>
            printed_with_ascriptions(s.value)
          ),
        );
      },
    );
  let tests =
    TestMap.to_list(state.tests)
    |> List.map(~f=((_, rs)) => TestStatus.show(TestMap.joint_status(rs)));
  (errors(map), tests, values);
};
let run = z => {
  let term = MakeTerm.from_zip_for_sem(z, ~root).term;
  observe(
    ~errors=ErrorPrint.all,
    term,
    ScratchProgram.result_probes(~root, term),
  );
};
[@deriving sexp]
type observations = (
  list((int, int, string)),
  list(string),
  list((string, list(string))),
);
let snapshot = (z, term, own) => {
  let measured =
    Measured.of_segment(
      Zipper.unselect_and_zip(z),
      Id.Map.empty,
      Id.Map.empty,
    );
  let errors =
    ErrorPrint.all_with((info, message) => {
      /* A GUI projects a complete expression onto one piece. In that
         case the nearest visible ancestor locates the diagnostic. */
      let pos =
        List.find_map(
          [Info.id_of(info), ...Info.all_ancestors_of(info)], ~f=id =>
          Measured.find_opt_by_id(id, measured)
        )
        |> Option.value_exn;
      (pos.origin.row + 1, pos.origin.col + 1, message);
    });
  let (messages, tests, values) = observe(~errors, term, own);
  let ctx = Builtins.ctx_init(Some(Int));
  sexp_of_observations((
    List.sort(messages, ~compare=Poly.compare),
    tests,
    List.map(values, ~f=((ty, vs)) =>
      (ErrorPrint.Print.typ(~ctx, ty), vs)
    ),
  ))
  |> Sexplib.Sexp.to_string_hum
  |> Util.StringUtil.trim_trailing_whitespace;
};
let reference = () => {
  let dir =
    List.find_exn(
      ["hazel-programs/docs/reference", "../hazel-programs/docs/reference"],
      ~f=Stdlib.Sys.file_exists,
    );
  let golden =
    List.find_exn(
      ["test/goldens/reference", "goldens/reference"],
      ~f=Stdlib.Sys.file_exists,
    );
  ParsedCorpus.find_hz(dir)
  |> List.iter(~f=path => {
       let name = Filename.basename(path);
       let text = In_channel.read_all(path);
       let z = load(text);
       check(
         string,
         name,
         Util.StringUtil.strip_final_newline(text),
         MarkerParse.to_text(z),
       );
       check(
         string,
         name ++ " indentation",
         MarkerParse.to_text(z),
         MarkerParse.to_text(act(z, Format(Indent))),
       );
       let expected =
         In_channel.read_all(Filename.concat(golden, name ++ ".sexp"));
       let term = MakeTerm.from_zip_for_sem(z, ~root).term;
       check(
         string,
         name,
         expected,
         snapshot(z, term, ScratchProgram.result_probes(~root, term)) ++ "\n",
       );
     });
};
let programs = {
  open QCheck.Gen;
  let* (defs, scope) = Laws.gen_items(~depth=0, []);
  let* (leaf, _) = Laws.gen_use(scope);
  let* test = oneof_list(["true", "false", "1"]);
  let+ result = oneof_list([leaf, "z + 2", "(let n = 2 in n + z)"]);
  let prefix = "let z = 7; let g = string_length; " ++ defs;
  let body = "test " ++ test ++ " end; " ++ result;
  (
    prefix ++ "; " ++ body,
    String.substr_replace_all(prefix, ~pattern="; ", ~with_=" in ")
    ++ " in "
    ++ body,
  );
};
let agrees = ((slide, expression)) => {
  let (ty, errors, tests, _, v) = Laws.observations(expression);
  let (errors', tests', values) = run(load(slide));
  check(list(string), slide, errors, errors');
  check(list(string), "test results", tests, tests');
  check(
    list(
      pair(
        testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal),
        list(string),
      ),
    ),
    "expression probes",
    [(ty, [v])],
    values,
  );
  true;
};
let fast = text =>
  switch (FastParse.parsed_of_text(~root, text)) {
  | Error(why) => fail(text ++ ": " ++ why)
  | Ok({ segment, _ }) =>
    check(string, text, text, Printer.of_segment(~holes="", segment));
    true;
  };
let reached = {
  open QCheck.Gen;
  let* n = int_range(1, 4);
  let* wrappers =
    list_size(
      return(n),
      oneof_list([
        "type T = Int in ",
        "use Float in ",
        "type T = Int in use Float in ",
        "",
      ]),
    );
  let+ leaf = oneof_list(["1 + 2", "let x = 1 in x", "(fun x -> x)(3)"]);
  List.map(wrappers, ~f=prefix => prefix ++ leaf);
};
/* Compare jumps with ordinary key movement, including the actual
   surrounding tree, inner caret and selection direction. */
let navigation = ((program, _)) => {
  let text = String.substr_replace_all(program, ~pattern="; ", ~with_=";\n");
  let first = load(text);
  let measured = CachedSyntax.init(~root, first).measured;
  let same = (name, a, b) => check(bool, name, true, Zipper.equal(a, b));
  let walk = (d, z) => Zipper.do_to_extreme(Move.local(ByToken, d), z);
  let last = walk(Right, first);
  same("start", walk(Left, last), Move.to_start(last));
  same("end", last, Move.to_end(first));
  same("all", Select.to_end(first), Select.all(first));
  let row = Measured.total_rows(measured) / 2;
  List.iter(
    [first, last],
    ~f=z => {
      let goal: Util.Point.t = {
        row,
        col: 3,
      };
      let slow =
        Zipper.do_towards_point(~measured, Move.local(ByChar), goal, z)
        |> Option.value(~default=z);
      same(
        "click",
        slow,
        Move.to_point(~measured, ~goal, z) |> Option.value_exn,
      );
    },
  );
  true;
};
let tests = (
  "ScratchProgram",
  QuickAndSlow.law(
    ~quick=2,
    ~count=100,
    "A slide agrees with in",
    QCheck.make(~print=fst, programs),
    agrees,
  )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=50,
      "Typing and loading a slide give the same term",
      QCheck.make(~print=fst, programs),
      ((text, _)) => {
        let term = z => MakeTerm.from_zip_for_sem(z, ~root).term;
        Exp.fast_equal(term(typed(text)), term(load(text)));
      },
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=50,
      "Slide navigation agrees with walking",
      QCheck.make(~print=fst, programs),
      navigation,
    )
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      "Each reached expression has a sample",
      QCheck.make(~print=String.concat(~sep="; "), reached),
      items => {
        let (_, _, values) = run(load(String.concat(~sep="; ", items)));
        List.length(items) == List.length(values)
        && List.for_all(values, ~f=((_, samples)) =>
             !List.is_empty(samples)
           );
      },
    )
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      "A final separator stays on the fast path",
      QCheck.make(~print=fst, programs),
      ((text, _)) =>
      fast(text ++ ";")
    )
  @ [
    test_case(
      "Empty and unfinished slides load without replaying keys", `Quick, () =>
      List.iter(
        [
          "",
          "# empty #",
          "let x = 1; # next #",
          "let z = ; let y = 2;",
          "let z = ; 3",
        ],
        ~f=text =>
        ignore(fast(text))
      )
    ),
  ]
  @ [
    test_case(
      "Reference slides keep their errors, tests and expression values",
      `Slow,
      reference,
    ),
    test_case(
      "Typing, saving and loading preserve each expression result",
      `Quick,
      () => {
        let text = "let x = 1; let y = x + 1; test y == 2 end; y; x + y";
        let z = typed(text);
        let persisted = PersistentZipper.persist(z);
        List.iter(
          [z, PersistentZipper.unpersist(persisted, ~root), load(text)],
          ~f=z => {
            let (errors, tests, values) = run(z);
            check(list(string), "errors", [], errors);
            check(int, "one test", 1, List.length(tests));
            check(
              list(list(string)),
              "values",
              [["2"], ["3"]],
              List.map(values, ~f=snd),
            );
          },
        );
      },
    ),
    test_case(
      "Structural edits retain the slide root",
      `Quick,
      () => {
        let z = load("let x = 1; let y = x + 1; y");
        let syntax = CachedSyntax.init(~root, z);
        let updated =
          switch (
            CompositionGo.Public.go(
              ~syntax,
              ~z,
              ~a=Update(Definition, "x", "2"),
            )
          ) {
          | Ok(z) => z
          | Error(e) => fail(Action.Failure.show(e))
          };
        let (errors, _, values) = run(updated);
        check(list(string), "errors", [], errors);
        check(
          list(list(string)),
          "updated use",
          [["3"]],
          List.map(values, ~f=snd),
        );
      },
    ),
    test_case(
      "A manual probe leaves the next result on the same line",
      `Quick,
      () => {
        let z = load("^^probe(1); 2");
        let syntax = CachedSyntax.init(~root, z);
        let z =
          ProbePerform.add_ids_from_multi_term(
            ~syntax,
            ~info_map=Id.Map.empty,
            z,
          );
        check(int, "one manual probe", 1, List.length(z.refractors.manuals));
        check(
          int,
          "one other result",
          1,
          Id.Map.length(z.refractors.multis.ephemerals),
        );
      },
    ),
    test_case(
      "Typing and formatting keep items flush",
      `Quick,
      () => {
        let text = "let x = 1;\nlet y = 2;\nx + y";
        let z =
          List.fold(
            Test_Editing.string_to_ltr_actions(text),
            ~init=Zipper.init(),
            ~f=act,
          );
        List.iter(
          [z, act(z, Format(Indent)), act(z, Format(Pretty))], ~f=z =>
          check(string, "flush", text, MarkerParse.to_text(z))
        );
      },
    ),
    test_case("Only completed modules hide the result bar", `Quick, () => {
      List.iter(
        [
          ("let x = 1; x", true),
          ("let ; let y = 2; y", false),
          ("theorem _ = true; let y = 2; y", false),
          ("let Some(x) = None; 3", false),
          ("let (a, 1) = (1, 2); 3", false),
        ],
        ~f=((text, expected)) => {
          let term = MakeTerm.from_zip_for_sem(load(text), ~root).term;
          let (_, elab) =
            statics_with_probes(
              ~check_entries=false,
              {
                all: false,
                own: [],
              },
              term,
            );
          let result = evaluate(elab);
          check(
            bool,
            text,
            expected,
            ScratchProgram.shown_inline(~inline_results=true, result),
          );
        },
      )
    }),
    test_case(
      "Manual probes and slide results sample erased bindings at their body",
      `Quick,
      () =>
      List.iter(
        [
          ("type T = Int in let x : T = 1 in x", "1"),
          ("use Float in 1 + 2", "3.0"),
        ],
        ~f=((text, value)) =>
        List.iter(
          [typed(text), load(text)],
          ~f=z => {
            let (_, _, values) = run(z);
            check(
              list(list(string)),
              text,
              [[value]],
              List.map(values, ~f=snd),
            );
            let term = MakeTerm.from_zip_for_sem(z, ~root).term;
            let (map, _) =
              statics_with_probes(
                ~check_entries=false,
                {
                  all: false,
                  own: [],
                },
                term,
              );
            switch (term.term) {
            | Module([{ term: ModExp(e), _ }]) =>
              check(
                bool,
                "same manual target",
                true,
                List.equal(
                  Id.equal,
                  ScratchProgram.result_probes(~root, term),
                  ProbeTargets.target_subterm_ids(Exp.rep_id(e), map),
                ),
              )
            | _ => fail(text)
            };
          },
        )
      )
    ),
    test_case("One expression is a slide", `Quick, () =>
      List.iter(
        ["1 + 2", "(fun x -> x)(3)", "let x = 1 in x + 2"],
        ~f=text => {
          let (errors, _, values) = run(typed(text));
          check(list(string), text, [], errors);
          check(
            list(list(string)),
            text,
            [["3"]],
            List.map(values, ~f=snd),
          );
        },
      )
    ),
  ],
);

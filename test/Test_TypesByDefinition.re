open Util;
open Language;
open Haz3lcore;
open Alcotest;

module Edit = Test_ItemCompletionLaw;
module Eval = Test_Evaluator_Prelude;
let settings = CoreSettings.on;

let step = (~root, previous, z) => {
  Edit.after_key(~root, z);
  let current =
    CachedStatics.init(
      ~previous,
      ~settings,
      ~root,
      ~stitch=Fn.id,
      ~is_dynamic_term=false,
      z,
    );
  ignore(WholeCheck.check(current));
  current;
};

let term_step = (~probes=Eval.no_probes, previous, term) => {
  let current =
    CachedStatics.init_from_term(
      ~previous,
      ~settings={
        ...settings,
        probe_all: probes.all,
      },
      ~probe_ids=Eval.probe_ids(probes),
      ~is_dynamic_term=false,
      term,
    );
  ignore(WholeCheck.check(current));
  current;
};

let evaluate = (~prev=?, st: CachedStatics.t) =>
  Evaluator.evaluate(
    ~prev?,
    ~env=Builtins.env_init,
    ~eval_info=
      EvalInfo.of_info_map(
        ~probe_all=st.probe_all,
        ~targets=st.targets,
        st.info_map,
      ),
    st.elaborated,
  );

/* The edited value, tests and probe samples agree with a fresh run. */
let check_change = (before, after) => {
  let (old, seed) = evaluate(before);
  let (value, state) as warmed = evaluate(~prev=seed.incr_eval, after);
  let (_, fresh) as scratch = evaluate(after);
  let ids = Eval.written_ids(after.term);
  let run = Test_Evaluator_Properties.run_of(ids);
  switch (SameResults.difference(~scratch=run(scratch), run(warmed))) {
  | Some(d) => fail(d.what ++ " " ++ d.detail)
  | None => ()
  };
  Eval.check_same_samples(
    "captures",
    ids,
    EvaluatorState.get_probes(fresh),
    EvaluatorState.get_probes(state),
  );
  check(
    bool,
    "the literal reached the result",
    false,
    Alcotest.equal(Eval.dhexp_typ, old, value),
  );
};

let token = (~keep_id, needle, repl, term: Exp.t) => {
  let changed = ref(false);
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    | Atom(Int(i))
        when ! changed^ && String.equal(Bigint.to_string(i), needle) =>
      changed := true;
      let term: Exp.term = Atom(Int(Bigint.of_string(repl)));
      keep_id
        ? {
          ...e,
          term,
        }
        : Exp.fresh(term);
    | _ => continue(e)
    };
  let after = Exp.map_term(~f_exp, term);
  check(bool, "edited the literal", true, changed^);
  after;
};

let script = (src, edits, ()) => {
  let run =
    term_step(
      ~probes={
        all: true,
        own: [],
      },
    );
  let first = run(CachedStatics.empty, Programs.parse(src));
  ignore(
    List.fold(
      edits,
      ~init=first,
      ~f=(before, (edit, assertion)) => {
        let after = run(before, edit(before.term));
        assertion(before, after);
        after;
      },
    ),
  );
};
let changes_value = edit => (edit, check_change);
/* a literal edit keeps its id, as typing into a token does: seeded
   evaluation must see the new value through unchanged ids */
let literal_edits = {
  let row = (name, src) =>
    test_case(
      name,
      `Quick,
      script(src, [token(~keep_id=true, "1", "5") |> changes_value]),
    );
  [
    row("a top-level literal", "let a = 1 in\nlet b = a + 10 in\nb"),
    row(
      "a module member's literal",
      "module M = {\nlet a = 1;\nlet b = a + 10\n} in\nM.b",
    ),
    row(
      "a let-bound module literal's",
      "let m = {\nlet a = 1;\nlet b = a + 10\n} in\nm.b",
    ),
    row(
      "a literal upstream of a member",
      "let k = 1 in\nmodule M = {\nlet b = k + 10\n} in\nM.b",
    ),
  ];
};
let chain_src = "let a = 1 in\nlet b = a + 1 in\ntype T = Int in\nlet c : T = b in\nc";
let e_src = "module M = {\n  let a = 1;\n  let b = a + 1;\n  type T = Int;\n  let c : T = b\n} in\nlet a = 5 in\nlet d : M.T = M.a + a in\nd";
let m_src = "module M = {\n  let a = 1;\n  let b = a + 1;\n  type T = Int;\n  let c : T = b\n};\nlet a = 5;\nlet d : M.T = M.a + a;\nd";
/* a member that is a let chain, at a Mod root */
let mx_src = "let x = 1;\nlet y = x + 1;\nlet a = y in let b = a + 2 in b + x";
let statics = (~root, z) => {
  let term = Edit.completed_term(~root, z);
  let first = term_step(CachedStatics.empty, term);
  let editor = term_step(first, term);
  let (info_map, elaborated) = WholeCheck.check(editor);
  (
    editor,
    {
      ...editor,
      info_map,
      elaborated,
    },
  );
};
/* The ordinary editor always reads an expression. For a bare module
   use the module reading and its term ranges, as for the completion law. */
let perform = (~root, ~statics: CachedStatics.t, z, a) => {
  let syntax = CachedSyntax.init(z);
  let MakeTerm.{ term_data, terms, _ } = Edit.completed_read(~root, z);
  /* Its synthetic braces cover exactly the visible member list. */
  let term_data =
    if (Sort.equal(root, Mod)) {
      let seg = MakeTerm.semantic_source(z);
      let data =
        TermData.mk(
          List.hd_exn(seg),
          Mod,
          Segment.skel(~sort=Mod, seg),
          seg,
        );
      List.fold(IdTagged.ids(statics.term), ~init=term_data, ~f=(m, key) =>
        Id.Map.set(m, ~key, ~data)
      );
    } else {
      term_data;
    };
  Test_Editing.perform_one(
    ~syntax={
      ...syntax,
      term_data,
      terms,
    },
    ~settings,
    ~root,
    ~statics,
    a,
    z,
  )
  |> Result.ok;
};
let at = (~root, ~statics, src, needle, z) => {
  let start = String.substr_index_exn(src, ~pattern=needle);
  let lines = String.split(String.prefix(src, start), ~on='\n');
  let point =
    Point.mk(
      ~row=List.length(lines) - 1,
      ~col=String.length(List.last_exn(lines)),
    );
  perform(~root, ~statics, z, Move(Point(point, None)));
};
let grow = (~root, ~statics, ~n, src, needle, z) => {
  let rec go = (n, z) =>
    n == 0
      ? Some(z)
      : Option.bind(
          perform(~root, ~statics, z, Select(Term(Current))),
          ~f=go(n - 1),
        );
  switch (Option.bind(at(~root, ~statics, src, needle, z), ~f=go(n))) {
  | None => "Cant_select"
  | Some(z) =>
    Printer.of_segment(~holes="?", ~refractors=[], z.selection.content)
    |> String.split(~on='\n')
    |> List.map(~f=String.strip)
    |> String.concat(~sep=" ⏎ ")
  };
};

let cmd_d = (~root, src, needle, expect: list(string), ()) => {
  let z = Edit.loaded(~root, src);
  let (editor, whole) = statics(~root, z);
  List.iteri(
    ~f=
      (i, want) =>
        List.iter(
          ~f=
            ((what, statics)) =>
              check(
                string,
                Printf.sprintf("Cmd+D x%d (%s)", i + 1, what),
                want,
                grow(~root, ~statics, ~n=i + 1, src, needle, z),
              ),
          [("editor", editor), ("whole", whole)],
        ),
    expect,
  );
};

let cmd_d_tests = [
  test_case(
    "Cmd+D in a let chain, Exp root",
    `Quick,
    cmd_d(
      ~root=Exp,
      chain_src,
      "a + 1",
      [
        "a",
        "a + 1",
        "let b = a + 1 in",
        "let b = a + 1 in ⏎ type T = Int in ⏎ let c : T = b in ⏎ c",
        "let a = 1 in ⏎ let b = a + 1 in ⏎ type T = Int in ⏎ let c : T = b in ⏎ c",
        "Cant_select",
      ],
    ),
  ),
  test_case(
    "Cmd+D in a let chain after a module, Exp root",
    `Quick,
    cmd_d(
      ~root=Exp,
      e_src,
      "M.a",
      [
        "M",
        "M.a",
        "M.a + a",
        "let d : M.T = M.a + a in",
        "let d : M.T = M.a + a in ⏎ d",
        "let a = 5 in ⏎ let d : M.T = M.a + a in ⏎ d",
        "module M = { ⏎ let a = 1; ⏎ let b = a + 1; ⏎ type T = Int; ⏎ let c : T = b ⏎ } in ⏎ let a = 5 in ⏎ let d : M.T = M.a + a in ⏎ d",
        "Cant_select",
      ],
    ),
  ),
  test_case(
    "Cmd+D in a let chain, Mod root",
    `Quick,
    cmd_d(
      ~root=Mod,
      mx_src,
      "a + 2",
      [
        "a",
        "a + 2",
        "let b = a + 2 in",
        "let b = a + 2 in b + x",
        "let a = y in let b = a + 2 in b + x",
        "let x = 1; ⏎ let y = x + 1; ⏎ let a = y in let b = a + 2 in b + x",
        "Cant_select",
      ],
    ),
  ),
  /* a member grows to its module, not to the members after it */
  test_case(
    "Cmd+D from a member, Mod root",
    `Quick,
    cmd_d(
      ~root=Mod,
      m_src,
      "a + 1",
      [
        "a",
        "a + 1",
        "let b = a + 1",
        "{ ⏎ let a = 1; ⏎ let b = a + 1; ⏎ type T = Int; ⏎ let c : T = b ⏎ }",
        "module M = { ⏎ let a = 1; ⏎ let b = a + 1; ⏎ type T = Int; ⏎ let c : T = b ⏎ }",
        "module M = { ⏎ let a = 1; ⏎ let b = a + 1; ⏎ type T = Int; ⏎ let c : T = b ⏎ }; ⏎ let a = 5; ⏎ let d : M.T = M.a + a; ⏎ d",
        "Cant_select",
      ],
    ),
  ),
];
/* Each attempted key, including refusals, agrees with a full read and check. */
let keys_agree = (~root, z, actions) => {
  let next = ((z, previous), action) => {
    let z = Edit.perform(~root, z, action);
    (z, step(~root, previous, z));
  };
  ignore(
    List.fold(
      actions,
      ~init=(z, step(~root, CachedStatics.empty, z)),
      ~f=next,
    ),
  );
  true;
};

let completed = {
  let shrink = ((s, t, keys), yield) =>
    QCheck.Shrink.list(keys, xs => yield((s, t, xs)));
  let draws = size =>
    QCheck.make(
      ~print=Edit.show_edit,
      ~shrink,
      Test_TypingOrder.gen_actions(~size),
    );
  QuickAndSlow.law(
    ~quick=1,
    ~count=60,
    ~slow_cases=draws(5),
    "Completed syntax and statics agree after each key",
    draws(1),
    ((root, text, actions)) => {
      let z =
        String.is_empty(text) ? Zipper.init() : Edit.loaded(~root, text);
      keys_agree(~root, z, actions);
    },
  );
};

let neighbors = root =>
  QuickAndSlow.law(
    ~quick=1,
    ~count=40,
    ~slow_cases=EditorPrograms.edits(~root, `Slow),
    "Every neighboring item agrees after edits at " ++ Sort.show(root),
    EditorPrograms.edits(~root, `Quick),
    ((seg, left, actions)) =>
    keys_agree(~root, EditorPrograms.start(seg, left), actions)
  );

/* Replay adjacent states even through undo, redo, probe and fold changes. */
let history_agrees = keys => {
  let prev = ref(CachedStatics.empty);
  Test_EditSequence.run(
    ~attempt=_ => (),
    ~observe=
      (_, _, _, m) =>
        prev := step(~root=Exp, prev^, Test_EditSequence.zipper(m)),
    keys,
  );
  true;
};

let histories =
  Test_EditSequence.(
    QuickAndSlow.law(
      ~quick=0,
      ~count=30,
      ~parts=6,
      "Each undo and redo agrees with a whole check",
      QCheck.make(~print=show, ~shrink, histories_of(~max_blocks=8, ())),
      history_agrees,
    )
  );

/* The same law for typed and ill-typed edits, with no evaluation premise. */
let terms_agree = ((exp, edits, probe)) => {
  let apply = (previous: CachedStatics.t, edit) => {
    let term = ProgramEdits.apply(edit, previous.term);
    term_step(~probes=ProgramEdits.probes_of(term, probe), previous, term);
  };
  let before = term_step(CachedStatics.empty, exp);
  let last = List.fold(edits, ~init=before, ~f=apply);
  let undone = term_step(last, exp);
  ignore(
    term_step(
      ~probes=ProgramEdits.probes_of(last.term, probe),
      undone,
      last.term,
    ),
  );
  true;
};

let edited = programs =>
  QCheck.triple(
    programs,
    QCheck.make(
      ~print=QCheck.Print.list(ProgramEdits.show),
      ~shrink=QCheck.Shrink.list,
      QCheck.Gen.list_size(QCheck.Gen.int_range(1, 3), ProgramEdits.gen),
    ),
    QCheck.make(~print=ProgramEdits.show_probing, ProgramEdits.gen_probing),
  );

let programs = n =>
  Programs.arb({
    ...Programs.running,
    size: n,
    stuck: true,
    shadows: true,
  });

let hidden = {
  open Test_ModuleNameLaws;
  let abstract =
    Abstract.(
      QCheck.Gen.map(
        e =>
          scope(e, e.repr, false)
          ++ "let p="
          ++ fst(client(e))
          ++ " in p@<A.T>(A.x,A.y,A.step)",
        generate,
      )
    );
  let computed = {
    open QCheck.Gen;
    let+ route = Programs.gen_route
    and+ hide = bool
    and+ int_ = bool
    and+ named = bool;
    let s =
      spell_box(
        ~direct=false,
        ~with_function=true,
        (route, hide, int_, named),
      );
    Computed.client(s) ++ Computed.inner(s) ++ ".x";
  };
  QCheck.make(
    ~print=Programs.show,
    ~shrink=Programs.shrink,
    QCheck.Gen.map(Programs.parse, QCheck.Gen.oneof([abstract, computed])),
  );
};

let edited_programs =
  QuickAndSlow.law(
    ~quick=1,
    ~count=25,
    ~slow_cases=edited(programs(4)),
    "All sites agree after each program edit",
    edited(programs(1)),
    terms_agree,
  );
let clients =
  QuickAndSlow.law(
    ~quick=0,
    ~count=40,
    ~parts=8,
    "All sites agree in clients of hidden types",
    edited(hidden),
    terms_agree,
  );

let boundaries =
  test_case(
    "Resealing, a moved member and a different call argument",
    `Quick,
    () => {
      let before =
        term_step(
          CachedStatics.empty,
          Programs.parse(
            "module A : {let x:Int} = {let x=1; let y=2} in module B={let x=3} in let f=fun m -> m.x in f(A)",
          ),
        );
      List.iter(
        ProgramEdits.[Reseal(0), Move_member(0), Redirect(0)],
        ~f=edit => {
          let term = ProgramEdits.apply(edit, before.term);
          check(
            bool,
            ProgramEdits.show(edit),
            false,
            Exp.fast_equal_with_annotations(before.term, term),
          );
          let after = term_step(before, term);
          ignore(term_step(after, before.term));
        },
      );
    },
  );

/* Both the reference and the editor must reach the end without growing the stack. */
let long = members => {
  let lines =
    List.init(4000, ~f=i => "let x" ++ Int.to_string(i) ++ " = true");
  let src =
    members
      ? "module M = {\n"
        ++ String.concat(~sep=";\n", lines)
        ++ "\n} in M.x3999"
      : String.concat(~sep=" in\n", lines) ++ " in\nx3999";
  let z = EditorWork.zipper_of(src);
  let current =
    CachedStatics.init(
      ~previous=CachedStatics.empty,
      ~settings,
      ~root=Exp,
      ~stitch=Fn.id,
      ~is_dynamic_term=false,
      z,
    );
  let (whole, _) = Statics.whole(WholeCheck.ctx, current.term);
  check(int, "no errors", 0, List.length(current.error_ids));
  check(
    int,
    "all infos",
    Id.Map.length(whole),
    Id.Map.length(current.info_map),
  );
  check(
    bool,
    "all bindings",
    true,
    Id.Map.length(current.info_map) >= 12001,
  );
  let info =
    Option.value_exn(
      Statics.Map.lookup_exp(Exp.rep_id(current.term), current.info_map),
    );
  check(
    bool,
    "body type",
    true,
    Typ.fast_equal(info.syn_ty, Typ.temp(Atom(Bool))),
  );
};

let tests = (
  "Types by definition",
  literal_edits
  @ cmd_d_tests
  @ [boundaries]
  @ completed
  @ neighbors(Exp)
  @ neighbors(Mod)
  @ histories
  @ edited_programs
  @ clients
  @ [
    test_case("4000 lets", `Slow, () => long(false)),
    test_case("4000 members", `Slow, () => long(true)),
  ],
);

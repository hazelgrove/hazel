open Util;
open Language;
open Haz3lcore;
open Alcotest;

module Edit = Test_ItemCompletionLaw;
module Eval = Test_Evaluator_Prelude;
let settings = CoreSettings.on;

let step = (~root, previous, z) => {
  Edit.after_key(~root, z);
  let cache = CachedStatics.Walks.previous(~root, previous);
  let current =
    CachedStatics.init(
      ~previous,
      ~settings,
      ~root,
      ~stitch=Fn.id,
      ~is_dynamic_term=false,
      z,
    );
  ignore(WholeCheck.after_edit(cache, previous.info_map, current));
  current;
};

let term_step = (~probes=Eval.no_probes, previous, term) => {
  let cache = CachedStatics.Walks.previous(~root=Exp, previous);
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
  ignore(WholeCheck.after_edit(cache, previous.info_map, current));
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
    "the edit reached the result",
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
let statics = term => {
  let analyze = previous =>
    CachedStatics.init_from_term(
      ~previous,
      ~settings,
      ~is_dynamic_term=false,
      term,
    );
  let editor = analyze(analyze(CachedStatics.empty));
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
let selection_syntax = (~root, z, MakeTerm.{ term, term_data, terms, _ }) => {
  let syntax = CachedSyntax.init(z);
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
      List.fold(IdTagged.ids(term), ~init=term_data, ~f=(m, key) =>
        Id.Map.set(m, ~key, ~data)
      );
    } else {
      term_data;
    };
  {
    ...syntax,
    term_data,
    terms,
  };
};
let at = (perform, src, needle, z) => {
  let start = String.substr_index_exn(src, ~pattern=needle);
  let lines = String.split(String.prefix(src, start), ~on='\n');
  let point =
    Point.mk(
      ~row=List.length(lines) - 1,
      ~col=String.length(List.last_exn(lines)),
    );
  perform(z, Action.Move(Point(point, None)));
};
let selection = z =>
  switch (z) {
  | None => "Cant_select"
  | Some(z: Zipper.t) =>
    Printer.of_segment(~holes="?", ~refractors=[], z.selection.content)
    |> String.split(~on='\n')
    |> List.map(~f=String.strip)
    |> String.concat(~sep=" ⏎ ")
  };

let cmd_d = (~root, src, needle, expect: list(string), ()) => {
  let z = Edit.loaded(~root, src);
  let read = Edit.completed_read(~root, z);
  let (editor, whole) = statics(read.term);
  /* Selection changes neither the pieces nor the analysis. */
  let syntax = selection_syntax(~root, z, read);
  List.iter(
    [("editor", editor), ("whole", whole)],
    ~f=((what, statics)) => {
      let perform = (z, a) =>
        Test_Editing.perform_one(~syntax, ~settings, ~root, ~statics, a, z)
        |> Result.ok;
      let selected = ref(at(perform, src, needle, z));
      List.iteri(
        expect,
        ~f=(i, want) => {
          selected :=
            Option.bind(selected^, ~f=z =>
              perform(z, Select(Term(Current)))
            );
          check(
            string,
            Printf.sprintf("Cmd+D x%d (%s)", i + 1, what),
            want,
            selection(selected^),
          );
        },
      );
    },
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
    `Slow,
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
    `Slow,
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
  /* The normal preview is an expression at both roots. Also check
     actual members between the same two synthetic braces at each key. */
  let braces = Id.mk();
  let check = (z, (previous, members)) => {
    let editor = step(~root, previous, z);
    let members =
      Sort.equal(root, Mod)
        ? term_step(members, Edit.completed_read(~braces, ~root, z).term)
        : members;
    (z, (editor, members));
  };
  let next = ((z, previous), action) =>
    check(Edit.perform(~root, z, action), previous);
  ignore(
    List.fold(
      actions,
      ~init=check(z, (CachedStatics.empty, CachedStatics.empty)),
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
  let prior = ref((None, Statics.Map.empty));
  Test_EditSequence.run(
    ~evaluate=Fn.id,
    ~attempt=_ => (),
    ~observe=
      (_, _, _, m) => {
        let z = Test_EditSequence.zipper(m);
        Edit.after_key(~root=Exp, z);
        let st = Web.Page.Update.get_editor(m.current).statics;
        /* Before the first accepted key the scratchpad can still be unloaded. */
        let st =
          phys_equal(st, CachedStatics.empty)
            ? step(~root=Exp, st, z) : CachedStatics.up_to_date(z, st);
        let current = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
        check(
          bool,
          "history shows the current term",
          true,
          FloatLitBits.same_exp(st.term, current),
        );
        let (cache, before) = prior^;
        prior := WholeCheck.after_edit(cache, before, st);
        /* Also take the normal route, which can recover a whole answer
           after a history or slide change. */
        ignore(WholeCheck.changes_agree(~memoize=true, cache, before, st));
      },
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
let terms_agree = (changed, (exp, edits, probe)) => {
  let apply = (previous: CachedStatics.t, edit) => {
    let term = ProgramEdits.apply(edit, previous.term);
    term_step(~probes=ProgramEdits.probes_of(term, probe), previous, term);
  };
  let before = term_step(CachedStatics.empty, exp);
  let last = List.fold(edits, ~init=before, ~f=apply);
  if (!Exp.fast_equal_with_annotations(exp, last.term)) {
    QuickAndSlow.reach(changed);
  };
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

let at_pattern = "type T = + A(Bool) in module M : {let x:Int; let y:Int} = {let A(x)=A(true); let y=x+1} in M.y";
let nested_guide = "module M : {let m:{type T; let n:Int}} = {let m=let x=1 in {type T=Bool; let n=x}} in M.m.n";

/* Change a member type while leaving the pattern or the guided literal
   and all its sites in place. The outer signature itself is type 0. */
let member_type = st => {
  let (text, index) =
    Programs.pick([(at_pattern, 1), (nested_guide, 2)], st);
  let ty = Programs.pick(["Bool", "Float", "?"], st);
  let edit = ProgramEdits.Type(index, Write(ty), Annotation);
  (Programs.parse(text), [edit], ProgramEdits.gen_probing(st));
};

let edited = programs =>
  QCheck.triple(
    programs,
    QCheck.make(
      ~print=QCheck.Print.list(ProgramEdits.show),
      ~shrink=QCheck.Shrink.list,
      QCheck.Gen.(
        list_size(
          int_range(1, 3),
          oneof_weighted([
            (3, ProgramEdits.gen),
            (1, ProgramEdits.gen_placing),
          ]),
        )
      ),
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

/* A missing edit site can still exercise probes. Check that case too,
   but count only traces where undo changes the program. */
let edit_law = (~quick=0, ~count, ~parts, name, traces) => {
  let changed =
    QuickAndSlow.aim(~minimum=count / 5, "traces with a changed program");
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~parts,
    ~aims=[changed],
    name,
    traces,
    QuickAndSlow.count_applicable(terms_agree, changed),
  );
};

let edited_programs =
  edit_law(
    ~count=25,
    ~parts=6,
    "All sites agree after each program edit",
    edited(programs(4)),
  );
let clients =
  edit_law(
    ~count=40,
    ~parts=8,
    "All sites agree in clients of hidden types",
    edited(hidden),
  );

let traces = gen =>
  QCheck.make(
    ~print=
      QCheck.Print.triple(
        Programs.show,
        QCheck.Print.list(ProgramEdits.show),
        ProgramEdits.show_probing,
      ),
    gen,
  );

/* Use one application alone or both together, then remove that use.
   The other use must give the same answer in either order. */
let alias_edits = st => {
  let depth = QCheck.Gen.int_range(0, 3, st);
  let chain =
    Test_TypWalk.chain(depth, (i, prev) =>
      Printf.sprintf("type P%d(a) = P%d(a)", i, prev)
    );
  let arg = Programs.pick(["x", "[x]", "(x, x)"], st);
  let ty = Printf.sprintf("P%d(%s) -> Int", depth, arg);
  let (ty, body) =
    QCheck.Gen.bool(st)
      ? ("{let h : " ++ ty ++ "}", "{let h = fun x -> 1}")
      : (ty, "fun x -> 1");
  let pair = QCheck.Gen.bool(st) ? "(f, g)" : "(g, f)";
  let single = Programs.pick(["f", "g"], st);
  let (first, last) =
    QCheck.Gen.bool(st) ? (pair, single) : (single, pair);
  let text =
    "type P0(a) = a in "
    ++ chain
    ++ Printf.sprintf(
         "type Apply(x) = %s in let f : Apply(Int) = %s in let g : Apply(Int) = %s in let first = [%s] in [%s]",
         ty,
         body,
         body,
         first,
         last,
       );
  (
    Programs.parse(text),
    [ProgramEdits.Delete(depth + 4)],
    ProgramEdits.gen_probing(st),
  );
};

let aliases =
  edit_law(
    ~quick=1,
    ~count=12,
    ~parts=2,
    "All sites agree after editing repeated type applications",
    traces(alias_edits),
  );

let signatures =
  edit_law(
    ~count=12,
    ~parts=1,
    "All sites agree after editing a member type",
    traces(member_type),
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

/* #3609's retokening, using the shared tile visitor for nested modules. */
let retoken = (~index=0, seg, needle, repl) => {
  let remaining = ref(index);
  let change = (p: Piece.t) =>
    switch (p) {
    | Tile(t) when List.equal(String.equal, Tile.label(t), [needle]) =>
      decr(remaining);
      remaining^ == (-1)
        ? Piece.Tile({
            ...t,
            form: Form.Tok(repl),
          })
        : p;
    | _ => p
    };
  let edited = Segment.map_deep(List.map(~f=change), seg);
  check(bool, "retokened " ++ needle, true, remaining^ < 0);
  edited;
};

let segment = s => Parser.to_segment(~root=Exp, s) |> Option.value_exn;

/* A different argument changes the owner of a hidden result. */
let tickets = () => {
  let seg =
    segment(
      "type Desk={let start:Int} in module Red={let start=1} in module Blue={let start=1} in let tickets:Desk -> {type T; let issue:T; let number:T -> Int} = fun d -> {type T=Int; let issue=d.start; let number=fun n -> n} in module Alias=Red in let r=tickets(Alias) in let t:tickets(Red).T=r.issue in tickets(Red).number(t)",
    );
  let edited = retoken(~index=1, seg, "Alias", "Blue");
  let a = step(~root=Exp, CachedStatics.empty, Zipper.unzip(seg));
  let b = step(~root=Exp, a, Zipper.unzip(edited));
  check(int, "same owner", 0, List.length(a.error_ids));
  check(bool, "different owner", false, List.is_empty(b.error_ids));
};

/* A second seal gives B.T a different owner even when the body is A. */
let resealing = () => {
  let sealed =
    Programs.parse(
      "type Id={type T; let make:Int -> T; let read:T -> Int} in module A:Id={type T=Int; let make(n)=n; let read(x)=x} in module B:Id=A in let key:B.T=A.make(7) in B.read(key)",
    );
  let alias = ProgramEdits.apply(Reseal(1), sealed);
  let a = term_step(CachedStatics.empty, alias);
  let b = term_step(a, sealed);
  check(int, "alias", 0, List.length(a.error_ids));
  check(bool, "independent seal", false, List.is_empty(b.error_ids));
};

let walk = CachedStatics.Walks.previous(~root=Exp);

let frame =
    (
      ~settings=settings,
      ~key="scratch:0",
      ~is_edited=true,
      ~statics_mode=Web.StaticsMode.Force,
      ~autoprobe_mode=AutoProbe.Off,
      previous,
      z,
    ) =>
  CachedStatics.Walks.during(
    ~key,
    () => {
      let model =
        Web.CodeWithStatics.Model.mk(
          ~statics=previous,
          Editor.Model.mk(~root=Exp, z),
        );
      Web.CodeWithStatics.Update.calculate(
        ~settings,
        ~autoprobe_mode,
        ~is_edited,
        ~statics_mode,
        ~stitch=Fn.id,
        ~dynamics=Dynamics.Map.empty,
        ~is_dynamic_term=false,
        model,
      ).
        statics;
    },
  );

/* Idle frames keep the last walk available for the next edit. */
let idle = () => {
  let seg = segment("let a = 1 in let b = 2 in a + b");
  let z = Zipper.unzip(seg);
  let before = frame(CachedStatics.empty, z);
  let pause = s => frame(~is_edited=false, ~statics_mode=Normal, s, z);
  let after =
    frame(pause(pause(before)), Zipper.unzip(retoken(seg, "2", "3")));
  ignore(WholeCheck.check(after));
  let definitions = (s: CachedStatics.t) =>
    switch (s.term.term) {
    | Let(_, a, { term: Let(_, b, _), _ }) =>
      let info = e => Id.Map.find_exn(s.info_map, Exp.rep_id(e));
      (info(a), info(b));
    | _ => fail("expected two definitions")
    };
  let (a, b) = definitions(before);
  let (a', b') = definitions(after);
  check(bool, "kept the first definition", true, phys_equal(a, a'));
  check(bool, "checked the edit", false, phys_equal(b, b'));
};

/* A deferred key has no completed result. Autoprobes belong to the
   refreshed zipper and an old slide has no live cache. */
let refresh = () => {
  let seg = segment("let x = 1 in let f(n) = n + x in f(3)");
  let z = Zipper.unzip(retoken(seg, "1", "2"));
  let a = frame(CachedStatics.empty, Zipper.unzip(seg));
  let pending = frame(~statics_mode=Defer, a, z);
  check(bool, "waiting for statics", true, Option.is_some(pending.catch_up));
  check(
    bool,
    "waiting for completion",
    true,
    Option.is_none(pending.completion),
  );
  check(
    bool,
    "unpublished",
    true,
    phys_equal(
      Option.value_exn(walk(a)),
      Option.value_exn(walk(pending)),
    ),
  );
  let b = frame(~autoprobe_mode=All, pending, z);
  check(bool, "autoprobe added probes", false, Id.Map.is_empty(b.probe_ids));
  check(bool, "finished", true, Option.is_some(b.completion));
  ignore(WholeCheck.check(b));
  check(
    bool,
    "returned the new program",
    false,
    Exp.fast_equal_with_annotations(a.term, b.term),
  );
  check(bool, "replaced", true, Option.is_none(walk(a)));
  ignore(frame(~key="scratch:1", CachedStatics.empty, z));
  check(bool, "switched away", true, Option.is_none(walk(b)));
};

/* Switching between slides recovers each slide's walk, changing core settings
   updates the answer, and catching up a deferred edit reuses the walk. */
let slides_and_settings = () => {
  let seg0 = segment("let a = 1 in let b = 2 in a + b");
  let seg1 = segment("let u = 10 in let v = 20 in u + v");
  let z0 = Zipper.unzip(seg0);
  let z1 = Zipper.unzip(seg1);
  let s0 = frame(~key="scratch:0", CachedStatics.empty, z0);
  let s1 = frame(~key="scratch:1", CachedStatics.empty, z1);
  check(bool, "slide 0 left live table", true, Option.is_none(walk(s0)));
  let s0_back =
    frame(~key="scratch:0", ~is_edited=false, ~statics_mode=Normal, s0, z0);
  check(bool, "slide 0 walk recalled", true, Option.is_some(walk(s0_back)));
  let z0_edit = Zipper.unzip(retoken(seg0, "2", "3"));
  let s0_edited = frame(~key="scratch:0", s0_back, z0_edit);
  ignore(WholeCheck.check(s0_edited));
  let first_def = (s: CachedStatics.t) =>
    switch (s.term.term) {
    | Let(_, d, _) => Id.Map.find_exn(s.info_map, Exp.rep_id(d))
    | _ => fail("expected a let")
    };
  check(
    bool,
    "reused after slide switch",
    true,
    phys_equal(first_def(s0), first_def(s0_edited)),
  );
  /* Changing settings updates elaboration, targets and disabled statics. */
  let no_eval = {
    ...settings,
    dynamics: false,
    elaborate: false,
  };
  let disabled_elab =
    frame(~settings=no_eval, ~key="scratch:0", s0_edited, z0_edit);
  check(
    bool,
    "elaboration disabled",
    false,
    FloatLitBits.same_exp(disabled_elab.elaborated, s0_edited.elaborated),
  );
  let probed =
    frame(
      ~settings={
        ...settings,
        probe_all: true,
      },
      ~key="scratch:0",
      disabled_elab,
      z0_edit,
    );
  check(bool, "probe_all recorded", true, probed.probe_all);
  check(bool, "probe_all targets", false, Id.Map.is_empty(probed.targets));
  ignore(WholeCheck.check(probed));
  let off =
    frame(
      ~settings={
        ...settings,
        statics: false,
      },
      ~key="scratch:0",
      probed,
      z0_edit,
    );
  check(
    bool,
    "statics off empties map",
    true,
    Id.Map.is_empty(off.info_map),
  );
  /* Catching up a deferred edit reuses the walk and keeps it for the next frame. */
  let s1_back =
    frame(~key="scratch:1", ~is_edited=false, ~statics_mode=Normal, s1, z1);
  let z1_edit = Zipper.unzip(retoken(seg1, "20", "30"));
  let pending =
    frame(~key="scratch:1", ~statics_mode=Defer, s1_back, z1_edit);
  let caught = CachedStatics.up_to_date(z1_edit, pending);
  ignore(WholeCheck.check(caught));
  check(
    bool,
    "catch_up reused unchanged definition",
    true,
    phys_equal(first_def(s1), first_def(caught)),
  );
  check(
    bool,
    "catch_up published walk",
    true,
    Option.is_some(walk(caught)),
  );
};

/* Replacing one token keeps its id. Undo it, then redo it or try another edit. */
let replace =
    (~index=0, ~speed=`Quick, ~after_undo=?, (name, text, needle, repl)) =>
  test_case(
    name,
    speed,
    () => {
      let seg = segment(text);
      let edited = retoken(~index, seg, needle, repl);
      let a = Zipper.unzip(seg);
      let b = Zipper.unzip(edited);
      let next =
        Option.value_map(after_undo, ~default=b, ~f=edit =>
          Zipper.unzip(edit(seg))
        );
      ignore(
        List.fold(
          [a, b, a, next],
          ~init=CachedStatics.empty,
          ~f=step(~root=Exp),
        ),
      );
    },
  );

let examples =
  [
    replace(("a use appears", "let a = 1 in let b = 2 in b", "2", "a")),
    replace(
      ~speed=`Slow,
      (
        "a previously missing constructor",
        "type T = + A in let x = B in x",
        "A",
        "B",
      ),
    ),
  ]
  @ (
    [
      (
        "a constructor in both pattern and expression",
        "type T = + C(Int) in let f = fun C(n) -> n in f(C(3))",
        "Int",
        "Bool",
      ),
      (
        "a shadowed module",
        "module M = { type T = Int } in let a : M.T = 1 in module M = { type T = Bool } in let b = a in b + 1",
        "Int",
        "Float",
      ),
      (
        "a new expectation at an exported member",
        "module M : {let x:Int} = {let x=1} in M.x",
        "Int",
        "Bool",
      ),
      (
        "a signature around a nested module",
        "type S = {let x:Int; let y:Int} in module O={module M:S={let x=1; let y=2}} in O.M.x",
        "Int",
        "Bool",
      ),
      (
        "a nested member",
        "module M={module N={let x=1; let y=x}; let p=N.y} in M.p",
        "1",
        "true",
      ),
      (
        "an exported use changes",
        "module M={let x=1; let y=2} in M.x",
        "y",
        "x",
      ),
      (
        "a different arithmetic mode",
        "use Float in let x = 1.0 + 2.0 in x",
        "Float",
        "Int",
      ),
      (
        "a hole depends on its enclosing function",
        "let f = fun x -> let y = ? in y + x in f",
        "+",
        "&&",
      ),
      (
        "a changed dependency at the same type",
        "let x = 1 in let y = x + 1 in y",
        "1",
        "12",
      ),
    ]
    |> List.map(~f=replace)
  );

/* A probe edit refreshes captures as well as references in enclosing entries. */
let probe_only = () => {
  let seg = segment("let x = 1 in let f(n) = n + x in f(3)");
  let read = seg =>
    MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Exp).term;
  let e = read(seg);
  let use = ref(None);
  ignore(
    Exp.map_term(e, ~f_exp=(go, e) =>
      switch (e.term) {
      | Var("x") =>
        use := Some(Exp.rep_id(e));
        e;
      | _ => go(e)
      }
    ),
  );
  let use = Option.value_exn(use^);
  let (p, d) =
    switch (e.term) {
    | Let(p, d, _) => (Pat.rep_id(p), Exp.rep_id(d))
    | _ => fail("expected a let")
    };
  let before = term_step(CachedStatics.empty, e);
  let sample = ((before, prev), (id, all)) => {
    let own = Option.to_list(id);
    let after =
      term_step(
        ~probes={
          all,
          own,
        },
        before,
        e,
      );
    let (_, warm) = evaluate(~prev, after);
    let (_, cold) = evaluate(after);
    let samples = EvaluatorState.get_probes(warm);
    Eval.check_same_samples(
      "probe edit",
      Eval.written_ids(e),
      EvaluatorState.get_probes(cold),
      samples,
    );
    List.iter(own, ~f=id =>
      check(
        bool,
        "a real sample",
        true,
        Option.exists(Id.Map.find(samples, id), ~f=xs => !List.is_empty(xs)),
      )
    );
    (after, warm.incr_eval);
  };
  let (_, state) = evaluate(before);
  let (with_probe, _) =
    List.fold(
      [
        (Some(p), false),
        (Some(d), false),
        (Some(p), true),
        (None, true),
        (None, false),
        (Some(use), false),
      ],
      ~init=(before, state.incr_eval),
      ~f=sample,
    );
  let minus = read(retoken(seg, "+", "-"));
  let after =
    term_step(
      ~probes={
        all: false,
        own: [use],
      },
      with_probe,
      minus,
    );
  check_change(with_probe, after);
};

let warm_entries = () => {
  let analyze = (~probe_ids, ctx, term) => {
    let (_, _, cached, _) =
      Statics.incremental(~previous=None, ~probe_ids, ctx, term);
    let (m, e, _, _) =
      Statics.incremental(~previous=Some(cached), ~probe_ids, ctx, term);
    (m, e);
  };
  List.iter(
    [chain_src, e_src, "let f(x) = if x == 0 then 0 else f(x - 1) in f(2)"],
    ~f=text =>
    ProgramEntries.check(~analyze, Programs.parse(text))
  );
};

/* Exact entry equality includes the bits of a known literal, even when
   the type, the name and all the sites are unchanged. */
let zero = () => {
  let a = Programs.parse("let a = 0.0 in let b = a in b");
  let b =
    Exp.map_term(a, ~f_exp=(continue, e) =>
      switch (e.term) {
      | Atom(Float(0.0)) => {
          ...e,
          term: Atom(Float(-0.0)),
        }
      | _ => continue(e)
      }
    );
  check(bool, "changed bits", false, FloatLitBits.same_exp(a, b));
  ignore(
    List.fold([a, b, a], ~init=CachedStatics.empty, ~f=(s, t) =>
      term_step(s, t)
    ),
  );
};

/* A hole where a type's name belongs can hold an expression. */
let zero_in_type_name = () => {
  let e = Programs.parse("type T = Int in 1");
  let literal = Exp.fresh(EmptyHole);
  let named = f =>
    switch (e.term) {
    | TyAlias(p, t, body) =>
      let zero: Exp.t = {
        ...literal,
        term: Atom(Float(f)),
      };
      let p: TPat.t = {
        ...p,
        term: MultiHole([Exp(zero)]),
      };
      (
        {
          ...e,
          term: TyAlias(p, t, body),
        }: Exp.t
      );
    | _ => fail("expected a type declaration")
    };
  ignore(
    List.fold(
      [named(0.0), named(-0.0), named(0.0)],
      ~init=CachedStatics.empty,
      ~f=(s, t) =>
      term_step(s, t)
    ),
  );
};

/* A changed return must recompute warnings without rechecking a definition. */
let uses = () => {
  let a = Programs.parse("let x = 1 in let y = x + 1 in y");
  let with_body = e =>
    switch (a.term) {
    | Let(p, d, { term: Let(q, f, _), _ } as rest) => (
        {
          ...a,
          term:
            Let(
              p,
              d,
              {
                ...rest,
                term: Let(q, f, e),
              },
            ),
        }: Exp.t
      )
    | _ => fail("expected a chain")
    };
  let def =
    switch (a.term) {
    | Let(_, _, { term: Let(_, f, _), _ }) => Exp.rep_id(f)
    | _ => fail("expected a chain")
    };
  let first = term_step(CachedStatics.empty, a);
  let old = Id.Map.find_exn(first.info_map, def);
  let hole = term_step(first, with_body(Programs.parse("?")));
  let lost = term_step(hole, with_body(Programs.parse("0")));
  check(int, "possible use", 0, List.length(hole.warning_ids));
  check(int, "unused", 1, List.length(lost.warning_ids));
  check(
    bool,
    "definition reused",
    true,
    phys_equal(old, Id.Map.find_exn(lost.info_map, def)),
  );
};

/* A lazy input once closed over the pass which held the previous walk.
   Counting fields by walking JS objects would miss that edge. Give each
   walk a private marker and let V8 count the survivors after a full GC.
   Keep the last walk live through the count. */
let retained = () => {
  open Js_of_ocaml;
  let mark =
    Js.Unsafe.js_expr(
      {|(() => {
          class Walk {}
          const key = Symbol();
          return walk => {
            if (walk) { walk[key] = new Walk(); return 0; }
            return require("v8").queryObjects(Walk, {format: "count"});
          };
        })()|},
    );
  let count = (walk): int =>
    Js.Unsafe.fun_call(mark, [|Js.Unsafe.inject(walk)|]);
  /* History holds every displayed map. Only the memo and the active
     editor should retain walks. Overfill both partitions with distinct keys. */
  let history = ref([CachedStatics.empty]);
  let fill = (size, bound) => {
    let chain =
      List.init(size, ~f=i => "let x" ++ Int.to_string(i) ++ " = 1 in ")
      |> String.concat;
    let term = Programs.parse(chain ++ "99");
    for (n in 1 to bound + 2) {
      let previous = List.hd_exn(history^);
      let st =
        CachedStatics.init_from_term(
          ~previous,
          ~settings,
          ~is_dynamic_term=false,
          token(~keep_id=true, "99", Int.to_string(n), term),
        );
      check(bool, "partition", size > 1, Id.Map.length(st.info_map) > 500);
      ignore(count(Option.value_exn(walk(st))));
      history := [st, ...history^];
    };
  };
  fill(1, 64);
  fill(167, 16);
  let alive = count(0);
  check(int, "displayed answers still live", 85, List.length(history^));
  check(int, "64 small and 16 large walks", 80, alive);
  check(
    int,
    "only the current answer has a live editor walk",
    1,
    List.count(history^, ~f=s => Option.is_some(walk(s))),
  );
};

/* On a return key the answer, the replacement and the walk are from
   the same edit. A restored slide uses that walk on the next key. */
let returning = () => {
  let a = Programs.parse("let a = 1 in let b = 2 in a + b");
  let b = token(~keep_id=true, "1", "3", a);
  let first = term_step(CachedStatics.empty, a);
  let earlier = Option.value_exn(walk(first));
  let changed = term_step(first, b);
  let (steps, (m, _, cache, changes)) =
    WholeCheck.through(
      Statics.start(~previous=walk(changed), WholeCheck.ctx, a),
    );
  check(int, "no definition visited", 0, steps);
  check(bool, "restored map", true, phys_equal(m, first.info_map));
  check(bool, "restored walk", true, phys_equal(cache, earlier));
  check(
    bool,
    "restored reader",
    true,
    Id.Map.equal(phys_equal, m, WholeCheck.apply(changed.info_map, changes)),
  );
  let back = term_step(changed, a);
  check(bool, "undo", true, phys_equal(back.info_map, first.info_map));
  let again = term_step(back, b);
  check(bool, "redo", true, phys_equal(again.info_map, changed.info_map));
  CachedStatics.Walks.reset();
  let next = term_step(first, token(~keep_id=true, "2", "4", a));
  let id =
    switch (a.term) {
    | Let(_, v, _) => Exp.rep_id(v)
    | _ => fail("expected let")
    };
  check(
    bool,
    "continued from restored slide",
    true,
    phys_equal(
      Id.Map.find_exn(first.info_map, id),
      Id.Map.find_exn(next.info_map, id),
    ),
  );
};

/* An item's original ancestors can disappear while its scope stays the
   same. Conversely removing a binding can leave the syntax unchanged. */
let remove_parent = (text, ()) => {
  let e = Programs.parse(text);
  let body =
    switch (e.term) {
    | Let(_, _, body)
    | Seq(_, body) => body
    | _ => fail("expected a parent")
    };
  ignore(
    List.fold([e, body, e], ~init=CachedStatics.empty, ~f=(s, t) =>
      term_step(s, t)
    ),
  );
};

/* If an id moves out of a deleted declaration it must survive the
   retirement of the old local Info map. */
let moved_ids = () => {
  let a = Programs.parse("let x = 1 in let y = 2 in y");
  let b =
    switch (a.term) {
    | Let(_, d, { term: Let(p, _, body), _ } as item) => (
        {
          ...item,
          term: Let(p, d, body),
        }: Exp.t
      )
    | _ => fail("expected two items")
    };
  ignore(
    List.fold([a, b, a], ~init=CachedStatics.empty, ~f=(s, t) =>
      term_step(s, t)
    ),
  );
};

/* Unchanged tail syntax can be checked against another external type. */
let expected = () => {
  let term = Programs.parse("1");
  let check = (previous, atom) => {
    let ana = Typ.temp(Atom(atom));
    let (info_map, elaborated, cache, _) =
      Statics.incremental(~previous, ~ana, WholeCheck.ctx, term);
    let st = {
      ...CachedStatics.empty,
      term,
      info_map,
      elaborated,
      error_ids: Statics.Map.error_ids(info_map),
      warning_ids: Statics.Map.warning_ids(info_map),
    };
    ignore(WholeCheck.check(~ana, st));
    Some(cache);
  };
  let types: list(Atom.cls) = [Int, Bool, Int];
  ignore(List.fold(types, ~init=None, ~f=check));
};

/* Even when the ids are unchanged, a different final expression
   changes elaboration. */
let statement = () => {
  let a = Programs.parse("let x = true in 1");
  let b = token(~keep_id=true, "1", "2", a);
  ignore(
    List.fold([a, b, a], ~init=CachedStatics.empty, ~f=(s, t) =>
      term_step(s, t)
    ),
  );
};

/* The same saved scope is available after crossing an unchanged literal.
   The descendant belongs to the module, the reader to the outer scope. */
let across = () => {
  let text = "module M = {let x=1; let y=x + 1} in let a=M.y in let b=2 in a + b";
  let a = Programs.parse(text);
  let b = token(~keep_id=true, "2", "3", a);
  let before = term_step(CachedStatics.empty, a);
  let after = term_step(before, b);
  let same = (id, name) =>
    check(
      bool,
      name,
      true,
      phys_equal(
        Id.Map.find_exn(before.info_map, id),
        Id.Map.find_exn(after.info_map, id),
      ),
    );
  switch (a.term) {
  | ModuleExp(
      _,
      { term: Module([{ term: ModLet(_, x), _ }, ..._]), _ },
      { term: Let(_, d, _), _ },
    ) =>
    same(Exp.rep_id(x), "member reused");
    same(Exp.rep_id(d), "outer reader reused");
  | _ => fail("expected module and reader")
  };
};

/* A definition and the final statement can write different Infos at a
   shared site. The whole check decides which one wins. */
let repeated_expression = () => {
  let e = Programs.parse("type T = Int in let x : T = 1 in x");
  let edited: Exp.t =
    switch (e.term) {
    | TyAlias(t, ty, { term: Let(p, d, _), _ } as rest) => {
        ...e,
        term:
          TyAlias(
            t,
            ty,
            {
              ...rest,
              term: Let(p, d, d),
            },
          ),
      }
    | _ => fail("expected a type declaration and a binding")
    };
  let before = term_step(CachedStatics.empty, e);
  ignore(term_step(before, edited));
};

/* The two bindings have the same representative id. A partial result
   cannot disambiguate the writes that the whole check orders. */
let collision = () => {
  let e = Programs.parse("let x = 1 in let y = 2 in x + y");
  let broken =
    switch (e.term) {
    | Let(x, d, { term: Let(y, f, body), _ } as rest) =>
      let other: Pat.t = {
        ...y,
        annotation: x.annotation,
      };
      (
        {
          ...e,
          term:
            Let(
              x,
              d,
              {
                ...rest,
                term: Let(other, f, body),
              },
            ),
        }: Exp.t
      );
    | _ => fail("expected two lets")
    };
  ignore(
    List.fold([e, broken, e], ~init=CachedStatics.empty, ~f=(s, t) =>
      term_step(s, t)
    ),
  );
};

/* A renamed type in the second declaration also invalidates a failed lookup. */
let alias = () => {
  let a = Programs.parse("type S = Int in type T = S in let x:T = 1 in x");
  let b =
    switch (a.term) {
    | TyAlias(_, _, body) => body
    | _ => fail("expected alias")
    };
  ignore(
    List.fold([a, b, a], ~init=CachedStatics.empty, ~f=(s, t) =>
      term_step(s, t)
    ),
  );
};

/* The prefix stays in scope when the last binding is removed. */
let deletion = () => {
  let a = Programs.parse("let x = 1 in let y = 2 in x");
  let b =
    switch (a.term) {
    | Let(p, d, { term: Let(_, _, body), _ }) => (
        {
          ...a,
          term: Let(p, d, body),
        }: Exp.t
      )
    | _ => fail("expected a chain")
    };
  let first = term_step(CachedStatics.empty, a);
  let after = term_step(first, b);
  let id =
    switch (a.term) {
    | Let(_, d, _) => Exp.rep_id(d)
    | _ => fail("expected a prefix")
    };
  check(
    bool,
    "kept the prefix",
    true,
    phys_equal(
      Id.Map.find_exn(first.info_map, id),
      Id.Map.find_exn(after.info_map, id),
    ),
  );
  ignore(term_step(after, a));
};

/* Compare checks of the very same expression in different positions.
   A complete editor always starts outside filters and annotations, so
   use the public expression checker as reference at this boundary. */
let check_position = (term, ana, positions) => {
  let ctx = WholeCheck.ctx;
  let check = (previous, (name, is_in_filter, scope, own_tvars, chain)) => {
    let source: DefinitionWalk.statement = {
      term,
      result: true,
      ana,
      guide: None,
      ap_head: Unapplied,
      chain,
      own_tvars,
    };
    let mode: DefinitionWalk.mode = {
      scope,
      ana_written: false,
      is_in_filter,
    };
    let probe_ids = Id.Map.empty;
    let pass = DefinitionWalk.start(~previous, ~probe_ids);
    let analyze = m =>
      Statics.uexp_to_info_map(
        ~ctx,
        ~ancestors=[],
        ~ana,
        ~is_in_filter,
        ~scope,
        ~own_tvars,
        ~chain,
        term,
        m,
      );
    let (i, e, m) =
      DefinitionWalk.statement(
        ~pass,
        ~mode,
        ~ctx,
        ~ancestors=[],
        source,
        Statics.Map.empty,
        analyze,
      );
    let (m, cache) = DefinitionWalk.finish(~probe_ids, pass, m);
    let (info, elab, whole) = analyze(Statics.Map.empty);
    let r = WholeCheck.relation(term);
    WholeCheck.require(name, WholeCheck.agrees(r, (info, elab), (i, e)));
    WholeCheck.sites_agree(r, whole, m);
    Some(cache);
  };
  ignore(List.fold(positions, ~init=None, ~f=check));
};

/* A filter metavariable becomes a free variable outside the filter. */
let filter_position = () => {
  open ImplicitQuantification;
  let position = inside => ("filter", inside, empty_scope, [], empty_chain);
  check_position(
    Exp.fresh(Var("$e")),
    Statics.syn,
    List.map([true, false, true], ~f=position),
  );
};

/* A written annotation makes its quantified name available. In a
   signature only an unnameable variable is available at the same type. */
let implicit_position = () => {
  open ImplicitQuantification;
  let ctx = WholeCheck.ctx;
  switch (
    Programs.parse("let id : poly a -> a -> a = fun (x:a) -> x in id").term
  ) {
  | Let(p, term, _) =>
    let ana = written_type(p);
    let scope = enter(annotate(ctx, ana, term), term);
    let (_, chain) =
      Option.value_exn(
        wrap_exp(~ctx, ~ana, ~own=[], ~scope, ~chain=empty_chain, term),
      );
    check_position(
      term,
      ana,
      [
        ("written", false, scope, [], empty_chain),
        ("signature", false, empty_scope, [], empty_chain),
        ("under an implicit function", false, empty_scope, [], chain),
      ],
    );
    let (_, own) = quantify_pat(~ctx, ~def=term, Pat.fresh(Var("id")));
    check(bool, "the function binds a", false, List.is_empty(own));
    check_position(
      term,
      Statics.syn,
      [
        ("a binding", false, empty_scope, own, empty_chain),
        ("a standalone function", false, empty_scope, [], empty_chain),
      ],
    );
  | _ => fail("expected an annotated identity")
  };
};

/* Type memo hits can freshen a quantified binder in another order. */
let quantified = () => {
  let a =
    Programs.parse(
      "type T(a) = Either(a, _)(T(a)) in let h : a -> T = fun y -> 1 in let x : T(Int) = ? in x",
    );
  let b =
    switch (a.term) {
    | TyAlias(p, t, { term: Let(_, _, body), _ }) => (
        {
          ...a,
          term: TyAlias(p, t, body),
        }: Exp.t
      )
    | _ => fail("expected a type and a binding")
    };
  ignore(
    List.fold([b, a, b], ~init=CachedStatics.empty, ~f=(s, t) =>
      term_step(s, t)
    ),
  );
};

/* A renaming cannot merge two generated sites, lose an earlier pairing
   or change a site that was already in the input. */
let bijection = () => {
  let e = Programs.parse("1");
  let r = WholeCheck.relation(e);
  let (a, b, c) = (Id.mk(), Id.mk(), Id.mk());
  check(bool, "a generated site", true, WholeCheck.agrees(r, a, b));
  check(bool, "inconsistent image", false, WholeCheck.agrees(r, a, c));
  check(bool, "two sites identified", false, WholeCheck.agrees(r, c, b));
  check(
    bool,
    "source is fixed",
    false,
    WholeCheck.agrees(r, Exp.rep_id(e), c),
  );
  check(bool, "sign of zero", false, WholeCheck.agrees(r, -0.0, 0.0));
};

/* Members under braces (and under transparent wrappers) have their
   own definition boundaries. Ordinary nested lets stay in one unit. */
let nested = () => {
  let exercise = text => {
    let a = Programs.parse(text);
    let b = token(~keep_id=true, "2", "3", a);
    let first = term_step(CachedStatics.empty, a);
    let last = term_step(first, b);
    let literal = ref(None);
    ignore(
      Exp.map_term(a, ~f_exp=(continue, e) =>
        switch (e.term) {
        | Atom(Int(i)) when String.equal(Bigint.to_string(i), "1") =>
          literal := Some(Exp.rep_id(e));
          e;
        | _ => continue(e)
        }
      ),
    );
    let site = Option.value_exn(literal^);
    phys_equal(
      Id.Map.find_exn(first.info_map, site),
      Id.Map.find_exn(last.info_map, site),
    );
  };
  check(
    bool,
    "parenthesized module",
    true,
    exercise("let m = ({let a=1;let b=2}) in m.a"),
  );
  check(
    bool,
    "member expression",
    true,
    exercise("module M = {let a=1 in let b=2 in a+b} in M"),
  );
  check(
    bool,
    "ordinary right hand side",
    false,
    exercise("let x = let a=1 in let b=2 in a+b in x"),
  );
};

/* The outer header carries its own pattern site. SugaredLet.desugar
   keeps just the inner name and argument ids in its output. */
let header = () => {
  let a = Programs.parse("let f(x) = x in f(1)");
  let b =
    switch (a.term) {
    | Let(p, d, body) =>
      let q = Pat.fresh(p.term);
      let (binder, _) = SugaredLet.desugar(p, d);
      check(
        bool,
        "header has a separate site",
        false,
        Id.equal(Pat.rep_id(binder), Pat.rep_id(p)),
      );
      (
        {
          ...a,
          term: Let(q, d, body),
        }: Exp.t
      );
    | _ => fail("expected a function binding")
    };
  ignore(
    List.fold([a, b, a], ~init=CachedStatics.empty, ~f=(s, t) =>
      term_step(s, t)
    ),
  );
};

/* A result is reusable at the same checking position. Across different
   positions the rule must run again even if this particular literal would
   give the same answer. Count calls at the public boundary of the walk. */
let distinct_positions = () => {
  let ctx = WholeCheck.ctx;
  let term = Programs.parse("1");
  let probe_ids = Id.Map.empty;
  let initial: DefinitionWalk.statement = {
    term,
    result: true,
    ana: Statics.syn,
    guide: None,
    ap_head: Unapplied,
    chain: ImplicitQuantification.empty_chain,
    own_tvars: [],
  };
  let check_once = (previous, ana_written, source) => {
    let pass = DefinitionWalk.start(~previous, ~probe_ids);
    let mode: DefinitionWalk.mode = {
      ana_written,
      scope: ImplicitQuantification.empty_scope,
      is_in_filter: false,
    };
    let checked = ref(false);
    let analyze = m => {
      checked := true;
      Statics.uexp_to_info_map(~ctx, ~ancestors=[], term, m);
    };
    let (_, _, m) =
      DefinitionWalk.statement(
        ~pass,
        ~mode,
        ~ctx,
        ~ancestors=[],
        source,
        Statics.Map.empty,
        analyze,
      );
    (Some(snd(DefinitionWalk.finish(~probe_ids, pass, m))), checked^);
  };
  let (previous, _) = check_once(None, false, initial);
  let ran = (written, source) => snd(check_once(previous, written, source));
  check(bool, "same position", false, ran(false, initial));
  check(bool, "written type", true, ran(true, initial));
  check(
    bool,
    "non-result position",
    true,
    ran(
      false,
      {
        ...initial,
        result: false,
      },
    ),
  );
  check(
    bool,
    "application head",
    true,
    ran(
      false,
      {
        ...initial,
        ap_head: BeforeDot,
      },
    ),
  );
  check(
    bool,
    "guided position",
    true,
    ran(
      false,
      {
        ...initial,
        guide: Some(Typ.temp(Atom(Int))),
      },
    ),
  );
};

/* A reused descent can return at another binder type. Compare that
   pattern with the ordinary pattern checker at each spelling. */
let binder_spelling = () => {
  let written = Programs.parse("let a:Int = 1 in let b:Int = 2 in b");
  let spellings =
    switch (written.term) {
    | Let(a, _, { term: Let(b, _, _), _ }) =>
      List.map([a, b], ~f=ImplicitQuantification.written_type)
    | _ => fail("expected two annotated bindings")
    };
  open DefinitionWalk;
  let ctx = WholeCheck.ctx;
  let p = Pat.fresh(Var("x"));
  let def = Programs.parse("1");
  let source: binding = {
    p,
    user_pat: p,
    def,
    expectation: None,
    guide: None,
    at_binder: [],
  };
  let mode: mode = {
    scope: ImplicitQuantification.empty_scope,
    ana_written: false,
    is_in_filter: false,
  };
  let probe_ids = Id.Map.empty;
  let compute = m => {
    let (def, def_elab, m) =
      Statics.uexp_to_info_map(~ctx, ~ancestors=[], def, m);
    let b: let_binding = {
      p,
      def,
      def_elab,
      ty_p: def.syn_ty,
      ctx_scope: ctx,
      modules: ModuleNames.empty,
      declared: [],
      is_rec: false,
      checked_at: None,
      at_binder: [],
      own_ty: def.syn_ty,
    };
    (b, m);
  };
  let pattern = (ana, co_ctx, m) =>
    Statics.upat_to_info_map(
      ~is_synswitch=false,
      ~ctx,
      ~co_ctx,
      ~ancestors=[],
      ~ana,
      p,
      m,
    );
  let complete = (b: let_binding, co_ctx, m) => {
    let (p_ana, p_elab, m) = pattern(b.ty_p, co_ctx, m);
    (
      {
        p_ana,
        p_elab,
        def_elab: b.def_elab,
        marks: [],
        co_ctx,
        probe_targets: SubexpProbeTargets.empty,
      },
      m,
    );
  };
  let check = (previous, ty_p) => {
    let pass = start(~previous, ~probe_ids);
    let (b, m, done_) =
      prepare(
        ~pass,
        ~ctx,
        ~mode,
        ~ancestors=[],
        source,
        Statics.Map.empty,
        compute,
        complete,
      );
    let (f, m) =
      done_(
        {
          ...b,
          ty_p,
        },
        CoCtx.empty,
        m,
      );
    let (expected, _, _) = pattern(ty_p, CoCtx.empty, Statics.Map.empty);
    WholeCheck.require(
      "binder_spelling",
      WholeCheck.agrees(WholeCheck.relation(written), expected, f.p_ana),
    );
    Some(snd(finish(~probe_ids, pass, m)));
  };
  ignore(List.fold(spellings, ~init=None, ~f=check));
};

/* A reader gets the changed binding and can keep the unaffected one. */
let changed_binding = () => {
  let a = Programs.parse("let x = 1 in let y = 2 in 0");
  let b = token(~keep_id=true, "2", "3", a);
  let (_, _, cache, _) =
    Statics.incremental(~previous=None, WholeCheck.ctx, a);
  let (_, _, _, changes) =
    Statics.incremental(~previous=Some(cache), WholeCheck.ctx, b);
  switch (a.term, changes) {
  | (Let(p, _, { term: Let(q, _, _), _ }), Patch(edits)) =>
    let present = pat =>
      List.exists(edits, ~f=edit =>
        Option.equal(Id.equal, edit.definition, Some(Pat.rep_id(pat)))
      );
    check(bool, "unchanged definition", false, present(p));
    check(bool, "edited definition", true, present(q));
  | _ => fail("expected a patch for the two bindings")
  };
};

/* Abandoning a check at any boundary leaves the previous answer intact.
   A different edit can still start from it and agree with a whole check. */
let abandoned = () => {
  let a =
    Programs.parse(
      "module M : {module N : {let x:Int}} = {module N = {let a=1; let b=?; let x=a+2}} in M.N.x",
    );
  let previous =
    CachedStatics.init_from_term(
      ~previous=CachedStatics.empty,
      ~settings,
      ~is_dynamic_term=false,
      a,
    );
  let kept = WholeCheck.check(previous);
  let cache =
    Some(
      Option.value_exn(CachedStatics.Walks.previous(~root=Exp, previous)),
    );
  let edit = token(~keep_id=true, "2", "3", a);
  let newer = token(~keep_id=true, "1", "4", a);
  let (fresh, program) = Statics.whole(WholeCheck.ctx, newer);
  let start = memoize =>
    Statics.start(~memoize, ~previous=cache, WholeCheck.ctx, edit);
  let (steps, _) = WholeCheck.through(start(false));
  WholeCheck.require("pauses inside the nested literal", steps >= 8);
  for (stop in 1 to steps) {
    let cursor = start(true);
    for (_i in 1 to stop) {
      WholeCheck.require(
        "unfinished prefix",
        Option.is_none(Statics.advance(cursor)),
      );
    };
    WholeCheck.answer_agrees(previous, kept);
    let (_, (m, e, _, changes)) =
      WholeCheck.through(
        Statics.start(~memoize=false, ~previous=cache, WholeCheck.ctx, newer),
      );
    let r = WholeCheck.relation(newer);
    WholeCheck.require(
      "elaboration after dropping a check",
      WholeCheck.agrees(r, program, e),
    );
    WholeCheck.sites_agree(r, fresh, m);
    WholeCheck.require(
      "patch after dropping a check",
      Id.Map.equal(
        phys_equal,
        m,
        WholeCheck.apply(previous.info_map, changes),
      ),
    );
  };
};

/* Edit the body of f, undo, then edit its first use. The last edit
   leaves both bindings in scope but makes a fresh check expand both
   applications together in the list element type. */
let applications = {
  let twice = (name, aliases, body) =>
    replace(
      ~index=1,
      ~after_undo=retoken(~index=1, _, "f", "1"),
      (
        name,
        "type Id(a) = a in "
        ++ aliases
        ++ "let f : Apply(Int) = "
        ++ body
        ++ " in "
        ++ "let g : Apply(Int) = "
        ++ body
        ++ " in "
        ++ "let first = [f] in [(f, g)]",
        "z",
        "1",
      ),
    );
  [
    twice(
      "An application through an alias",
      "type Apply(x) = Id(x) -> Int in ",
      "fun z -> z",
    ),
    twice(
      "An application through two aliases",
      "type Next(b) = Id(b) in type Apply(x) = Next(x) -> Int in ",
      "fun z -> z",
    ),
    twice(
      "A parameterized signature",
      "type Apply(x) = {let h : Id(x) -> Int} in ",
      "{let h = fun z -> z}",
    ),
    twice(
      "A recursive type function",
      "type Helper = Int in type R(a) = + Base(Helper) + Leaf(Id(a)) + More(R(a)) in type Apply(x) = R(Id(x)) -> Int in ",
      "fun z -> let _ = z in 1",
    ),
  ];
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
  @ signatures
  @ applications
  @ aliases
  @ [
    test_case("4000 lets", `Slow, () => long(false)),
    test_case("4000 members", `Slow, () => long(true)),
    test_case("A changed finish", `Quick, uses),
    test_case("A new spelling at the binder", `Quick, binder_spelling),
    test_case("Only the changed binding", `Quick, changed_binding),
    test_case("Drop at every boundary", `Quick, abandoned),
    test_case("Signed zero", `Quick, zero),
    test_case("Signed zero in a type's name", `Quick, zero_in_type_name),
    test_case("Probe-only changes", `Quick, probe_only),
    test_case("Program entries after reuse", `Quick, warm_entries),
    test_case(
      "Autoprobe after a deferred edit and slide switch",
      `Quick,
      refresh,
    ),
    test_case("Returning to a program", `Quick, returning),
    test_case("Retained walks", `Slow, retained),
    test_case("Call paths", `Slow, tickets),
    test_case("Independent seals", `Quick, resealing),
  ]
  @ examples
  @ [
    test_case(
      "A different scope",
      `Quick,
      remove_parent("let a = 1 in let b = a in b"),
    ),
    test_case(
      "A different ancestor",
      `Quick,
      remove_parent("1; let a = 1 in a"),
    ),
    test_case(
      "A type declaration moves",
      `Quick,
      remove_parent("1; type T = Int in let x : T = 1 in x"),
    ),
    test_case("A site moves", `Quick, moved_ids),
    test_case("A different expected type", `Quick, expected),
    test_case("A changed final expression", `Quick, statement),
    test_case("Reuse across a module", `Quick, across),
    test_case(
      "A repeated expression across a binding",
      `Quick,
      repeated_expression,
    ),
    test_case("Colliding bindings", `Quick, collision),
    test_case("An alias is no longer bound", `Quick, alias),
    test_case("A binding is removed", `Quick, deletion),
    replace(("A signature at a binder", at_pattern, "Int", "Bool")),
    replace(("A guide for a nested literal", nested_guide, "Int", "Bool")),
    test_case("Filter position", `Quick, filter_position),
    test_case("Quantified binder", `Quick, quantified),
    test_case("One renaming", `Quick, bijection),
    test_case("Nested definition boundaries", `Quick, nested),
    test_case("Implicit position", `Quick, implicit_position),
    test_case("The written function header", `Quick, header),
    test_case("Different checking positions", `Quick, distinct_positions),
    replace(
      ~index=1,
      (
        "A path through a module member",
        "module A={let x=1} in module B={let x=2} in module P={module I=A} in let y=P.I.x in y",
        "A",
        "B",
      ),
    ),
    replace((
      "A constructor is shadowed",
      "type A=+Same(Int) in type B=+Other(Bool) in let x=Same(1) in x",
      "Other",
      "Same",
    )),
    replace((
      "A formerly missing alias",
      "type T=Int in let x:U=1 in x",
      "T",
      "U",
    )),
    replace((
      "A known part without a path for the whole",
      "let p = (a=1,b=2) in let y=p.a in y",
      "1",
      "3",
    )),
    test_case("Reuse after idle frames", `Quick, idle),
    test_case(
      "Slides, settings and deferred catch-up",
      `Quick,
      slides_and_settings,
    ),
  ],
);

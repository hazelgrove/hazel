/* Writing a gray group unchanged preserves types, marks, elaboration and
   value. Showing it has the same meaning. Hiding is an involution on the
   editor and neither toggle enters history. Arrows leave every position. */
open Haz3lcore;
open Web;
open Language;

module Inferred = Test_Inference;
module Written = Test_ImplicitQuantificationLaws;
module Gen = QCheck.Gen;

let require = (property, ok) =>
  ok || QCheck.Test.fail_reportf("%s", property);

let analyze =
  CachedStatics.init(
    ~settings=CoreSettings.on,
    ~is_dynamic_term=false,
    ~stitch=Fn.id,
    ~root=Exp,
  );

/* Check every original value and pattern, including missing correspondents. */
let same_types = (~instances, before, after) =>
  Id.Map.for_alli(before, ~f=(~key as id, ~data as _) =>
    switch (Inferred.type_at(before, id)) {
    | None => true
    | Some((ctx, ty)) =>
      let other = Id.Map.find(instances, id) |> Option.value(~default=id);
      Inferred.type_at(after, other)
      |> Option.exists(~f=((_, ty')) =>
           Typ.equal_up_to_aliases(ctx, ty, ty')
         );
    }
  );

/* Marks agree both in their location and kind, and in their messages. */
let same_marks = (~instances, before, after) =>
  Inferred.same_errors(~instances, before, after)
  && Inferred.same_marks(before, after);

/* Compare the checked terms with casts, list and constructor types intact. */
let same_elaboration = (a, b) =>
  Inferred.same_program(Inferred.single_arg(a), Inferred.single_arg(b));

/* Compare independently evaluated values, including for programs with errors. */
let same_value = (a, b) =>
  same_elaboration(Written.result(a), Written.result(b));

let same_meaning = (~instances, a: CachedStatics.t, b: CachedStatics.t) =>
  require("types", same_types(~instances, a.info_map, b.info_map))
  && require("marks", same_marks(~instances, a.info_map, b.info_map))
  && require("elaboration", same_elaboration(a.elaborated, b.elaborated))
  && require("result", same_value(a.elaborated, b.elaborated));

/* Each character step can be undone. Together the steps span the entire
   printed insertion, including the inside of a multi-character delimiter. */
let can_leave = (z, group: Inserted.t) => {
  let first = Piece.id(List.hd_exn(group.text));
  let last = Piece.id(List.last_exn(group.text));
  let edge = (d, id) =>
    Move.jump_to_side_of_id(d, z, id) |> Option.value_exn;
  let point =
    Zipper.Caret.point(Printer.measured_no_projectors(Zipper.zip(z)));
  let rec cross = (z, n) =>
    n == 0
      ? Poly.equal(point(z), point(edge(Right, last)))
      : Move.by_char(Right, z)
        |> Option.exists(~f=next =>
             Move.by_char(Left, next)
             |> Option.exists(~f=back =>
                  Poly.equal(point(back), point(z)) && cross(next, n - 1)
                )
           );
  cross(edge(Left, first), Token.length(Printer.of_segment(group.text)));
};

let history = (z, statics) => {
  let cell = CellEditor.Model.mk(Editor.Model.mk(z, ~root=Exp));
  let editor = {
    ...cell,
    editor: {
      ...cell.editor,
      statics,
    },
  };
  let pad = ScratchMode.Scratchpad.mk_code(~name="Check", ~editor, ());
  let editors: Editors.Model.t =
    Scratch({
      current: 0,
      scratchpads: [pad],
    });
  let m = Test_Undo.mk_model();
  let entry =
    Updated.return(
      History.Model.{
        state: m.current,
        focus: None,
      },
    );
  History.Model.{
    current: {
      ...m.current,
      editors,
      selection: Editors.Selection.default_selection(editors),
    },
    undo_stack: [entry],
    redo_stack: [entry],
  };
};

let toggle = m => Test_Undo.apply(m, Test_Undo.edit(ToggleExplicables));

/* A round trip preserves the actual zipper, piece ids, caret and both stacks. */
let reversible = (before: History.Model.t, shown: History.Model.t) => {
  let after = toggle(shown);
  let kept = (m: History.Model.t) =>
    phys_equal(m.undo_stack, before.undo_stack)
    && phys_equal(m.redo_stack, before.redo_stack);
  kept(shown)
  && kept(after)
  && Poly.equal(Test_Undo.zipper(before), Test_Undo.zipper(after));
};

let applications = QuickAndSlow.aim(~minimum=100, "type groups shown");
let labels = QuickAndSlow.aim(~minimum=100, "labels shown");

/* Reading the visible text, with no marks or stored molds, writes the
   same program. Readback creates new ids, so compare by structure here. */
let readable = (z, st: CachedStatics.t) => {
  let read =
    Printer.of_zipper(z)
    |> PersistentZipper.from_backup_text(~root=Exp)
    |> analyze;
  same_elaboration(st.elaborated, read.elaborated)
  && Inferred.same_marks(st.info_map, read.info_map)
  && same_value(st.elaborated, read.elaborated);
};

let instance_ids = groups =>
  List.fold(groups, ~init=Id.Map.empty, ~f=(ids, g: Inserted.t) =>
    switch (g.origin) {
    | TypeArguments =>
      QuickAndSlow.reach(applications);
      Id.Map.set(ids, ~key=g.site, ~data=Piece.id(List.last_exn(g.text)));
    | ExpectedLabel =>
      QuickAndSlow.reach(labels);
      ids;
    }
  );

/* Replacing a gray tile by its own text writes just that group. Check
   both the surviving marks and the actual saved program after the edit. */
let paste_writes_one = (shown, st: CachedStatics.t) => {
  let z = Test_Undo.zipper(shown);
  let g = List.hd_exn(z.inserted);
  let p = List.hd_exn(g.text);
  let written = {
    ...z,
    inserted: List.tl_exn(z.inserted),
  };
  let act = (m, a) => Test_Undo.apply(m, Test_Undo.edit(a));
  let selected = act(shown, Select(Tile(Id(Piece.id(p), Right))));
  let pasted =
    act(selected, Paste(Printer.of_segment([p]))) |> Test_Undo.zipper;
  let after = analyze(pasted);
  List.length(pasted.inserted) == List.length(written.inserted)
  && String.equal(
       PersistentZipper.to_string(pasted),
       PersistentZipper.to_string(written),
     )
  && String.equal(Printer.of_zipper(pasted), Printer.of_zipper(z))
  && same_elaboration(st.elaborated, after.elaborated)
  && Inferred.same_marks(st.info_map, after.info_map)
  && same_value(st.elaborated, after.elaborated);
};

let check_site = (z, st, (id, n)) => {
  let before = history(Move.jump_to_tile(z, id) |> Option.value_exn, st);
  let shown = toggle(before);
  let visible = Test_Undo.zipper(shown);
  let groups = visible.inserted;
  let explicit = {
    ...visible,
    inserted: [],
  };
  require("number of shown groups", List.length(groups) == n)
  && require("show then hide", reversible(before, shown))
  && require(
       "leave both ways",
       List.for_all(groups, ~f=can_leave(visible)),
     )
  && same_meaning(~instances=Id.Map.empty, st, analyze(visible))
  && same_meaning(~instances=instance_ids(groups), st, analyze(explicit))
  && require("visible text read back", readable(visible, st))
  && require("paste writes one", paste_writes_one(shown, st));
};

/* Independent witnesses from the elaboration and the tuple's matching.
   A missing suggestion must fail even if what remains happens to be right. */
let sites = (st: CachedStatics.t) => {
  let apps =
    Inferred.found_in(st.elaborated)
    |> Id.Map.keys
    |> List.map(~f=id => (id, 1));
  let tuples =
    Id.Map.to_alist(st.info_map)
    |> List.filter_map(~f=((id, info)) =>
         switch (info) {
         | Info.InfoExp({
             user_term,
             label_inference:
               Some(
                 MultiLabelInference({
                   introduced_labels: [_, ..._] as ls,
                   matched: [first, ..._],
                   _,
                 }),
               ),
             _,
           })
             when Id.equal(id, Exp.rep_id(user_term)) =>
           Some((first, List.length(ls)))
         | InfoPat({
             user_term,
             label_inference:
               Some(
                 MultiLabelInference({
                   introduced_labels: [_, ..._] as ls,
                   matched: [first, ..._],
                   _,
                 }),
               ),
             _,
           })
             when Id.equal(id, Pat.rep_id(user_term)) =>
           Some((first, List.length(ls)))
         | _ => None
         }
       );
  apps @ tuples;
};

/* Draw the two independent mechanisms together. The value generator supplies
   small closed terms. All labels are omitted, even at nested applications. */
let program = rs => {
  let names = Written.tuple_names(rs) @ ["last"];
  let fields =
    List.mapi(
      names,
      ~f=(i, l) => {
        let t: Written.typ = Gen.oneof_list([Written.Int, Written.Bool], rs);
        let v =
          Written.gen_exp(~ill=false, ref(0), Written.empty_env, 0, t, rs).
            implicit;
        let v = i == 0 && Poly.equal(t, Written.Int) ? "-" ++ v : v;
        let call = i == 0 ? v : "id(" ++ v ++ ")";
        let (ty, value) =
          switch (i == 0 ? 2 : Gen.int_bound(3, rs)) {
          | 0 => (Written.Option(t), "Some(" ++ call ++ ")")
          | 1 => (Written.List(t), "[" ++ call ++ "]")
          | _ => (t, call)
          };
        (
          l ++ "=" ++ Written.print(ty),
          i == 1 && Gen.bool(rs) ? "(" ++ value ++ " : String)" : value,
        );
      },
    );
  let tuple = xs => "(" ++ String.concat(~sep=",", xs) ++ ")";
  Inferred.id
  ++ "let p : "
  ++ tuple(List.map(fields, ~f=fst))
  ++ " = "
  ++ tuple(List.map(fields, ~f=snd))
  ++ (
    if (Gen.bool(rs)) {
      let vars =
        tuple(List.mapi(names, ~f=(i, _) => "v" ++ Int.to_string(i)));
      " in let " ++ vars ++ " = p in " ++ vars;
    } else {
      " in p";
    }
  );
};

let law = text => {
  let z = PersistentZipper.from_backup_text(text, ~root=Exp);
  let st = analyze(z);
  let targets = sites(st);
  require(
    "both kinds drawn",
    List.exists(targets, ~f=((_, n)) => n > 1)
    && List.exists(targets, ~f=((_, n)) => n == 1),
  )
  && List.for_all(targets, ~f=check_site(z, st));
};

/* Use the web editor, including the statics pass that follows an edit. */
let settings: Settings.t = {
  ...Settings.Model.init,
  core: {
    ...CoreSettings.on,
    assist: false,
  },
};

let editor = z =>
  CodeEditable.Model.mk(~statics=analyze(z), Editor.Model.mk(z, ~root=Exp));
let start = text => Test_Editing.parse_zipper(text) |> editor;
let zip = (m: CodeEditable.Model.t) => m.editor.state.zipper;
let step = (m, action) => {
  let u = CodeEditable.Update.update(~settings, Perform(action), m);
  CodeEditable.Update.calculate(
    ~settings=settings.core,
    ~is_edited=u.is_edit,
    ~dynamics=u.model.dynamics,
    ~is_dynamic_term=false,
    ~stitch=Fn.id,
    u.model,
  );
};
let run = (m, actions) => List.fold(actions, ~init=m, ~f=step);
let visible = (m, expected) =>
  Alcotest.(check(string, "visible", expected, Printer.of_zipper(zip(m))));
let source = (m, expected) =>
  Alcotest.(
    check(string, "written", expected, PersistentZipper.to_string(zip(m)))
  );
let left: Action.t = Move(Local(Left, ByChar));
let right: Action.t = Move(Local(Right, ByChar));
let select_left: Action.t = Select(Resize(Local(Left, ByChar)));
let with_id = () => start(Inferred.id ++ "i¦d(1)");

let rendered = () => {
  let m = with_id();
  let key: Util.Key.t = {
    key: D("F8"),
    code: "F8",
    sys: Mac,
    meta: Up,
    alt: Up,
    shift: Up,
    ctrl: Up,
  };
  let action =
    switch (CodeEditable.Selection.handle_key_event(~selection=(), m, key)) {
    | Some(Perform(ToggleExplicables)) => Action.ToggleExplicables
    | _ => Alcotest.fail("F8 did not toggle")
    };
  Alcotest.(
    check(
      bool,
      "sign at id",
      true,
      Explicables.hidden(zip(m), m.statics.info_map),
    )
  );
  let shown = step(m, action);
  visible(shown, Inferred.id ++ "id@<Int>(1)");
  module H = Virtual_dom_test_helpers.Node_helpers;
  let gray =
    CodeWithStatics.View.view(
      ~globals=Globals.Model.init(~settings, ()),
      shown,
    )
    |> H.unsafe_convert_exn
    |> H.select(~selector=".inserted .token")
    |> List.map(~f=H.inner_text)
    |> String.concat;
  Alcotest.(check(string, "gray tokens", "@<Int>", gray));
};

let change_argument = () => {
  let m =
    run(
      with_id(),
      [ToggleExplicables, Move(End), left, select_left, Paste("true")],
    );
  visible(m, Inferred.id ++ "id@<Bool>(true)");
  source(m, Inferred.id ++ "id(true)");
  visible(step(m, ToggleExplicables), Inferred.id ++ "id(true)");
};

let first_edit = () => {
  let m = run(with_id(), [ToggleExplicables, right, right, right, right]);
  let z = zip(m);
  Alcotest.(
    check(
      string,
      "walk inside",
      Inferred.id ++ "id@<I¦nt>(1)",
      Printer.of_zipper(~caret="¦", z),
    )
  );
  let page = history(z, m.statics);
  let edit = Test_Undo.apply(page, Test_Undo.insert("x"));
  Alcotest.(
    check(
      string,
      "written type",
      Inferred.id ++ "id@<Ixnt>(1)",
      PersistentZipper.to_string(Test_Undo.zipper(edit)),
    )
  );
  let undo = Test_Undo.apply(edit, Test_Undo.undo);
  Alcotest.(
    check(
      bool,
      "undo restores gray",
      true,
      Poly.equal(z, Test_Undo.zipper(undo)),
    )
  );
  let pasted =
    run(
      m,
      [right, right, select_left, select_left, select_left, Paste("Int")],
    );
  source(pasted, Inferred.id ++ "id@<Int>(1)");
};

let label = () => {
  let prefix = "let p : (x=Int,y=Int) = (";
  let m = run(start(prefix ++ "¦1,2) in p"), [ToggleExplicables]);
  visible(m, prefix ++ "x=1,y=2) in p");
  let edited = run(m, [left, select_left, Paste("x")]);
  visible(edited, prefix ++ "x=1,y=2) in p");
  source(edited, prefix ++ "x=1,2) in p");
};

let clipboard = () => {
  let shown = step(with_id(), ToggleExplicables);
  let group = List.hd_exn(zip(shown).inserted);
  let tile = Piece.id(List.hd_exn(group.text));
  let selected = step(shown, Select(Tile(Id(tile, Right))));
  Alcotest.(
    check(
      string,
      "copy",
      "@<Int>",
      Printer.copied(~shown=false, zip(selected)).text,
    )
  );
  let cut = step(selected, Cut);
  visible(cut, Inferred.id ++ "id(1)");
  source(cut, Inferred.id ++ "id(1)");
  visible(step(shown, Format(Spacing)), Inferred.id ++ "id(1)");
  visible(step(shown, Reparse), Inferred.id ++ "id(1)");
};

let saved = () => {
  let m = run(with_id(), [ToggleExplicables, right, right, right, right]);
  let z = zip(m);
  let written = Inferred.id ++ "id(1)";
  let saved = PersistentZipper.persist(z);
  Alcotest.(
    check(
      string,
      "reload",
      written,
      Printer.of_zipper(PersistentZipper.unpersist(saved, ~root=Exp)),
    )
  );
  Alcotest.(
    check(string, "backup", written, String.strip(saved.backup_text))
  );
  let agent =
    CompositionView.Public.print(
      ~info_map=m.statics.info_map,
      m.editor,
      AgentContext.Utils.init(),
    );
  Alcotest.(
    check(
      bool,
      "assistant source: " ++ agent,
      false,
      String.is_substring(agent, ~substring="@<"),
    )
  );
  let pad =
    ScratchMode.Scratchpad.mk_code(
      ~name="Shown",
      ~editor=CellEditor.Model.mk(m.editor),
      (),
    );
  let opened =
    Test_ExportAll.follow_share(
      pad,
      {
        current: 0,
        scratchpads: [],
      },
    );
  switch (List.hd_exn(opened.scratchpads).kind) {
  | Code({ editor, _ }) =>
    Alcotest.(
      check(string, "shared", written, CellEditor.Model.to_string(editor))
    )
  | _ => Alcotest.fail("share")
  };
};

let groups = () => {
  let k = "let k : poly a -> poly b -> (a,b) -> a = fun (x,_) -> x in ";
  let both = step(start(k ++ "¦k(1,true)"), ToggleExplicables);
  visible(both, k ++ "k@<Int>@<Bool>(1,true)");
  let second = run(both, List.init(10, ~f=_ => right) @ [Insert("x")]);
  source(second, k ++ "k@<Int>@<Bxool>(1,true)");
  let given = step(start(k ++ "k@<I¦nt>(1,true)"), ToggleExplicables);
  visible(given, k ++ "k@<Int>@<Bool>(1,true)");
  source(given, k ++ "k@<Int>(1,true)");
};

let nearby = () => {
  let m = run(start(Inferred.id ++ "So¦me(id(1))"), [ToggleExplicables]);
  visible(m, Inferred.id ++ "Some@<Int>(id(1))");
  let both = run(m, List.init(10, ~f=_ => right) @ [ToggleExplicables]);
  visible(both, Inferred.id ++ "Some@<Int>(id@<Int>(1))");
  let changed =
    run(both, [Move(End), left, left, select_left, Paste("true")]);
  visible(changed, Inferred.id ++ "Some@<Bool>(id@<Bool>(true))");
  source(changed, Inferred.id ++ "Some(id(true))");
};

let close_inside = () => {
  let m =
    run(
      with_id(),
      [ToggleExplicables, right, right, right, right, ToggleExplicables],
    );
  Alcotest.(
    check(
      string,
      "hide inside",
      Inferred.id ++ "id¦(1)",
      Printer.of_zipper(~caret="¦", zip(m)),
    )
  );
};

let probe = () => {
  let z = zip(with_id());
  let id = Indicated.index(z) |> Option.value_exn;
  let probed = Zipper.add_manual(id, Probe, z);
  let m = step(editor(probed), ToggleExplicables);
  Alcotest.(
    check(
      bool,
      "still probed",
      true,
      List.Assoc.mem(zip(m).refractors.manuals, id, ~equal=Id.equal),
    )
  );
  let folded = step(m, Test_Editing.fold);
  Alcotest.(
    check(bool, "folded", true, Test_Editing.has_fold(zip(folded)))
  );
  Alcotest.(
    check(
      bool,
      "no gray inside fold",
      false,
      String.is_substring(Printer.of_zipper(zip(folded)), ~substring="@<"),
    )
  );
};

let unavailable = () => {
  List.iter(
    [
      Inferred.pair ++ "pa¦ir(1,true)",
      "let poke : ((a -> Int) -> Int) -> Int = fun _ -> 1 in po¦ke(fun k -> (let g : b -> Int = fun y -> k(y) in 1))",
    ],
    ~f=text => {
      let m = start(text);
      Alcotest.(
        check(
          bool,
          "conflict or name escapes",
          false,
          Explicables.hidden(zip(m), m.statics.info_map),
        )
      );
      Alcotest.(
        check(
          bool,
          "no change",
          true,
          Poly.equal(zip(m), zip(step(m, ToggleExplicables))),
        )
      );
    },
  );
};

let adjacent = () => {
  let prefix =
    Inferred.id ++ "let add : (x=Int,y=Int) -> Int = fun (a,b) -> a+b in add(";
  let m =
    run(
      start(prefix ++ "i¦d(1),2)"),
      [ToggleExplicables, Move(End), left, ToggleExplicables],
    );
  visible(m, prefix ++ "x=id@<Int>(1),y=2)");
  source(m, prefix ++ "id(1),2)");
  let after = step(m, ToggleExplicables);
  visible(after, prefix ++ "id@<Int>(1),2)");
};

let pattern = () => {
  let prefix = "let add : (x=Int,y=Int) -> Int = fun (";
  let suffix = ") -> a+b in add(1,2)";
  let m = step(start(prefix ++ "¦a,b" ++ suffix), ToggleExplicables);
  visible(m, prefix ++ "x=a,y=b" ++ suffix);
  source(m, prefix ++ "a,b" ++ suffix);
  let explicit = {
    ...zip(m),
    inserted: [],
  };
  Alcotest.(
    check(
      bool,
      "same binding",
      true,
      same_meaning(~instances=Id.Map.empty, m.statics, analyze(explicit)),
    )
  );
};

let context = () => {
  let show = (input, expected) =>
    visible(step(start(input), ToggleExplicables), expected);
  let hole = step(start(Inferred.id ++ "i¦d(?) + 2"), ToggleExplicables);
  visible(hole, Inferred.id ++ "id@<?>(?) + 2");
  Alcotest.(
    check(
      bool,
      "type hole reads back",
      true,
      readable(zip(hole), hole.statics),
    )
  );
  show(
    "let p : [(x=Int,y=Int)] = [(1,¦2)] in p",
    "let p : [(x=Int,y=Int)] = [(x=1,y=2)] in p",
  );
  let first = "let first : (a,b) -> a = fun (x,_) -> x in ";
  let m = step(start(first ++ "f¦irst(1,true)"), ToggleExplicables);
  let t = Printer.of_zipper(zip(m));
  Alcotest.(
    check(
      string,
      "one application of two types",
      first ++ "first@<Int,Bool>(1,true)",
      String.substr_replace_all(t, ~pattern=", ", ~with_=","),
    )
  );
  Alcotest.(
    check(
      bool,
      "printed type group reads back",
      true,
      readable(zip(m), m.statics),
    )
  );
};

let editor_tests = {
  let quick = (name, f) => Alcotest.test_case(name, `Quick, f);
  [
    quick("second type group needs the first", groups),
    quick("nested sites refresh together", nearby),
    quick("hide from inside an insertion", close_inside),
    quick("probe and fold", probe),
    quick("names and conflicts", unavailable),
    quick("labels around a polymorphic call", adjacent),
    quick("labels on parameter patterns", pattern),
    quick("operator, list and multiple type arguments", context),
    quick("F8 and gray text", rendered),
    quick("change the argument under an inferred type", change_argument),
    quick(
      "edit one character and undo, paste the identical type",
      first_edit,
    ),
    quick("each label is independent", label),
    quick("copy, cut, format and reparse", clipboard),
    quick("save, share and assistant use source", saved),
  ];
};

let tests = (
  "Explicables",
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    ~parts=4,
    ~aims=[applications, labels],
    "Writing an insertion preserves meaning, hiding restores the editor, and the caret can leave both ways",
    QCheck.make(program, ~print=Fn.id),
    law,
  )
  @ editor_tests,
);

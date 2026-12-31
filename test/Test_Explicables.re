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
  && require("visible text read back", readable(visible, st));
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
  ++ " in p";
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

let tests = (
  "Explicables",
  QuickAndSlow.law(
    ~quick=2,
    ~count=100,
    ~parts=4,
    ~aims=[applications, labels],
    "Writing an insertion preserves meaning, hiding restores the editor, and the caret can leave both ways",
    QCheck.make(program, ~print=Fn.id),
    law,
  ),
);

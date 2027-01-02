/* Count the same action on a warm editor, including the first virtual
   DOM patch, without checking types or running a worker between keys.
   The individual views below are separate probes, not added to the total. */
open Haz3lcore;
open Web;
module Node = Virtual_dom.Vdom.Node;

let from_zipper = z => {
  let cell = Editor.Model.mk(~root=Exp, z) |> CellEditor.Model.mk;
  let pad = ScratchMode.Scratchpad.mk_code(~name="cost", ~editor=cell, ());
  let m = Test_Undo.mk_model();
  let editors: Editors.Model.t =
    Scratch({
      current: 0,
      scratchpads: [pad],
    });
  {
    ...m,
    current: {
      ...m.current,
      editors,
      selection: Editors.Selection.default_selection(editors),
    },
  };
};

let model = (z, token) => {
  let open_tile =
    Test_HighlightProjector.tile(token, Zipper.zip(z)) |> Option.value_exn;
  let z = Move.jump_to_side_of_id(Right, z, open_tile) |> Option.value_exn;
  from_zipper(z);
};

let view = (~globals, model: CodeEditable.Model.t) =>
  CodeEditable.View.view(
    ~globals,
    ~signal=_ => Ui_effect.Ignore,
    ~edit_mode=
      Editable({
        inject: _ => Ui_effect.Ignore,
        escape: _ => Ui_effect.Ignore,
        take_focus: _ => Ui_effect.Ignore,
        focus: Some(),
      }),
    ~lines=true,
    ~cull=true,
    ~shown=false,
    ~dynamics=model.dynamics,
    model,
  );

let probes = (~globals: Globals.t, model: CodeEditable.Model.t, run) => {
  let syntax = model.editor.syntax;
  let z = model.editor.state.zipper;
  let font_metrics = globals.live.font_metrics;
  let measured = syntax.measured;
  let info_map = model.statics.info_map;
  let probe = (name, f) => {
    ignore(EditorWork.take_work());
    f();
    run(name, EditorWork.take_work());
  };
  probe("text", () =>
    ignore(
      CodeViewable.view(
        ~globals,
        ~measured,
        ~term_data=syntax.term_data,
        ~shape_map=syntax.shape_map,
        ~refractor_rows=syntax.refractor_rows,
        ~buffer_ids=[],
        ~refine_sort=
          (id, mold_out) =>
            Language.Info.refine_sort_from_mold(~info_map, ~id, mold_out),
        syntax.segment,
      ),
    )
  );
  probe("numbers", () => ignore(LineNumbers.View.view(model, false, true)));
  probe("ends", () => ignore(ProbeStagger.row_ends_attr(measured)));
  probe("active", () =>
    ignore(CodeEditable.View.deco(~syntax, ~info_map, ~globals, z))
  );
  probe("caret", () => ignore(CaretDec.view(~font_metrics, ~measured, z)));
  probe("selection", () =>
    ignore(
      Highlight.selection(
        ~font_metrics,
        ~measured,
        ~shape_map=syntax.shape_map,
        z,
      ),
    )
  );
  probe("probes", () =>
    ignore(
      Arms.Refractors.all(
        ~font_metrics,
        ~syntax,
        ~completion=Arms.lazy_completion(z),
        z,
      ),
    )
  );
};

let prepare = (~prior=?, ~take, m: History.Model.t, action) => {
  let globals = m.current.globals;
  let globals = {
    ...globals,
    settings: {
      ...globals.settings,
      line_numbers: true,
    },
  };
  let draw = view(~globals);
  let initial = Page.Update.get_editor(m.current);
  let statics = Option.value(prior, ~default=initial.statics);
  let initial =
    switch (prior) {
    | None => initial
    | Some(statics) => {
        ...initial,
        statics,
        editor: {
          ...initial.editor,
          syntax: EditorWork.syntax(initial.editor.state.zipper, statics),
        },
      }
    };
  let before = initial.editor.syntax;
  let previous = draw(initial);
  ignore(Node.to_raw(previous));
  ignore(take());
  let changed = Test_Undo.apply(m, action);
  let action_work = take();
  let model = Page.Update.get_editor(changed.current);
  let z = model.editor.state.zipper;
  let pieces = Zipper.unselect_and_zip(z);
  let measure =
    Measured.of_program_segment(
      ~previous=initial.editor.syntax.measured,
      pieces,
      before.shape_map,
      before.refractor_rows,
    );
  let layout = take();
  let editor =
    Editor.Update.calculate(
      ~settings=globals.settings.core,
      ~autoprobe_mode=Off,
      ~is_edited=true,
      statics,
      Id.Map.empty,
      model.editor,
    );
  let syntax = take();
  let model = {
    ...model,
    editor,
    statics,
  };
  if (!phys_equal(measure, editor.syntax.measured)) {
    failwith("measurement was not the one displayed");
  };
  let patch = () => {
    let current = draw(model);
    let render = take();
    let patch = Node.Patch.create(~previous, ~current);
    let diff = take();
    if (Node.Patch.is_empty(patch)) {
      failwith("edit did not affect the view");
    };
    (render, diff);
  };
  (changed, patch, (action_work, layout, syntax), globals, model);
};

let count = (~prior=?, shape, n, label, m, action) => {
  let (changed, patch, (action_work, layout, syntax), globals, model) =
    prepare(~prior?, ~take=EditorWork.take_work, m, action);
  let output = (name, work) =>
    Stdlib.Printf.printf(" %s=%.0f%!", name, work);
  let z = model.editor.state.zipper;
  let editor = model.editor;
  let (render, diff) = patch();
  Stdlib.Printf.printf("key %s %d %s", shape, n, label);
  output("edit", action_work);
  output("measure", layout);
  output("syntax", syntax);
  output("view", render);
  output("patch", diff);
  probes(~globals, model, output);
  if (Option.is_some(prior)) {
    output("manuals", Float.of_int(List.length(z.refractors.manuals)));
    output(
      "selected",
      Float.of_int(List.length(editor.syntax.selection_ids)),
    );
  };
  Stdlib.print_newline();
  changed;
};

let measure = (shape, n) => {
  let (target, text) = EditorWork.drawing_program(~brackets=true, shape, n);
  let z = EditorWork.zipper_of(text);
  let m = model(z, target);
  let name = "x" ++ Int.to_string(n / 2);
  let letter = model(z, name);
  let key = count(shape, n);
  let edit = (a: Action.t): Page.Update.t => Globals(ActiveEditor(a));
  let test = (label, initial, action, expected) => {
    let after = key(label, initial, edit(action));
    if (!String.is_substring(Test_Undo.text_of(after), ~substring=expected)) {
      failwith("wrong edit for " ++ label);
    };
    after;
  };
  ignore(test("letter", letter, Insert("a"), name ++ "a"));
  ignore(test("open", m, Insert("("), target ++ "("));
  ignore(test("equals", m, Insert("="), target ++ "="));
  ignore(test("enter", m, Insert("\n"), target ++ "\n"));
  let next = Test_Undo.apply(m, edit(Move(Local(Right, ByChar))));
  let back = key("backspace", next, edit(Destruct(Local(Left, ByChar))));
  let src = Test_Undo.text_of(m);
  if (!
        String.equal(
          Test_Undo.text_of(back),
          String.substr_replace_first(
            src,
            ~pattern=target ++ ")",
            ~with_=target,
          ),
        )) {
    failwith("missed bracket");
  };
  let undo = key("undo", back, Test_Undo.undo);
  if (!String.equal(Test_Undo.text_of(undo), src)) {
    failwith("undo failed");
  };
  ignore(test("paste", m, Paste("123"), target ++ "123"));
};

/* A frame with the last type check still visible. Anchor a manual probe
   away from the key. Move a selection without changing the text as well. */
let with_marks = (shape, n) => {
  let (target, text) = EditorWork.drawing_program(~brackets=true, shape, n);
  let z = EditorWork.zipper_of(text);
  let id =
    Test_HighlightProjector.tile("10001", Zipper.zip(z)) |> Option.value_exn;
  let z = {
    ...z,
    refractors: {
      ...z.refractors,
      manuals: [(id, Refractors.mk_entry(Probe))],
    },
  };
  let m = model(z, target);
  let z = Page.Update.get_editor(m.current).editor.state.zipper;
  let statics = EditorWork.statics(~is_dynamic_term=false, z);
  (m, statics);
};

let decorated = (shape, n) => {
  let (m, statics) = with_marks(shape, n);
  Stdlib.Printf.printf(
    "marks warnings=%d errors=%d\n%!",
    List.length(statics.warning_ids),
    List.length(statics.error_ids),
  );
  let one = (label, a) =>
    ignore(
      count(~prior=statics, shape, n, label, m, Globals(ActiveEditor(a))),
    );
  one("decorated", Insert("1"));
  one("select", Select(Resize(Local(Left, ByToken))));
};

/* The dev test bundle preserves names. Count virtual-dom constructors
   and its diff walker, including visits that stop at physical equality. */
let drawing_counts = (shape, n) => {
  let (m, prior) = with_marks(shape, n);
  let (after, patch, _, _, _) =
    prepare(~prior, ~take=() => 0., m, Globals(ActiveEditor(Insert("1"))));
  let needle = Int.to_string(10000 + n / 2) ++ "1";
  if (!String.is_substring(Test_Undo.text_of(after), ~substring=needle)) {
    failwith("did not edit middle row");
  };
  let calls =
    EditorWork.call_counts(
      ["describe_line", "VirtualNode", "VirtualText", "walk"], () =>
      ignore(patch())
    );
  if (calls[2] == 0 || calls[3] == 0 || calls[4] == 0) {
    failwith("missing virtual-dom counters");
  };
  (calls[1], calls[2] + calls[3], calls[4], calls[0]);
};

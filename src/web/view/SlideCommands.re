open Haz3lcore;
open Js_of_ocaml;

let show_notice = message => {
  let d = Dom_html.document;
  let node = Dom_html.createDiv(d);
  node##.className := Js.string("command-notice");
  node##setAttribute(Js.string("role"), Js.string("status"));
  node##.textContent := Js.some(Js.string(message));
  Dom.appendChild(d##.body, node);
  () => Dom.removeChild(d##.body, node);
};

let notice = ref(show_notice);

/* Step into and Pin can name dynamically chosen functions far from the caret.
   The other gestures may need the row candidates for a new multi. */
let probe_sites = (key: CodeEditable.Update.t) =>
  switch (key) {
  | Perform(Probe(Pin(stack, id))) =>
    Some(List.map(stack, ~f=(f: Language.CallStack.frame) => f.id) @ [id])
  | Perform(Probe(StepInto(_, frame))) =>
    Some([frame.id, ...Option.to_list(frame.fn_def_id)])
  | Perform(Probe(ToggleManual | ToggleAuto | ToggleStatics)) => Some([])
  | TAB
  | ContextMenu(_)
  | DebugConsole(_)
  | Perform(
      Probe(RemoveAll) | Reparse | Buffer(_) | Paste(_) | Copy | Cut |
      Project(_) |
      Move(_) |
      Select(_) |
      Unselect |
      Destruct(_) |
      Insert(_) |
      Put_down |
      ApplyCompletion(_) |
      Introduce |
      Format(_) |
      AdjustIndent(_) |
      ToggleLineComment |
      Structural(_),
    ) =>
    None
  };

let reads_statics = (key: CodeEditable.Update.t): bool =>
  switch (key) {
  | TAB
  | ContextMenu(_)
  | DebugConsole(_)
  | Perform(
      Introduce | Buffer(Set(TyDi) | Accept) |
      Move(Goal(BindingSiteOfIndicatedVar | NextProblem(_))) |
      Project(SetIndicated(_)) |
      Probe(ToggleManual | ToggleAuto | ToggleStatics | StepInto(_) | Pin(_)),
    ) =>
    true
  | Perform(
      Probe(RemoveAll) | Reparse | Buffer(Set(LLM(_)) | Clear) | Paste(_) |
      Copy |
      Cut |
      Project(
        SampleFocus(_) | RemoveIndicated | NewlineInString | JoinTextLines(_) |
        SetSyntax(_) |
        SetModel(_) |
        Focus(_) |
        Escape(_) |
        EscapeToLineEnd(_),
      ) |
      Move(
        Start | End | Line(_) | Local(_) | Vertical(_) | Point(_) |
        Goal(Hole(_) | TileId(_)),
      ) |
      Select(_) |
      Unselect |
      Destruct(_) |
      Insert(_) |
      Put_down |
      ApplyCompletion(_) |
      Format(_) |
      AdjustIndent(_) |
      ToggleLineComment |
      Structural(_),
    ) =>
    false
  };

let needs = (~pending, key: CodeEditable.Update.t) =>
  pending && reads_statics(key);

let still_here =
    (
      command: CodeEditable.Update.t,
      cursor: Zipper.t,
      model: CodeEditable.Model.t,
    ) => {
  let z = Zipper.clear_unparsed_buffer(model.editor.state.zipper);
  Poly.equal(cursor.caret, z.caret)
  && Poly.equal(cursor.selection, z.selection)
  && Poly.compare(cursor.relatives, z.relatives) == 0
  /* An outstanding sample can arrive while Tab waits. Only
     gestures on a particular sample depend on that focus. */
  && (
    switch (command) {
    | Perform(Probe(Pin(_) | StepInto(_))) =>
      Poly.equal(cursor.refractors.sample_focus, z.refractors.sample_focus)
    | TAB
    | ContextMenu(_)
    | DebugConsole(_)
    | Perform(
        Probe(ToggleManual | ToggleAuto | ToggleStatics | RemoveAll) | Reparse |
        Buffer(_) |
        Paste(_) |
        Copy |
        Cut |
        Project(_) |
        Move(_) |
        Select(_) |
        Unselect |
        Destruct(_) |
        Insert(_) |
        Put_down |
        ApplyCompletion(_) |
        Introduce |
        Format(_) |
        AdjustIndent(_) |
        ToggleLineComment |
        Structural(_),
      ) =>
      true
    }
  );
};

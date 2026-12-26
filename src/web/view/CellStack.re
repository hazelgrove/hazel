open Haz3lcore;
open Util;

/* Only open items have editors. The first saved id breaks ties when a
   caret is exactly between two items. An open item that is not an item
   of the program right now has an id here, and no pane. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  ids: list(Id.t),
  panes: list((Id.t, CodeEditable.Model.t)),
};
let restore = ids => {
  ids,
  panes: [],
};
let empty = restore([]);
let active = (s, id) => Option.exists(List.hd(s.ids), ~f=Id.equal(id));
let pane = (s, id) => List.Assoc.find(s.panes, id, ~equal=Id.equal);
let select = (s, id) => {
  ...s,
  ids: [id, ...List.filter(s.ids, ~f=i => !Id.equal(i, id))],
};
let divide = (s, e: Editor.t) =>
  Program.divide(
    ~root=e.root,
    ~prefer=?List.hd(s.ids),
    Program.whole(e.state.zipper),
  );

/* The whole editor already did the type check and evaluation. A copy
   needs layout for local clicks and selections. Keep the binding and
   call information even for ids outside it. Never catch up on a copy. */
let refresh = (s, whole: CellEditor.Model.t) =>
  switch (s.ids) {
  | [] => empty
  | [_, ..._] =>
    let w = whole.editor;
    let p = divide(s, w.editor);
    switch (Program.active(p)) {
    | None => empty
    | Some(current) =>
      /* A jump may have opened another editor. Keep focus requests for
         specific probes and textareas ahead of the ordinary caret. */
      if (!active(s, current.id) && Option.is_none(FocusEffect.scheduled^)) {
        FocusEffect.schedule_cell();
      };
      let wanted = select(s, current.id);
      let panes =
        List.filter_map(Program.cells(p), ~f=c =>
          if (!List.mem(wanted.ids, c.id, ~equal=Id.equal)) {
            None;
          } else {
            let root = c.root;
            let zipper = Program.for_editor(c);
            let prev = pane(s, c.id);
            let local =
              Option.value_or_thunk(prev, ~default=() =>
                CodeEditable.Model.mk(Editor.Model.mk(~root, zipper))
              );
            let old = local.editor;
            let same =
              Segment.same_pieces(
                Zipper.zip(old.state.zipper),
                Zipper.zip(zipper),
              );
            let zipper =
              same && !Id.equal(c.id, current.id)
                ? {
                  ...old.state.zipper,
                  refractors: zipper.refractors,
                }
                : zipper;
            let syntax =
              CachedSyntax.calculate(
                ~root,
                ~show_implicit_quantifiers=
                  w.editor.syntax.shape_show_implicit_quantifiers,
                zipper,
                w.statics.info_map,
                w.dynamics,
                ~elaborated=Some(w.statics.elaborated),
                same ? old.syntax : CachedSyntax.mark_old(old.syntax),
              );
            let here = List.filter(~f=id => Id.Map.mem(syntax.term_data, id));
            let statics = {
              ...w.statics,
              error_ids: here(w.statics.error_ids),
              warning_ids: here(w.statics.warning_ids),
              catch_up: None,
            };
            /* The column that up and down keep to is the caret's: an edit of
               the program has cleared it there, not on the copy. */
            let state =
              Id.equal(c.id, current.id) ? w.editor.state : old.state;
            let editor = {
              ...old,
              syntax,
              state: {
                ...state,
                zipper,
              },
            };
            Some((
              c.id,
              {
                ...local,
                editor,
                statics,
                dynamics: w.dynamics,
              },
            ));
          }
        );
      {
        /* An item without a pane stays open: an unfinished delimiter or a
           selection can put it inside another item for a while. */

        ...wanted,
        panes,
      };
    };
  };

[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | Open(Id.t)
  | Join
  | Close(Id.t)
  | Leave(Id.t, Direction.t)
  | In(Id.t, CodeEditable.Update.t);

let update = (~settings, action, s, whole: CellEditor.Model.t) => {
  open Updated;
  let stay = () => return_quiet((s, whole));
  let focus = (s, whole) => {
    FocusEffect.schedule_cell();
    /* Logged, or a replay would have no editor for the edits in it. */
    return_quiet(
      ~recalculate=true,
      ~scroll=Always,
      ~logged=true,
      (s, whole),
    );
  };
  let move = id => {
    let result =
      CellEditor.Update.update(
        ~settings,
        ~mode=Editable,
        MainEditor(Perform(Move(Goal(TileId(id))))),
        whole,
      );
    focus(select(s, id), result.model);
  };
  let put = (id, local: CodeEditable.Model.t) => {
    let w = whole.editor.editor;
    let p = divide(s, w);
    let zipper = local.editor.state.zipper;
    let cell =
      Program.from_editor({
        root: local.editor.root,
        id,
        zipper,
      });
    Option.map(Program.place(cell, p), ~f=zipper =>
      CellEditor.Model.with_editor(
        {
          ...w,
          state: {
            ...local.editor.state,
            zipper,
          },
        },
        whole,
      )
    );
  };
  let leave = (id, d, col, otherwise) => {
    let ordered = Direction.equal(d, Right) ? s.panes : List.rev(s.panes);
    switch (List.drop_while(ordered, ~f=((i, _)) => !Id.equal(i, id))) {
    | [_, (next, local), ..._] =>
      let old = local.editor.state.zipper;
      let edge =
        Zipper.unzip(~direction=Direction.toggle(d), Zipper.zip(old));
      let edge = {
        ...edge,
        refractors: old.refractors,
      };
      let zipper =
        switch (col) {
        | None => edge
        | Some(col) =>
          let measured = local.editor.syntax.measured;
          let row =
            Direction.equal(d, Right) ? 0 : max(0, measured.total_rows - 1);
          Option.value(
            Move.to_point(
              ~measured,
              ~goal={
                row,
                col,
              },
              edge,
            ),
            ~default=edge,
          );
        };
      let local = {
        ...local,
        editor: {
          ...local.editor,
          state: {
            zipper,
            col_target: col,
          },
        },
      };
      focus(
        select(s, next),
        Option.value(put(next, local), ~default=whole),
      );
    /* The first and last cell have no further neighbour. */
    | []
    | [_] => otherwise()
    };
  };
  switch (action) {
  | Join => focus(empty, whole)
  | Open(id) => move(id)
  | Close(id) =>
    let rest = {
      ...s,
      ids: List.filter(s.ids, ~f=i => !Id.equal(i, id)),
    };
    if (!active(s, id)) {
      focus(rest, whole);
    } else {
      switch (
        List.find_map(rest.ids, ~f=i =>
          Option.map(pane(s, i), ~f=local => (i, local))
        )
      ) {
      | Some((next, local)) =>
        focus(
          select(rest, next),
          Option.value(put(next, local), ~default=whole),
        )
      /* None that is shown is left. */
      | None => focus(empty, whole)
      };
    };
  | Leave(id, d) => leave(id, d, None, stay)
  | In(id, a) =>
    switch (pane(s, id)) {
    | None => stay()
    | Some(local) =>
      let was_active = active(s, id);
      let s = select(s, id);
      let with_pane = local => {
        ...s,
        panes:
          List.map(s.panes, ~f=((i, m)) =>
            (i, Id.equal(i, id) ? local : m)
          ),
      };
      let navigate = () => {
        let* local = CodeEditable.Update.update(~settings, a, local);
        (with_pane(local), Option.value(put(id, local), ~default=whole));
      };
      switch (a) {
      | Perform(Move(Vertical(v, ByChar)))
          when Selection.is_empty(local.editor.state.zipper.selection) =>
        let measured = local.editor.syntax.measured;
        let { row, col }: Point.t =
          Zipper.Caret.point(measured, local.editor.state.zipper);
        let col = Option.value(local.editor.state.col_target, ~default=col);
        switch (v) {
        | Up when row == 0 => leave(id, Left, Some(col), navigate)
        | Down when row == measured.total_rows - 1 =>
          leave(id, Right, Some(col), navigate)
        | Up
        | Down => navigate()
        };
      /* The end hole is not drawn, and is taken off again after the move:
         stepping over it would leave the caret where it is. */
      | Perform(Move(Local(Right, ByChar)))
          when
            Selection.is_empty(local.editor.state.zipper.selection)
            && Program.before_padding(id, local.editor.state.zipper) =>
        leave(id, Right, None, stay)
      | Perform(
          Move(Start | End | Line(_) | Vertical(_) | Local(_) | Point(_)) |
          Select(_) |
          Unselect |
          Project(
            SetModel(_) | ResetModel(_) | SetSyntax(_) | Escape(_) |
            EscapeToLineEnd(_) |
            Focus(_) |
            JoinTextLines(_),
          ),
        )
      | ContextMenu(_) => navigate()
      /* Edits, probes and non-local navigation see the whole document. */
      | Perform(
          Move(Goal(_)) | Reparse | Buffer(_) | Paste(_) | Copy | Cut |
          Destruct(_) |
          Insert(_) |
          Put_down |
          ApplyCompletion(_) |
          Introduce |
          Probe(_) |
          Format(_) |
          AdjustIndent(_) |
          ToggleLineComment |
          Structural(_) |
          Project(
            SampleFocus(_) | SetIndicated(_) | RemoveIndicated |
            NewlineInString,
          ),
        )
      | TAB
      | DebugConsole(_) =>
        let* whole =
          CellEditor.Update.update(
            ~settings,
            ~mode=Editable,
            MainEditor(a),
            was_active
              ? whole : Option.value(put(id, local), ~default=whole),
          );
        /* The action closes a menu, and the menu is the copy's. */
        (
          with_pane({
            ...local,
            context_menu: None,
          }),
          whole,
        );
      };
    }
  };
};

open Haz3lcore;
open Util;

/* Only open items have editors. The first saved id breaks ties when a
   caret is exactly between two items. An open item that is not an item
   of the program right now has an id here, and no pane. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  zoom: option(Id.t),
  ids: list(Id.t),
  panes: list((Id.t, CodeEditable.Model.t)),
};
let restore = (~zoom=?, ids) => {
  zoom,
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
/* The same cuts work for a program and for the members of a module.
   Moving to a binding outside the module leaves the zoom. */
let scope = (s, e: Editor.t) => {
  let z = e.state.zipper;
  switch (s.zoom) {
  | None => (s, e.root, z, Fn.id)
  | Some(body) =>
    switch (Program.within(body, z)) {
    | None => (empty, e.root, z, Fn.id)
    | Some((members, put)) => (s, Sort.Mod, members, put)
    }
  };
};
/* A move made on a copy bypasses Editor.Update.update on the whole.
   It cancels a pending offer there too. The displayed layout includes
   the old suggestion until the next calculation. */
let moved = (whole: CellEditor.Model.t, state: Editor.Model.state) => {
  let w = whole.editor.editor;
  let syntax =
    Selection.is_buffer(w.state.zipper.selection)
      ? CachedSyntax.mark_old(w.syntax) : w.syntax;
  CellEditor.Model.with_editor(
    {
      ...w,
      state,
      awaiting_offer: false,
      syntax,
    },
    whole,
  );
};

let enter = (~prefer=?, body, whole: CellEditor.Model.t) => {
  let z = Buffer.buffer_clear(whole.editor.editor.state.zipper);
  /* Returning to a zoom after an unrelated edit should not open
     the first member when another one was active. */
  let member =
    prefer
    |> Option.filter(~f=id => !Id.equal(body, id))
    |> Option.bind(~f=Move.jump_to_tile(z, _))
    |> Option.filter(~f=z => Option.is_some(Program.within(body, z)));
  (
    switch (member) {
    | Some(_) => member
    | None =>
      Move.jump_to_side_of_id(Left, z, body)
      |> Option.bind(~f=Move.by_char(Right))
      |> Option.filter(~f=z => Option.is_some(Program.within(body, z)))
    }
  )
  |> Option.map(~f=zipper =>
       moved(
         whole,
         {
           zipper,
           col_target: None,
         },
       )
     );
};

/* A row command can land outside the visible module, as can the old
   caret restored by undo. Only explicit navigation should leave a live
   zoom. If the brace itself is gone, scope will fall back to the slide. */
let keep_zoom = (s, whole: CellEditor.Model.t) =>
  switch (s.zoom) {
  | Some(body)
      when
        Option.is_none(
          Program.within(body, whole.editor.editor.state.zipper),
        ) =>
    Option.value(
      enter(~prefer=?List.hd(s.ids), body, whole),
      ~default=whole,
    )
  | Some(_)
  | None => whole
  };
let divide = (s, root, z) =>
  switch (s.zoom) {
  | Some(id)
      /* A temporarily empty member list also displays the body. Only
         an explicit whole-module view has no member ids to restore. */
      when
        List.equal(Id.equal, s.ids, [id]) || List.is_empty(Zipper.zip(z)) =>
    let current: Program.cell = {
      root,
      id,
      zipper: z,
    };
    (
      [current],
      Some(current),
      ((_, z) => Some(Program.from_editor(~first=true, current, z).zipper)),
    );
  /* Outside zoom or showing individual members. */
  | Some(_)
  | None =>
    let p =
      Program.divide(~root, ~prefer=?List.hd(s.ids), Program.whole(z));
    (
      Program.cells(p),
      Program.active(p),
      ((id, z) => Program.place_editor(id, z, p)),
    );
  };

let pane_statics = (syntax: CachedSyntax.t, statics: CachedStatics.t) => {
  let here = List.filter(~f=id => Id.Map.mem(syntax.term_data, id));
  {
    ...statics,
    error_ids: here(statics.error_ids),
    warning_ids: here(statics.warning_ids),
    catch_up: None,
  };
};

/* The whole editor already did the type check and evaluation. A copy
   needs layout for local clicks and selections. Keep the binding and
   call information even for ids outside it. Never catch up on a copy. */
let refresh = (previous, whole: CellEditor.Model.t) => {
  /* A jump can replace the focused DOM node, including on the way
     out of a zoom. Keep more specific probe and textarea requests. */
  let refocus = () =>
    if (Option.is_none(FocusEffect.scheduled^)) {
      FocusEffect.schedule_cell();
    };
  let w = whole.editor;
  let (s, root, z, _) = scope(previous, w.editor);
  switch (s.ids) {
  | [] =>
    if (!List.is_empty(previous.ids)) {
      refocus();
    };
    empty;
  | [_, ..._] =>
    let (cells, current, _) = divide(s, root, z);
    switch (current) {
    | None =>
      refocus();
      empty;
    | Some(current) =>
      if (!active(s, current.id)) {
        refocus();
      };
      let wanted = select(s, current.id);
      let panes =
        List.filter_mapi(cells, ~f=(i, c: Program.cell) =>
          if (!List.mem(wanted.ids, c.id, ~equal=Id.equal)) {
            None;
          } else {
            let root = c.root;
            let zipper = Program.for_editor(~first=i == 0, c);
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
                PageStatics.of_cache(w.statics),
                w.dynamics,
                same ? old.syntax : CachedSyntax.mark_old(old.syntax),
              );
            /* The whole edit owns the live drawers and receives their
               measurements. Use only those anchored in this copy. */
            let here = id => Id.Map.mem(syntax.term_data, id);
            let drawers = w.editor.syntax.drawers;
            let syntax =
              CachedSyntax.with_drawers(
                zipper,
                {
                  steps:
                    Option.filter(drawers.steps, ~f=d =>
                      here(d.content.probe_id)
                    ),
                  proofs: Id.Map.filter_keys(drawers.proofs, ~f=here),
                },
                syntax,
              );
            let statics = pane_statics(syntax, w.statics);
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
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | Open(Id.t)
  | Zoom(Id.t)
  | ZoomOut
  | Join
  | Close(Id.t)
  | Leave(Id.t, Direction.t)
  | In(Id.t, CodeEditable.Update.t)
  | Here(CodeEditable.Update.t);

/* What means a place in the pane it was made on: a point of its layout,
   or a projector by its index. The rest is done at the caret or names
   what it is about by id. */
let on_pane: CodeEditable.Update.t => bool =
  fun
  | Perform(
      Move(Point(_)) | Select(PointToPoint(_) | Resize(Point(_))) |
      Project(
        SetModel(_) | ResetModel(_) | SetSyntax(_) | Focus(_) | Escape(_) |
        EscapeToLineEnd(_) |
        JoinTextLines(_),
      ),
    ) =>
    true
  | Perform(
      Move(Start | End | Line(_) | Vertical(_) | Local(_) | Goal(_)) |
      Select(
        All | Smart(_) | Tile(_) | Term(_) | ToggleFocus | SetFocus(_) |
        Resize(Start | End | Line(_) | Vertical(_) | Local(_) | Goal(_)),
      ) |
      Project(
        SampleFocus(_) | SetIndicated(_) | RemoveIndicated | NewlineInString,
      ) |
      Reparse |
      Buffer(_) |
      Paste(_) |
      Copy |
      Cut |
      Unselect |
      Destruct(_) |
      Insert(_) |
      Put_down |
      ApplyCompletion(_) |
      Introduce |
      Rename(_) |
      Probe(_) |
      Format(_) |
      AdjustIndent(_) |
      ToggleLineComment |
      EditEntries(_) |
      Structural(_),
    )
  | RenameField(_)
  | ContextMenu(_)
  | TAB
  | CopySelection(_)
  | DebugConsole(_) => false;

let rec dispatch = (~settings, action, s, whole: CellEditor.Model.t) => {
  open Updated;
  let stay = () => return_quiet((s, whole));
  let clear_rename = (c: CellEditor.Model.t) =>
    Option.is_none(c.editor.rename)
      ? c
      : {
        ...c,
        editor: {
          ...c.editor,
          rename: None,
        },
      };
  let focus = (s, whole) => {
    let s = {
      ...s,
      panes:
        List.map(s.panes, ~f=((i, p: CodeEditable.Model.t)) =>
          (
            i,
            Option.is_none(p.rename)
              ? p
              : {
                ...p,
                rename: None,
              },
          )
        ),
    };
    FocusEffect.schedule_cell();
    /* Logged, or a replay would have no editor for the edits in it. */
    return_quiet(
      ~recalculate=true,
      ~scroll=Always,
      ~logged=true,
      (s, clear_rename(whole)),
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
    /* Opening a row outside a zoom is explicit navigation. Select
       the requested cell in the new scope, before refresh. */
    let (scope, _, _, _) = scope(s, result.model.editor.editor);
    focus(select(scope, id), result.model);
  };
  let put = (~whole=whole, id, local: CodeEditable.Model.t) => {
    let w = whole.editor.editor;
    let (s, root, z, put_back) = scope(s, w);
    let (_, _, place) = divide(s, root, z);
    let zipper = local.editor.state.zipper;
    /* The program as it is, if the item is gone from it. */
    Option.value_map(place(id, zipper), ~default=whole, ~f=zipper =>
      moved(
        whole,
        {
          ...local.editor.state,
          zipper: put_back(zipper),
        },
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
      focus(select(s, next), put(next, local));
    /* The first and last cell have no further neighbour. */
    | []
    | [_] => otherwise()
    };
  };
  /* All of what the stack is a view of: the module, or the program. */
  let join = () =>
    switch (s.zoom) {
    | None => focus(empty, whole)
    | Some(body) => focus(restore(~zoom=body, [body]), whole)
    };
  switch (action) {
  | ZoomOut => focus(empty, whole)
  | Zoom(body) =>
    switch (enter(body, whole)) {
    | None => stay()
    | Some(editor) => focus(restore(~zoom=body, [body]), editor)
    }
  | Join => join()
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
      | Some((next, local)) => focus(select(rest, next), put(next, local))
      /* None that is shown is left. */
      | None => join()
      };
    };
  | Leave(id, d) => leave(id, d, None, stay)
  | Here(a) =>
    switch (List.find(s.ids, ~f=id => Option.is_some(pane(s, id)))) {
    | Some(id) => dispatch(~settings, In(id, a), s, whole)
    | None =>
      let* whole =
        CellEditor.Update.update(
          ~settings,
          ~mode=Editable,
          MainEditor(a),
          whole,
        );
      (s, whole);
    }
  | In(id, a) =>
    switch (pane(s, id)) {
    | None => on_pane(a) ? stay() : dispatch(~settings, Here(a), s, whole)
    | Some(local) =>
      let was_active = active(s, id);
      let s = select(s, id);
      let with_pane = (~s=s, local) => {
        ...s,
        panes:
          List.map(s.panes, ~f=((i, m)) =>
            (i, Id.equal(i, id) ? local : m)
          ),
      };
      let navigate = () => {
        /* A pane never catches up on its own fragment, so catch up on
           the whole program when a local query (e.g. menu or smart
           selection) needs current statics. */
        let (s, local, whole) =
          if (CachedStatics.outdated(whole.editor.statics)
              && CodeEditable.Update.reads_statics(a, local)) {
            let statics =
              CachedStatics.up_to_date(
                whole.editor.editor.state.zipper,
                whole.editor.statics,
              );
            let whole = {
              ...whole,
              editor: {
                ...whole.editor,
                statics,
              },
            };
            let refresh_pane = (p: CodeEditable.Model.t) => {
              ...p,
              statics: pane_statics(p.editor.syntax, statics),
            };
            let s = {
              ...s,
              panes:
                List.map(s.panes, ~f=((i, p)) => (i, refresh_pane(p))),
            };
            (s, refresh_pane(local), whole);
          } else {
            (s, local, whole);
          };
        let* local = CodeEditable.Update.update(~settings, a, local);
        (with_pane(~s, local), put(~whole, id, local));
      };
      /* A suggestion is cleared before deletion and therefore does
         not protect a hidden brace. Check the actual module, since a
         member edge may be well inside it. */
      let with_zoom = f =>
        Option.bind(
          s.zoom,
          ~f=body => {
            let w = was_active ? whole : put(id, local);
            let state = w.editor.editor.state;
            let cleared = Buffer.buffer_clear(state.zipper);
            let had_buffer = Selection.is_buffer(state.zipper.selection);
            Option.bind(Program.within(body, cleared), ~f=((z, put_body)) =>
              f(~body, ~w, ~state, ~cleared, ~had_buffer, z, put_body)
            );
          },
        );
      let block = (~w, ~state, ~cleared, ~had_buffer) =>
        Some((
          `Block(had_buffer),
          moved(
            w,
            {
              ...state,
              zipper: cleared,
            },
          ),
        ));
      let at_brace = (~escape_inner=false, d) =>
        with_zoom((~body as _, ~w, ~state, ~cleared, ~had_buffer, z, _) => {
          let probe = escape_inner ? Zipper.Caret.set(Outer, z) : z;
          Selection.is_empty(z.selection)
          && Option.is_none(Move.by_char(d, probe))
            ? block(~w, ~state, ~cleared, ~had_buffer) : None;
        });
      let on_brace_line = () =>
        with_zoom((~body, ~w, ~state, ~cleared, ~had_buffer, _, _) => {
          let measured = w.editor.editor.syntax.measured;
          switch (Measured.find_by_id(body, measured)) {
          | None => None
          | Some(span) =>
            let focus = Zipper.Caret.point(measured, cleared);
            let anchor =
              Zipper.selection_anchor_point(measured, cleared)
              |> Option.value(~default=focus);
            let first = min(focus.row, anchor.row);
            let last = max(focus.row, anchor.row);
            first == span.origin.row || last == span.last.row
              ? block(~w, ~state, ~cleared, ~had_buffer) : None;
          };
        });
      let line_left = () =>
        with_zoom((~body, ~w, ~state, ~cleared, ~had_buffer, z, put_body) =>
          if (!Selection.is_empty(z.selection)) {
            None;
          } else if (Option.is_none(Move.by_char(Left, z))) {
            block(~w, ~state, ~cleared, ~had_buffer);
          } else {
            let measured = w.editor.editor.syntax.measured;
            switch (Measured.find_by_id(body, measured)) {
            | Some(span)
                when
                  Zipper.Caret.point(measured, cleared).row == span.origin.row =>
              /* On the same line as the hidden opening brace, bound
                 line deletion to the body so it stops at the brace. */
              switch (Select.to_linebreak(Left, z)) {
              | Some(sel) when !Selection.is_empty(sel.selection) =>
                Some((
                  `Edit,
                  moved(
                    w,
                    {
                      ...state,
                      zipper: put_body(sel),
                    },
                  ),
                ))
              | Some(_)
              | None => block(~w, ~state, ~cleared, ~had_buffer)
              }
            | Some(_)
            | None => None
            };
          }
        );
      let protected =
        switch (a) {
        | Perform(Destruct(Local(d, ByChar | BySmart))) => at_brace(d)
        /* ByToken escapes Inner(_) to Outer before deleting to the left. */
        | Perform(Destruct(Local(d, ByToken))) =>
          at_brace(~escape_inner=Direction.equal(d, Left), d)
        | Perform(Destruct(Line(Left))) => line_left()
        /* Shift+Backspace outside leading spaces falls through to Backspace. */
        | Perform(AdjustIndent(_, AtBoundary)) => at_brace(Left)
        /* Cut with an empty selection is also Backspace. */
        | Perform(Cut) => at_brace(Left)
        | Perform(ToggleLineComment) => on_brace_line()
        | Perform(
            Destruct(Line(Right)) | AdjustIndent(_, Always) | Move(_) |
            Select(_) |
            Unselect |
            Reparse |
            Buffer(_) |
            Paste(_) |
            Copy |
            Insert(_) |
            Put_down |
            ApplyCompletion(_) |
            Introduce |
            Probe(_) |
            Format(_) |
            EditEntries(_) |
            Rename(_) |
            Structural(_) |
            Project(_),
          )
        | CopySelection(_)
        | ContextMenu(_)
        | RenameField(_)
        | TAB
        | DebugConsole(_) => None
        };
      let run_whole = target => {
        let* whole =
          CellEditor.Update.update(
            ~settings,
            ~mode=Editable,
            MainEditor(a),
            target,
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
      switch (protected) {
      | Some((`Block(recalculate), w)) =>
        return_quiet(~recalculate, (s, w))
      | Some((`Edit, w)) => run_whole(w)
      | None =>
        switch (a) {
        /* Here has resolved the active pane, including any previous keys
           since the last draw. */
        | Perform(Move(move)) =>
          switch (
            CodeEditable.View.move_handoff(
              ~takes=CellEditor.Update.takes(Editable),
              local,
              move,
            )
          ) {
          | Some(`Escape(d)) => leave(id, d, None, stay)
          | Some(`Action(action)) =>
            dispatch(~settings, In(id, action), s, whole)
          | None =>
            switch (move) {
            | Vertical(v, ByChar)
                when Selection.is_empty(local.editor.state.zipper.selection) =>
              let measured = local.editor.syntax.measured;
              let { row, col }: Point.t =
                Zipper.Caret.point(measured, local.editor.state.zipper);
              let col =
                Option.value(local.editor.state.col_target, ~default=col);
              switch (v) {
              | Up when row == 0 => leave(id, Left, Some(col), navigate)
              | Down when row == measured.total_rows - 1 =>
                leave(id, Right, Some(col), navigate)
              | Up
              | Down => navigate()
              };
            /* The end hole is not drawn, and is taken off again after the move:
               stepping over it would leave the caret where it is. */
            | Local(Right, ByChar | ByToken)
                when
                  Selection.is_empty(local.editor.state.zipper.selection)
                  && Program.before_padding(id, local.editor.state.zipper) =>
              leave(id, Right, None, stay)
            | Start
            | End
            | Line(_)
            | Vertical(_)
            | Local(_)
            | Point(_) => navigate()
            | Goal(_) => run_whole(was_active ? whole : put(id, local))
            }
          }
        | Perform(
            Select(_) | Unselect |
            Project(
              SetModel(_) | ResetModel(_) | SetSyntax(_) | Escape(_) |
              EscapeToLineEnd(_) |
              Focus(_) |
              JoinTextLines(_),
            ),
          )
        | CopySelection(_)
        | ContextMenu(_) => navigate()
        /* Edits, probes and non-local navigation see the whole document. */
        | Perform(
            Reparse | Buffer(_) | Paste(_) | Copy | Cut | Destruct(_) |
            Insert(_) |
            Put_down |
            ApplyCompletion(_) |
            Introduce |
            Probe(_) |
            Format(_) |
            AdjustIndent(_) |
            ToggleLineComment |
            EditEntries(_) |
            Rename(_) |
            Structural(_) |
            Project(
              SampleFocus(_) | SetIndicated(_) | RemoveIndicated |
              NewlineInString,
            ),
          )
        | RenameField(_)
        | TAB
        | DebugConsole(_) => run_whole(was_active ? whole : put(id, local))
        }
      };
    }
  };
};

/* A cell edit can split an item, or insert an entire new one. Follow
   surviving pieces of the open panes and anything the edit added.
   History follows survivors only: ids of temporarily absent items
   already stay in s.ids, and a restored row may have been closed. */
let follow = (~before=?, ~rows=false, s, after: Editor.t) =>
  if (List.is_empty(s.panes)) {
    s;
  } else {
    let shown =
      List.concat_map(
        s.panes,
        ~f=((_, p)) => {
          /* A move reuses the gap at a place, even when its first
             space is now in front of a closed row. */
          let seg = p.editor.syntax.segment;
          Segment.ids(rows ? List.drop_while(seg, ~f=Piece.is_space) : seg);
        },
      )
      |> Id.Set.of_list;
    let old = Option.map(before, ~f=seg => Id.Set.of_list(Segment.ids(seg)));
    let keep = id =>
      Id.Set.mem(shown, id)
      || Option.exists(old, ~f=ids => !Id.Set.mem(ids, id));
    let (s', root, z, _) = scope(s, after);
    if (List.is_empty(s'.ids)) {
      s';
    } else {
      let (cells, _, _) = divide(s', root, z);
      let open_ = Id.Set.of_list(s'.ids);
      let added =
        List.filter_map(cells, ~f=(c: Program.cell) =>
          !Id.Set.mem(open_, c.id)
          && List.exists(Segment.ids(Zipper.zip(c.zipper)), ~f=keep)
            ? Some(c.id) : None
        );
      {
        ...s',
        ids: s'.ids @ added,
      };
    };
  };

/* Undo, an outline command and an assistant edit can all separate a
   continuation from an unfinished binding. Keep the old view of the
   surviving pieces. Only typing in a pane also opens inserted pieces. */
let keep_view = (~rows=false, s, whole) => {
  let whole = keep_zoom(s, whole);
  (follow(~rows, s, whole.editor.editor), whole);
};

let update = (~settings, action, s, whole: CellEditor.Model.t) => {
  let result = dispatch(~settings, action, s, whole);
  if (result.is_edit) {
    open Updated;
    let* (s, editor) = result;
    (
      follow(
        ~before=whole.editor.editor.syntax.segment,
        s,
        editor.editor.editor,
      ),
      editor,
    );
  } else {
    result;
  };
};

module View = {
  open Virtual_dom.Vdom;
  let view =
      (
        ~stack_action,
        ~inject,
        ~selected,
        ~dynamics,
        ~draw,
        stack,
        editor: CellEditor.Model.t,
      ) => {
    let button = (title, label, a) =>
      Node.button(
        ~attrs=[
          Attr.title(title),
          Attr.create("aria-label", title),
          Attr.on_click(_ => stack_action(a)),
        ],
        [Node.text(label)],
      );
    let count = List.length(stack.panes);
    switch (stack.panes) {
    | [] => [
        draw(
          ~inject,
          ~escape=None,
          ~selected,
          ~cull=true,
          ~status=true,
          editor,
        ),
      ]
    | panes => [
        Node.div(
          ~attrs=[Attr.class_("cell-toolbar")],
          switch (stack.zoom) {
          | None => [button("Show whole program", "Whole program", Join)]
          | Some(body) => [
              button("Zoom out to program", "Zoom out", ZoomOut),
              active(stack, body)
                ? Node.none
                : button("Show whole module", "Whole module", Join),
            ]
          },
        ),
        ...List.mapi(
             panes,
             ~f=(i, (id, local)) => {
               let active = active(stack, id);
               let last = i + 1 == count;
               /* The draft lives with the program, including quiet field updates. */
               let local: CodeEditable.Model.t = {
                 ...local,
                 rename: active ? editor.editor.rename : None,
               };
               /* The value drawer belongs below the entire stack. Keep
                  the probe state intact for all edits. */
               let local: CodeEditable.Model.t =
                 if (last) {
                   local;
                 } else {
                   let e: Editor.t = (local: CodeEditable.Model.t).editor;
                   let zipper =
                     Zipper.update_refractors(e.state.zipper, r =>
                       {
                         ...r,
                         tail_target: None,
                       }
                     );
                   {
                     ...local,
                     editor: {
                       ...e,
                       state: {
                         ...e.state,
                         zipper,
                       },
                     },
                   };
                 };
               Node.div(
                 ~key=Id.to_string(id),
                 ~attrs=[
                   Attr.classes([
                     "program-cell",
                     active ? "current" : "",
                     Program.has_padding(id, local.editor.syntax.segment)
                       ? "padded" : "",
                   ]),
                 ],
                 [
                   Option.exists(stack.zoom, ~f=Id.equal(id))
                     ? Node.none : button("Close cell", {js|×|js}, Close(id)),
                   draw(
                     ~inject=
                       fun
                       /* Until the next frame these listeners get keys for
                          what an earlier key has made the current cell: the
                          neighbour, or this one with a new id. */
                       | CellEditor.Update.MainEditor(a) =>
                         stack_action(
                           active && !on_pane(a) ? Here(a) : In(id, a),
                         )
                       | (ResultAction(_) | DrawerRows(_)) as a => inject(a),
                     ~escape=Some(d => stack_action(Leave(id, d))),
                     ~selected=active ? selected : None,
                     ~cull=active,
                     /* Tests and proofs are marked where they stand. Only
                        the elaboration, shown when nothing is run, is of
                        the whole program. */
                     ~status=last || dynamics,
                     {
                       ...editor,
                       editor: local,
                     },
                   ),
                 ],
               );
             },
           ),
      ]
    };
  };
};

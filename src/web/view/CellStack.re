open Haz3lcore;
open Util;

/* Only open items have editors. The first saved id breaks ties when a
   caret is exactly between two items. */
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
  switch (Option.bind(s.zoom, ~f=id => Program.within(id, z))) {
  | None => (
      {
        ...s,
        zoom: None,
      },
      e.root,
      z,
      (z => z),
    )
  | Some((members, put)) => (s, Sort.Mod, members, put)
  };
};
let divide = (s, root, z) =>
  switch (s.zoom) {
  | Some(id) when active(s, id) =>
    let current: Program.cell = {
      root,
      id,
      zipper: z,
    };
    ([current], Some(current), ((c: Program.cell) => Some(c.zipper)));
  /* Outside zoom or showing individual members. */
  | Some(_)
  | None =>
    let p =
      Program.divide(~root, ~prefer=?List.hd(s.ids), Program.whole(z));
    (Program.cells(p), Program.active(p), (c => Program.place(c, p)));
  };

/* The whole editor already did the type check and evaluation. A copy
   needs layout for local clicks and selections. Keep the binding and
   call information even for ids outside it. Never catch up on a copy. */
let refresh = (s, whole: CellEditor.Model.t) =>
  switch (s.ids) {
  | [] => empty
  | [_, ..._] =>
    let w = whole.editor;
    let (s, root, z, _) = scope(s, w.editor);
    let (cells, current, _) = divide(s, root, z);
    switch (current) {
    | None => empty
    | Some(current) =>
      /* A jump may have opened another editor. Keep focus requests for
         specific probes and textareas ahead of the ordinary caret. */
      if (!active(s, current.id) && Option.is_none(FocusEffect.scheduled^)) {
        FocusEffect.schedule_cell();
      };
      let wanted = select(s, current.id);
      let panes =
        List.filter_map(cells, ~f=(c: Program.cell) =>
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
            let editor = {
              ...old,
              syntax,
              state: {
                ...old.state,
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
      select(
        {
          zoom: s.zoom,
          ids: List.map(panes, ~f=fst),
          panes,
        },
        current.id,
      );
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
  | In(Id.t, CodeEditable.Update.t);

let update = (~settings, action, s, whole: CellEditor.Model.t) => {
  open Updated;
  let stay = () => return_quiet((s, whole));
  let focus = (s, whole) => {
    FocusEffect.schedule_cell();
    return_quiet(~recalculate=true, ~scroll=Always, (s, whole));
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
    let (s, root, z, put_back) = scope(s, w);
    let (_, _, place) = divide(s, root, z);
    let zipper = local.editor.state.zipper;
    let cell =
      Program.from_editor({
        root: local.editor.root,
        id,
        zipper,
      });
    Option.map(
      place(cell),
      ~f=zipper => {
        let zipper = put_back(zipper);
        CellEditor.Model.with_editor(
          {
            ...w,
            state: {
              ...local.editor.state,
              zipper,
            },
          },
          whole,
        );
      },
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
    | _ => otherwise()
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
    let w = whole.editor.editor;
    switch (
      Option.bind(
        Move.jump_to_side_of_id(Left, w.state.zipper, body),
        ~f=Move.by_token(Right),
      )
    ) {
    | None => stay()
    | Some(zipper) =>
      let editor = {
        ...w,
        state: {
          zipper,
          col_target: None,
        },
      };
      focus(
        restore(~zoom=body, [body]),
        CellEditor.Model.with_editor(editor, whole),
      );
    };
  | Join => join()
  | Open(id) => move(id)
  | Close(id) =>
    let ids = List.filter(s.ids, ~f=i => !Id.equal(i, id));
    switch (ids) {
    | [] => join()
    | [next, ..._] when active(s, id) =>
      switch (pane(s, next)) {
      | Some(local) =>
        focus(
          {
            ...s,
            ids,
          },
          Option.value(put(next, local), ~default=whole),
        )
      | None => stay()
      }
    | [_, ..._] =>
      focus(
        {
          ...s,
          ids,
        },
        whole,
      )
    };
  | Leave(id, d) => leave(id, d, None, stay)
  | In(id, a) =>
    switch (pane(s, id)) {
    | None => stay()
    | Some(local) =>
      let was_active = active(s, id);
      let s = select(s, id);
      let navigate = () => {
        let* local = CodeEditable.Update.update(~settings, a, local);
        let panes =
          List.map(s.panes, ~f=((i, m)) =>
            (i, Id.equal(i, id) ? local : m)
          );
        (
          {
            ...s,
            panes,
          },
          Option.value(put(id, local), ~default=whole),
        );
      };
      switch (a) {
      | Perform(Move(Vertical(v, ByChar)))
          when Selection.is_empty(local.editor.state.zipper.selection) =>
        let measured = local.editor.syntax.measured;
        let { row, col }: Point.t =
          Zipper.Caret.point(measured, local.editor.state.zipper);
        switch (v) {
        | Up when row == 0 => leave(id, Left, Some(col), navigate)
        | Down when row == measured.total_rows - 1 =>
          leave(id, Right, Some(col), navigate)
        | Up
        | Down => navigate()
        };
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
      | Perform(_)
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
        (s, whole);
      };
    }
  };
};

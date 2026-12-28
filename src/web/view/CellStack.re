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
        List.filter_mapi(Program.cells(p), ~f=(i, c) =>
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
                w.statics.info_map,
                w.dynamics,
                ~elaborated=Some(w.statics.elaborated),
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
  let put = (~whole=whole, id, local: CodeEditable.Model.t) => {
    let w = whole.editor.editor;
    let p = divide(s, w);
    let zipper = local.editor.state.zipper;
    /* The program as it is, if the item is gone from it. */
    Option.value_map(
      Program.place_editor(id, zipper, p), ~default=whole, ~f=zipper =>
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
      focus(select(s, next), put(next, local));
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
      | Some((next, local)) => focus(select(rest, next), put(next, local))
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
          if (whole.editor.statics.outdated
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
          Rename(_) |
          Structural(_) |
          Project(
            SampleFocus(_) | SetIndicated(_) | RemoveIndicated |
            NewlineInString,
          ),
        )
      | RenameField(_)
      | TAB
      | DebugConsole(_) =>
        let* whole =
          CellEditor.Update.update(
            ~settings,
            ~mode=Editable,
            MainEditor(a),
            was_active ? whole : put(id, local),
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
          [button("Show whole program", "Whole program", Join)],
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
                   button("Close cell", {js|×|js}, Close(id)),
                   draw(
                     ~inject=
                       fun
                       | CellEditor.Update.MainEditor(a) =>
                         stack_action(In(id, a))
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

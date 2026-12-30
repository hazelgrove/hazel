open Haz3lcore;
open Util;

/* The slide owns the program. Panes are views of that program. Their
   order on screen is source order, their most recent focus comes first
   in ids. A temporarily swallowed item retains its place in ids. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  zoom: option(Id.t),
  ids: list(Id.t),
  panes: list((Id.t, CodeEditable.Model.t)),
  /* Borrow the whole layout from the frame that produced the panes.
     An undo already comes with the layout of the restored program. */
  layout: [@opaque] [@sexp.opaque] [@yojson.opaque] Measured.t,
};
let restore = (~zoom=?, ids) => {
  zoom,
  ids,
  panes: [],
  layout: Measured.empty,
};
let empty = restore([]);
let active = (s, id) => Option.exists(List.hd(s.ids), ~f=Id.equal(id));
let pane = (s, id) => List.Assoc.find(s.panes, id, ~equal=Id.equal);
let current = s => Option.bind(List.hd(s.ids), ~f=pane(s));
let select = (s, id) =>
  active(s, id)
    ? s
    : {
      ...s,
      ids: [id, ...List.filter(s.ids, ~f=i => !Id.equal(i, id))],
    };
let focus = () =>
  if (Option.is_none(FocusEffect.scheduled^)) {
    FocusEffect.schedule_cell();
  };

/* Layout is local. A name and its definition, or a projector and its
   index, still belong to the whole. Never parse or check the fragment. */
let layout =
    (
      whole: CachedSyntax.t,
      z: Zipper.t,
      segment,
      prior: option(CodeEditable.Model.t),
    ) => {
  let selection_ids = Selection.selection_ids(z.selection);
  let measured =
    switch (prior) {
    | Some({ editor: { syntax: old, _ }, _ })
        when
          phys_equal(old.shape_map, whole.shape_map)
          && phys_equal(old.refractor_rows, whole.refractor_rows)
          && Segment.ptr_eq(old.segment, segment) =>
      old.measured
    | _ => Measured.of_segment(segment, whole.shape_map, whole.refractor_rows)
    };
  let here = id => Option.is_some(Measured.find_opt_by_id(id, measured));
  {
    ...whole,
    segment,
    selection_ids,
    measured,
    refractor_rows: Id.Map.filter_keys(whole.refractor_rows, ~f=here),
    missing_shards:
      List.filter(whole.missing_shards, ~f=(t: Tile.t) => here(t.id)),
  };
};
let local_statics = (measured, syntax: CachedSyntax.t, st: CachedStatics.t) => {
  let here =
    /* Resolve hidden terms in the whole program first. In a fragment
       the nearest visible ancestor could belong to an earlier let. */
    List.filter(~f=id =>
      Option.exists(
        ErrorSites.located(~info_map=st.info_map, ~measured, id), ~f=site =>
        Option.is_some(Measured.find_opt_by_id(site, syntax.measured))
      )
    );
  {
    ...st,
    error_ids: here(st.error_ids),
    warning_ids: here(st.warning_ids),
    catch_up: None,
  };
};

let project = (w: CodeEditable.Model.t, root, p, s, c: Program.cell) => {
  let prior = pane(s, c.id);
  let (zipper, segment, _) = Program.editor(p, c);
  let prev = Option.value(prior, ~default=w);
  let e = prev.editor;
  let state =
    if (active(s, c.id)) {
      {
        ...w.editor.state,
        zipper,
      };
    } else if (Option.is_some(prior)
               && Poly.equal(Zipper.zip(e.state.zipper), Zipper.zip(zipper))) {
      {
        ...e.state,
        zipper: {
          ...e.state.zipper,
          refractors: zipper.refractors,
        },
      };
    } else {
      {
        zipper,
        col_target: None,
      };
    };
  let syntax = layout(w.editor.syntax, state.zipper, segment, prior);
  (
    c.id,
    {
      ...w,
      editor: {
        ...w.editor,
        root,
        state,
        syntax,
      },
      context_menu: active(s, c.id) ? prev.context_menu : None,
      statics: local_statics(w.editor.syntax.measured, syntax, w.statics),
    },
  );
};

/* Deleting a delimiter can join cells and typing it again can split
   them. What survives of the open editors, plus what the key inserted,
   must stay visible even when the first token of an item changes. */
let visible = (s, ids) => {
  let shown =
    lazy(
      List.concat_map(s.panes, ~f=((_, p)) =>
        Segment.ids(p.editor.syntax.segment)
      )
      |> Id.Set.of_list
    );
  let open_ = Id.Set.of_list(ids);
  (id, seg) =>
    Id.Set.mem(open_, id)
    || !List.is_empty(s.panes)
    && Segment.exists_deep(
         seg,
         ~f=p => {
           let id = Piece.id(p);
           Id.Set.mem(Lazy.force(shown), id)
           || !Measured.is_laid_out(p, s.layout);
         },
       );
};
/* The same item cuts apply inside a module. Leaving it, for example
   by following a reference to an outer definition, shows the slide. */
let scope = (s, e: Editor.t) => {
  let z = e.state.zipper;
  switch (s.zoom) {
  | None => Some((e.root, z, Fn.id))
  | Some(body) =>
    Program.within(body, z)
    |> Option.map(~f=((members, put)) => (Sort.Mod, members, put))
  };
};
let divide = (s, e: Editor.t) =>
  Option.map(
    scope(s, e),
    ~f=((root, z, put)) => {
      /* TermData has the same assembled pieces that the editor measured.
         Reassembling a local selection a second time walks its neighbours. */
      let assembled =
        if (e.syntax.old) {
          None;
        } else {
          switch (s.zoom) {
          | None => Some(e.syntax.segment)
          | Some(id) =>
            Option.bind(TermData.root_tile(id, e.syntax.term_data), ~f=t =>
              List.hd(t.children)
            )
          };
        };
      let p =
        switch (s.zoom) {
        | Some(body) when active(s, body) || List.is_empty(Zipper.zip(z)) =>
          Program.single(~assembled?, body, z)
        | _ => Program.divide(~root, ~prefer=?List.hd(s.ids), ~assembled?, z)
        };
      (root, p, put);
    },
  );

let refresh = (s, whole: CellEditor.Model.t) => {
  let w = whole.editor;
  switch (List.is_empty(s.ids) ? None : divide(s, w.editor)) {
  | None =>
    if (Option.is_some(s.zoom)) {
      focus();
    };
    empty;
  | Some((root, p, _)) =>
    let id = Program.active(p).id;
    if (!active(s, id)) {
      focus();
    };
    let wanted = select(s, id);
    let cells = Program.cells(~keep=visible(s, wanted.ids), p);
    let extra =
      List.filter_map(cells, ~f=(c: Program.cell) =>
        List.mem(wanted.ids, c.id, ~equal=Id.equal) ? None : Some(c.id)
      );
    let panes = List.map(cells, ~f=project(w, root, p, wanted));
    {
      layout: w.editor.syntax.measured,
      zoom: s.zoom,
      ids: wanted.ids @ extra,
      panes,
    };
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | Zoom(Id.t)
  | ZoomOut
  | Open(Id.t)
  | Join
  | Close(Id.t)
  | In(Id.t, CodeEditable.Update.t)
  | Here(CodeEditable.Update.t);

let moved =
    (~edited=false, whole: CellEditor.Model.t, state: Editor.Model.state) => {
  let w = whole.editor.editor;
  let syntax =
    edited || Selection.is_buffer(w.state.zipper.selection)
      ? CachedSyntax.mark_old(w.syntax) : w.syntax;
  {
    ...whole,
    editor: {
      ...whole.editor,
      editor: {
        ...w,
        state,
        syntax,
        pending_edit: edited || w.pending_edit,
      },
    },
  };
};

/* Validate the destination before publishing the new caret. A stale
   button may name an unfinished brace, a signature or another form. */
let enter = (~prefer=?, body, whole: CellEditor.Model.t) => {
  let z = Zipper.clear_buffer(whole.editor.editor.state.zipper);
  let within = z => Option.is_some(Program.within(body, z));
  let at =
    prefer
    |> Option.bind(~f=Move.jump_to_tile(z, _))
    |> Option.filter(~f=within);
  let start = () =>
    Move.jump_to_side_of_id(Left, z, body)
    |> Option.bind(~f=Move.by_char(Right))
    |> Option.filter(~f=within);
  (Option.is_some(at) ? at : start())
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

/* Undo can restore a caret outside the module that is open now. */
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
  | _ => whole
  };
let place = (s, whole: CellEditor.Model.t, id, model: CodeEditable.Model.t) =>
  Option.bind(
    divide(s, whole.editor.editor),
    ~f=((_, p, restore)) => {
      let state = model.editor.state;
      List.find(
        Program.cells(~keep=(i, _) => Id.equal(i, id), p),
        ~f=(c: Program.cell) =>
        Id.equal(id, c.id)
      )
      |> Option.bind(~f=c => {
           let (_, _, put) = Program.editor(p, c);
           Program.place(p, put(state.zipper));
         })
      |> Option.map(~f=zipper =>
           moved(
             ~edited=model.editor.pending_edit,
             whole,
             {
               ...state,
               zipper: restore(zipper),
             },
           )
         );
    },
  );

let focus_view = (s, whole) => {
  focus();
  Updated.return_quiet(
    ~recalculate=true,
    ~scroll=Always,
    ~logged=true,
    (s, whole),
  );
};

/* Hand a move to the previous or next visible definition. Vertical
   moves remember the column even across a shorter line. */
let leave = (s, whole, id, d, col, otherwise) => {
  let ordered = Direction.equal(d, Right) ? s.panes : List.rev(s.panes);
  switch (List.drop_while(ordered, ~f=((i, _)) => !Id.equal(i, id))) {
  | [_, (next, local), ..._] =>
    let old = local.editor.state.zipper;
    let edge = {
      ...Zipper.unzip(~direction=Direction.toggle(d), Zipper.zip(old)),
      refractors: old.refractors,
    };
    let measured = local.editor.syntax.measured;
    let zipper =
      switch (col) {
      | None => edge
      | Some(col) =>
        let row =
          Direction.equal(d, Right)
            ? 0 : max(0, Measured.total_rows(measured) - 1);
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
    let editor = {
      ...local.editor,
      state: {
        zipper,
        col_target: col,
      },
    };
    switch (
      place(
        s,
        whole,
        next,
        {
          ...local,
          editor,
        },
      )
    ) {
    | Some(w) => focus_view(select(s, next), w)
    | None => otherwise()
    };
  | []
  | [_] => otherwise()
  };
};

let use = (s, id, model) => {
  ...select(s, id),
  panes:
    List.map(s.panes, ~f=((i, m)) => (i, Id.equal(i, id) ? model : m)),
};

/* The program shares one set of probes. Clearing or replacing a
   fragment can only remove the anchors owned by its written pieces. */
let clear_here = (before: Editor.t, after: Editor.t) => {
  let probes =
    ProbePerform.remove_in(before.syntax.segment, before.state.zipper);
  let state = after.state;
  let zipper = {
    ...state.zipper,
    refractors: probes.refractors,
  };
  {
    ...after,
    state: {
      ...state,
      zipper,
    },
  };
};

/* A move, a selection or a transform of the visible buffer uses its
   own layout. Only the program, with the edit put back, is checked. */
let navigate =
    (
      ~settings,
      s,
      whole: CellEditor.Model.t,
      id,
      a,
      local: CodeEditable.Model.t,
    ) => {
  let w = whole.editor;
  /* CodeEditable knows which actions read types. Its callback must
     see the whole zipper, including definitions above the pane. */
  let catch_up =
    Option.map(w.statics.catch_up, ~f=(f, _) => f(w.editor.state.zipper));
  let local = {
    ...local,
    statics: {
      ...w.statics,
      catch_up,
    },
  };
  open Updated;
  let before = local.editor;
  let* local = CodeEditable.Update.update(~settings, a, local);
  let local =
    switch (a) {
    | Perform(Probe(RemoveAll) | Reparse) => {
        ...local,
        editor: clear_here(before, local.editor),
      }
    | _ => local
    };
  let statics =
    Option.is_none(local.statics.catch_up) ? local.statics : w.statics;
  let whole = {
    ...whole,
    editor: {
      ...w,
      statics,
    },
  };
  let local = {
    ...local,
    statics:
      local_statics(w.editor.syntax.measured, local.editor.syntax, statics),
  };
  switch (place(s, whole, id, local)) {
  | None => (s, whole)
  | Some(w) => (use(s, id, local), w)
  };
};

/* Commands that delete up to a line edge must stop at an invisible
   brace if it shares that line. A member boundary is never a brace. */
let limit = (action: Action.t, z: Zipper.t) => {
  let edge = CodeEditable.View.at_edge;
  let touches = d => {
    let at = Move.unselect_at_focus(Zipper.set_focus(z, d));
    Option.exists(Move.to_linebreak_raw(d, at), ~f=edge(d));
  };
  let stop = (d, z) => edge(d, z) ? `Stop : `Whole;
  switch (action) {
  | ToggleLineComment => touches(Left) || touches(Right) ? `Body : `Whole
  | _ when !Selection.is_empty(z.selection) => `Whole
  /* Inside the first token even a word deletion takes that token. */
  | Destruct(Local(d, _)) => stop(d, z)
  | AdjustIndent(_, AtBoundary)
  | Cut => stop(Left, z)
  | Destruct(Line(Left)) =>
    edge(Left, z) ? `Stop : touches(Left) ? `Body : `Whole
  | _ => `Whole
  };
};

let protected = (s, a: CodeEditable.Update.t, whole: CellEditor.Model.t, run) => {
  open Updated;
  let w = whole.editor;
  let e = w.editor;
  let in_editor = editor => {
    ...whole,
    editor: {
      ...w,
      editor,
    },
  };
  switch (s.zoom, a) {
  | (
      Some(body),
      Perform(
        (Destruct(_) | AdjustIndent(_, AtBoundary) | Cut | ToggleLineComment) as key,
      ),
    ) =>
    let zipper = Zipper.clear_buffer(e.state.zipper);
    switch (Program.within(body, zipper)) {
    | None => run(whole)
    | Some((members, put)) =>
      switch (limit(key, members)) {
      | `Whole => run(whole)
      | `Stop =>
        return_quiet(
          ~recalculate=true,
          (
            s,
            moved(
              whole,
              {
                ...e.state,
                zipper,
              },
            ),
          ),
        )
      | `Body =>
        let syntax =
          layout(e.syntax, members, Zipper.unselect_and_zip(members), None);
        let editor: Editor.t = {
          ...e,
          root: Mod,
          state: {
            ...e.state,
            zipper: members,
          },
          syntax,
        };
        let* (s, changed: CellEditor.Model.t) = run(in_editor(editor));
        let state = changed.editor.editor.state;
        let editor = {
          ...changed.editor.editor,
          root: e.root,
          state: {
            ...state,
            zipper: put(state.zipper),
          },
          syntax: CachedSyntax.mark_old(e.syntax),
        };
        (
          s,
          {
            ...changed,
            editor: {
              ...changed.editor,
              editor,
            },
          },
        );
      }
    };
  | _ => run(whole)
  };
};

let in_cell =
    (
      ~settings,
      s,
      whole,
      id,
      a: CodeEditable.Update.t,
      local: CodeEditable.Model.t,
    ) => {
  open Updated;
  let nav = () => navigate(~settings, s, whole, id, a, local);
  let stay = () => return_quiet((s, whole));
  let { zipper, col_target }: Editor.Model.state = local.editor.state;
  let bare = Selection.is_empty(zipper.selection);
  let edit = () => {
    let target = active(s, id) ? Some(whole) : place(s, whole, id, local);
    switch (target) {
    | None => stay()
    | Some(w) =>
      protected(
        s,
        a,
        w,
        w => {
          let* edited =
            CellEditor.Update.update(~settings, MainEditor(a), w);
          (
            use(
              s,
              id,
              {
                ...local,
                context_menu: None,
              },
            ),
            edited,
          );
        },
      )
    };
  };
  switch (a) {
  /* Clearing an offer changes the text at the cut. A step may
     continue into the next item, or accept part of the offer. */
  | Perform(Move(Local(_)) | Select(Resize(Local(_))))
      when Selection.is_buffer(zipper.selection) =>
    edit()

  | CodeEditable.Update.Perform(Move(Local(d, _)))
      when bare && CodeEditable.View.at_edge(d, zipper) =>
    leave(s, whole, id, d, None, stay)
  | Perform(Move(Vertical(v, ByChar))) when bare =>
    let measured = local.editor.syntax.measured;
    let { row, col }: Point.t = Zipper.Caret.point(measured, zipper);
    let col = Some(Option.value(col_target, ~default=col));
    switch (v) {
    | Up when row == 0 => leave(s, whole, id, Left, col, nav)
    | Down when row == Measured.total_rows(measured) - 1 =>
      leave(s, whole, id, Right, col, nav)
    | _ => nav()
    };
  | Perform(
      Move(Start | End | Line(_) | Vertical(_) | Local(_) | Point(_)) |
      Select(_) |
      Unselect |
      Reparse |
      Format(_) |
      AdjustIndent(_, Always) |
      ApplyCompletion(All | One(_)) |
      Probe(RemoveAll),
    )
  | ContextMenu(_) => nav()
  | Perform(
      Move(Goal(_)) | Buffer(_) | Paste(_) | Copy | Cut | Destruct(_) |
      Insert(_) |
      Put_down |
      ApplyCompletion(Next) |
      Introduce |
      Probe(_) |
      AdjustIndent(_, AtBoundary) |
      ToggleLineComment |
      Structural(_) |
      Project(_),
    )
  | TAB
  | DebugConsole(_) => edit()
  };
};

let update = (~settings, action, s, whole: CellEditor.Model.t) => {
  open Updated;
  let stay = () => return_quiet((s, whole));
  let join = () =>
    switch (s.zoom) {
    | None => focus_view(empty, whole)
    | Some(body) => focus_view(restore(~zoom=body, [body]), whole)
    };
  let here = a =>
    switch (List.hd(s.ids), current(s)) {
    | (Some(id), Some(local)) => in_cell(~settings, s, whole, id, a, local)
    | _ =>
      let* edited =
        CellEditor.Update.update(~settings, MainEditor(a), whole);
      (s, edited);
    };
  let close = id => {
    let keep = i => !Id.equal(i, id);
    let rest = {
      ...s,
      ids: List.filter(s.ids, ~f=keep),
      panes: List.filter(s.panes, ~f=((i, _)) => keep(i)),
    };
    if (!active(s, id)) {
      focus_view(rest, whole);
    } else {
      switch (
        List.find_map(rest.ids, ~f=i =>
          Option.map(pane(rest, i), ~f=local => (i, local))
        )
      ) {
      | None => join()
      | Some((next, local)) =>
        Option.value_map(place(s, whole, next, local), ~default=stay(), ~f=w =>
          focus_view(select(rest, next), w)
        )
      };
    };
  };
  switch (action) {
  | Zoom(body) =>
    switch (enter(body, whole)) {
    | None => stay()
    | Some(w) => focus_view(restore(~zoom=body, [body]), w)
    }
  | ZoomOut => focus_view(empty, whole)
  | Join => join()
  | Close(id) => close(id)
  | Open(id) =>
    let result =
      CellEditor.Update.update(
        ~settings,
        MainEditor(Perform(Move(Goal(TileId(id))))),
        whole,
      );
    let s =
      switch (s.zoom) {
      | Some(_) when Option.is_none(scope(s, result.model.editor.editor)) => empty
      | Some(body) when active(s, body) => restore(~zoom=body, [])
      | _ => s
      };
    focus_view(select(s, id), result.model);
  | Here(a) => here(a)
  | In(id, a) =>
    switch (pane(s, id)) {
    | Some(local) => in_cell(~settings, s, whole, id, a, local)
    | None => stay()
    }
  };
};
module View = {
  open Virtual_dom.Vdom;
  let view =
      (
        ~globals,
        ~signal,
        ~stack_action,
        ~inject,
        ~selected,
        s,
        whole: CellEditor.Model.t,
      ) => {
    let draw = CellEditor.View.view(~globals, ~signal, ~lines=true);
    let button = (title, label, a) =>
      Node.button(
        ~attrs=[
          Attr.title(title),
          Attr.create("aria-label", title),
          Attr.on_click(_ => stack_action(a)),
        ],
        [Node.text(label)],
      );
    switch (s.panes) {
    | [] => [draw(~inject, ~selected, whole)]
    | panes =>
      let count = List.length(panes);
      let toolbar =
        Node.div(
          ~attrs=[Attr.class_("cell-toolbar")],
          switch (s.zoom) {
          | None => [button("Show whole program", "Whole program", Join)]
          | Some(body) => [
              button("Zoom out to program", "Zoom out", ZoomOut),
              active(s, body)
                ? Node.none
                : button("Show whole module", "Whole module", Join),
            ]
          },
        );
      let cell = (i, (id, local)) => {
        let current = active(s, id);
        let last = i + 1 == count;
        let send = (
          fun
          | CellEditor.Update.MainEditor(a) => stack_action(In(id, a))
          | ResultAction(_) as a => inject(a)
        );
        let selected =
          switch (selected) {
          | Some(CellEditor.Selection.MainEditor) when !current => None
          | Some(Result(_)) when !last => None
          | _ => selected
          };
        Node.div(
          ~key=Id.to_string(id),
          ~attrs=[Attr.classes(["program-cell", current ? "current" : ""])],
          [
            Option.exists(s.zoom, ~f=Id.equal(id))
              ? Node.none : button("Close cell", {js|×|js}, Close(id)),
            draw(
              ~inject=send,
              ~selected,
              ~cull=current,
              ~stack_key=a => stack_action(Here(a)),
              ~result_kind=last ? `EvalResults : `TestSigilsOnly,
              {
                ...whole,
                editor: local,
              },
            ),
          ],
        );
      };
      [toolbar, ...List.mapi(panes, ~f=cell)];
    };
  };
};

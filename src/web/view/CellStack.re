open Haz3lcore;
open Util;

/* The slide owns the program. Panes are views of that program. Their
   order on screen is source order, their most recent focus comes first
   in ids. The open ids name panes. A nested row opens its owner. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  zoom: option(Id.t),
  ids: list(Id.t),
  panes: list((Id.t, CodeEditable.Model.t)),
  probes: Id.Map.t(Refractors.Map.t),
  waiting: Id.Map.t(Language.EvalWorklist.t),
  running: option(Id.t),
  reports:
    [@opaque] [@sexp.opaque] [@yojson.opaque]
    Id.Map.t(list(Language.TestMap.report)),
  /* Borrow the whole layout from the frame that produced the panes.
     An undo already comes with the layout of the restored program. */
  layout: [@opaque] [@sexp.opaque] [@yojson.opaque] Measured.t,
};
/* Refresh visits, cumulative like TypingWork. */
module Work = {
  let closed = ref(0);
  let drawers = ref(0);
  let marks = ref(0);
  let layouts = ref(0);
  let zips = ref(0);
};
let restore = (~zoom=?, ids) => {
  zoom,
  ids,
  panes: [],
  reports: Id.Map.empty,
  probes: Id.Map.empty,
  waiting: Id.Map.empty,
  running: None,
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
let drawer_rows = (rows, segment) =>
  Id.Map.is_empty(rows)
    ? rows
    : List.fold(
        Segment.ids(segment),
        ~init=Id.Map.empty,
        ~f=(acc, id) => {
          incr(Work.drawers);
          switch (Id.Map.find(rows, id)) {
          | None => acc
          | Some(height) => Id.Map.set(acc, ~key=id, ~data=height)
          };
        },
      );

let layout =
    (
      whole: CachedSyntax.t,
      z: Zipper.t,
      segment,
      prior: option(CachedSyntax.t),
      same,
    ) => {
  let selection_ids = Selection.selection_ids(z.selection);
  let rows = drawer_rows(whole.refractor_rows, segment);
  let refractor_rows =
    Option.value_map(prior, ~default=rows, ~f=old =>
      CachedSyntax.keep_rows(old, rows)
    );
  let measured =
    switch (prior) {
    | Some(old)
        when
          phys_equal(old.shape_map, whole.shape_map)
          && phys_equal(old.refractor_rows, refractor_rows)
          && same =>
      old.measured
    | _ =>
      incr(Work.layouts);
      Measured.of_segment(segment, whole.shape_map, refractor_rows);
    };
  {
    ...whole,
    segment,
    selection_ids,
    measured,
    refractor_rows,
  };
};
/* Resolve a hidden term against the whole slide, then send the mark
   to the pane that draws that piece. A pane cannot supply its own
   ancestors and must not look up every problem in the slide. */
let owners = (~segment, views) => {
  let index =
    lazy(
      List.fold(views, ~init=Id.Map.empty, ~f=(map, (id, view)) =>
        List.fold(Segment.ids(segment(view)), ~init=map, ~f=(map, key) =>
          Id.Map.set(map, ~key, ~data=id)
        )
      )
    );
  site => Id.Map.find(Lazy.force(index), site);
};
let by_pane = (owner, site, marks) =>
  List.fold_right(
    marks,
    ~init=Id.Map.empty,
    ~f=(mark, map) => {
      incr(Work.marks);
      switch (Option.bind(site(mark), ~f=owner)) {
      | None => map
      | Some(key) => Id.Map.add_multi(map, ~key, ~data=mark)
      };
    },
  );
let distribute = (whole: CachedSyntax.t, st: CachedStatics.t, owner) => {
  let each = (site, marks) => {
    let grouped = by_pane(owner, site, marks);
    id => Id.Map.find_multi(grouped, id);
  };
  let located =
    ErrorSites.located(~info_map=st.info_map, ~measured=whole.measured);
  let errors = each(located, st.error_ids);
  let warnings = each(located, st.warning_ids);
  let missing = each((t: Tile.t) => Some(t.id), whole.missing_shards);
  id => (
    missing(id),
    {
      ...st,
      error_ids: errors(id),
      warning_ids: warnings(id),
      catch_up: None,
    },
  );
};

let project =
    (
      w: CodeEditable.Model.t,
      root,
      s,
      previous,
      marks,
      (id, (zipper: Zipper.t, segment, _)),
    ) => {
  let prior = Id.Map.find(previous, id);
  let prev = Option.value(prior, ~default=w);
  let e = prev.editor;
  /* Remolding can produce an equal tile in a new box. Compare the
     assembled pieces once, for both the caret and the layout. */
  let same =
    Option.is_some(prior)
    && (
      Segment.ptr_eq(e.syntax.segment, segment)
      || Poly.equal(e.syntax.segment, segment)
    );
  let keep_position = () =>
    same
    && (
      Selection.is_empty(e.state.zipper.selection)
      && !e.syntax.old
      || {
        incr(Work.zips);
        Poly.equal(Zipper.zip(e.state.zipper), segment);
      }
    );
  let state =
    if (active(s, id)) {
      {
        ...w.editor.state,
        zipper,
      };
    } else if (keep_position()) {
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
  let (missing_shards, statics) = marks(id);
  let syntax =
    layout(
      w.editor.syntax,
      state.zipper,
      segment,
      Option.map(prior, ~f=p => p.editor.syntax),
      same,
    );
  (
    id,
    {
      ...w,
      statics,
      editor: {
        ...w.editor,
        root,
        state,
        syntax: {
          ...syntax,
          missing_shards,
        },
      },
      context_menu: active(s, id) ? prev.context_menu : None,
    },
  );
};

/* Deleting a delimiter can join cells and typing it again can split
   them. What survives of the open editors, plus what the key inserted,
   must stay visible even when the first token of an item changes. */
let visible = (s, open_) => {
  let shown =
    lazy(
      List.concat_map(s.panes, ~f=((_, p)) =>
        Segment.ids(p.editor.syntax.segment)
      )
      |> Id.Set.of_list
    );
  switch (s.panes) {
  | [] => ((id, _) => Id.Set.mem(open_, id))
  | [(_, prior), ..._] =>
    let needed = p => {
      incr(Work.closed);
      Id.Set.mem(Lazy.force(shown), Piece.id(p))
      || !Measured.is_laid_out(p, s.layout);
    };
    /* A closed tile hid all its children. Remolding can copy them.
       Check the old assembly before looking up each child's visibility. */
    let changed = (
      fun
      | Piece.Tile({ children: [_, ..._] as children, id, _ }) => {
          let old = TermData.root_tile(id, prior.editor.syntax.term_data);
          !
            Option.exists(old, ~f=t =>
              phys_equal(children, t.children)
              || Poly.equal(children, t.children)
            )
          && List.exists(children, ~f=Segment.exists_deep(~f=needed));
        }
      | Tile(_)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
    );
    (
      (id, seg) =>
        Id.Set.mem(open_, id)
        || List.exists(seg, ~f=p => needed(p) || changed(p))
    );
  };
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

/* Like TermData.extreme_measures, a pane can display a term
   only if it contains both ends. */
let term_owner = (owner, terms, id) =>
  Option.bind(TermData.extreme_ids(id, terms), ~f=((left, right)) =>
    Option.filter(owner(left), ~f=pane =>
      Option.exists(owner(right), ~f=Id.equal(pane))
    )
  );

let terms_by_pane = (pane, terms) =>
  Id.Map.fold(terms, ~init=Id.Map.empty, ~f=(~key as id, ~data, grouped) =>
    switch (pane(id)) {
    | None => grouped
    | Some(key) =>
      Id.Map.update(grouped, key, ~f=old =>
        Id.Map.set(Option.value(old, ~default=Id.Map.empty), ~key=id, ~data)
      )
    }
  );

/* A pending expression is active by its place in the slide, even
   when its pane is closed. A local measurement alone cannot tell. */
let pending = (pane, whole: CellEditor.Model.t) => {
  let syntax = whole.editor.editor.syntax;
  let waiting = EvalResult.Model.pending_eval_ids(whole.result);
  let first =
    Highlight.pending(
      ~syntax,
      ~visible=None,
      ~show_active=EvalResult.Model.eval_is_pending(whole.result),
      waiting,
    ).
      active;
  (terms_by_pane(pane, waiting), Option.bind(first, ~f=pane));
};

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
    let known = Id.Set.of_list(wanted.ids);
    let cells = Program.cells(~keep=visible(s, known), p);
    /* A row might be inside a definition, or two definitions might have
       joined. Keep focus order only among the panes that actually exist.
       The surviving pieces, above, reopen an item when it splits again. */
    let present = List.map(cells, ~f=(c: Program.cell) => c.id);
    let displayed = Id.Set.of_list(present);
    let ordered = List.filter(wanted.ids, ~f=Id.Set.mem(displayed));
    let extra = List.filter(present, ~f=id => !Id.Set.mem(known, id));
    let views = List.map(cells, ~f=c => (c.id, Program.editor(p, c)));
    let owner = owners(~segment=((_, seg, _)) => seg, views);
    let marks = distribute(w.editor.syntax, w.statics, owner);
    /* Only the overlays are local. The footer still uses the slide result. */
    let reports =
      switch (EvalResult.Model.test_results(whole.result)) {
      | None => Id.Map.empty
      | Some(r) => by_pane(owner, ((id, _)) => Some(id), r.test_map)
      };
    let pane = term_owner(owner, w.editor.syntax.term_data);
    let (waiting, running) = pending(pane, whole);
    let previous = Id.Map.of_list(s.panes);
    let panes =
      List.map(views, ~f=project(w, root, wanted, previous, marks));
    {
      reports,
      probes:
        terms_by_pane(
          pane,
          Refractors.entries(w.editor.state.zipper.refractors),
        ),
      waiting,
      running,
      layout: w.editor.syntax.measured,
      zoom: s.zoom,
      ids: ordered @ extra,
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
  | Here(CodeEditable.Update.t)
  | PasteClipboard(string);

let moved = (whole: CellEditor.Model.t, state: Editor.Model.state) => {
  let w = whole.editor.editor;
  let syntax =
    Selection.is_buffer(w.state.zipper.selection)
      ? CachedSyntax.mark_old(w.syntax) : w.syntax;
  {
    ...whole,
    editor: {
      ...whole.editor,
      editor: {
        ...w,
        state,
        syntax,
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

/* An edge shared by two panes has two possible addresses. The first
   piece may have been replaced, so prefer the pane in the restored
   text. An empty module has to show the body because no member is
   left. That is not a request to keep the members joined on undo. */
let restore_focus = (~saved, live) => {
  let joined = body =>
    active(live, body)
    && Option.exists(current(live), ~f=p =>
         !List.is_empty(p.editor.syntax.segment)
       );
  switch (List.hd(saved.ids)) {
  | Some(id)
      when
        !active(live, id)
        && Option.equal(Id.equal, live.zoom, saved.zoom)
        && !List.is_empty(live.ids)
        && !
             Option.exists(live.zoom, ~f=body =>
               joined(body) || Id.equal(id, body)
             ) =>
    focus();
    select(live, id);
  | _ => live
  };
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
             whole,
             {
               ...state,
               zipper: restore(zipper),
             },
           )
         );
    },
  );

/* The view is saved with the slide. A view change arms autosave
   without making an undo entry. Crossing between open panes is a move. */
let focus_view = (~is_edit=true, s, whole) => {
  focus();
  Updated.return_quiet(
    ~is_edit,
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
    | Some(w) => focus_view(~is_edit=false, select(s, next), w)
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

/* The visible region is the same cut used to draw the pane, including
   the break left outside its border. */
let region = (s, w: Editor.t, local: Editor.t) =>
  Option.map(
    divide(s, w),
    ~f=((sort, p, restore)) => {
      let (view, put, neighbours) = Program.focus(p);
      Perform.{
        anchor: Program.active(p).id,
        sort,
        layout: local.syntax,
        view,
        neighbours,
        put: z => restore(put(z)),
      };
    },
  );

/* Clicking and selecting use local coordinates. When typing outran
   statics, catch up on the whole before asking about the selection. */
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
  let before = local.editor.state.zipper;
  let* local = CodeEditable.Update.update(~settings, a, local);
  let statics =
    Option.is_none(local.statics.catch_up) ? local.statics : w.statics;
  let whole = {
    ...whole,
    editor: {
      ...w,
      statics,
    },
  };
  let owner = site =>
    Option.map(
      Measured.find_opt_by_id(site, local.editor.syntax.measured), ~f=_ =>
      id
    );
  let local = {
    ...local,
    statics: snd(distribute(w.editor.syntax, statics, owner, id)),
  };
  switch (place(s, whole, id, local)) {
  | None => (s, whole)
  | Some(placed) =>
    /* Moving inside one token need not replace either side in the
       whole zipper. Keep the validated position and its other fields. */
    let after = local.editor.state.zipper;
    let state = placed.editor.editor.state;
    let placed =
      switch (a, state.zipper.caret) {
      | (Perform(Move(Local(_, ByChar))), Inner(_))
          when
            active(s, id)
            && Selection.is_empty(before.selection)
            && !Selection.is_buffer(before.selection)
            && phys_equal(
                 before.relatives.siblings,
                 after.relatives.siblings,
               )
            && phys_equal(
                 before.relatives.ancestors,
                 after.relatives.ancestors,
               ) =>
        moved(
          placed,
          {
            ...state,
            zipper: {
              ...state.zipper,
              relatives: w.editor.state.zipper.relatives,
            },
          },
        )
      | _ => placed
      };
    (use(s, id, local), placed);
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
  let edit = (~bounded=true, ()) => {
    let target = active(s, id) ? Some(whole) : place(s, whole, id, local);
    switch (target) {
    | None => stay()
    | Some(w) =>
      let s =
        use(
          s,
          id,
          {
            ...local,
            context_menu: None,
          },
        );
      let scope = bounded ? region(s, w.editor.editor, local.editor) : None;
      if (bounded && Option.is_none(scope)) {
        stay();
      } else {
        let* editor =
          CodeEditable.Update.update(~scope?, ~settings, a, w.editor);
        /* A jump names its destination, even when the caret didn't
           move. As for Open, refresh keeps only the owning pane.
           A joined module remains a single pane until explicitly split. */
        let target =
          switch (a) {
          | Perform(Move(Goal(TileId(target)))) => Some(target)
          | Perform(Move(Goal(_)) | Probe(StepInto(_))) =>
            Indicated.index(editor.editor.state.zipper)
          | TAB
          | DebugConsole(_)
          | ContextMenu(_)
          | Perform(
              Move(
                Start | End | Local(_) | Vertical(_) | Point(_) | Line(_),
              ) |
              Probe(
                ToggleManual | ToggleAuto | ToggleStatics | ShowSteps(_) |
                HideSteps |
                Pin(_) |
                RemoveAll,
              ) |
              Reparse |
              Buffer(_) |
              Paste(_) |
              Copy |
              Cut |
              Project(_) |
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
        let s =
          switch (target) {
          | Some(i) when !Option.exists(s.zoom, ~f=active(s)) =>
            focus();
            select(s, i);
          | _ => s
          };
        (
          s,
          {
            ...w,
            editor,
          },
        );
      };
    };
  };
  /* The editor border supplies no text. Deleting there can dismiss
     a suggestion but cannot reach the piece on its other side. */
  let erase = d => {
    let written = Zipper.clear_buffer(zipper);
    if (Selection.is_empty(written.selection)
        && CodeEditable.View.at_edge(d, written)) {
      if (Selection.is_buffer(zipper.selection)) {
        let state = whole.editor.editor.state;
        return_quiet(
          ~recalculate=true,
          (
            s,
            moved(
              whole,
              {
                ...state,
                zipper: Zipper.clear_buffer(state.zipper),
              },
            ),
          ),
        );
      } else {
        stay();
      };
    } else {
      edit();
    };
  };
  switch (a) {
  /* Clearing an offer changes the text at the cut. A step may
     continue into the next item, or accept part of the offer. */
  | Perform(Move(Local(_)) | Select(Resize(Local(_))))
      when Selection.is_buffer(zipper.selection) =>
    edit(~bounded=false, ())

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
    | Up
    | Down => nav()
    };
  | Perform(Destruct(Local(d, _) | Line(d))) => erase(d)
  | Perform(Cut | AdjustIndent(_, AtBoundary)) => erase(Left)
  /* An empty module token has no inner row to comment. */
  | Perform(ToggleLineComment)
      when Option.is_some(s.zoom) && List.is_empty(Zipper.zip(zipper)) =>
    stay()
  /* A jump can lead to a closed definition. Resolve its destination
     in the whole program, including a sample's function parameters. */
  | Perform(Move(Goal(_)) | Probe(StepInto(_)))
  /* Typing at the caret needs the surrounding grammar. */
  | Perform(
      Buffer(_) | Paste(_) | Insert(_) | Put_down | ApplyCompletion(Next),
    )
  | TAB => edit(~bounded=false, ())
  | Perform(Move(_) | Select(_) | Unselect | Copy)
  | ContextMenu(_)
  | DebugConsole(_) => nav()
  | Perform(
      Reparse | Format(_) | AdjustIndent(_, Always) |
      ApplyCompletion(All | One(_)) |
      Probe(_) |
      Introduce |
      ToggleLineComment |
      Structural(_) |
      Project(_),
    ) =>
    edit()
  };
};

/* A target inside folded code is not a caret position. Remove only
   the folds on its path, like the user's own unfold, including probe
   migration and settling. The click is one undo step. */
let reveal = (~settings, id, whole: CellEditor.Model.t) => {
  let e = whole.editor.editor;
  let uncover = (w: CellEditor.Model.t, pr: Base.projector) => {
    let state = w.editor.editor.state;
    let z = Zipper.clear_buffer(state.zipper);
    let zipper =
      switch (Select.tile(pr.id, z)) {
      | Some(
          { selection: { content: [Projector({ kind: Fold, _ })], _ }, _ } as z,
        ) => z
      /* Removing a projector is safe only after selecting exactly the fold
         we set out to reveal. Reject any other selection. */
      | _ => Updated.raise_invalid_action(w)
      };
    CellEditor.Update.update(
      ~settings,
      MainEditor(Perform(Project(RemoveIndicated))),
      moved(
        w,
        {
          ...state,
          zipper,
        },
      ),
    ).
      model;
  };
  if (Id.Map.is_empty(e.syntax.projectors)
      || Option.is_some(Measured.find_opt_by_id(id, e.syntax.measured))) {
    whole;
  } else {
    switch (
      Move.projector_path(
        id,
        Zipper.unselect_and_zip(Zipper.clear_buffer(e.state.zipper)),
      )
    ) {
    | Some(path)
        when
          List.for_all(path, ~f=pr => ProjectorCore.Kind.equal(pr.kind, Fold)) =>
      List.fold(path, ~init=whole, ~f=uncover)
    | _ => whole
    };
  };
};

let update = (~settings, action, s, whole: CellEditor.Model.t) => {
  open Updated;
  let destination = (id, visit) => {
    let w = reveal(~settings, id, whole);
    switch (visit(w)) {
    | None => return_quiet((s, whole))
    | Some(result) when phys_equal(w, whole) => result
    | Some(result) => {
        ...result,
        is_edit: true,
        historic: true,
      }
    };
  };
  let stay = () => return_quiet((s, whole));
  let join = () =>
    switch (s.zoom) {
    | None => focus_view(empty, whole)
    | Some(body) => focus_view(restore(~zoom=body, [body]), whole)
    };
  let here = (whole, a) =>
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
    destination(body, w =>
      Option.map(enter(body, w), ~f=at =>
        focus_view(restore(~zoom=body, [body]), at)
      )
    )
  | ZoomOut => focus_view(empty, whole)
  | Join => join()
  | Close(id) => close(id)
  | Open(id) =>
    destination(
      id,
      whole => {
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
        Some(focus_view(select(s, id), result.model));
      },
    )
  | Here(Perform(Move(Goal(TileId(id)))) as a) =>
    destination(id, w => Some(here(w, a)))
  | Here(a) => here(whole, a)
  | PasteClipboard(text) =>
    let z = whole.editor.editor.state.zipper;
    here(whole, Perform(Paste(Parser.prepare_clipboard(z, text))));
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
          Attr.on_click(_ =>
            Effect.Many([signal(MakeActive(MainEditor)), stack_action(a)])
          ),
        ],
        [Node.text(label)],
      );
    switch (s.panes) {
    | [] => [draw(~inject, ~selected, ~result_kind=`StatusLine, whole)]
    | panes =>
      /* Actions index the slide's probes, including ones in closed panes. */
      let probe_ids =
        ProjectorPerform.refractor_list(whole.editor.editor.state.zipper);
      let frozen =
        switch (
          CodeEditable.View.frozen_ids(
            ~globals,
            EvalResult.Model.latest_incr_eval(whole.result),
          )
        ) {
        | [] => Id.Map.empty
        | ids =>
          let owner =
            owners(
              ~segment=
                (local: CodeEditable.Model.t) => local.editor.syntax.segment,
              panes,
            );
          by_pane(
            term_owner(owner, whole.editor.editor.syntax.term_data),
            id => Some(id),
            ids,
          );
        };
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
          | (DrawerRows(_, _) | ResultAction(_)) as a => inject(a)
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
              ~stack_key=
                fun
                | Perform(Paste(text)) =>
                  stack_action(PasteClipboard(text))
                /* Only Paste carries raw clipboard text to prepare at the live caret.
                   Every other key already carries its complete editor action. */
                | a => stack_action(Here(a)),
              ~decorations={
                probes:
                  Option.value(
                    Id.Map.find(s.probes, id),
                    ~default=Id.Map.empty,
                  ),
                probe_ids,
                frozen: Id.Map.find_multi(frozen, id),
              },
              ~pending=(
                Option.value(
                  Id.Map.find(s.waiting, id),
                  ~default=Id.Map.empty,
                ),
                Option.exists(s.running, ~f=Id.equal(id)),
              ),
              ~test_reports=Id.Map.find_multi(s.reports, id),
              ~result_kind=last ? `StatusLine : `TestSigilsOnly,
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

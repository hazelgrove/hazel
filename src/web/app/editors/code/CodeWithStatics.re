open Util.WebUtil;
open Haz3lcore;
open Poly;

/* Read-only code viewer with statics, but no interaction. Notably,
   since there is no interaction, the user can see that there is an
   error but cannot select the error for more details. */

/* This file follows conventions in [docs/ui-architecture.md] */

module Model = {
  /* Context menu state lives in Util.Menu — None = closed, Some({…})
   * holds the selected item index and (unused for the editor menu) the
   * submenu path. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type context_menu_state = Util.Menu.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    // Updated:
    editor: Editor.t,
    context_menu: context_menu_state,
    statics: CachedStatics.t,
    dynamics: Language.Dynamics.Map.t,
  };

  let context_menu_is_open = (model: t): bool =>
    Util.Menu.is_open(model.context_menu);

  let mk =
      (
        ~dynamics=Language.Dynamics.Map.empty,
        ~statics=CachedStatics.empty,
        editor,
      ) => {
    editor,
    statics,
    dynamics,
    context_menu: None,
  };

  let mk_from_exp =
      (
        ~ctx,
        ~settings: Language.CoreSettings.t,
        ~inline=false,
        ~width=?,
        ~preserve=?,
        ~root: Sort.t,
        term: Language.Exp.t,
      ) => {
    let seg =
      ExpToSegment.exp_to_segment(
        ~ctx,
        term,
        ~settings=ExpToSegment.Settings.of_core(~inline, settings),
      )
      |> ExpToSegment.with_operand_holes;
    let seg = inline ? seg : PrettySegment.prettify(~width?, seg);
    let zipper =
      switch (preserve) {
      | None => Zipper.unzip(seg)
      | Some(before) => CaretPreserving.transform(before, _ => seg)
      };
    zipper |> Editor.Model.mk(~root) |> mk;
  };

  /* What an editor whose syntax was dropped holds until calculate rebuilds
     it: shared, and marked old. */
  let stale_syntax =
    lazy(
      CachedSyntax.mark_old(
        CachedSyntax.init(
          Zipper.unzip(
            ~direction=Left,
            [
              Piece.Grout({
                id: Id.mk(),
                shape: Convex,
                spaces: 0,
              }),
            ],
          ),
        ),
      )
    );

  let drop_caches = (model: t): t => {
    ...model,
    editor: {
      ...model.editor,
      syntax: Lazy.force(stale_syntax),
    },
    statics: CachedStatics.empty,
    dynamics: Language.Dynamics.Map.empty,
  };

  let get_statics = (model: t) => model.statics;

  /* The errors in syntax the projector at the cursor folds away. */
  let folded_error_ids = (model: t, piece: option(Piece.t)): list(Id.t) =>
    switch (piece) {
    | Some(Projector({ id, _ })) =>
      ErrorSites.folded_into(
        ~info_map=model.statics.info_map,
        ~measured=model.editor.syntax.measured,
        id,
        model.statics.error_ids,
      )
    | Some(Tile(_) | Grout(_) | Secondary(_))
    | None => []
    };

  /* Statics marks a mismatch on the term inside parentheses and
     projectors. Show that term's own error and count only the rest. */
  let inspect_fold = (info_map, inspected: option(Language.Info.t), folded) => {
    open Language;
    /* A type wrapper can carry the marks of its inner type. Compare
       both the site and the marks: a constructor position can give
       the wrapper a different error, and two sites can say the same thing. */
    let error_at = id =>
      switch (Statics.Map.lookup_typ(id, info_map)) {
      | Some({ user_term, marks, _ }) => (
          Typ.rep_id(Typ.strip_wrappers(user_term)),
          marks,
        )
      | None => (id, [])
      };
    let same_error = (id, other) => {
      let (site, marks) = error_at(id);
      let (other, other_marks) = error_at(other);
      Id.equal(site, other) && List.equal(Poly.equal, marks, other_marks);
    };
    /* One pass, with the marks seen so far at each site: a fold can hide
       thousands of errors, and this runs at every caret move. */
    let folded =
      List.fold(
        folded,
        ~init=(Id.Map.empty, []),
        ~f=((seen, kept), id) => {
          let (site, marks) = error_at(id);
          let there = Option.value(Id.Map.find(seen, site), ~default=[]);
          List.mem(there, marks, ~equal=List.equal(Poly.equal))
            ? (seen, kept)
            : (
              Id.Map.set(seen, ~key=site, ~data=[marks, ...there]),
              [id, ...kept],
            );
        },
      )
      |> snd
      |> List.rev;
    let show = info => (
      Some(info),
      List.filter(folded, ~f=id => !same_error(Info.id_of(info), id)),
    );
    let show_error = id =>
      switch (Id.Map.find(info_map, id)) {
      | Some(info)
          when Info.is_error(info) && List.exists(folded, ~f=same_error(id)) =>
        show(info)
      | Some(_)
      | None => (inspected, folded)
      };
    switch (inspected) {
    | Some(info) when Info.is_error(info) => show(info)
    | Some(InfoExp({ user_term: { term: Projector(_, e), _ }, _ })) =>
      show_error(Exp.rep_id(Exp.strip_wrappers(e)))
    | Some(InfoPat({ user_term: { term: Projector(_, p), _ }, _ })) =>
      show_error(Pat.rep_id(Pat.strip_wrappers(p)))
    | Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => (inspected, folded)
    };
  };

  /* The editor already has the term ranges. A segment such as 1+2 in
     1+2*3 parses by itself but is no term of this program. */
  let selected_piece = (content, term_data, measured) => {
    open Util.OptUtil.Syntax;
    let sel =
      content
      |> Segment.trim_secondary(Left)
      |> Segment.trim_secondary(Right);
    let* id = TermData.get_root_id_using_ranges(sel, term_data, measured);
    let* segment = TermData.segment(id, term_data);
    if (segment == sel) {
      let+ piece = TermData.root_piece(id, term_data);
      (id, Some(piece));
    } else {
      None;
    };
  };

  /* Resolving each range walks the shared piece list. Keep just the
     last lookup (even a miss) while these immutable inputs are unchanged.
     Statics may finish later, so always read the current info map. */
  let selected_term = {
    let last = ref(None);
    (model: t) => {
      let z = model.editor.state.zipper;
      if (Selection.is_empty(z.selection)
          || Selection.is_buffer(z.selection)
          || Zipper.has_char_selection(z)) {
        last := None;
        None;
      } else {
        let { term_data, measured, _ }: CachedSyntax.t = model.editor.syntax;
        let content = z.selection.content;
        switch (last^) {
        | Some((s, d, m, piece))
            when
              phys_equal(s, content)
              && phys_equal(d, term_data)
              && phys_equal(m, measured) => piece
        | Some(_)
        | None =>
          let piece = selected_piece(content, term_data, measured);
          last := Some((content, term_data, measured, piece));
          piece;
        };
      };
    };
  };

  let get_cursor_info = (model: t): Cursor.cursor(Action.t) => {
    let z = model.editor.state.zipper;
    let map = model.statics.info_map;
    let info = Indicated.ci_of(z, map);
    let selection_info = {
      open Util.OptUtil.Syntax;
      let* (id, piece) = selected_term(model);
      let+ selected = Language.Statics.Map.lookup(id, map);
      (piece, Some(selected), Option.map(piece, ~f=Piece.id));
    };
    let (indicated_piece, inspected, entry_id) =
      switch (selection_info) {
      | Some(selection) => selection
      | None => (
          Indicated.for_decoration(z)
          |> Option.map(~f=({ piece, _ }: Indicated.piece) => piece),
          info,
          Indicated.index(z),
        )
      };
    let (inspected, folded_error_ids) =
      inspect_fold(
        map,
        Indicated.presented(map, inspected),
        folded_error_ids(model, indicated_piece),
      );
    {
      info,
      inspected,
      entry_value: Indicated.entry_value_of(entry_id, map),
      implied_hole: Lazy.from_val(None),
      indicated_piece,
      selection: Some(z.selection.content),
      editor: Some(model.editor),
      editor_read_only: true,
      editor_action: x => Some(x),
      undo_action: None,
      redo_action: None,
      error_ids: model.statics.error_ids,
      folded_error_ids,
      contextual_actions: [],
    };
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type persistent = Editor.Model.persistent;
  let persist = (model: t) => model.editor |> Editor.Model.persist;
  let to_string = (model: t) => model.editor |> Editor.Model.to_string;
  let unpersist = p => p |> Editor.Model.unpersist |> mk;
};

/* Debounce statics computation during rapid typing. Only one mode is
   active at a time, so a single timer/flag is shared across all modes. */
module StaticsDebounce = {
  let debounce_ms = 225.0;
  let timer_id: ref(option(Js_of_ocaml.Dom_html.timeout_id)) = ref(None);
  let force_on_next: ref(bool) = ref(false);

  let pending = () => timer_id^ != None || force_on_next^;

  /* Call from calculate to get the statics_mode for this cycle.
     schedule_refresh should dispatch the mode's RefreshStatics action. */
  let consume = (~is_edited, ~schedule_refresh: unit => unit): StaticsMode.t => {
    let force_now = force_on_next^;
    force_on_next := false;
    /* a projector commit is one discrete edit: run statics now rather
       than after the typing debounce (livelit drag → result: -225ms) */
    let projector_edit = Util.AgentPulse.projector_commit^;
    Util.AgentPulse.projector_commit := false;
    if (force_now || is_edited && projector_edit) {
      switch (timer_id^) {
      | Some(id) =>
        Js_of_ocaml.Dom_html.window##clearTimeout(id);
        timer_id := None;
      | None => ()
      };
      Force;
    } else if (is_edited && Float.(debounce_ms > 0.0)) {
      switch (timer_id^) {
      | Some(id) => Js_of_ocaml.Dom_html.window##clearTimeout(id)
      | None => ()
      };
      timer_id :=
        Some(
          Js_of_ocaml.Dom_html.window##setTimeout(
            Js_of_ocaml.Js.wrap_callback(() => {
              timer_id := None;
              /* Keep sends waiting until the scheduled refresh is consumed. */
              force_on_next := true;
              schedule_refresh();
            }),
            Js_of_ocaml.Js.float(debounce_ms),
          ),
        );
      Defer;
    } else {
      Normal;
    };
  };
};

module Update = {
  // There are no events for a read-only editor
  type t;

  /* Calculates the statics for the editor. */
  let calculate =
      (
        ~settings,
        ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
        ~tail_probe=false,
        ~is_edited,
        ~statics_mode: StaticsMode.t=Normal,
        ~ctx=?,
        ~stitch,
        ~dynamics: Language.Dynamics.Map.t,
        ~is_dynamic_term,
        ~ana=?,
        { editor, statics, context_menu, _ }: Model.t,
      )
      : Model.t => {
    /* Throttle gate for full statics recompute. Bypass the debounce when probe
     * ids change, else stale info_map probe_targets let IncrEval.reuse_check
     * reuse old probes and a new probe shows ∅ until the next refresh. Bypass
     * it too when there are no statics yet, as in a restored undo entry
     * (History.slim): there is nothing to show meanwhile, so types and errors
     * would blink off. */
    /* editor passed as a param so this reads the *new* (post-autoprobe) zipper,
     * not a stale captured one. A recompute first takes the statics the agent
     * tool path OFFERED for this very program (CachedStatics.offered_for),
     * computed there for its error check — one statics pass per tool call
     * instead of several. */
    let do_init = (~previous=?, editor: Editor.t) =>
      try(
        switch (
          settings.Language.CoreSettings.statics
          && ctx == None
          && ana == None
          && !is_dynamic_term
          && editor.root == Sort.Exp
            ? CachedStatics.offered_for(~settings, editor.state.zipper) : None
        ) {
        | Some(st)
            when
              phys_equal(stitch(st.term), st.term)
              && Option.is_none(st.catch_up) =>
          Option.iter(previous, ~f=CachedStatics.Walks.forget);
          st;
        | Some(_)
        | None =>
          PerfMetrics.time_statics(() =>
            CachedStatics.init(
              ~previous?,
              ~settings,
              ~stitch,
              ~ctx?,
              ~ana?,
              ~is_dynamic_term,
              ~root=editor.root,
              editor.state.zipper,
            )
          )
        }
      ) {
      | Stack_overflow => CachedStatics.too_deep
      };
    let needs_refresh =
      statics_mode == StaticsMode.Force
      /* Undoing a non-edit (e.g. a pin) can restore a deferred check
         after its timer has fired. No further edit will be needed. */
      || Option.is_some(statics.catch_up)
      && statics_mode != StaticsMode.Defer
      && !StaticsDebounce.pending()
      || phys_equal(statics, CachedStatics.empty)
      || CachedStatics.probes_differ(editor.state.zipper, statics)
      || is_edited
      && statics_mode != StaticsMode.Defer;
    /* A deferred edit can change external typing context even when this
       editor's source is unchanged. Implied-hole info must wait for refresh. */
    let statics =
      needs_refresh
        ? do_init(~previous=statics, editor)
        : is_edited
            ? {
              ...statics,
              completion: None,
              catch_up:
                Some(
                  zipper =>
                    do_init({
                      ...editor,
                      state: {
                        ...editor.state,
                        zipper,
                      },
                    }),
                ),
            }
            : statics;
    PerfMetrics.record_statics_counts(
      ~recompute=needs_refresh,
      ~mode=statics_mode,
      statics,
    );

    let editor =
      PerfMetrics.time_syntax(() =>
        Editor.Update.calculate(
          ~settings,
          ~autoprobe_mode,
          ~tail_probe,
          ~is_edited,
          statics,
          dynamics,
          editor,
        )
      );
    PerfMetrics.record_syntax_counts(editor.syntax);

    /* Editor.calculate may add/remove probes (autoprobe); re-init statics so
     * probe_targets match. Compared against the statics computed above, so
     * this fires only when calculate itself changed the probe set. */
    let statics =
      CachedStatics.probes_differ(editor.state.zipper, statics)
        ? do_init(~previous=statics, editor) : statics;

    /* refresh only statics.targets against the new refractors (cheap; rest of
     * statics stays valid) */
    let statics =
      is_dynamic_term
        ? statics
        : CachedStatics.with_targets(~settings, editor.state.zipper, statics);
    CachedStatics.Walks.keep(statics);
    {
      editor,
      statics,
      dynamics,
      context_menu,
    };
  };
};

module View = {
  // There are no events for a read-only editor
  type event;

  let view =
      (~globals, ~overlays: list(Node.t)=[], ~cull=false, model: Model.t) => {
    let {
      editor:
        {
          syntax:
            {
              measured,
              selection_ids,
              segment,
              shape_map,
              refractor_rows,
              term_data,
              _,
            },
          state: { zipper: z, _ },
          _,
        },
      _,
    }: Model.t = model;
    let info_map = model.statics.info_map;
    let refine_sort = (id, mold_out) =>
      Language.Info.refine_sort_from_mold(~info_map, ~id, mold_out);
    let code_text_view =
      CodeViewable.view(
        ~globals,
        ~measured,
        ~term_data,
        ~buffer_ids=Selection.is_buffer(z.selection) ? selection_ids : [],
        ~shape_map,
        ~refractor_rows,
        ~refine_sort,
        segment,
      );
    /* shared by the error and warning arms */
    let completion = Arms.lazy_completion(z);
    let error_decos =
      Arms.Errors.of_ids(
        ~refine_sort,
        ~simple_indication=globals.settings.simple_indication,
        ~font_metrics=globals.live.font_metrics,
        ~syntax=model.editor.syntax,
        ~completion,
        ErrorSites.drawn(
          ~info_map=model.statics.info_map,
          ~measured=model.editor.syntax.measured,
          model.statics.error_ids,
        ),
      );
    let warning_ids =
      Language.CoreSettings.showing_warnings(globals.settings.core)
        ? model.statics.warning_ids : [];
    let warning_decos =
      Arms.Errors.of_ids(
        ~refine_sort,
        ~is_warning=true,
        ~simple_indication=globals.settings.simple_indication,
        ~font_metrics=globals.live.font_metrics,
        ~syntax=model.editor.syntax,
        ~completion,
        ErrorSites.drawn(
          ~info_map=model.statics.info_map,
          ~measured=model.editor.syntax.measured,
          warning_ids,
        ),
      );
    let container_classes =
      ["code-container"]
      @ (globals.live.meta_down ? ["meta-down"] : [])
      @ (globals.settings.show_row_lines ? ["show-row-lines"] : [])
      /* the cell the viewport-culling range is measured on
         (JsUtil.code_viewport_geometry) */
      @ (cull ? ["cull-scope"] : []);
    Node.div(
      ~attrs=[
        Attr.classes(container_classes),
        /* this editor's line ends, for the per-container offside stagger */
        ProbeStagger.row_ends_attr(measured),
      ],
      // errors after warnings to prioritize errors over warnings
      [code_text_view, warning_decos, error_decos] @ overlays,
    );
  };
};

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
  [@deriving (show({with_path: false}), sexp, yojson)]
  type context_menu_state = Util.Menu.t;

  [@deriving (show({with_path: false}), sexp, yojson)]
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
        ~settings: Language.CoreSettings.t,
        ~inline=false,
        ~root: Sort.t,
        term: Language.Exp.t,
      ) => {
    let seg =
      ExpToSegment.exp_to_segment(
        term,
        ~settings=ExpToSegment.Settings.of_core(~inline, settings),
      );
    let seg = inline ? seg : PrettySegment.prettify(seg);
    seg |> Zipper.unzip |> Editor.Model.mk(~root) |> mk;
  };

  let get_statics = (model: t) => model.statics;

  let get_cursor_info = (model: t): Cursor.cursor(Action.t) => {
    info: Indicated.ci_of(model.editor.state.zipper, model.statics.info_map),
    inspected:
      Indicated.presented_ci(
        model.editor.state.zipper,
        model.statics.info_map,
      ),
    implied_hole: Lazy.from_val(None),
    indicated_piece:
      Indicated.for_decoration(model.editor.state.zipper)
      |> Option.map(~f=({piece, _}: Indicated.piece) => piece),
    selected_text:
      Some(
        () => {
          let z = model.editor.state.zipper;
          Printer.selected_text(
            ~indent=" ",
            ~refractors=z.refractors.manuals,
            z,
          );
        },
      ),
    selection: Some(model.editor.state.zipper.selection.content),
    editor: Some(model.editor),
    editor_read_only: true,
    editor_action: x => Some(x),
    undo_action: None,
    redo_action: None,
    error_ids: model.statics.error_ids,
    contextual_actions: [],
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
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
            debounce_ms,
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
        ~is_edited,
        ~statics_mode: StaticsMode.t=Normal,
        ~ctx=?,
        ~stitch,
        ~dynamics: Language.Dynamics.Map.t,
        ~is_dynamic_term,
        ~ana=?,
        {editor, statics, context_menu, _}: Model.t,
      )
      : Model.t => {
    /* Throttle gate for full statics recompute. Bypass the debounce when probe
     * ids change, else stale info_map probe_targets let IncrEval.reuse_check
     * reuse old probes and a new probe shows ∅ until the next refresh. */
    let probes_differ = (z, statics: CachedStatics.t) =>
      !
        Language.Id.Map.equal(
          (==),
          CachedStatics.probe_ids_of_zipper(z),
          Language.Id.Map.map(statics.targets, ~f=_ => ()),
        );
    /* editor passed as a param so this reads the *new* (post-autoprobe) zipper,
     * not a stale captured one. A recompute first takes the statics the agent
     * tool path OFFERED for this very program (CachedStatics.offered_for),
     * computed there for its error check — one statics pass per tool call
     * instead of several. */
    let do_init = (editor: Editor.t) =>
      switch (
        ctx == None
        && ana == None
        && !is_dynamic_term
        && editor.root == Sort.Exp
          ? CachedStatics.offered_for(~settings, editor.state.zipper) : None
      ) {
      | Some(st) when phys_equal(stitch(st.term), st.term) => st
      | Some(_)
      | None =>
        PerfMetrics.time_statics(() =>
          CachedStatics.init(
            ~settings,
            ~stitch,
            ~ctx?,
            ~ana?,
            ~is_dynamic_term,
            ~root=editor.root,
            editor.state.zipper,
          )
        )
      };
    let needs_refresh =
      statics_mode == StaticsMode.Force
      || probes_differ(editor.state.zipper, statics)
      || is_edited
      && statics_mode != StaticsMode.Defer;
    /* A deferred edit can change external typing context even when this
       editor's source is unchanged. Implied-hole info must wait for refresh. */
    let statics =
      needs_refresh
        ? do_init(editor)
        : is_edited
            ? {
              ...statics,
              completion: None,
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
      probes_differ(editor.state.zipper, statics)
        ? do_init(editor) : statics;

    /* refresh only statics.targets against the new refractors (cheap; rest of
     * statics stays valid) */
    let statics =
      CachedStatics.with_targets(~settings, editor.state.zipper, statics);
    {
      editor,
      statics,
      dynamics,
      context_menu,
    };
  };
};

/* The editor's grid, and its block padding when the blocks are laid out
   padded. Memoized on the identity of the measured map and the block list
   and on the settings that enter it, so a frame that changes none of them
   pays nothing; a few entries, since a page shows a few editors at once. */
type layout = {
  grid: Grid.t,
  padding: option(Padding.t),
};

type layout_key = {
  measured: Measured.t,
  blocks: list(Language.Blocks.t),
  font_metrics: FontMetrics.t,
  show: Settings.Blocks.t,
  how: Settings.Blocks.layout,
  pad: int,
};

let layout_cache: ref(list((layout_key, layout))) = ref([]);
let layout_cache_size = 8;

/* The evaluation blocks join the statics with the last result, so they are
   memoized on the identity of both, like the layout. */
type eval_blocks_key = {
  info_map: Language.Statics.Map.t,
  evaluations: Language.Id.Map.t(int),
};

let eval_blocks_cache:
  ref(list((eval_blocks_key, list(Language.Blocks.t)))) =
  ref([]);

let eval_blocks = (model: Model.t): list(Language.Blocks.t) => {
  let key = {
    info_map: model.statics.info_map,
    evaluations: model.dynamics.evaluations,
  };
  let same = (k: eval_blocks_key) =>
    phys_equal(k.info_map, key.info_map)
    && phys_equal(k.evaluations, key.evaluations);
  switch (List.find(~f=((k, _)) => same(k), eval_blocks_cache^)) {
  | Some((_, blocks)) => blocks
  | None =>
    let blocks =
      Language.EvalBlocks.of_evaluations(
        ~info_map=key.info_map,
        key.evaluations,
      );
    eval_blocks_cache :=
      List.filteri(
        ~f=(i, _) => i < layout_cache_size,
        [(key, blocks), ...eval_blocks_cache^],
      );
    blocks;
  };
};

/* The blocks the settings ask for. */
let blocks = (~globals: Globals.t, model: Model.t): list(Language.Blocks.t) =>
  switch (globals.settings.blocks) {
  | Off => []
  | Types => model.statics.type_blocks
  | Scopes => model.statics.scope_blocks
  | Evaluations => eval_blocks(model)
  };

let layout = (~globals: Globals.t, model: Model.t): layout => {
  let key = {
    measured: model.editor.syntax.measured,
    blocks: blocks(~globals, model),
    font_metrics: globals.font_metrics,
    show: globals.settings.blocks,
    how: globals.settings.block_layout,
    pad: globals.settings.block_pad,
  };
  let same = (k: layout_key) =>
    phys_equal(k.measured, key.measured)
    && phys_equal(k.blocks, key.blocks)
    && FontMetrics.equal(k.font_metrics, key.font_metrics)
    && Settings.Blocks.equal(k.show, key.show)
    && Settings.Blocks.equal_layout(k.how, key.how)
    && k.pad == key.pad;
  switch (List.find(~f=((k, _)) => same(k), layout_cache^)) {
  | Some((_, layout)) => layout
  | None =>
    let layout =
      switch (key.show, key.how) {
      | (Types | Scopes | Evaluations, Padded) =>
        let padding =
          Padding.of_blocks(
            ~pad_cols=float_of_int(key.pad) /. key.font_metrics.col_width,
            ~measured=key.measured,
            ~term_data=model.editor.syntax.term_data,
            key.blocks,
          );
        {
          grid:
            Grid.of_padding(
              ~font_metrics=key.font_metrics,
              ~pad=float_of_int(key.pad),
              padding,
            ),
          padding: Some(padding),
        };
      | (Off, _)
      | (Types | Scopes | Evaluations, Inset) => {
          grid: Grid.flat(key.font_metrics),
          padding: None,
        }
      };
    layout_cache :=
      List.filteri(
        ~f=(i, _) => i < layout_cache_size,
        [(key, layout), ...layout_cache^],
      );
    layout;
  };
};

module View = {
  // There are no events for a read-only editor
  type event;

  let view =
      (
        ~globals: Globals.t,
        ~overlays: list(Node.t)=[],
        ~cull=false,
        model: Model.t,
      ) => {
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
          state: {zipper: z, _},
          _,
        },
      _,
    }: Model.t = model;
    let {grid, padding} = layout(~globals, model);
    let info_map = model.statics.info_map;
    let refine_sort = (id, mold_out) =>
      Language.Info.refine_sort_from_mold(~info_map, ~id, mold_out);
    let code_text_view =
      CodeViewable.view(
        ~globals,
        ~grid,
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
        ~grid,
        ~syntax=model.editor.syntax,
        ~completion,
        ErrorSites.drawn(
          ~info_map=model.statics.info_map,
          ~measured=model.editor.syntax.measured,
          model.statics.error_ids,
        ),
      );
    let warning_ids =
      globals.settings.core.display_warnings ? model.statics.warning_ids : [];
    let warning_decos =
      Arms.Errors.of_ids(
        ~refine_sort,
        ~is_warning=true,
        ~simple_indication=globals.settings.simple_indication,
        ~grid,
        ~syntax=model.editor.syntax,
        ~completion,
        ErrorSites.drawn(
          ~info_map=model.statics.info_map,
          ~measured=model.editor.syntax.measured,
          warning_ids,
        ),
      );
    let blocks =
      switch (padding, blocks(~globals, model)) {
      | (_, []) => []
      | (Some(padding), _) => [
          Highlight.blocks(Highlight.padded_boxes(~grid, padding)),
        ]
      | (None, blocks) => [
          Highlight.blocks(
            Highlight.inset_boxes(~grid, ~syntax=model.editor.syntax, blocks),
          ),
        ]
      };
    let row_lines =
      globals.settings.show_row_lines
        ? [
          div_c(
            "row-lines",
            List.init(Measured.total_rows(measured), ~f=row =>
              Node.div(
                ~attrs=[
                  Attr.classes(["row-line"]),
                  Attr.create(
                    "style",
                    Printf.sprintf(
                      "top: %fpx;",
                      Grid.y_bottom(grid, row) -. 1.,
                    ),
                  ),
                ],
                [],
              )
            ),
          ),
        ]
        : [];
    let container_classes =
      ["code-container"]
      @ (globals.meta_down ? ["meta-down"] : [])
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
      row_lines
      @ blocks
      @ [code_text_view, warning_decos, error_decos]
      @ overlays,
    );
  };
};

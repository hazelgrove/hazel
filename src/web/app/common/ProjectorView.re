open Haz3lcore;
open Virtual_dom.Vdom;
open Node;
open ProjectorBase;
open Util;
open Util.OptUtil.Syntax;
open Util.WebUtil;
open Poly;

/* Re-export visible_rows type from Globals for convenience */
type visible_rows = Globals.VisibleRows.t;

let offside_offset = 4; /* Num characters offset to the right of the end of the line */

/* Filter projector data to only include items in visible row range.
 * For multi-line projectors (like large text areas), we check if ANY part
 * of the projector overlaps with the visible range, not just the origin. */
let filter_by_visibility =
    (
      visible: option(visible_rows),
      data: list('a),
      get_row_range: 'a => (int, int),
    )
    : list('a) =>
  switch (visible) {
  | None => data
  | Some({ first, last }) =>
    List.filter(
      ~f=
        item => {
          let (origin_row, last_row) = get_row_range(item);
          /* Projector is visible if it overlaps with visible range:
           * - Starts before visible area ends: origin_row <= last
           * - Ends after visible area starts: last_row >= first */
          origin_row <= last && last_row >= first;
        },
      data,
    )
  };

module Model = {
  type status = ProjectorBase.View.status;

  type projector_data = {
    owner: int,
    p: Piece.projector,
    info: ProjectorBase.info,
    measurement: Measured.measurement,
    offside_base: int,
    status,
    /* Map refs for view cache identity comparison. `elaborated` is the whole-
     * editor elaborated Exp.t that P.view() may consume via info.elaborated;
     * it must participate in the cache key since info.elaborated is derived
     * from it. Refractors pass None. */
    statics_map: Language.Statics.Map.t,
    dynamics_map: Language.Dynamics.Map.t,
    sample_focus: Language.Sample.Focus.t,
    elaborated: option(Language.Exp.t),
  };

  type t = list(projector_data);

  /* Is projector indicated and if so what side is the caret on? */
  let indication = (p: option(Indicated.piece), id) =>
    switch (p) {
    | Some({ piece: p, side: d, _ }) when Id.equal(Piece.id(p), id) =>
      Some(Direction.toggle(d))
    | _ => None
    };

  /* Find the end of row offset position in grid units. */
  let offside_base =
      (~offset: int, measurement: Measured.measurement, measured: Measured.t)
      : int => {
    Measured.start_row_width(measurement, measured)
    + offset
    - measurement.origin.col;
  };

  let mk_status =
      (
        p: Base.projector,
        ~editor_active: bool,
        ~read_only: bool,
        ~indicated: option(Indicated.piece),
        ~selection_ids: list(Id.t),
        ~error: bool,
        ~warning: bool,
        ~id: Id.t,
        ~sort: Sort.t,
      )
      : status => {
    sort,
    error,
    warning,
    kind: p.kind,
    editor_active,
    read_only,
    indication: editor_active ? indication(indicated, id) : None,
    selected:
      editor_active ? List.mem(selection_ids, id, ~equal=Id.equal) : false,
  };

  let mk =
      (
        ~owner,
        ~syntax: CachedSyntax.t,
        ~indicated: option(Indicated.piece),
        ~statics: Language.Statics.Map.t,
        ~dynamics: Language.Dynamics.Map.t,
        ~sample_focus: Language.Sample.Focus.t,
        ~editor_active: bool,
        ~read_only: bool,
        ~elaborated: option(Language.Exp.t),
        ~error_ids: list(Id.t),
        ~warning_ids: list(Id.t),
      ) => {
    let { projectors, measured, term_data, selection_ids, _ }: CachedSyntax.t = syntax;
    /* Where the editor shows each error and warning. A projector hides its
       syntax, so a problem anywhere in it, projectors it folds included, is
       shown at the projector, as next/previous problem finds it. */
    let shown_at = ids =>
      Id.Map.is_empty(projectors)
        ? Id.Set.empty
        : List.fold(ids, ~init=Id.Set.empty, ~f=(shown, id) =>
            switch (ErrorSites.located(~info_map=statics, ~measured, id)) {
            | Some(id) => Id.Set.add(shown, id)
            | None => shown
            }
          );
    let errors_shown_at = shown_at(error_ids);
    let warnings_shown_at = shown_at(warning_ids);
    List.filter_map(
      ~f=
        ((id, _)) => {
          let* p = Id.Map.find(projectors, id);
          let+ measurement = Measured.find_pr_opt(p, measured);
          let info =
            /* as the shapes were computed */
            ProjectorInfo.mk_info(
              ~show_implicit_quantifiers=
                syntax.shape_show_implicit_quantifiers,
              p,
              ~sample_focus,
              ~statics,
              ~dynamics,
              ~elaborated,
            );
          {
            owner,
            p,
            info,
            measurement,
            offside_base:
              offside_base(~offset=offside_offset, measurement, measured),
            status:
              mk_status(
                p,
                ~sort=TermData.sort(id, term_data),
                ~editor_active,
                ~read_only,
                ~indicated,
                ~selection_ids,
                ~error=Id.Set.mem(errors_shown_at, id),
                ~warning=Id.Set.mem(warnings_shown_at, id),
                ~id,
              ),
            statics_map: statics,
            dynamics_map: dynamics,
            sample_focus,
            elaborated,
          };
        },
      Id.Map.to_alist(projectors),
    );
  };
};

/* Projectors get a default backing decoration similar
 * to token decorations. This can be made transparent
 * in the CSS if no backing is wanted */
let backing_deco =
    (~font_metrics: FontMetrics.t, ~measurement: Measured.measurement, p) =>
  ShardDec.relative({
    font_metrics,
    measurement,
    tips: p |> ProjectorCore.shapes |> ShardDec.tips_of_shapes,
  });

/* Adds attributes to a projector UI to support
 * custom styling when selected or indicated */
let projector_clss =
    (
      ~view_error: bool=false,
      ~id: Id.t,
      { kind, sort, indication, selected, error, warning, editor_active, _ }: Model.status,
    ) =>
  ["projector", ProjectorCore.Kind.name(kind), Sort.show(sort)]
  @ (selected ? ["selected"] : [])
  @ (error || view_error ? ["error"] : [])
  @ (warning ? ["warning"] : [])
  @ (
    editor_active && Option.is_some(OpenMenu.of_probe(id))
      ? ["has-open-menu"] : []
  )
  @ (
    switch (indication) {
    | Some(d) => ["indicated", Direction.show(d)]
    | None => []
    }
  );

/* Whether a cell that takes no edits makes the view of this kind of projector
 * inert: the browser leaves it out of presses, keys, focus and text selection,
 * and a press reaches the cell's code under it, which selects and copies the
 * projector like any other code. Every new kind has to answer.
 * Those that are not made inert have something to read that needs the browser:
 * text to select, a sample to copy, a fold to open. What they ask of the
 * program is dropped in mk_view, so a control of theirs that moves by itself
 * has to look at `status.read_only`. */
let inert_when_read_only = (kind: ProjectorCore.Kind.t): bool =>
  switch (kind) {
  | Checkbox
  | Slider
  | SliderF
  | Card
  | Csv
  | Keybinding
  | Color => true
  /* For now: a livelit may well have something to use without an edit, which
   * needs a design of its own (#3516). */
  | Livelit => true
  | Fold
  | Probe
  | Statics
  | TextArea
  | Table => false
  };

/* The same syntax can appear in two editors. While an editor keeps a
   view, its event handlers must follow the current action dispatcher
   and the current indices, including for a different probe it focuses. */
type outlet = {
  inject: Action.t => Ui_effect.t(unit),
  make_active: Effect.t(unit),
  listed: list(Id.t),
};
let send = (~activate=false, outlet: outlet, id, action) =>
  switch (List.findi(outlet.listed, ~f=(_, x) => Id.equal(x, id))) {
  | Some((idx, _)) =>
    let effect = outlet.inject(action(idx));
    activate ? Effect.Many([outlet.make_active, effect]) : effect;
  | None => Effect.Ignore
  };

module ViewCache = {
  type entry = {
    sources: ProbeProj.sources(string),
    program_value: bool,
    syntax: Segment.t,
    status: Model.status,
    font_metrics: FontMetrics.t,
    core_settings: Language.CoreSettings.t,
    open_menu: option((string, Menu.state)),
    outlet: ref(outlet),
    view: View.t,
  };
  let cache: Swept.t((int, Id.t, bool), entry) = Swept.mk(~bound=128, ());
  let clear = () => Swept.clear(cache);
  let hits = ref(0);
  let misses = ref(0);
  let log_frame = () => {
    hits := 0;
    misses := 0;
    Swept.next_view(cache);
  };

  /* Even a closed probe shows a sample, so focus and window changes
     always matter for its view. The row count can skip those checks
     when no drawer is open. */
  let matches =
      (
        e: entry,
        sources,
        data: Model.projector_data,
        font_metrics,
        core_settings,
      ) =>
    ProbeProj.same_sources(
      ~same_models=String.equal,
      ~any_open=true,
      e.sources,
      sources,
    )
    && Bool.equal(e.program_value, data.info.program_value)
    && Poly.equal(e.core_settings, core_settings)
    && Poly.equal(e.open_menu, OpenMenu.of_probe(data.p.id))
    && Poly.equal(e.status, data.status)
    && FontMetrics.equal(e.font_metrics, font_metrics)
    /* Include ids and grout too. A move can re-zip identical syntax. */
    && Segment.same_pieces(e.syntax, data.info.syntax);
};

/* Keyed by projector id: under culling a scroll step adds/removes probes at
 * the edges; unkeyed, the vdom differ matches positionally and repatches onto
 * a different probe, jumping keyboard focus off the user's probe. */
let view_wrapper =
    (
      ~inject: Action.t => Ui_effect.t(unit),
      ~make_active,
      ~font_metrics: FontMetrics.t,
      ~measurement: Measured.measurement,
      ~status: Model.status,
      ~view_error: bool=false,
      ~listed: list(Id.t),
      ~kind: ProjectorCore.Kind.t,
      ~id: Id.t,
      views: list(Node.t),
    ) =>
  div(
    ~key="proj-" ++ Id.to_string(id),
    ~attrs=[
      Attr.classes(projector_clss(~view_error, ~id, status)),
      /* Stopping propagation here stops the base editor's
       * drag-select interaction from being triggered.
       * However, we let right-clicks bubble through so the
       * context menu can be shown. */
      Attr.on_pointerdown_js_of_ocaml(evt =>
        switch (Pointer.Event.mk(evt)) {
        | { button: Right, _ } => Effect.Ignore /* Let right-clicks bubble for context menu */
        | _ =>
          Effect.Many([
            Effect.Stop_propagation,
            send(
              ~activate=true,
              {
                inject,
                make_active,
                listed,
              },
              id,
              idx =>
              Project(Focus(idx, kind, None))
            ),
          ])
        }
      ),
      DecUtil.abs_style(measurement, ~font_metrics),
      status.read_only && inert_when_read_only(kind)
        ? Attr.create("inert", "") : Attr.empty,
    ],
    views,
  );

/* Dispatches projector external actions to editor-level actions */
let handle = (idx, kind, action: external_action): Action.t =>
  switch (action) {
  | Remove => Project(RemoveIndicated)
  | Escape(d) => Project(Escape(idx, d))
  | EscapeToLineEnd(kind) => Project(EscapeToLineEnd(idx, kind))
  | SetSyntax(f) => Project(SetSyntax(idx, kind, f))
  | JoinTextLines(start, finish, d) =>
    Project(JoinTextLines(idx, start, finish, d))
  | SampleFocus(sc) => Project(SampleFocus(sc))
  | ResetModel(model) => Project(ResetModel(idx, kind, model))
  | Probe(p) => Probe(p)
  | FocusById(_) => failwith("FocusById: intercepted in parent closure")
  };

let offside_wrapper =
    (
      font_metrics: FontMetrics.t,
      offside_base: int,
      ~row: int,
      ~origin_col: int,
      v: Node.t,
    ) =>
  div(
    ~attrs=[
      /* class + row/col identity for the after-display stagger pass
         (ProbeStagger): displays spanning several rows get pushed past
         longer lines below and past displays from rows above */
      Attr.classes(["offside-wrapper"]),
      Attr.create("data-row", string_of_int(row)),
      Attr.create("data-ocol", string_of_int(origin_col)),
      Attr.create(
        "style",
        sprintf(
          "position: absolute; left: %fpx;",
          font_metrics.col_width *. float_of_int(offside_base),
        ),
      ),
    ],
    [v],
  );

/* below view at pane col 0: shift back by origin.col (wrapper sits at the projector's col) */
let below_wrapper =
    (
      font_metrics: FontMetrics.t,
      origin_col: int,
      ~program_value,
      ~shared=false,
      ~rows: option(int),
      v: Node.t,
    ) =>
  div(
    ~attrs=[
      Attr.classes(
        ["below-wrapper"]
        @ (program_value ? ["program-value"] : [])
        @ (shared ? ["shared-line"] : []),
      ),
      /* Gates the scroll-affordance fade (proj-probe.css .at-bottom). */
      Attr.on_scroll_js_of_ocaml(evt => {
        JsUtil.sync_at_bottom_class(evt);
        Effect.Ignore;
      }),
      Attr.create(
        "style",
        Printf.sprintf(
          "position: absolute; top: %fpx; left: %fpx;%s",
          font_metrics.row_height,
          -. (font_metrics.col_width *. float_of_int(origin_col)),
          /* in code-line units, as the content is (font_metrics.row_height
             can differ in the last decimal and show a needless scrollbar),
             plus the 2px top border (border-box; proj-probe.css) and 1px more
             that a card takes */
          switch (rows) {
          | Some(n) =>
            Printf.sprintf(
              " max-height: calc(%d * var(--line-height) * var(--base-font-size) + 3px);",
              n,
            )
          | None => ""
          },
        ),
      ),
    ],
    [v],
  );

let simple_code =
    (
      ~core_settings: Language.CoreSettings.t=Settings.Model.init.core,
      ~background=false,
      ~bare=false,
      ~classes=?,
      font_metrics,
      _sort,
      segment,
    )
    : Node.t => {
  let shape_map = ProjectorCore.Shape.Map.empty; /* Assume this doesn't contain projectors */
  let refractor_rows = Id.Map.empty; /* Assume this doesn't contain refractors (probes) */
  let measured = Measured.of_segment(segment, shape_map, Id.Map.empty);
  let settings = {
    ...Settings.Model.init,
    core: core_settings,
  };
  let code =
    Code.view(
      ~classes?,
      ~measured,
      ~settings,
      ~shape_map,
      ~refractor_rows,
      ~font_metrics,
      ~term_data=Id.Map.empty,
      ~buffer_ids=[],
      segment,
    );
  let backing =
    if (background) {
      switch (
        Highlight.of_segment(
          ~measured,
          ~shape_map,
          ~font_metrics,
          ~shape_init=Some(Convex),
          ~clss=[],
          segment,
        )
      ) {
      | exception _ => []
      | view => view
      };
    } else {
      [];
    };
  div(
    ~attrs=[Attr.class_("code")],
    bare
      ? code
      : [span_c("code-text", code)] @ [div_c("quick-select-deco", backing)],
  );
};

let text_code = (segment): Node.t =>
  div(
    ~attrs=[Attr.class_("code")],
    [
      span_c(
        "code-text",
        [
          div(
            ~attrs=[Attr.classes(["token", "Exp"])],
            [Node.text(Printer.of_segment(~holes="?", segment))],
          ),
        ],
      ),
    ],
  );

let flex_code =
    (
      ~core_settings: Language.CoreSettings.t,
      ~font_metrics,
      ~background=?,
      ~text_only=false,
      ~bare=?,
      ~classes=?,
      sort,
      segment,
    ) => {
  text_only
    ? text_code(segment)
    : simple_code(
        ~core_settings,
        ~background?,
        ~bare?,
        ~classes?,
        font_metrics,
        sort,
        segment,
      );
};

/* What an action that is a projector's own does to it, as part of the drag that
 * is going on, if one is. */
let local_action = (idx: int, p: Piece.projector, info: info, a): Action.t => {
  let (module P) = ProjectorInit.to_module(p.kind);
  let new_model = P.update(p.model, info, a);
  Project(SetModel(idx, p.kind, new_model, DragStep.current^));
};

/* Route top-level metadata to the projector view function. */
let mk_view =
    (
      inject: Action.t => Ui_effect.t(unit),
      make_active,
      font_metrics: FontMetrics.t,
      ~core_settings: Language.CoreSettings.t,
      ~refractor=false,
      { owner, p, info, status, _ } as data: Model.projector_data,
      projector_list: list(Id.t),
    )
    : View.t => {
  let key = (owner, p.id, refractor);
  /* A checkbox needs a fresh hook at every patch. */
  let cacheable = p.kind != Checkbox;
  let current = {
    inject,
    make_active,
    listed: projector_list,
  };
  let sources =
    ProbeProj.sources(
      ~models=p.model,
      ~statics=data.statics_map,
      ~dynamics=data.dynamics_map,
      ~focus=data.sample_focus,
      ~elaborated=data.elaborated,
    );
  switch (Swept.find_opt(ViewCache.cache, key)) {
  | Some(e)
      when
        cacheable
        && ViewCache.matches(e, sources, data, font_metrics, core_settings) =>
    incr(ViewCache.hits);
    e.outlet := current;
    e.view;
  | None
  | Some(_) =>
    incr(ViewCache.misses);
    let (module P) = ProjectorInit.to_module(p.kind);
    let outlet = ref(current);
    let view =
      P.view({
        model: p.model,
        info,
        /* In a read-only cell even a local update can have effects. */
        local: a =>
          status.read_only
            ? Effect.Ignore
            : send(outlet^, p.id, idx => local_action(idx, p, info, a)),
        parent: a =>
          switch (a) {
          | _ when status.read_only => Effect.Ignore
          | FocusById(id) =>
            send(~activate=true, outlet^, id, idx =>
              Project(Focus(idx, Probe, None))
            )
          | a => send(outlet^, p.id, idx => handle(idx, p.kind, a))
          },
        view_seg:
          (~background=?, ~classes=?, ~text_only=?, ~bare=?, sort, segment) =>
          flex_code(
            ~core_settings,
            ~font_metrics,
            ~background?,
            ~classes?,
            ~text_only?,
            ~bare?,
            sort,
            segment,
          ),
        status,
        core_settings,
      });
    if (cacheable) {
      Swept.replace(
        ViewCache.cache,
        key,
        {
          sources,
          syntax: info.syntax,
          program_value: info.program_value,
          status,
          font_metrics,
          core_settings,
          open_menu: OpenMenu.of_probe(p.id),
          outlet,
          view,
        },
      );
    };
    view;
  };
};

/* Extract and collate different layers of the resulting view
 * in order to stratify z-levels across all projectors */
let split_views =
    (
      inject: Action.t => Ui_effect.t(unit),
      make_active,
      font_metrics: FontMetrics.t,
      ~core_settings: Language.CoreSettings.t,
      ~drawer: Id.t => option(Node.t)=_ => None,
      ~share_with_proof: int => bool=_ => false,
      ~skip_inline: bool,
      { p, offside_base, measurement, status, _ } as projector_data: Model.projector_data,
      projector_list: list(Id.t),
    )
    : (Node.t, option(Node.t)) => {
  let views =
    mk_view(
      inject,
      make_active,
      font_metrics,
      ~core_settings,
      ~refractor=skip_inline,
      projector_data,
      projector_list,
    );
  let wrapper =
    view_wrapper(
      ~inject,
      ~make_active,
      ~font_metrics,
      ~measurement,
      ~status,
      ~view_error=views.error,
      ~listed=projector_list,
      ~kind=p.kind,
      ~id=p.id,
    );
  /* The web editor owns interactive drawer contents. Compose them after
     the cached projector view so a new step needs no global invalidation. */
  let views =
    switch (drawer(p.id)) {
    | Some(node) => {
        ...views,
        below: Some(node),
        below_rows: None,
      }
    | None => views
    };
  let views =
    projector_data.info.program_value
      ? {
        ...views,
        offside: None,
      }
      : views;
  let line_view = {
    let offside_view =
      views.offside
      |> Option.map(
           ~f=
             offside_wrapper(
               font_metrics,
               offside_base,
               ~row=measurement.origin.row,
               ~origin_col=measurement.origin.col,
             ),
         )
      |> Option.to_list;
    let below_view =
      views.below
      |> Option.map(~f=node => {
           let program_value = projector_data.info.program_value;
           below_wrapper(
             font_metrics,
             measurement.origin.col,
             ~program_value,
             ~shared=
               !program_value && share_with_proof(measurement.origin.row),
             ~rows=views.below_rows,
             node,
           );
         })
      |> Option.to_list;
    wrapper(
      (skip_inline ? [] : [views.inline])
      @ [backing_deco(~font_metrics, ~measurement, p)]
      @ offside_view
      @ below_view,
    );
  };
  let overlay_view = Option.map(~f=v => wrapper([v]), views.overlay);
  (line_view, overlay_view);
};

let by_measurement = (pd1: Model.projector_data, pd2: Model.projector_data) =>
  compare(pd1.measurement.origin.row, pd2.measurement.origin.row);

/* Returns a div containing all projector UIs, intended to
 * be absolutely positioned atop a rendered editor UI */
let all =
    (
      inject: Action.t => Ui_effect.t(unit),
      make_active,
      font_metrics: FontMetrics.t,
      ~core_settings: Language.CoreSettings.t,
      ~visible: option(visible_rows)=?,
      projector_data: list(Model.projector_data),
      projector_list: list(Id.t),
    ) => {
  /* Sorting the projectors by position tends to be a good
   * z-index default; projectors further to the right or
   * further down count as a higher. On its own this could
   * impinge on hover-dropdowns, but the hovered projector
   * has z-index handled separately. But ideally dropdowns
   * should be on the overlay layer so this doesn't come up */
  let get_row_range = (d: Model.projector_data) => (
    d.measurement.origin.row,
    d.measurement.last.row,
  );
  let (base_views, overlay_views) =
    projector_data
    |> filter_by_visibility(visible, _, get_row_range)
    |> List.sort(~compare=by_measurement)
    |> List.map(
         ~f=
           split_views(
             ~skip_inline=false,
             ~core_settings,
             inject,
             make_active,
             font_metrics,
             _,
             projector_list,
           ),
       )
    |> List.unzip;
  let overlay_views = List.filter_opt(overlay_views);
  [
    div_c(
      "projectors",
      [div_c("base", base_views), div_c("overlays", overlay_views)],
    ),
  ];
};

let move_dir = (key: Key.t): option(Direction.t) =>
  switch (key) {
  | {
      key: D("ArrowLeft"),
      sys: _,
      shift: Up,
      meta: Up,
      ctrl: Up,
      alt: Up,
      _,
    } =>
    Some(Left)
  | {
      key: D("ArrowRight"),
      sys: _,
      shift: Up,
      meta: Up,
      ctrl: Up,
      alt: Up,
      _,
    } =>
    Some(Right)
  | _ => None
  };

/* When a bare caret (the caller checks that nothing is selected) is
 * directly adjacent to a projector, keyboard commands can be overridden
 * here. Right now, trying to move into the projector, that is, pressing
 * left when it's to the left or right when it's to the right, without
 * holding down a modifier, will give the projector focus if its
 * focusable.keyboard is set. Be conservative about these kind of
 * overloads; you need to consider how they interact with all the editor
 * keyboard commands. */
let key_handoff =
    (editor: Editor.t, key: Key.t, projector_list: list(Id.t))
    : option(Action.project) => {
  let z = editor.state.zipper;
  let focus_projector =
      (id: Id.t, kind: ProjectorCore.Kind.t, dir: Direction.t) => {
    let (module P) = ProjectorInit.to_module(kind);
    let idx =
      List.findi(projector_list, ~f=(_, x) => Id.equal(x, id))
      |> Option.map(~f=fst)
      |> Option.value_exn;
    Option.is_some(P.focusable.keyboard)
      ? Some(Action.Focus(idx, kind, Some(dir))) : None;
  };
  if (z.caret != Outer) {
    None;
  } else {
    let (l, r) = Siblings.neighbors(z.relatives.siblings);
    switch (move_dir(key)) {
    | None => None
    | Some(Left) =>
      switch (l) {
      | Some(Projector({ id, kind, _ })) => focus_projector(id, kind, Right)
      | Some(Tile(_) | Grout(_) | Secondary(_))
      | None => None
      }
    | Some(Right) =>
      switch (r) {
      | Some(Projector({ id, kind, _ })) => focus_projector(id, kind, Left)
      | Some(Tile(_) | Grout(_) | Secondary(_))
      | None => None
      }
    };
  };
};

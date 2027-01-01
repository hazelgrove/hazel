open Haz3lcore;
open Virtual_dom.Vdom;
open Node;
open ProjectorBase;
open Util;
open Util.OptUtil.Syntax;
open Util.WebUtil;
open Poly;

let offside_offset = 4; /* Num characters offset to the right of the end of the line */

/* What a projector's view does to the page. */
module Actions = {
  type t = {
    inject: Action.t => Ui_effect.t(unit),
    make_active: Ui_effect.t(unit),
    inject_global: Globals.Action.t => Ui_effect.t(unit),
  };
};

/* Cache projector view results to avoid expensive P.view() calls
 * when statics/dynamics haven't changed (e.g. during debounced typing).
 * It holds only the views of the last two frames. A view reaches the page only
 * through `actions`, which each frame renews: the page's own callbacks hold the
 * whole model they were made for, and that would stay as long as the view. */
module ViewCache = {
  type entry = {
    syntax: Segment.t,
    statics_map: Language.Statics.Map.t,
    dynamics_map: Language.Dynamics.Map.t,
    sample_focus: Language.Sample.Focus.t,
    elaborated: option(Language.Exp.t),
    /* Code.view reads these even when history restores the settings. */
    core_settings: Language.CoreSettings.t,
    secondary_icons: bool,
    settings_version: int,
    open_menu: option((string, Menu.state)),
    status: View.status,
    model: string,
    /* A pin keeps its model when ⇓ changes where its sample goes and
       what Escape does. Only reuse a view drawn for the same role. */
    program_value: bool,
    actions: ref(Actions.t),
    view: View.t,
  };
  /* Several cells of an exercise can draw one projector. */
  type frame = Hashtbl.t(Id.t, list(entry));
  let mk_frame = (): frame => Hashtbl.create(~size=64, (module Id.Key));

  let last: ref(frame) = ref(mk_frame());
  let current: ref(frame) = ref(mk_frame());

  let hits = ref(0);
  let misses = ref(0);

  let new_frame = () => {
    last := current^;
    current := mk_frame();
    hits := 0;
    misses := 0;
  };

  let clear = () => {
    last := mk_frame();
    current := mk_frame();
  };

  let store = (id, entry) =>
    Hashtbl.update(current^, id, ~f=entries =>
      Option.value(entries, ~default=[]) @ [entry]
    );

  /* The view that the last frame drew for the same inputs. It is taken out:
   * a second cell in this frame needs a view with its own actions. */
  let reuse =
      (
        id,
        ~syntax,
        ~statics_map,
        ~dynamics_map,
        ~sample_focus,
        ~elaborated,
        ~settings: Settings.Model.t,
        ~status,
        ~model,
        ~program_value,
        ~actions: Actions.t,
      )
      : option(View.t) => {
    let same = e =>
      /* Fold draws the source even when a comment edit leaves both maps
         intact. Structural comparison stops at shared subtrees. */
      phys_equal(e.statics_map, statics_map)
      && Poly.equal(e.syntax, syntax)
      && phys_equal(e.dynamics_map, dynamics_map)
      && Language.Sample.Focus.equal(e.sample_focus, sample_focus)
      && Option.equal(phys_equal, e.elaborated, elaborated)
      && Poly.equal(e.core_settings, settings.core)
      && e.secondary_icons == settings.secondary_icons
      && e.settings_version == ProbeProj.Settings.version^
      && Poly.equal(e.open_menu, OpenMenu.of_probe(id))
      && Poly.equal(e.status, status)
      && String.equal(e.model, model)
      && e.program_value == program_value;
    switch (
      List.split_while(Hashtbl.find_multi(last^, id), ~f=e => !same(e))
    ) {
    | (_, []) => None
    | (before, [e, ...after]) =>
      Hashtbl.set(last^, ~key=id, ~data=before @ after);
      e.actions := actions;
      store(id, e);
      Some(e.view);
    };
  };
};

module Model = {
  type status = ProjectorBase.View.status;

  type projector_data = {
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
      List.filter_map(
        ids,
        ~f=ErrorSites.located(~info_map=statics, ~measured),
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
                syntax.sources.show_implicit_quantifiers,
              p,
              ~sample_focus,
              ~statics,
              ~dynamics,
              ~elaborated,
            );
          {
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
                ~error=List.mem(errors_shown_at, id, ~equal=Id.equal),
                ~warning=List.mem(warnings_shown_at, id, ~equal=Id.equal),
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
  ["projector", ProjectorCore.Kind.name(kind), Sort.class_of(sort)]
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
 * program is dropped in draw, so a control of theirs that moves by itself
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
      ~idx: int,
      ~kind: ProjectorCore.Kind.t,
      ~id: Id.t,
      ~after_code=false,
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
            make_active,
            inject(Project(Focus(idx, kind, None))),
          ])
        }
      ),
      after_code
        ? Attr.class_("after-code")
        : DecUtil.abs_style(measurement, ~font_metrics),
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

/* In code-line units, as the content is (font_metrics.row_height can differ in
 * the last decimal and show a needless scrollbar), plus the 2px top border
 * (border-box; proj-probe.css) and 1px more that a card takes. */
let max_height = (rows: int): string =>
  sprintf(
    "max-height: calc(%d * var(--line-height) * var(--base-font-size) + 3px);",
    rows,
  );

/* below view at pane col 0: shift back by origin.col (wrapper sits at the projector's col) */
let below_wrapper =
    (
      font_metrics: FontMetrics.t,
      origin_col: int,
      ~rows: option(int),
      ~program_value,
      ~shift,
      ~shared,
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
        (
          program_value
            ? ""
            : sprintf(
                "position: absolute; top: %fpx; left: %fpx;",
                font_metrics.row_height *. float_of_int(1 + shift),
                -. (font_metrics.col_width *. float_of_int(origin_col)),
              )
        )
        ++ Option.value_map(rows, ~default="", ~f=max_height),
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

/* Route top-level metadata to the projector view function. The view is cached,
 * so nothing here may hold the page's callbacks: it gets `actions` instead. */
let draw =
    (
      ~actions: ref(Actions.t),
      ~settings: Settings.Model.t,
      ~live: Globals.Live.t,
      ~color_highlights,
      { p, info, status, _ }: Model.projector_data,
      projector_list: list(Id.t),
    )
    : View.t => {
  let inject = a => actions^.inject(a);
  let core_settings = settings.core;
  let font_metrics = live.font_metrics;
  let globals: Globals.t = {
    ...Globals.Model.init(~settings, ()),
    live,
    color_highlights,
    /* The only global action of a projector is to follow a link out of it. */
    inject_global: a =>
      Effect.Many([actions^.make_active, actions^.inject_global(a)]),
  };
  let (module P) = ProjectorInit.to_module(p.kind);
  let index = id =>
    List.findi(projector_list, ~f=(_, x) => Id.equal(x, id))
    |> Option.map(~f=fst);
  let idx = Option.value_exn(index(p.id));
  P.view({
    model: p.model,
    info,
    /* A read-only editor would ignore these; not asking for them also
       spares the projector's own update, which may have effects. */
    local: a =>
      status.read_only
        ? Effect.Ignore : inject(local_action(idx, p, info, a)),
    parent: a =>
      switch (a) {
      | _ when status.read_only => Effect.Ignore
      | FocusById(id) =>
        switch (index(id)) {
        | Some(target_idx) =>
          Effect.Many([
            actions^.make_active,
            inject(Project(Focus(target_idx, Probe, None))),
          ])
        | None => Effect.Ignore
        }
      | a => inject(handle(idx, p.kind, a))
      },
    view_typ:
      CodeViewable.view_linked_typ(
        ~globals,
        ~settings=CodeViewable.code_view_settings,
      ),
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
};

let mk_view =
    (
      inject: Action.t => Ui_effect.t(unit),
      make_active,
      ~globals as
        { settings, live, color_highlights, inject_global, _ }: Globals.t,
      { p, status, statics_map, dynamics_map, sample_focus, elaborated, _ } as data: Model.projector_data,
      projector_list: list(Id.t),
    )
    : View.t => {
  let actions: Actions.t = {
    inject,
    make_active,
    inject_global,
  };
  /* A cached view keeps the same properties, which the vdom differ skips,
   * hooks included. A checkbox needs its hook run at every patch. */
  let program_value = data.info.program_value;
  let cached: option(View.t) =
    switch (p.kind) {
    | Checkbox => None
    | _ =>
      ViewCache.reuse(
        p.id,
        ~syntax=data.info.syntax,
        ~statics_map,
        ~dynamics_map,
        ~sample_focus,
        ~elaborated,
        ~settings,
        ~status,
        ~model=p.model,
        ~program_value,
        ~actions,
      )
    };
  switch (cached) {
  | Some(view) =>
    ViewCache.hits := ViewCache.hits^ + 1;
    view;
  | None =>
    ViewCache.misses := ViewCache.misses^ + 1;
    let actions = ref(actions);
    let view =
      draw(
        ~actions,
        ~settings,
        ~live,
        ~color_highlights,
        data,
        projector_list,
      );
    ViewCache.store(
      p.id,
      {
        syntax: data.info.syntax,
        statics_map,
        dynamics_map,
        sample_focus,
        elaborated,
        core_settings: settings.core,
        secondary_icons: settings.secondary_icons,
        settings_version: ProbeProj.Settings.version^,
        open_menu: OpenMenu.of_probe(p.id),
        status,
        model: p.model,
        program_value,
        actions,
        view,
      },
    );
    view;
  };
};

/* Extract and collate different layers of the resulting view
 * in order to stratify z-levels across all projectors */
let split_views =
    (
      inject: Action.t => Ui_effect.t(unit),
      make_active,
      ~globals: Globals.t,
      ~drawer: ProjectorBase.info => option(Node.t)=_ => None,
      ~below_line=_ => (0, false),
      ~skip_inline: bool,
      { p, offside_base, measurement, status, _ } as projector_data: Model.projector_data,
      projector_list: list(Id.t),
    )
    : (Node.t, option(Node.t)) => {
  let idx =
    List.findi(projector_list, ~f=(_, x) => Id.equal(x, p.id))
    |> Option.map(~f=fst)
    |> Option.value_exn;
  let font_metrics = globals.live.font_metrics;
  let views =
    mk_view(inject, make_active, ~globals, projector_data, projector_list);
  let wrapper =
    view_wrapper(
      ~inject,
      ~make_active,
      ~font_metrics,
      ~measurement,
      ~status,
      ~view_error=views.error,
      ~idx,
      ~kind=p.kind,
      ~id=p.id,
    );
  /* The web editor owns interactive drawer contents. Compose them after
     the cached projector view so a new step needs no global invalidation. */
  let views =
    switch (drawer(projector_data.info)) {
    | Some(node) => {
        ...views,
        below: Some(node),
        below_rows: None,
      }
    | None => views
    };
  let program_value = projector_data.info.program_value;
  let views =
    program_value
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
           let (shift, shared) =
             program_value ? (0, false) : below_line(measurement.origin.row);
           below_wrapper(
             font_metrics,
             measurement.origin.col,
             ~rows=views.below_rows,
             ~program_value,
             ~shift,
             ~shared,
             node,
           );
         })
      |> Option.to_list;
    wrapper(
      ~after_code=program_value,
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
      ~globals: Globals.t,
      ~visible: option(Globals.VisibleRows.t)=?,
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
    |> Globals.VisibleRows.filter(visible, _, get_row_range)
    |> List.sort(~compare=by_measurement)
    |> List.map(
         ~f=
           split_views(
             ~skip_inline=false,
             ~globals,
             inject,
             make_active,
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

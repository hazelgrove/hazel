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

/* Where a view's handlers send their actions. An action names its projector
 * by its index in the editor's list, which moves when a projector above comes
 * or goes: so a handler reads this when it runs, and a kept view needs no
 * redrawing for it. */
type outlet = {
  mutable inject: Action.t => Ui_effect.t(unit),
  mutable listed: list(Id.t),
};

let index_of = (listed: list(Id.t), id: Id.t): option(int) =>
  List.findi(listed, ~f=(_, x) => Id.equal(x, id)) |> Option.map(~f=fst);

/* Cache projector view results to avoid expensive P.view() calls when
 * nothing the view is drawn from has changed (e.g. during debounced typing).
 * Per editor and projector: editors can share ids (a stack cell and its
 * program). */
module ViewCache = {
  module Key = {
    /* the measuring editor (Measured.t.owner), and the projector */
    [@deriving sexp_of]
    type t = (int, Id.Key.t);
    let compare = ((m, a): t, (n, b): t) =>
      switch (Int.compare(m, n)) {
      | 0 => Id.compare(a, b)
      | c => c
      };
    let hash = ((n, id): t) => n * 31 + Id.hash(id);
  };
  type entry = {
    /* what the projector stands for: the same pieces, or ones a caret move
       re-zipped */
    syntax: Segment.t,
    font_metrics: FontMetrics.t,
    outlet,
    statics_map: Language.Statics.Map.t,
    dynamics_map: Language.Dynamics.Map.t,
    sample_focus: Language.Sample.Focus.t,
    elaborated: option(Language.Exp.t),
    core_settings: Language.CoreSettings.t,
    settings_version: int,
    status: View.status,
    model: string,
    view: View.t,
    last_used: int /* tick of the last hit or store */
  };
  let cache: Hashtbl.t(Key.t, entry) =
    Hashtbl.create(~size=64, (module Key));

  /* jsoo has no weak refs: an id that stops rendering (autoprobe mints
     fresh probe ids per edit) would pin its entry, and with it a whole
     generation of statics, dynamics, elaboration and vdom closures.
     log_frame ticks once per editor per frame and sweeps stale entries */
  let tick: ref(int) = ref(0);

  let lookup =
      (
        key,
        ~syntax,
        ~font_metrics,
        ~statics_map,
        ~dynamics_map,
        ~sample_focus,
        ~elaborated,
        ~core_settings,
        ~status,
        ~model,
      )
      : option(entry) =>
    switch (Hashtbl.find(cache, key)) {
    | Some(e)
        when
          phys_equal(e.statics_map, statics_map)
          && phys_equal(e.dynamics_map, dynamics_map)
          && Language.Sample.Focus.equal(e.sample_focus, sample_focus)
          && CachedSyntax.elaborated_phys_eq(e.elaborated, elaborated)
          && Poly.equal(e.core_settings, core_settings)
          && e.settings_version == ProbeProj.Settings.version^
          && Poly.equal(e.status, status)
          && String.equal(e.model, model)
          && FontMetrics.equal(e.font_metrics, font_metrics)
          && Segment.same_program(e.syntax, syntax) =>
      if (e.last_used != tick^) {
        Hashtbl.set(
          cache,
          ~key,
          ~data={
            ...e,
            last_used: tick^,
          },
        );
      };
      Some(e);
    | _ => None
    };

  let store =
      (
        key,
        ~syntax,
        ~font_metrics,
        ~outlet,
        ~statics_map,
        ~dynamics_map,
        ~sample_focus,
        ~elaborated,
        ~core_settings,
        ~status,
        ~model,
        ~view,
      ) =>
    Hashtbl.set(
      cache,
      ~key,
      ~data={
        syntax,
        font_metrics,
        outlet,
        statics_map,
        dynamics_map,
        sample_focus,
        elaborated,
        core_settings,
        settings_version: ProbeProj.Settings.version^,
        status,
        model,
        view,
        last_used: tick^,
      },
    );

  let hits = ref(0);
  let misses = ref(0);
  let log_frame = () => {
    hits := 0;
    misses := 0;
    incr(tick);
    if (tick^ mod 8 == 0) {
      Hashtbl.filter_inplace(cache, ~f=e => tick^ - e.last_used <= 24);
    };
  };
};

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
    /* the editor (Measured.t.owner) */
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
            ProjectorInfo.mk_info(
              p,
              ~sample_focus,
              ~statics,
              ~dynamics,
              ~elaborated,
            );
          {
            owner: measured.owner,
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
      { kind, sort, indication, selected, error, warning }: Model.status,
    ) =>
  ["projector", ProjectorCore.Kind.name(kind), Sort.show(sort)]
  @ (selected ? ["selected"] : [])
  @ (error || view_error ? ["error"] : [])
  @ (warning ? ["warning"] : [])
  @ (
    switch (indication) {
    | Some(d) => ["indicated", Direction.show(d)]
    | None => []
    }
  );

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
      views: list(Node.t),
    ) =>
  div(
    ~key="proj-" ++ Id.to_string(id),
    ~attrs=[
      Attr.classes(projector_clss(~view_error, status)),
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
      DecUtil.abs_style(measurement, ~font_metrics),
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
let below_wrapper = (font_metrics: FontMetrics.t, origin_col: int, v: Node.t) =>
  div(
    ~attrs=[
      Attr.classes(["below-wrapper"]),
      /* Gates the scroll-affordance fade (proj-probe.css .at-bottom). */
      Attr.on_scroll_js_of_ocaml(evt => {
        JsUtil.sync_at_bottom_class(evt);
        Effect.Ignore;
      }),
      Attr.create(
        "style",
        Printf.sprintf(
          "position: absolute; top: %fpx; left: %fpx;",
          font_metrics.row_height,
          -. (font_metrics.col_width *. float_of_int(origin_col)),
        ),
      ),
    ],
    [v],
  );

let simple_code =
    (~background=false, ~classes=?, font_metrics, _sort, segment): Node.t => {
  let shape_map = ProjectorCore.Shape.Map.empty; /* Assume this doesn't contain projectors */
  let refractor_rows = Id.Map.empty; /* Assume this doesn't contain refractors (probes) */
  let measured = Measured.of_segment(segment, shape_map, Id.Map.empty);
  let code =
    Code.view(
      ~classes?,
      ~measured,
      ~settings=Settings.Model.init,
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
    [span_c("code-text", code)] @ [div_c("quick-select-deco", backing)],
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
      ~font_metrics,
      ~background=?,
      ~text_only=false,
      ~classes=?,
      sort,
      segment,
    ) => {
  text_only
    ? text_code(segment)
    : simple_code(~background?, ~classes?, font_metrics, sort, segment);
};

/* Route top-level metadata to the projector view function. */
let mk_view =
    (
      inject: Action.t => Ui_effect.t(unit),
      font_metrics: FontMetrics.t,
      ~core_settings: Language.CoreSettings.t,
      {
        owner,
        p,
        info,
        status,
        statics_map,
        dynamics_map,
        sample_focus,
        elaborated,
        _,
      }: Model.projector_data,
      projector_list: list(Id.t),
    )
    : View.t =>
  switch (
    ViewCache.lookup(
      (owner, p.id),
      ~syntax=info.syntax,
      ~font_metrics,
      ~statics_map,
      ~dynamics_map,
      ~sample_focus,
      ~elaborated,
      ~core_settings,
      ~status,
      ~model=p.model,
    )
  ) {
  | Some({ outlet, view, _ }) =>
    ViewCache.hits := ViewCache.hits^ + 1;
    outlet.inject = inject;
    outlet.listed = projector_list;
    view;
  | None =>
    ViewCache.misses := ViewCache.misses^ + 1;
    let (module P) = ProjectorInit.to_module(p.kind);
    let outlet = {
      inject,
      listed: projector_list,
    };
    /* nothing to do once the projector is gone */
    let send = (id: Id.t, action: int => Action.t) =>
      switch (index_of(outlet.listed, id)) {
      | Some(idx) => outlet.inject(action(idx))
      | None => Effect.Ignore
      };
    let view =
      P.view({
        model: p.model,
        info,
        local: a => {
          let new_model = P.update(p.model, info, a);
          send(p.id, idx => Project(SetModel(idx, p.kind, new_model)));
        },
        parent: a =>
          switch (a) {
          | FocusById(id) =>
            send(id, idx => Project(Focus(idx, Probe, None)))
          | a => send(p.id, idx => handle(idx, p.kind, a))
          },
        view_seg: (~background=?, ~classes=?, ~text_only=?, sort, segment) =>
          flex_code(
            ~font_metrics,
            ~background?,
            ~classes?,
            ~text_only?,
            sort,
            segment,
          ),
        status,
        core_settings,
      });
    ViewCache.store(
      (owner, p.id),
      ~syntax=info.syntax,
      ~font_metrics,
      ~outlet,
      ~statics_map,
      ~dynamics_map,
      ~sample_focus,
      ~elaborated,
      ~core_settings,
      ~status,
      ~model=p.model,
      ~view,
    );
    view;
  };

/* Extract and collate different layers of the resulting view
 * in order to stratify z-levels across all projectors */
let split_views =
    (
      inject: Action.t => Ui_effect.t(unit),
      make_active,
      font_metrics: FontMetrics.t,
      ~core_settings: Language.CoreSettings.t,
      ~skip_inline: bool,
      { p, offside_base, measurement, status, _ } as projector_data: Model.projector_data,
      projector_list: list(Id.t),
    )
    : (Node.t, option(Node.t)) => {
  let idx = index_of(projector_list, p.id) |> Option.value_exn;
  let views =
    mk_view(
      inject,
      font_metrics,
      ~core_settings,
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
      ~idx,
      ~kind=p.kind,
      ~id=p.id,
    );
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
      |> Option.map(~f=below_wrapper(font_metrics, measurement.origin.col))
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

/* When the caret is directly adjacent to a projector, keyboard commands
 * can be overidden here. Right now, trying to move into the projector,
 * that is, pressing left when it's to the right or vice-versa, without
 * holding down a modifier, will give the projector focus (if its can_focus)
 * flag is set. Be conservative about these kind of overloads; you need
 * to consider how they interact with all the editor keyboard commands.
 * For example, without the modifiers check, this would break selection
 * around a projector. */
let key_handoff =
    (editor: Editor.t, key: Key.t, projector_list: list(Id.t))
    : option(Action.project) => {
  let z = editor.state.zipper;
  switch (
    move_dir(key),
    Siblings.neighbors(editor.state.zipper.relatives.siblings),
  ) {
  | _ when z.caret != Outer => None
  | (Some(Left), (Some(Projector({ id, kind, _ })), _)) =>
    let (module P) = ProjectorInit.to_module(kind);
    let idx = index_of(projector_list, id) |> Option.value_exn;
    Option.is_some(P.focusable.keyboard)
      ? Some(Focus(idx, kind, Some(Right))) : None;
  | (Some(Right), (_, Some(Projector({ id, kind, _ })))) =>
    let (module P) = ProjectorInit.to_module(kind);
    let idx = index_of(projector_list, id) |> Option.value_exn;
    Option.is_some(P.focusable.keyboard)
      ? Some(Focus(idx, kind, Some(Left))) : None;
  | _ => None
  };
};

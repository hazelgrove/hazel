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

/* Cache projector view results to avoid expensive P.view() calls
 * when statics/dynamics haven't changed (e.g. during debounced typing).
 * Per-projector cache keyed on map identity + status + model. Handles
 * multiple editors calling into the same cache without thrashing. */
module ViewCache = {
  type entry = {
    statics_map: Language.Statics.Map.t,
    dynamics_map: Language.Dynamics.Map.t,
    sample_focus: Language.Sample.Focus.t,
    elaborated: option(Language.Exp.t),
    core_settings: Language.CoreSettings.t,
    settings_version: int,
    /* ForeignStore.version when drawn: a livelit's view reads foreign data
       by foreign_get, which a write changes with no change to the model */
    foreign_version: int,
    open_menu: option((string, Menu.state)),
    status: View.status,
    model: string,
    view: View.t,
  };
  let cache: Hashtbl.t(Id.t, entry) =
    Hashtbl.create(~size=64, (module Id.Key));

  let lookup =
      (
        id,
        ~statics_map,
        ~dynamics_map,
        ~sample_focus,
        ~elaborated,
        ~core_settings,
        ~status,
        ~model,
      )
      : option(View.t) =>
    switch (Hashtbl.find(cache, id)) {
    | Some(e)
        when
          phys_equal(e.statics_map, statics_map)
          && phys_equal(e.dynamics_map, dynamics_map)
          && Language.Sample.Focus.equal(e.sample_focus, sample_focus)
          && CachedSyntax.elaborated_phys_eq(e.elaborated, elaborated)
          && Poly.equal(e.core_settings, core_settings)
          && e.settings_version == ProbeProj.Settings.version^
          && e.foreign_version == Language.ForeignStore.version^
          && Poly.equal(e.open_menu, OpenMenu.of_probe(id))
          && Poly.equal(e.status, status)
          && String.equal(e.model, model) =>
      Some(e.view)
    | _ => None
    };

  let store =
      (
        id,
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
      ~key=id,
      ~data={
        statics_map,
        dynamics_map,
        sample_focus,
        elaborated,
        core_settings,
        settings_version: ProbeProj.Settings.version^,
        foreign_version: Language.ForeignStore.version^,
        open_menu: OpenMenu.of_probe(id),
        status,
        model,
        view,
      },
    );

  let clear = () => Hashtbl.clear(cache);

  let hits = ref(0);
  let misses = ref(0);
  let log_frame = () => {
    hits := 0;
    misses := 0;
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
    editor_active,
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
        /* The frame drawn: None for the root editor, Some(sid) for splice
           sid's sub-editor. A projector in a splice is drawn by that
           splice's frame alone, where it is measured. */
        ~frame: option(Id.t),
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
          let* () =
            CachedSyntax.frame_owns_id(frame, id, syntax) ? Some() : None;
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
      ~id: Id.t,
      { kind, sort, indication, selected, error, warning, editor_active }: Model.status,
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
  | SetTerm(term, keep_splices) =>
    Project(SetTerm(idx, kind, term, keep_splices))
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

/* What draws a splice: a sub-editor of the main editor, from CodeEditable,
   which ProjectorView cannot name. */
type render_splice = Base.splice => Node.t;

/* A splice drawn as its code, for a caller with no sub-editor to give. */
let static_splice = (~core_settings, ~font_metrics, s: Base.splice): Node.t =>
  div(
    ~attrs=[Attr.classes(["splice"])],
    [flex_code(~core_settings, ~font_metrics, Sort.Any, s.content)],
  );

/* Route top-level metadata to the projector view function. */
let mk_view =
    (
      inject: Action.t => Ui_effect.t(unit),
      make_active,
      font_metrics: FontMetrics.t,
      ~core_settings: Language.CoreSettings.t,
      ~render_splice: option(render_splice)=?,
      {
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
    : View.t => {
  let splices = Segment.direct_splices(p.syntax);
  /* A cached view keeps the same properties, which the vdom differ skips,
   * hooks included. A checkbox needs its hook run at every patch. A view
   * with splices draws their code and the caret in them, which its key
   * does not hold, so it is drawn afresh. */
  let cacheable =
    switch (p.kind, splices) {
    | (Checkbox, _)
    | (_, [_, ..._]) => false
    | (_, []) => true
    };
  let cached: option(View.t) =
    switch (cacheable) {
    | false => None
    | true =>
      ViewCache.lookup(
        p.id,
        ~statics_map,
        ~dynamics_map,
        ~sample_focus,
        ~elaborated,
        ~core_settings,
        ~status,
        ~model=p.model,
      )
    };
  switch (cached) {
  | Some(view) =>
    ViewCache.hits := ViewCache.hits^ + 1;
    view;
  | None =>
    ViewCache.misses := ViewCache.misses^ + 1;
    let (module P) = ProjectorInit.to_module(p.kind);
    let idx =
      List.findi(projector_list, ~f=(_, x) => Id.equal(x, p.id))
      |> Option.map(~f=fst)
      |> Option.value_exn;
    let splice_sizes = Measured.splice_sizes(p.syntax);
    let render_splice =
      Option.value(
        render_splice,
        ~default=static_splice(~core_settings, ~font_metrics),
      );
    let view =
      P.view({
        model: p.model,
        info,
        local: a => {
          let new_model = P.update(p.model, info, a);
          inject(Project(SetModel(idx, p.kind, new_model)));
        },
        parent: a =>
          switch (a) {
          | FocusById(id) =>
            let target_idx =
              List.findi(projector_list, ~f=(_, x) => Id.equal(x, id))
              |> Option.map(~f=fst);
            switch (target_idx) {
            | Some(target_idx) =>
              Effect.Many([
                make_active,
                inject(Project(Focus(target_idx, Probe, None))),
              ])
            | None => Effect.Ignore
            };
          | a => inject(handle(idx, p.kind, a))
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
        splice_view: id =>
          switch (
            List.find(splices, ~f=(s: Base.splice) => Id.equal(s.id, id))
          ) {
          | Some(s) => render_splice(s)
          | None => Node.none
          },
        splice_size: id => Measured.splice_size_of(splice_sizes, id),
        splices,
        status,
        core_settings,
      });
    if (cacheable) {
      ViewCache.store(
        p.id,
        ~statics_map,
        ~dynamics_map,
        ~sample_focus,
        ~elaborated,
        ~core_settings,
        ~status,
        ~model=p.model,
        ~view,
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
      ~render_splice: option(render_splice)=?,
      ~skip_inline: bool,
      { p, offside_base, measurement, status, _ } as projector_data: Model.projector_data,
      projector_list: list(Id.t),
    )
    : (Node.t, option(Node.t)) => {
  let idx =
    List.findi(projector_list, ~f=(_, x) => Id.equal(x, p.id))
    |> Option.map(~f=fst)
    |> Option.value_exn;
  let views =
    mk_view(
      inject,
      make_active,
      font_metrics,
      ~core_settings,
      ~render_splice?,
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
      ~render_splice: option(render_splice)=?,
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
             ~render_splice?,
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
      | Some(Tile(_) | Grout(_) | Secondary(_) | Splice(_))
      | None => None
      }
    | Some(Right) =>
      switch (r) {
      | Some(Projector({ id, kind, _ })) => focus_projector(id, kind, Left)
      | Some(Tile(_) | Grout(_) | Secondary(_) | Splice(_))
      | None => None
      }
    };
  };
};

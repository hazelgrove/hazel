open Util;
open ProjectorBase;
open Poly;
open Virtual_dom.Vdom;

open Js_of_ocaml;
open Language;
open RichProbe;
open RichProbeRegistry;

/* Global, UI-only probe display state (mutable refs). See ZipperBase.re. */

[@deriving (show({with_path: false}), sexp, yojson)]
type probe_model = {
  active_renderer: option(packed_model),
  drawer_mode: bool,
  /* Bumped to force a repaint when only the global open_dropdown ref
   * changed (SetModel repaints only on structural model change). */
  dropdown_redraw: int,
  /* When no renderer is explicitly active, render the first applicable
   * one automatically (canvas value wells). Off for editor probes. */
  [@default false]
  auto_rich: bool,
  /* dbl-click toggles the auto rendering back to the text view */
  [@default false]
  rich_off: bool,
  /* Drawer folds, by path into the value, shared by the probe's samples:
     a group the user opened (true) or folded (false), and the items a
     sequence shows after `…+N` clicks. See ValueOutline. */
  [@default []]
  folds: list((string, bool)),
  [@default []]
  shown: list((string, int)),
  /* the drawer's height cap in rows, once its edge is dragged */
  [@default None]
  drawer_rows: option(int),
  /* the drawer's sample width, once the first sample is resized */
  [@default None]
  drawer_width: option(int),
  /* per-sample explicit widths (sample.id -> columns), most recent first */
  [@default []]
  widths: list((int, int)),
  /* keyboard fold cursor in drawer mode (path key, or path ++ "#more") */
  [@default None]
  fold_cursor: option(string),
};

let init_probe_model: probe_model = {
  active_renderer: None,
  drawer_mode: false,
  dropdown_redraw: 0,
  auto_rich: false,
  rich_off: false,
  folds: [],
  shown: [],
  drawer_rows: None,
  drawer_width: None,
  widths: [],
  fold_cursor: None,
};

/* Any deserialization failure resets to defaults (transient UI state). */
let probe_model_of_sexp = sexp =>
  switch (probe_model_of_sexp(sexp)) {
  | model => model
  | exception (RichProbeRegistry.Unknown_renderer(rid)) =>
    print_endline("probe_model_of_sexp: unknown renderer " ++ rid);
    init_probe_model;
  | exception (Failure(msg)) =>
    print_endline("probe_model_of_sexp: malformed payload: " ++ msg);
    init_probe_model;
  | exception _ => init_probe_model
  };

/* `^^probe_<rid>` trigger-option mapping: a pin whose model selects
   renderer <rid> (in its empty state) round-trips through text. A
   drawer-only renderer's trigger opens the drawer too. */
let model_string_for_renderer = (rid: string): option(string) =>
  rid == "drawer"
    ? Some(
        sexp_of_probe_model({
          ...init_probe_model,
          drawer_mode: true,
        })
        |> Sexplib.Sexp.to_string,
      )
    : RichProbeRegistry.find(rid)
      |> Option.map(~f=(r: packed_renderer) =>
           sexp_of_probe_model({
             ...init_probe_model,
             active_renderer: Some(r.empty_model),
             drawer_mode: r.drawer_only,
           })
           |> Sexplib.Sexp.to_string
         );

/* Canvas wells pass their stored model (or the default) through this to
   turn on automatic rich rendering. */
let model_string_auto_rich = (stored: option(string)): string => {
  let m =
    switch (stored) {
    | Some(s) =>
      try(probe_model_of_sexp(Sexplib.Sexp.of_string(s))) {
      | _ => init_probe_model
      }
    | None => init_probe_model
    };
  {
    ...m,
    auto_rich: true,
  }
  |> sexp_of_probe_model
  |> Sexplib.Sexp.to_string;
};

/* Equal up to dropdown_redraw and fold_cursor, which are transient UI state:
   undo would have nothing to show for a change in them alone. */
let same_for_history = (a: string, b: string): bool => {
  let key = s =>
    switch (probe_model_of_sexp(Sexplib.Sexp.of_string(s))) {
    | m =>
      Some(
        sexp_of_probe_model({
          ...m,
          dropdown_redraw: 0,
          fold_cursor: None,
        })
        |> Sexplib.Sexp.to_string,
      )
    | exception _ => None
    };
  String.equal(a, b)
  || (
    switch (key(a), key(b)) {
    | (Some(ka), Some(kb)) => String.equal(ka, kb)
    | (Some(_), None)
    | (None, Some(_))
    | (None, None) => false
    }
  );
};

let renderer_of_model_string = (model: string): option(string) =>
  switch (probe_model_of_sexp(Sexplib.Sexp.of_string(model))) {
  | {active_renderer: Some(PModel(rid, _, _)), _} => Some(rid)
  | {active_renderer: None, drawer_mode: true, _} => Some("drawer")
  | {active_renderer: None, _} => None
  | exception _ => None
  };

[@deriving (show({with_path: false}), sexp, yojson)]
type action =
  | ChangeLength(int, int)
  | ToggleModal(option(packed_model))
  | RendererAction(packed_action)
  | ToggleWindowMode
  | ToggleAutoRich
  | ToggleDrawerMode
  | SetDrawerMode(bool)
  | SetFold(string, bool)
  | ShowItems(string, int)
  | SetFoldCursor(option(string))
  | SetDrawerRows(int)
  | SetDrawerWidth(int)
  | Repaint
  | ToggleDropdown(string)
  | SetDropdown(option(string))
  | ResetSettings;

type sample_display =
  | Inline
  | Block;

module Settings = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type sample_base =
    | Calls
    | Hybrid
    | StepRange
    | Simple;

  [@deriving (show({with_path: false}), sexp, yojson)]
  type drawer_settings = {width: int};

  [@deriving (show({with_path: false}), sexp, yojson)]
  type settings = {
    window: Sample.Window.mode,
    sample_base,
    before_cutoff: option(int),
    after_cutoff: option(int),
    caller_cutoff: option(int),
    callee_cutoff: option(int),
    drawer: drawer_settings,
    /* render the first applicable rich view in place of sample text for
       ANY probe (small content only — the in-chip embed); per-probe
       dbl-click still opts out */
    auto_rich_default: bool,
  };

  type set_action =
    | ToggleAutoRichDefault
    | ToggleWindow
    | SetWindow(Sample.Window.mode)
    | SetSampleBase(sample_base)
    | ToggleBeforeCutoff
    | ToggleAfterCutoff
    | ToggleCallerCutoff
    | ToggleCalleeCutoff;

  let init_drawer: drawer_settings = {width: 80};

  let init: settings = {
    window: Single,
    sample_base: Simple,
    before_cutoff: None,
    after_cutoff: None,
    caller_cutoff: None,
    callee_cutoff: None,
    drawer: init_drawer,
    auto_rich_default: true,
  };

  let skip_unaligned_nav = true;

  let update = (settings: settings, action: set_action): settings =>
    switch (action) {
    | ToggleAutoRichDefault => {
        ...settings,
        auto_rich_default: !settings.auto_rich_default,
      }
    | ToggleWindow => {
        ...settings,
        window:
          switch (settings.window) {
          | Sample.Window.Single => Many
          | Many => Single
          },
      }
    | SetWindow(window) => {
        ...settings,
        window,
      }
    | SetSampleBase(base) => {
        ...settings,
        sample_base: base,
      }
    | ToggleBeforeCutoff => {
        ...settings,
        before_cutoff: settings.before_cutoff == None ? Some(1) : None,
      }
    | ToggleAfterCutoff => {
        ...settings,
        after_cutoff: settings.after_cutoff == None ? Some(1) : None,
      }
    | ToggleCallerCutoff => {
        ...settings,
        caller_cutoff: settings.caller_cutoff == None ? Some(1) : None,
      }
    | ToggleCalleeCutoff => {
        ...settings,
        callee_cutoff: settings.callee_cutoff == None ? Some(1) : None,
      }
    };

  let offset = Stdlib.Hashtbl.create(100);

  let s = ref(init);
  let version = ref(0);

  /* '/' keyboard mode (orthogonal to open_dropdown): the focused sample's
   * dropdown stays open and follows arrow-nav. CSS-driven, transient. */
  let sticky = ref(false);

  /* Set by Page.view each render; lets the projector's '/' affordance
   * dispatch a global Settings update. */
  let on_sticky_toggle: ref(unit => Virtual_dom.Vdom.Effect.t(unit)) =
    ref(_ => Virtual_dom.Vdom.Effect.Ignore);

  let set_sticky = (b: bool) => {
    sticky := b;
    version := version^ + 1;
  };

  /* DOM id of the open right-click dropdown (None = closed). */
  let open_dropdown: ref(option(string)) = ref(None);
  let set_open_dropdown = (o: option(string)) => {
    open_dropdown := o;
    version := version^ + 1;
  };

  let reset_mode = () => {
    Stdlib.Hashtbl.clear(offset);
    s := init;
    open_dropdown := None;
    sticky := false;
    version := version^ + 1;
  };

  let go = (a: set_action): unit => {
    s := update(s^, a);
    version := version^ + 1;
  };
};

open Settings;
open Node;

type probe_ctx = {
  id: Id.t,
  ap_id: option(Id.t),
  statics: Language.Statics.Info.t,
  settings,
  dynamics: Dynamics.Info.t,
  utility: ProjectorBase.utility,
  parent: external_action => Ui_effect.t(unit),
  local: action => Ui_effect.t(unit),
  sort: Sort.t,
  active_renderer_id: option(string),
  /* auto-rich applies here: value dbl-click toggles rich <-> text
     (instead of ToggleWindowMode) */
  auto_rich_ready: bool,
  /* the explicitly chosen renderer's model, for in-value rendering */
  rich_model: option(packed_model),
  /* auto-rich is on and not toggled off */
  auto_rich_on: bool,
  /* per-probe auto (canvas wells): embed regardless of size — the
     global default only auto-embeds content that fits inline_rows_cap */
  auto_unbounded: bool,
  /* the parent editor's caret is on this probe's term */
  indicated: bool,
  p_info: info,
  /* drawer folds, height and width live in the model */
  model: probe_model,
  /* the first sample shown, whose width is the drawer's */
  first_sample: option(int),
};

module WindowState = {
  let get_offset = (k: Id.t): int =>
    switch (Stdlib.Hashtbl.find_opt(offset, k)) {
    | Some(v) => v
    | None => 0
    };

  let set_offset = (k: Id.t, v: int) => Stdlib.Hashtbl.replace(offset, k, v);

  let reform =
      (
        ~window: Sample.Window.mode,
        id: Id.t,
        all_samples: int,
        cursor_idx: int,
      )
      : (int, int) => {
    let max = Sample.Window.max_samples(window);
    let new_offset =
      Sample.Window.adjusted_offset(
        ~cursor_idx,
        ~current_offset=get_offset(id),
        ~max_samples=max,
        ~total=all_samples,
      );
    set_offset(id, new_offset);
    (new_offset, max);
  };
};

module SampleWidth = {
  let max_entries = 64;

  let find = (model: probe_model, sample_id: int): option(int) =>
    List.Assoc.find(model.widths, ~equal=Int.equal, sample_id);

  let is_explicit = (model: probe_model, sample: Sample.t): bool =>
    Option.is_some(find(model, sample.id));

  let get =
      (model: probe_model, window: Sample.Window.mode, sample: Sample.t): int =>
    find(model, sample.id)
    |> Option.value(~default=window == Single ? 150 : 12);

  let set = (model: probe_model, id: int, length: int): list((int, int)) =>
    ListUtil.take(
      max_entries,
      [
        (id, length),
        ...List.Assoc.remove(model.widths, ~equal=Int.equal, id),
      ],
    );
};

let select_samples =
    (
      ~settings: settings,
      ~id: Id.t,
      ~ap_id: option(Id.t),
      ~filtered: option(list(Sample.t))=?,
      dynamics: Dynamics.Info.t,
    )
    : list(Sample.t) => {
  let samples =
    switch (filtered) {
    | Some(s) => s
    | None =>
      Sample.Selection.filter_by_pin(
        ~ap_id,
        ~pinned=dynamics.sample_focus.pinned_stack,
        ~pinned_interval=dynamics.pinned_interval,
        dynamics.samples,
      )
    };
  let first_idx =
    Sample.Selection.most_aligned_index(
      ~ap_id,
      dynamics.sample_focus,
      samples,
    );
  if (first_idx == None && settings.window == Single) {
    [];
  } else {
    let cursor_idx = first_idx |> Option.value(~default=0);
    let all_samples = List.length(samples);
    let (new_offset, max) =
      WindowState.reform(
        ~window=settings.window,
        id,
        all_samples,
        cursor_idx,
      );
    ListUtil.slice(new_offset, max, samples) |> List.rev;
  };
};

let seg_of_exp = ProbeUtil.seg_of_exp;
let abbreviated_seg_of = ProbeUtil.abbreviated_seg_of;

/* rich content at most this many rows renders IN the offside row;
   taller content lives in the drawer instead (an explicit activation
   auto-opens it) */
let inline_rows_cap = 4;

/* Whether rich content `rows` tall, from renderer `r`, lives in the
   drawer rather than in a sample chip */
let in_drawer = (r: packed_renderer, rows: int): bool =>
  rows > inline_rows_cap || r.drawer_only;

module DrawerHeight = {
  /* Cap until the drawer's edge is dragged; taller content scrolls
     inside `.below-wrapper`. */
  let max_rows = 15;
  /* the range a drag of the edge sets */
  let min_rows = 2;
  let most_rows = 60;

  /* In-progress drag previews held outside the undo snapshot so each drag
     commits a single undoable model update on release. */
  let preview_rows: ref(option((Id.t, int))) = ref(Stdlib.Option.None);

  type width_preview = {
    probe_id: Id.t,
    sample_id: int,
    is_drawer_width: bool,
    action_of_width: int => action,
    start: int,
    mutable current: int,
  };
  let preview_width: ref(option(width_preview)) = ref(Stdlib.Option.None);

  let cap = (~id: option(Id.t)=?, model: probe_model): int =>
    switch (id, preview_rows^) {
    | (Some(id), Some((pid, r))) when Id.equal(id, pid) => r
    | _ => Option.value(model.drawer_rows, ~default=max_rows)
    };

  /* The first sample's width is the probe's, and resizing it (by shift-drag
     or Shift+Left/Right) resizes them all. A later sample resizes on its own:
     resizing it for all would move it out from under the pointer. */
  let first_shown = (samples: list(Sample.t)): option(int) =>
    switch (Sample.Selection.collate(samples) |> snd |> List.concat) {
    | [s, ..._] => Some(s.id)
    | [] => None
    };

  let is_probe_width = (~first: option(int), sample_id: int): bool =>
    first == Some(sample_id);

  let resize_action =
      (~first: option(int), sample_id: int, width: int): action => {
    let w = max(ValueOutline.min_width, width);
    is_probe_width(~first, sample_id)
      ? SetDrawerWidth(w) : ChangeLength(sample_id, w);
  };

  let sample_width =
      (
        ~id: option(Id.t)=?,
        model: probe_model,
        ~first: option(int),
        sample: Sample.t,
      )
      : int => {
    let probe_wide =
      switch (id, preview_width^) {
      | (Some(id), Some(p))
          when Id.equal(id, p.probe_id) && p.is_drawer_width =>
        p.current
      | _ =>
        Option.value(model.drawer_width, ~default=Settings.s^.drawer.width)
      };
    /* a later sample's width may come from a narrower inline resize */
    let later_wide =
      switch (id, preview_width^) {
      | (Some(id), Some(p))
          when
            Id.equal(id, p.probe_id)
            && !p.is_drawer_width
            && p.sample_id == sample.id =>
        Some(p.current)
      | _ => SampleWidth.find(model, sample.id)
      };
    max(
      ValueOutline.min_width,
      first == Some(sample.id)
        ? probe_wide : Option.value(later_wide, ~default=probe_wide),
    );
  };

  let folds = (model: probe_model): ValueOutline.folds => {
    opened: model.folds,
    shown: model.shown,
  };

  let outline =
      (
        ~id: option(Id.t)=?,
        model: probe_model,
        utility,
        ~first,
        sample: Sample.t,
      )
      : ValueOutline.out =>
    ValueOutline.layout(
      utility,
      sample.value,
      ~width=sample_width(~id?, model, ~first, sample),
      ~rows=cap(~id?, model),
      ~folds=folds(model),
    );

  /* Uncapped content height in rows. */
  let content_rows = (model: probe_model, info: info): int =>
    switch (info.dynamics, info.statics) {
    | (Some(dynamics), Some(statics)) =>
      let settings = Settings.s^;
      let ap_id = Sample.Focus.cur_var_ap(statics);
      let samples = select_samples(~settings, ~id=info.id, ~ap_id, dynamics);
      let first = first_shown(samples);
      List.fold_left(
        ~f=
          (acc, sample) =>
            max(
              acc,
              ValueOutline.rows(
                outline(~id=info.id, model, info.utility, ~first, sample),
              ),
            ),
        ~init=1,
        samples,
      );
    | _ => 1
    };

  let compute = (model: probe_model, info: info): int =>
    min(cap(~id=info.id, model), content_rows(model, info));
};

module DrawerNav = {
  type head = (
    string,
    [
      | `Open
      | `Fold
      | `More(int)
    ],
  );

  let cursor_id = ((key, kind): head): string =>
    switch (kind) {
    | `Open
    | `Fold => key
    | `More(_) => key ++ "#more"
    };

  let strip_more = (s: string): string =>
    String.chop_suffix(s, ~suffix="#more") |> Option.value(~default=s);

  let parent_path = (s: string): option(string) =>
    if (String.is_empty(s)) {
      Stdlib.Option.None;
    } else {
      switch (String.rindex(s, '.')) {
      | Some(i) => Some(String.prefix(s, i))
      | None => Some("")
      };
    };

  /* Clamp a stored fold_cursor to a head present in `heads`, else the
     nearest enclosing or earlier head. */
  let clamp = (heads: list(head), cursor: option(string)): option(string) =>
    switch (cursor, heads) {
    | (None, _)
    | (_, []) => Stdlib.Option.None
    | (Some(target), _) =>
      let ids = List.map(heads, ~f=cursor_id);
      if (List.mem(ids, target, ~equal=String.equal)) {
        Some(target);
      } else {
        let rec find_ancestor = (k: string): option(string) =>
          if (List.mem(ids, k, ~equal=String.equal)) {
            Some(k);
          } else {
            switch (parent_path(k)) {
            | Some(p) => find_ancestor(p)
            | None => Stdlib.Option.None
            };
          };
        switch (find_ancestor(strip_more(target))) {
        | Some(_) as hit => hit
        | None =>
          let earlier =
            List.filter(ids, ~f=id => String.compare(id, target) <= 0);
          switch (List.last(earlier)) {
          | Some(_) as hit => hit
          | None => List.hd(ids)
          };
        };
      };
    };

  type nav_key = [
    | `Up
    | `Down
    | `Left
    | `Right
    | `Enter
  ];

  let step =
      (heads: list(head), ~cursor: option(string), key: nav_key)
      : option(action) =>
    switch (heads) {
    | [] => Stdlib.Option.None
    | _ =>
      let ids = List.map(heads, ~f=cursor_id);
      let cur = clamp(heads, cursor);
      let index_of = id =>
        List.findi(ids, ~f=(_, x) => String.equal(x, id))
        |> Option.map(~f=fst);
      switch (key, cur) {
      | (`Down, None) => Some(SetFoldCursor(Some(List.hd_exn(ids))))
      | (`Down, Some(id)) =>
        switch (index_of(id)) {
        | Some(i) =>
          let next_i = min(List.length(ids) - 1, i + 1);
          Some(SetFoldCursor(Some(List.nth_exn(ids, next_i))));
        | None => Stdlib.Option.None
        }
      | (`Up, None) => Stdlib.Option.None
      | (`Up, Some(id)) =>
        switch (index_of(id)) {
        | Some(i) when i > 0 =>
          Some(SetFoldCursor(Some(List.nth_exn(ids, i - 1))))
        | Some(_) => Some(SetFoldCursor(Stdlib.Option.None))
        | None => Stdlib.Option.None
        }
      | (`Enter | `Right | `Left, None) => Stdlib.Option.None
      | (`Enter | `Right, Some(id)) =>
        switch (List.find(heads, ~f=h => String.equal(cursor_id(h), id))) {
        | Some((k, `Open)) => Some(SetFold(k, true))
        | Some((k, `More(next))) => Some(ShowItems(k, next))
        | Some((_, `Fold))
        | None => Stdlib.Option.None
        }
      | (`Left, Some(id)) =>
        switch (List.find(heads, ~f=h => String.equal(cursor_id(h), id))) {
        | Some((k, `Fold)) => Some(SetFold(k, false))
        | Some((_, `Open | `More(_)))
        | None => Stdlib.Option.None
        }
      };
    };
};

let pos_rel_to_target = (e: Js.t(Dom_html.mouseEvent)): option(Point.t) => {
  open Float;
  let (col_width, row_height) = JsUtil.font_metrics_from_specimen();
  let text_box =
    e##.currentTarget
    |> Js.Opt.to_option
    |> Option.map(~f=JsUtil.get_child_with_class(_, "code"))
    |> Option.join;
  switch (text_box) {
  | None => None
  | Some(text_box) =>
    let x_rel = of_int(e##.clientX) -. text_box##getBoundingClientRect##.left;
    let y_rel = of_int(e##.clientY) -. text_box##getBoundingClientRect##.top;
    let row = to_int(y_rel /. row_height);
    let col = to_int(round(x_rel /. col_width));
    Some({
      row,
      col,
    });
  };
};

let length_cls = (length: int): string =>
  if (length > 10) {
    "extra";
  } else if (length > 4) {
    "s" ++ string_of_int(length - 4);
  } else {
    "s0";
  };

/* Depth classes from call stack relation (structural effects: displacement, stacking) */
let depth_clss =
    (~settings, ~ap_id, dynamics: Dynamics.Info.t, sample: Sample.t)
    : list(string) => {
  let relation =
    Sample.Focus.relation(
      ~trimmed=true,
      ~ap_id,
      dynamics.sample_focus,
      sample,
    );
  switch (relation.relative_level_to_cursor) {
  | Same => ["depth-same"]
  | Below(n)
      when settings.before_cutoff == None || Some(n) <= settings.before_cutoff => [
      "depth-below",
      "depth-" ++ string_of_int(n),
    ]
  | Above(n)
      when settings.after_cutoff == None || Some(n) <= settings.after_cutoff => [
      "depth-above",
      "depth-" ++ string_of_int(n),
    ]
  | _ => []
  };
};

let color_clss =
    (~settings, ~ap_id, dynamics: Dynamics.Info.t, sample: Sample.t)
    : list(string) => {
  let step_range_clss = () =>
    switch (
      Sample.Focus.step_containment(
        ~focus_range=dynamics.sample_focus.step_range,
        sample,
      )
    ) {
    | StepEqual => ["focus"]
    | StepContains => ["related-before"]
    | StepContainedWithin => ["related-after"]
    | StepDisjointBefore => ["tangent-before"]
    | StepDisjointAfter => ["tangent-after"]
    | StepNoFocus => ["unrelated"]
    };
  switch (settings.sample_base) {
  | Calls =>
    let relation =
      Sample.Focus.relation(
        ~trimmed=true,
        ~ap_id,
        dynamics.sample_focus,
        sample,
      );
    switch (
      relation.is_call_cursor,
      relation.is_call_above_call_cursor,
      relation.is_below_indicated_call,
    ) {
    | (true, _, _) => ["focus"]
    | (_, Some(0), _) => ["related-before"]
    | (_, Some(_), _) when settings.caller_cutoff == None => [
        "related-before",
      ]
    | (_, _, Some(0)) => ["related-after"]
    | (_, _, Some(_)) when settings.callee_cutoff == None => [
        "related-after",
      ]
    | (_, _, _) =>
      switch (relation.relative_level_to_cursor) {
      | Above(n)
          when
            settings.after_cutoff == None || Some(n) <= settings.after_cutoff => [
          "tangent-before",
        ]
      | Below(n)
          when
            settings.before_cutoff == None
            || Some(n) <= settings.before_cutoff => [
          "tangent-after",
        ]
      | _ => ["unrelated"]
      }
    };
  | StepRange => step_range_clss()
  | Hybrid =>
    if (sample.call_stack == []) {
      step_range_clss();
    } else {
      let relation =
        Sample.Focus.relation(
          ~trimmed=true,
          ~ap_id,
          dynamics.sample_focus,
          sample,
        );
      if (relation.is_call_cursor) {
        ["focus"];
      } else {
        step_range_clss();
      };
    }
  | Simple =>
    let relation =
      Sample.Focus.relation(
        ~trimmed=true,
        ~ap_id,
        dynamics.sample_focus,
        sample,
      );
    relation.is_call_cursor ? ["focus"] : ["off-focus"];
  };
};

let cursor_clss =
    (~settings, ~ap_id, dynamics: Dynamics.Info.t, sample: Sample.t)
    : list(string) => {
  color_clss(~settings, ~ap_id, dynamics, sample)
  @ depth_clss(~settings, ~ap_id, dynamics, sample);
};

module Debug = {
  let stack = (stack: CallStack.t): string =>
    stack
    |> List.map(~f=(f: CallStack.frame) => Id.str3(f.id))
    |> String.concat(~sep="\n");

  let str = (~ap_id: option(Id.t), sample: Sample.t): string =>
    "sample id: "
    ++ string_of_int(sample.id)
    ++ "\n"
    ++ "ap:"
    ++ (
      switch (Sample.Focus.cur_call(ap_id, sample)) {
      | Some([{id: ap_id, _}, ..._]) => Id.str3(ap_id)
      | _ => "None"
      }
    )
    ++ "\nstack:\n"
    ++ stack(sample.call_stack)
    ++ "\nstep-range:\n"
    ++ Printf.sprintf("[%d, %d]", sample.step_start, sample.step_end)
    ++ "\ntime: "
    ++ Printf.sprintf("%.0f", sample.time);
};

let pin_call = (ctx: probe_ctx) =>
  switch (ctx.ap_id, Dynamics.Info.is_in(ctx.dynamics)) {
  | (Some(ap_id), Some(sample)) =>
    let call_stack = CallStack.extend(ap_id, sample.call_stack);
    ctx.parent(Probe(Pin(call_stack, ap_id)));
  | _ => Effect.Ignore
  };

/* Pin enclosing call: pin the call that produced the sample, the head of
 * its stack. toggle_pin_call takes the pin's span from that call; giving
 * it the sample's own span would pin just the sample's evaluation and hide
 * (⍟) the rest of the call. */
let enclosing_call_pin = (sample: Sample.t): option(Action.sample_focus) =>
  switch (sample.call_stack) {
  | [] => None
  | call_stack => Some(TogglePin(call_stack, None))
  };

let focus_call = (ctx: probe_ctx) =>
  switch (
    Option.bind(Dynamics.Info.is_in(ctx.dynamics), ~f=enclosing_call_pin)
  ) {
  | Some(pin) => ctx.parent(SampleFocus(pin))
  | None => Effect.Ignore
  };

let find_best_budget = (width_at: int => int, target_width: int): int => {
  let rec find_upper = (b: int): int =>
    if (b > 500 || width_at(b) > target_width) {
      b;
    } else {
      find_upper(b * 2 + 1);
    };
  let upper = find_upper(max(1, target_width));
  let rec bisect = (lo: int, hi: int): int =>
    if (lo >= hi) {
      lo;
    } else {
      let mid = (lo + hi + 1) / 2;
      if (width_at(mid) <= target_width) {
        bisect(mid, hi);
      } else {
        bisect(lo, mid - 1);
      };
    };
  bisect(target_width, upper);
};

module ValueState = {
  let mousedown: ref(option(Js.t(Dom_html.element))) =
    ref(Stdlib.Option.None);
};

/* Shift-drag resizes a sample. While Shift is held, `shift-held` on the
   body gives samples a horizontal resize cursor (proj-probe.css limits it
   to the pointer being over a sample); during the drag, `sample-resizing`
   keeps it wherever the pointer goes. Shift is "held" only for a bare
   Shift: any other key clears it (capitals, Shift+arrows), and it is not
   set while a text field has focus. Installed once, at app startup. */
module ResizeCursor = {
  let installed = ref(false);
  let set_class = (cls: string, on: bool) => {
    let list = Dom_html.document##.body##.classList;
    on ? list##add(Js.string(cls)) : list##remove(Js.string(cls));
  };
  let dragging = (on: bool) => set_class("sample-resizing", on);
  /* The editor itself is a focusable div, so any of these has focus
     instead of it */
  let typing_elsewhere = (): bool =>
    switch (Js.Opt.to_option(Dom_html.document##.activeElement)) {
    | Some(el) =>
      Js.Opt.test(
        Js.Unsafe.meth_call(
          el,
          "closest",
          [|
            Js.Unsafe.inject(
              Js.string("input, textarea, [contenteditable]"),
            ),
          |],
        ),
      )
    | None => false
    };
  let install = () =>
    if (! installed^) {
      installed := true;
      let on_key = (down: bool, e: Js.t(Dom_html.keyboardEvent)) => {
        if (Js.Optdef.to_option(e##.key) == Some(Js.string("Shift"))) {
          set_class("shift-held", down && !typing_elsewhere());
        } else if (down) {
          set_class("shift-held", false);
        };
        Js._true;
      };
      let listen = (~capture=true, target, name, f) =>
        Dom_html.addEventListener(
          target,
          Dom_html.Event.make(name),
          Dom_html.handler(f),
          Js.bool(capture),
        )
        |> ignore;
      let end_drag = () => {
        ValueState.mousedown := None;
        dragging(false);
      };
      listen(Dom_html.document, "keydown", on_key(true));
      listen(Dom_html.document, "keyup", on_key(false));
      /* The chip's own pointerup misses a drag that ends after the chip is
         gone (Cmd+E mid-drag) or that the browser cancels */
      listen(
        Dom_html.document,
        "pointerup",
        _ => {
          end_drag();
          Js._true;
        },
      );
      listen(
        Dom_html.document,
        "pointercancel",
        _ => {
          DrawerHeight.preview_width := None;
          end_drag();
          Js._true;
        },
      );
      /* bubbling, so only the window's own blur: in the capture phase it
         would also see every element losing focus */
      listen(
        ~capture=false,
        Dom_html.window,
        "blur",
        _ => {
          set_class("shift-held", false);
          DrawerHeight.preview_width := None;
          end_drag();
          Js._true;
        },
      );
    };
};

let value_view =
    (
      ~display: sample_display,
      /* Thunk, not a prebuilt effect: local(action) runs eagerly, so a
         bare effect would toggle on every render instead of on click. */
      ~alt_toggle: unit => Ui_effect.t(unit),
      ~fold_cursor: option(string)=Stdlib.Option.None,
      ctx: probe_ctx,
      ~num_total,
      view_seg,
      local,
      sample: Sample.t,
    ) => {
  let {settings, ap_id, utility, _} = ctx;
  let val_pointerdown = (e: Js.t(Dom_html.pointerEvent)) => {
    if (Js.to_bool(e##.shiftKey)) {
      let target =
        e##.currentTarget |> Js.Opt.get(_, _ => failwith("no target"));
      JsUtil.setPointerCapture(target, e##.pointerId);
      ValueState.mousedown := Some(target);
      ResizeCursor.dragging(true);
    };
    ctx.parent(
      SampleFocus(Capture(Sample.capture_of_sample(sample), ap_id)),
    );
  };

  let commit_width_preview = (): Effect.t(unit) =>
    switch (DrawerHeight.preview_width^) {
    | Some(p) when Id.equal(ctx.id, p.probe_id) =>
      DrawerHeight.preview_width := None;
      if (p.current != p.start) {
        local(p.action_of_width(p.current));
      } else {
        local(Repaint);
      };
    | _ => Effect.Ignore
    };

  let val_pointerup = (e: Js.t(Dom_html.pointerEvent)) => {
    let target =
      e##.currentTarget |> Js.Opt.get(_, _ => failwith("no target"));
    if (JsUtil.hasPointerCapture(target, e##.pointerId)) {
      JsUtil.releasePointerCapture(target, e##.pointerId);
    };
    ValueState.mousedown := None;
    ResizeCursor.dragging(false);
    commit_width_preview();
  };

  let val_mousemove = (e: Js.t(Dom_html.mouseEvent)) => {
    /* buttons > 0 guards a stale drag flag: capture can be lost without a
       pointerup, which would otherwise resize on shift-hover with no button. */
    let buttons: int = Js.Unsafe.get(e, "buttons");
    if (buttons == 0) {
      ValueState.mousedown := None;
      ResizeCursor.dragging(false);
      commit_width_preview();
    } else {
      switch (
        ValueState.mousedown^,
        Js.to_bool(e##.shiftKey) ? pos_rel_to_target(e) : None,
      ) {
      | (Some(_), Some(goal)) =>
        let target_width = max(1, goal.col);
        /* Inline: width isn't linear in budget (Abbreviate is discrete), so
         * bisect. Block: wrap width is target_width directly, floored as the
         * drawer draws it, so a drag never stores a narrower width. */
        let budget =
          switch (display) {
          | Inline =>
            let width_at = (b: int): int =>
              abbreviated_seg_of(utility, b, sample.value) |> snd;
            find_best_budget(width_at, target_width);
          | Block => max(ValueOutline.min_width, target_width)
          };
        let is_drawer_width =
          display == Block
          && DrawerHeight.is_probe_width(~first=ctx.first_sample, sample.id);
        let action_of_width =
          switch (display) {
          | Block =>
            DrawerHeight.resize_action(~first=ctx.first_sample, sample.id)
          | Inline => (w => ChangeLength(sample.id, w))
          };
        switch (DrawerHeight.preview_width^) {
        | Some(p)
            when
              Id.equal(ctx.id, p.probe_id)
              && p.sample_id == sample.id
              && p.is_drawer_width == is_drawer_width =>
          if (budget != p.current) {
            p.current = budget;
            local(Repaint);
          } else {
            Effect.Ignore;
          }
        | _ =>
          let start =
            switch (display) {
            | Block =>
              DrawerHeight.sample_width(
                ctx.model,
                ~first=ctx.first_sample,
                sample,
              )
            | Inline => SampleWidth.get(ctx.model, settings.window, sample)
            };
          DrawerHeight.preview_width :=
            Some({
              probe_id: ctx.id,
              sample_id: sample.id,
              is_drawer_width,
              action_of_width,
              start,
              current: budget,
            });
          local(Repaint);
        };
      | _ => Effect.Ignore
      };
    };
  };

  let (seg, length_class) =
    switch (display) {
    | Inline =>
      let preview_inline =
        switch (DrawerHeight.preview_width^) {
        | Some(p)
            when
              Id.equal(ctx.id, p.probe_id)
              && !p.is_drawer_width
              && p.sample_id == sample.id =>
          Some(p.current)
        | _ => None
        };
      let length =
        switch (preview_inline) {
        | Some(w) => w
        | None =>
          if (!SampleWidth.is_explicit(ctx.model, sample) && num_total == 1) {
            150;
          } else {
            SampleWidth.get(ctx.model, settings.window, sample);
          }
        };
      let (seg, length) = abbreviated_seg_of(utility, length, sample.value);
      (Some(seg), [length_cls(length)]);
    | Block => (None, [])
    };
  let text_view = () =>
    switch (seg) {
    | Some(seg) => view_seg(~text_only=false, seg)
    | None =>
      ValueOutlineView.mk(
        ~cursor=fold_cursor,
        ~on_fold=(key, b) => local(SetFold(key, b)),
        ~on_show=(key, n) => local(ShowItems(key, n)),
        ~view_seg=view_seg(~text_only=false),
        DrawerHeight.outline(
          ~id=ctx.id,
          ctx.model,
          utility,
          ~first=ctx.first_sample,
          sample,
        ),
      )
    };

  div(
    ~attrs=[
      Attr.classes(
        ["value", ...length_class]
        @ cursor_clss(
            ~settings=ctx.settings,
            ~ap_id=ctx.ap_id,
            ctx.dynamics,
            sample,
          )
        @ (Option.is_some(ap_id) ? ["ap"] : [])
        @ (!ValueChecker.is_value(sample.value) ? ["indet"] : []),
      ),
      Attr.on_double_click(_ =>
        ctx.auto_rich_ready ? local(ToggleAutoRich) : local(ToggleWindowMode)
      ),
      /* Suppress the native menu (Ctrl is the escape hatch to it). */
      Attr.on_contextmenu(evt =>
        Key.ctrl_held(evt)
          ? Effect.Ignore
          : Effect.Many([Effect.Stop_propagation, Effect.Prevent_default])
      ),
      Attr.on_pointerdown(evt => {
        let button: int = Js.Unsafe.coerce(evt)##.button;
        let alt = Js.to_bool(Js.Unsafe.coerce(evt)##.altKey);
        let ctrl = Key.ctrl_held(evt);
        button == 2 && ctrl
          /* Ctrl + right-click defers to the native menu. */
          ? Effect.Ignore
          : button == 2 || alt
              /* Right-click/alt-click opens the sample dropdown; stop the
                 event before the editor's own pointerdown menu. Also fires
                 the Focus + sample-capture a normal click would. */
              ? Effect.Many([
                  ctx.parent(FocusById(ctx.id)),
                  val_pointerdown(evt),
                  alt_toggle(),
                  Effect.Stop_propagation,
                  Effect.Prevent_default,
                ])
              : Key.meta_held(evt)
                  /* Stop propagation: Pin can reorder the refractor list,
                     invalidating the wrapper's render-time Focus idx. */
                  ? Effect.Many([
                      Effect.Stop_propagation,
                      Option.is_some(ctx.ap_id)
                        ? pin_call(ctx) : focus_call(ctx),
                    ])
                  : val_pointerdown(evt);
      }),
      Attr.on_pointerup(val_pointerup),
      Attr.on_mousemove(val_mousemove),
    ],
    {
      /* rich content renders INSIDE the sample chip, inert
         (pointer-events: none), so the chip keeps every sample
         interaction: right/alt-click dropdown (with Hide), click to
         capture, dbl-click toggles. Explicit renderers embed unless
         they live in the drawer (in_drawer); auto-rich (wells) embeds
         unconditionally. */
      let render_rich = (r: packed_renderer, pm: packed_model) =>
        r.render_model(
          pm,
          ~scope=string_of_int(sample.id),
          ~info=ctx.p_info,
          ~exp=sample.value,
          ~view_seg=(_, sg) => view_seg(~text_only=false, sg),
          ~local=pa => local(RendererAction(pa)),
          ~parent=ctx.parent,
          ~sort=ctx.sort,
          (),
        );
      let rich_node =
        switch (ctx.rich_model) {
        | Some(pm) =>
          switch (find(RichProbe.renderer_id_of_model(pm))) {
          | Some(r)
              when
                r.can_handle(ctx.sort, sample.value)
                && (
                  switch (r.drawer_rows(ctx.sort, sample.value)) {
                  | Some(n) => !in_drawer(r, n)
                  | None => true
                  }
                ) =>
            render_rich(r, pm)
          | _ => None
          }
        | None when ctx.auto_rich_on =>
          switch (
            List.find(renderers, ~f=(r: packed_renderer) =>
              r.can_handle(ctx.sort, sample.value)
              /* a vacuous match (empty hand) still renders when a
                 SIBLING sample at this site is real evidence */
              && (
                r.auto_applies(ctx.sort, sample.value)
                || List.exists(
                     ~f=(s: Sample.t) => r.auto_applies(ctx.sort, s.value),
                     ctx.dynamics.samples,
                   )
              )
              && (
                ctx.auto_unbounded
                || (
                  switch (r.drawer_rows(ctx.sort, sample.value)) {
                  | Some(n) => n <= inline_rows_cap
                  | None => true
                  }
                )
              )
            )
          ) {
          | Some(r) =>
            switch (r.init_model(ctx.sort, sample.value)) {
            | Some(pm) => render_rich(r, pm)
            | None => None
            }
          | None => None
          }
        | None => None
        };
      switch (rich_node) {
      | Some(n) => [div(~attrs=[Attr.classes(["value-rich"])], [n])]
      | None => [text_view()]
      };
    },
  );
};

/* Standalone rich rendering for ONE value, outside any probe: the
   in-chip auto logic (first non-table matching renderer, inert) without
   the sample-stream machinery. Aggregate/type wells use this — mixing
   samples from different probes into one navigable stream would break
   the indication/window invariants, so they render value chips instead. */
let standalone_rich =
    (~info: info, ~sort: Sort.t, ~view_seg, value: Exp.t): option(Node.t) => {
  let pick =
    List.find(renderers, ~f=(r: packed_renderer) =>
      r.auto_applies(sort, value)
    );
  switch (pick) {
  | Some(r) =>
    switch (r.init_model(sort, value)) {
    | Some(pm) =>
      r.render_model(
        pm,
        ~scope="",
        ~info,
        ~exp=value,
        ~view_seg,
        ~local=_ => Ui_effect.Ignore,
        ~parent=_ => Ui_effect.Ignore,
        ~sort,
        (),
      )
    | None => None
    }
  | None => None
  };
};
/* Hard cap for code in the sample dropdown (env values + call args), so a
 * wide sample doesn't make them uselessly long. */
let dropdown_value_width = 50;

let env_val =
    (ctx: probe_ctx, view_seg, _sample, en: Sample.Env.entry): Node.t => {
  Node.div(
    ~attrs=[Attr.classes(["live-env-entry"])],
    [
      Node.text(en.binding.name ++ " ≡ "),
      switch (en.value) {
      | Opaque => Node.text("Opaque")
      | Val(d) =>
        let (seg, _) =
          abbreviated_seg_of(ctx.utility, dropdown_value_width, d);
        view_seg(~text_only=false, seg);
      },
    ],
  );
};

let show_pin = (ctx: probe_ctx, sample: Sample.t) => {
  switch (ctx.ap_id, ctx.dynamics.sample_focus.pinned_stack) {
  | (Some(ap_id), Some(pinned_stack)) =>
    CallStack.equal(pinned_stack, CallStack.extend(ap_id, sample.call_stack))
  | _ => false
  };
};

let show_focus = (ctx: probe_ctx, sample: Sample.t) =>
  switch (ctx.dynamics.sample_focus.pinned_stack) {
  | Some(pinned_stack) => CallStack.equal(pinned_stack, sample.call_stack)
  | _ => false
  };

let pin_view = (ctx: probe_ctx, sample: Sample.t) =>
  if (show_pin(ctx, sample)) {
    [div(~attrs=[Attr.classes(["pin"])], [])];
  } else if (show_focus(ctx, sample)) {
    [div(~attrs=[Attr.classes(["pin-enclosing"])], [])];
  } else {
    [];
  };

/* sample.id is collision-resistant + stable across re-eval, so an open dropdown keeps its identity. */
let dropdown_id = (sample: Sample.t): string =>
  Printf.sprintf("sample-dropdown-%d", sample.id);

let step_into_sample =
    (~parent, ~local, ~sample: Sample.t, ~ap_id: Id.t): Ui_effect.t(unit) => {
  /* ap_id (from statics) enriched with the sample's recorded fn_name/def_id. */
  let dyn = sample.frame;
  let frame: CallStack.frame = {
    id: ap_id,
    name: Option.bind(dyn, ~f=(f: CallStack.frame) => f.name),
    fn_def_id: Option.bind(dyn, ~f=(f: CallStack.frame) => f.fn_def_id),
  };
  Effect.Many([
    local(SetDropdown(None)),
    parent(Probe(StepInto(sample.call_stack, frame))),
  ]);
};

/* Step-into possible when: (static) the call is a named non-builtin var, or
 * (dynamic) the sample recorded a navigable fn_def_id from user code — the
 * latter covers higher-order and partial-application calls. */
let can_step_into = (statics: Language.Statics.Info.t, sample: Sample.t): bool => {
  let fn_var_name =
    switch (statics) {
    | InfoExp({user_term: {term: Ap(_, {term: Var(name), _}, _), _}, _}) =>
      Some(name)
    | _ => None
    };
  let is_builtin = name =>
    Environment.lookup(Builtins.env_init, name) != None;
  let static_ok =
    switch (fn_var_name) {
    | Some(name) => !is_builtin(name)
    | None => false
    };
  /* Suppress the dynamic offer for direct builtin call sites: their fn_def_id
     points to library code with nowhere to step. */
  let static_fn_is_builtin =
    switch (fn_var_name) {
    | Some(name) => is_builtin(name)
    | None => false
    };
  let dynamic_ok =
    !static_fn_is_builtin
    && (
      switch (sample.frame) {
      | Some(f) => Option.is_some(f.fn_def_id)
      | None => false
      }
    );
  static_ok || dynamic_ok;
};

let pin_action = (ctx: probe_ctx, sample: Sample.t) => {
  let is_pinned = show_pin(ctx, sample);
  div(
    ~attrs=[
      Attr.classes(
        ["action-item", "pin-action"] @ (is_pinned ? ["pinned"] : []),
      ),
      Attr.on_pointerdown(_
        /* Stop propagation: Pin can reorder the refractor list, invalidating
           the wrapper's render-time Focus idx. */
        => Effect.Many([Effect.Stop_propagation, pin_call(ctx)])),
    ],
    [
      text(is_pinned ? "Unpin this call" : "Pin this call"),
      span(~attrs=[Attr.classes(["shortcut"])], [text("P")]),
    ],
  );
};

let focus_action = (ctx: probe_ctx, sample: Sample.t) => {
  let is_focused = show_focus(ctx, sample);
  div(
    ~attrs=[
      Attr.classes(
        ["action-item", "pin-action"] @ (is_focused ? ["pinned"] : []),
      ),
      Attr.on_pointerdown(_
        /* Stop propagation: see pin_action above */
        => Effect.Many([Effect.Stop_propagation, focus_call(ctx)])),
    ],
    [
      text(is_focused ? "Unpin enclosing call" : "Pin enclosing call"),
      span(~attrs=[Attr.classes(["shortcut"])], [text("P")]),
    ],
  );
};

let step_into_action = (ctx: probe_ctx, sample: Sample.t, ap_id: Id.t) =>
  div(
    ~attrs=[
      Attr.classes(["action-item", "step-into-action"]),
      Attr.on_pointerdown(_
        /* Stop propagation so the wrapper's Focus doesn't move the cursor
           back after we jump. */
        =>
          Effect.Many([
            Effect.Stop_propagation,
            step_into_sample(
              ~parent=ctx.parent,
              ~local=ctx.local,
              ~sample,
              ~ap_id,
            ),
          ])
        ),
    ],
    [
      text("Step into"),
      span(~attrs=[Attr.classes(["shortcut"])], [text("Enter")]),
    ],
  );

let rich_probe_action =
    (ctx: probe_ctx, sample: Sample.t, r: packed_renderer): Node.t => {
  let is_active = ctx.active_renderer_id == Some(r.id);
  let label = (is_active ? "Hide " : "View as ") ++ r.id;
  div(
    ~attrs=[
      Attr.classes(["action-item", "rich-probe-action"]),
      Attr.on_pointerdown(_
        /* Stop propagation so the wrapper's Focus doesn't also fire. */
        =>
          Effect.Many([
            Effect.Stop_propagation,
            ctx.local(ToggleModal(r.init_model(ctx.sort, sample.value))),
          ])
        ),
    ],
    [r.badge, text(label)],
  );
};

let rich_probe_items = (ctx: probe_ctx, _sample: Sample.t): list(Node.t) =>
  switch (Dynamics.Info.most_aligned_sample(ctx.ap_id, ctx.dynamics)) {
  | None => []
  | Some(indicated) =>
    renderers
    |> List.filter_map(~f=r =>
         r.can_handle(ctx.sort, indicated.value)
           ? Some(rich_probe_action(ctx, indicated, r)) : None
       )
  };

let sample_primary_actions =
    (
      ctx: probe_ctx,
      ~can_step_into: bool,
      ~include_rich: bool=true,
      sample: Sample.t,
    )
    : list(Node.t) => {
  let rich_items = include_rich ? rich_probe_items(ctx, sample) : [];
  switch (ctx.ap_id) {
  | Some(ap_id) =>
    [pin_action(ctx, sample)]
    @ (can_step_into ? [step_into_action(ctx, sample, ap_id)] : [])
    @ rich_items
  | None when sample.call_stack != [] =>
    [focus_action(ctx, sample)] @ rich_items
  | None => rich_items
  };
};

let get_fn_name_from_statics =
    (statics: Language.Statics.Info.t): option(string) =>
  switch (statics) {
  | InfoExp({user_term: {term: Ap(_, fn_exp, _), _}, _}) =>
    switch (fn_exp.term) {
    | Var(name) => Some(name)
    | Constructor(name, _) => Some(name)
    | Fun(_) => Some({js|λ|js})
    | BuiltinFun(name) => Some(name)
    | _ => Some("fn")
    }
  | _ => None
  };

let get_arg_var_info =
    (statics: Language.Statics.Info.t): list(option(string)) => {
  let rec extract_var = (e: Exp.t): option(string) =>
    switch (e.term) {
    | Var(name) => Some(name)
    | Parens(inner) => extract_var(inner)
    | _ => None
    };
  switch (statics) {
  | InfoExp({user_term: {term: Ap(_, _, arg), _}, _}) =>
    switch (arg.term) {
    | Var(name) => [Some(name)]
    | Parens(inner) => [extract_var(inner)]
    | Tuple(elements) => List.map(~f=extract_var, elements)
    | _ => [None]
    }
  | _ => []
  };
};

let fn_header = (fn_name: string): list(Node.t) => [
  Node.span(~attrs=[Attr.classes(["fn-name"])], [Node.text(fn_name)]),
  Node.span(~attrs=[Attr.classes(["paren"])], [Node.text("(")]),
];

let arg_row =
    (~var_info: option(string), ~is_last: bool, rendered: Node.t): Node.t =>
  div(
    ~attrs=[Attr.classes(["call-arg-row"])],
    (
      switch (var_info) {
      | Some(name) => [
          Node.span(
            ~attrs=[Attr.classes(["arg-name"])],
            [Node.text(name)],
          ),
          Node.text(" = "),
        ]
      | None => []
      }
    )
    @ [rendered]
    @ (is_last ? [] : [Node.text(",")])
    @ (
      is_last
        ? [
          Node.span(~attrs=[Attr.classes(["paren"])], [Node.text(")")]),
        ]
        : []
    ),
  );

let sample_call_display =
    (ctx: probe_ctx, view_seg, sample: Sample.t): list(Node.t) =>
  switch (sample.args, get_fn_name_from_statics(ctx.statics)) {
  | (Some(arg_val), Some(fn_name)) =>
    let length = dropdown_value_width;
    let arg_var_info = get_arg_var_info(ctx.statics);
    let render_exp = (exp: Exp.t) => {
      let (seg, _) = abbreviated_seg_of(ctx.utility, length, exp);
      view_seg(~text_only=false, seg);
    };
    switch (arg_val) {
    | Opaque => [
        div(
          ~attrs=[Attr.classes(["call-display"])],
          fn_header(fn_name)
          @ [
            Node.text({js|⟨fn⟩|js}),
            Node.span(~attrs=[Attr.classes(["paren"])], [Node.text(")")]),
          ],
        ),
      ]
    | Val(arg_exp) =>
      switch (arg_exp.term) {
      | Tuple(elements) when List.length(elements) > 1 =>
        let num_elems = List.length(elements);
        let arg_rows =
          List.mapi(
            ~f=
              (i, elem) =>
                arg_row(
                  ~var_info=
                    switch (List.nth(arg_var_info, i)) {
                    | Some(v) => v
                    | None => None
                    },
                  ~is_last=i == num_elems - 1,
                  render_exp(elem),
                ),
            elements,
          );
        [
          div(
            ~attrs=[Attr.classes(["call-display", "multiline"])],
            [
              div(
                ~attrs=[Attr.classes(["call-header"])],
                fn_header(fn_name),
              ),
            ]
            @ arg_rows,
          ),
        ];
      | _ =>
        let var_label =
          switch (arg_var_info) {
          | [Some(name)] => [
              Node.span(
                ~attrs=[Attr.classes(["arg-name"])],
                [Node.text(name)],
              ),
              Node.text(" = "),
            ]
          | _ => []
          };
        [
          div(
            ~attrs=[Attr.classes(["call-display"])],
            fn_header(fn_name)
            @ var_label
            @ [
              render_exp(arg_exp),
              Node.span(
                ~attrs=[Attr.classes(["paren"])],
                [Node.text(")")],
              ),
            ],
          ),
        ];
      }
    };
  | _ => []
  };

let filtered_env_entries =
    (~filter_vars: list(string), sample: Sample.t): list(Sample.Env.entry) =>
  sample.env
  |> ListUtil.dedup
  |> Sample.Env.remove_opaques
  |> List.filter(~f=(en: Sample.Env.entry) =>
       !List.mem(filter_vars, en.binding.name, ~equal=String.equal)
     );

/* Variable bindings. filter_vars: names already shown in the call display. */
let sample_environment =
    (
      ctx: probe_ctx,
      ~filter_vars: list(string)=[],
      view_seg,
      sample: Sample.t,
    )
    : list(Node.t) => {
  let elems = filtered_env_entries(~filter_vars, sample);
  elems == []
    ? []
    : [
      div(
        ~attrs=[Attr.classes(["environment-section"])],
        [
          div(
            ~attrs=[Attr.classes(["live-env"])],
            List.map(~f=env_val(ctx, view_seg, sample), elems),
          ),
        ],
      ),
    ];
};

/* Don't redundantly show an env for variable references, patterns */
let hide_env = (statics: Language.Statics.Info.t): bool =>
  switch (statics) {
  | InfoExp({user_term: {term: Var(_), _}, _}) => true
  | InfoPat(_) => true
  | _ => false
  };

let sample_context_sections =
    (ctx: probe_ctx, ~include_rich: bool=true, view_seg, sample: Sample.t)
    : (bool, bool, list(Node.t)) => {
  let filter_vars =
    List.filter_map(~f=Fun.id, get_arg_var_info(ctx.statics));
  let env_elems = filtered_env_entries(~filter_vars, sample);
  let has_env = env_elems != [];
  let has_call = Option.is_some(sample.args);
  let primary =
    sample_primary_actions(
      ctx,
      ~can_step_into=can_step_into(ctx.statics, sample),
      ~include_rich,
      sample,
    );
  let call_display = sample_call_display(ctx, view_seg, sample);
  let env = sample_environment(ctx, ~filter_vars, view_seg, sample);
  /* Emit no nodes when empty so the caller suppresses the whole menu. */
  let nodes =
    primary == [] && call_display == [] && env == []
      ? []
      : [div(~attrs=[Attr.classes(["context-actions"])], primary)]
        @ call_display
        @ env;
  (has_env, has_call, nodes);
};

let sample_context_menu =
    (~show_env, ~drawer, ctx: probe_ctx, view_seg, sample: Sample.t)
    : list(Node.t) => {
  let (has_env, has_call, nodes) =
    sample_context_sections(ctx, view_seg, sample);
  /* In drawer mode `.below-wrapper`'s overflow would clip the menu, so promote it to a FloatingElement (position:fixed, tracked to its anchor). */
  let floating = drawer && show_env;
  let float_attrs =
    floating
      ? [
        Attr.create("data-float-anchor-class", "sample"),
        Attr.create("data-float-anchor-edge", "bottom"),
        Attr.create("data-float-local-top", "0"),
        Attr.create("data-float-local-left", "3"),
        /* Up and/or left when out of room, as inline (SampleMenuPlacement). */
        Attr.create("data-float-flip", "true"),
        /* Start hidden; update_all() positions + reveals after measuring. */
        Attr.create(
          "style",
          "position: fixed; visibility: hidden; top: 0; left: 0;",
        ),
      ]
      : [];
  switch (nodes) {
  | [] => []
  | _ => [
      div(
        ~attrs=
          [
            Attr.classes(
              ["sample-context-menu"]
              @ (floating ? ["floating-fixed"] : [])
              @ (has_env || has_call ? [] : ["no-env"])
              @ (show_env ? ["dropdown-active"] : []),
            ),
            Attr.id(dropdown_id(sample)),
          ]
          @ float_attrs,
        nodes,
      ),
    ]
  };
};

let sample_view =
    (
      ~display: sample_display,
      ~fold_cursor_for: int => option(string)=_ => Stdlib.Option.None,
      ctx: probe_ctx,
      ~indicated_sample_id,
      ~num_total,
      view_seg,
      local,
      sample: Sample.t,
    ) => {
  let is_indicated = indicated_sample_id == Some(sample.id);
  let did = dropdown_id(sample);
  let show_env = Settings.open_dropdown^ == Some(did);
  /* Only build the dropdown when something can reveal it (open or sticky):
   * building it for every sample dominated render cost in auto-probe All
   * mode. open_dropdown/sticky bump Settings.version to invalidate the cache. */
  let render_dropdown =
    show_env
    || Settings.sticky^
    && {
      let hide_env = hide_env(ctx.statics);
      let has_rich =
        switch (Dynamics.Info.most_aligned_sample(ctx.ap_id, ctx.dynamics)) {
        | Some(indicated) =>
          List.exists(
            ~f=r => r.can_handle(ctx.sort, indicated.value),
            renderers,
          )
        | None => false
        };
      !(hide_env && ctx.ap_id == None) || sample.call_stack != [] || has_rich;
    };
  /* `indicated-sample` marks the most-aligned sample, SampleAnchor's
   * fallback target on Left/Right.
   * NB: samples are deliberately NOT `menu-trigger` — that would exempt them
   * from click-outside dismissal and break closing a dropdown by clicking
   * another sample; the opening click is protected by the listener instead. */
  let sample_classes =
    ["sample"] @ (is_indicated ? ["indicated-sample"] : []);
  div(
    /* data-sample-id targets the exact sample for SampleAnchor; the
     * indicated-sample class can tie and mark several at once. */
    ~attrs=[
      Attr.classes(sample_classes),
      Attr.create("data-sample-id", string_of_int(sample.id)),
    ],
    [
      value_view(
        ~display,
        ~alt_toggle=() => local(ToggleDropdown(did)),
        ~fold_cursor=fold_cursor_for(sample.id),
        ctx,
        ~num_total,
        view_seg,
        local,
        sample,
      ),
    ]
    @ pin_view(ctx, sample)
    @ (
      render_dropdown
        ? sample_context_menu(
            ~show_env,
            ~drawer=display == Block,
            ctx,
            view_seg,
            sample,
          )
        : []
    ),
  );
};

/* Select a default sample by preferring the closest match to the current
 * sample focus. */
let mv_least_distant_sample = (ctx: probe_ctx, _evt): Effect.t(unit) => {
  let {ap_id, dynamics, parent, _} = ctx;
  let samples =
    Sample.Selection.filter_by_pin(
      ~ap_id,
      ~pinned=dynamics.sample_focus.pinned_stack,
      ~pinned_interval=dynamics.pinned_interval,
      dynamics.samples,
    );
  switch (
    Sample.Selection.most_aligned_sample(
      ~ap_id,
      ~cursor=dynamics.sample_focus,
      samples,
    )
  ) {
  | Some(selected) =>
    parent(SampleFocus(Capture(Sample.capture_of_sample(selected), ap_id)))
  | None => Effect.Ignore
  };
};

let ellipsis_view = (local): Node.t =>
  div(
    ~attrs=[
      Attr.classes(["ellipsis"]),
      Attr.on_double_click(_ => local(ToggleWindowMode)),
    ],
    [text("⋯")],
  );

let empty_status_view =
    (ctx: probe_ctx, ~status: Sample.Selection.empty_status, local): Node.t =>
  switch (status) {
  | NoSamplesExist =>
    div(
      ~attrs=[
        Attr.classes(["empty-status", "no-samples"]),
        Attr.title("This expression was never evaluated"),
      ],
      [text("∅")],
    )
  | HiddenByPin =>
    div(
      ~attrs=[
        Attr.classes(["empty-status", "hidden-by-pin"]),
        Attr.title("Samples hidden by pin — click to unpin"),
        Attr.on_pointerdown(_ => ctx.parent(SampleFocus(Reset))),
      ],
      [text("⍟")] //📌◌🔒
    )
  | NotAligned =>
    div(
      ~attrs=[
        Attr.classes(["empty-status", "not-aligned"]),
        Attr.title("Samples not aligned with focus — click to align"),
        Attr.on_pointerdown(mv_least_distant_sample(ctx)),
        Attr.on_double_click(_ =>
          ctx.auto_rich_ready
            ? local(ToggleAutoRich) : local(ToggleWindowMode)
        ),
      ],
      [text("⊖")],
    )
  | Evaluating =>
    div(
      ~attrs=[
        Attr.classes(["empty-status", "evaluating"]),
        Attr.title("Evaluating..."),
      ],
      [text("⟳")],
    )
  };

let move_cursor = (ctx: probe_ctx, offset: int) => {
  let {ap_id, dynamics, parent, _} = ctx;
  let samples =
    Sample.Selection.filter_by_pin(
      ~ap_id,
      ~pinned=dynamics.sample_focus.pinned_stack,
      ~pinned_interval=dynamics.pinned_interval,
      dynamics.samples,
    );
  let cursor_idx =
    Sample.Selection.most_aligned_index(
      ~ap_id,
      dynamics.sample_focus,
      samples,
    );
  switch (cursor_idx) {
  | Some(idx) =>
    let next_idx_maybe = idx - offset;
    if (next_idx_maybe >= 0 && next_idx_maybe < List.length(samples)) {
      let sample = List.nth_exn(samples, next_idx_maybe);
      /* Follow only when the indication actually moves (an arrow at
       * the ends is a no-op), scoped to this probe+sample. */
      SampleAnchor.capture(~scope=Id.cls(ctx.id), ~sample_id=sample.id, ());
      parent(
        SampleFocus(Capture(Sample.capture_of_sample(sample), ap_id)),
      );
    } else {
      Effect.Ignore;
    };
  | _ => Effect.Ignore
  };
};

/* Chevron hit-rect drawn LAST so it wins z-order over the diamond's bottom
 * corners; shape centered at (0,0) so CSS `scaleY(-1)` flips it in drawer mode. */
let nav_bar_view = (ctx: probe_ctx, ~num_total, ~show_arrows: bool) => {
  let (disable_left, disable_right) = {
    let samples =
      Sample.Selection.filter_by_pin(
        ~ap_id=ctx.ap_id,
        ~pinned=ctx.dynamics.sample_focus.pinned_stack,
        ~pinned_interval=ctx.dynamics.pinned_interval,
        ctx.dynamics.samples,
      );
    switch (
      Sample.Selection.most_aligned_index(
        ~ap_id=ctx.ap_id,
        ctx.dynamics.sample_focus,
        samples,
      )
    ) {
    | Some(idx) => (idx <= 0, idx >= num_total - 1)
    | None => (true, true)
    };
  };
  let svg_attr = (k, v) => Attr.create(k, v);
  let polygon = points =>
    Node.create_svg(
      "polygon",
      ~attrs=[Attr.classes(["visual"]), svg_attr("points", points)],
      [],
    );
  let hit_rect = (~x, ~y, ~w, ~h) =>
    Node.create_svg(
      "rect",
      ~attrs=[
        Attr.classes(["hit"]),
        svg_attr("x", x),
        svg_attr("y", y),
        svg_attr("width", w),
        svg_attr("height", h),
      ],
      [],
    );
  let title = (label: string) =>
    Node.create_svg("title", [Node.text(label)]);
  let meta = Util.Os.is_mac^ ? {js|⌘|js} : "Ctrl+";
  let arrow_group = (~side, ~disabled: bool, ~offset: int, ~hit_x: string) => {
    /* A disabled arrow stays clickable but inert: swallow pointerdown so it
     * doesn't fall through to the editor and move the caret. */
    let event_attrs =
      disabled
        ? [Attr.on_pointerdown(_ => Effect.Stop_propagation)]
        : [Attr.on_click(_ => move_cursor(ctx, offset))];
    Node.create_svg(
      "g",
      ~attrs=
        [Attr.classes(["nav-" ++ side] @ (disabled ? ["disabled"] : []))]
        @ event_attrs,
      [
        title(side == "left" ? "Previous sample (←)" : "Next sample (→)"),
        polygon(side == "left" ? "-7,-2 -1,-8 -1,4" : "1,-8 7,-2 1,4"),
        hit_rect(~x=hit_x, ~y="-10", ~w="9", ~h="11"),
      ],
    );
  };
  let toggle_group =
    Node.create_svg(
      "g",
      ~attrs=[
        Attr.classes(["drawer-mode-toggle"]),
        Attr.on_pointerdown(_ => {
          /* Toggling moves the focusable .live-offside between DOM slots,
           * which drops focus; schedule a restore via after_display. An
           * open drawer keeps its chevron when the probe isn't indicated;
           * closing it from there returns focus to the active editor, so
           * typing goes on at the caret (the click alone would focus this
           * probe's editor, which needn't be the active one). */
          if (ctx.indicated) {
            FocusEffect.schedule(ctx.id);
          } else {
            FocusEffect.schedule_editor();
          };
          Effect.Many([
            Effect.Stop_propagation,
            ctx.local(ToggleDrawerMode),
          ]);
        }),
      ],
      [
        title(
          "Toggle drawer ("
          ++ meta
          ++ {js|↓|js}
          ++ " / "
          ++ meta
          ++ {js|↑|js}
          ++ ")",
        ),
        polygon("-6,1 -7,2 0,9 7,2 6,1 0,7"),
        hit_rect(~x="-9", ~y="1", ~w="18", ~h="9"),
      ],
    );
  let arrow_groups =
    show_arrows
      ? [
        arrow_group(
          ~side="left",
          ~disabled=disable_left,
          ~offset=1,
          ~hit_x="-9",
        ),
        arrow_group(
          ~side="right",
          ~disabled=disable_right,
          ~offset=-1,
          ~hit_x="0",
        ),
      ]
      : [];
  Node.create_svg(
    "svg",
    ~attrs=[Attr.classes(["nav-bar"]), svg_attr("viewBox", "-9 -10 18 20")],
    arrow_groups @ [toggle_group],
  );
};

let num_samples_view = (~count: int) => {
  let description = count < 1000 ? string_of_int(count) : "1k+";
  let tooltip = string_of_int(count) ++ (count == 1 ? " sample" : " samples");
  div(
    ~attrs=[Attr.title(tooltip), Attr.classes(["num-samples"])],
    [text(description)],
  );
};

/* The sample-count circle, or nothing. Hidden when there's only a single
 * sample; change the guard to `count >= 1` to always show it. It sits at
 * the start of the samples row (see live_offside_view); in drawer mode CSS
 * pins it in the left gutter near the top. */
let count_badge_nodes = (~count: int) =>
  count > 1 ? [num_samples_view(~count)] : [];

let round_up = (ctx: probe_ctx, sample): int => {
  let (_, cur) =
    abbreviated_seg_of(
      ctx.utility,
      SampleWidth.get(ctx.model, ctx.settings.window, sample),
      sample.value,
    );
  let goal = cur + 1;
  let (_, max_len) =
    seg_of_exp(ctx.utility, DHExp.strip_ascriptions(sample.value));
  let rec find_target = (target: int): int => {
    let attempt_len =
      abbreviated_seg_of(ctx.utility, target, sample.value) |> snd;
    if (attempt_len < goal && target <= max_len) {
      find_target(target + 1);
    } else {
      target;
    };
  };
  find_target(goal);
};

let round_down = (ctx: probe_ctx, sample: Sample.t): int => {
  let (_, cur) =
    abbreviated_seg_of(
      ctx.utility,
      SampleWidth.get(ctx.model, ctx.settings.window, sample),
      sample.value,
    );
  let goal = max(1, cur - 1);
  let rec find_target = (target: int): int => {
    let attempt_len =
      abbreviated_seg_of(ctx.utility, target, sample.value) |> snd;
    if (attempt_len > goal && target > 0) {
      find_target(target - 1);
    } else {
      target;
    };
  };
  find_target(goal);
};

let indicated_sample = (ctx: probe_ctx): option(Sample.t) =>
  Dynamics.Info.most_aligned_sample(ctx.ap_id, ctx.dynamics);

let key_handler =
    (
      ctx: probe_ctx,
      ~id: Id.t,
      ~drawer_mode_active: bool,
      ~drawer_heads: list(DrawerNav.head)=[],
      local,
      evt,
    ) => {
  let {ap_id, parent, _} = ctx;
  open Effect;
  let key = Key.mk(KeyDown, evt);
  let fold_nav = (nav_key: DrawerNav.nav_key): option(Effect.t(unit)) =>
    if (drawer_mode_active
        && key.meta == Up
        && key.ctrl == Up
        && key.shift == Up) {
      DrawerNav.step(drawer_heads, ~cursor=ctx.model.fold_cursor, nav_key)
      |> Option.map(~f=act =>
           Many([local(act), Stop_propagation, Prevent_default])
         );
    } else {
      Stdlib.Option.None;
    };
  /* expect_blur stops the focus keeper re-grabbing the probe; blur drops focus; schedule_editor restores it to .code-editor after render. */
  let blur_to_editor = () => {
    FocusEffect.expect_blur();
    JsUtil.get_elem_by_id(Id.cls(id))##blur;
    FocusEffect.schedule_editor();
  };
  switch (key.key) {
  | D("E" | "e") when key.meta == Down || key.ctrl == Down =>
    /* the focused sample goes with the probe */
    blur_to_editor();
    parent(Remove);
  | D("Escape") when Settings.open_dropdown^ != None =>
    Many([local(SetDropdown(None)), Stop_propagation, Prevent_default])
  | D("Escape") when key.shift == Down =>
    blur_to_editor();
    Many([local(ResetSettings), parent(SampleFocus(Reset))]);
  | D("Escape") when drawer_mode_active =>
    Many([local(SetDrawerMode(false)), Stop_propagation, Prevent_default])
  | D("Escape") =>
    blur_to_editor();
    Many([Stop_propagation, Prevent_default]);
  | D("Enter") when key.meta == Down || key.ctrl == Down =>
    blur_to_editor();
    Many([
      parent(EscapeToLineEnd(Probe)),
      Stop_propagation,
      Prevent_default,
    ]);
  | D("ArrowLeft") when key.meta == Down || key.ctrl == Down =>
    blur_to_editor();
    Many([
      parent(EscapeToLineEnd(Probe)),
      Stop_propagation,
      Prevent_default,
    ]);
  | D("Home") =>
    blur_to_editor();
    Many([Stop_propagation, Prevent_default]);
  | D(("ArrowRight" | "ArrowLeft") as dir)
      when key.shift == Down && drawer_mode_active =>
    /* In the drawer, Shift+Left/Right follows the shift-drag rule (4 columns
       a step): the first sample (or none indicated) resizes the probe's
       drawer_width; a later sample resizes its own width. */
    let step = dir == "ArrowRight" ? 4 : (-4);
    let act =
      switch (indicated_sample(ctx)) {
      | None =>
        let width =
          Option.value(
            ctx.model.drawer_width,
            ~default=ctx.settings.drawer.width,
          );
        SetDrawerWidth(width + step);
      | Some(sample) =>
        let width =
          DrawerHeight.sample_width(
            ~id=ctx.id,
            ctx.model,
            ~first=ctx.first_sample,
            sample,
          );
        DrawerHeight.resize_action(
          ~first=ctx.first_sample,
          sample.id,
          width + step,
        );
      };
    Many([local(act), Stop_propagation, Prevent_default]);
  | D("ArrowRight") when key.shift == Down =>
    let effect =
      switch (indicated_sample(ctx)) {
      | Some(sample) =>
        local(ChangeLength(sample.id, round_up(ctx, sample)))
      | None => Ignore
      };
    Many([effect, Stop_propagation, Prevent_default]);
  | D("ArrowLeft") when key.shift == Down =>
    let effect =
      switch (indicated_sample(ctx)) {
      | Some(sample) =>
        local(ChangeLength(sample.id, round_down(ctx, sample)))
      | None => Ignore
      };
    Many([effect, Stop_propagation, Prevent_default]);
  | D("ArrowRight") =>
    switch (fold_nav(`Right)) {
    | Some(eff) => eff
    | None =>
      /* Prevent_default stops aggressive horizontal scroll. */
      Many([move_cursor(ctx, -1), Stop_propagation, Prevent_default])
    }
  | D("ArrowLeft") =>
    switch (fold_nav(`Left)) {
    | Some(eff) => eff
    | None => Many([move_cursor(ctx, 1), Stop_propagation, Prevent_default])
    }
  | D("ArrowDown") when key.meta == Down || key.ctrl == Down =>
    /* Enter drawer mode (Cmd/Ctrl+ArrowUp exits). */
    Many([local(SetDrawerMode(true)), Stop_propagation, Prevent_default])
  | D("ArrowUp") when key.meta == Down || key.ctrl == Down =>
    /* Exit drawer mode. */
    Many([local(SetDrawerMode(false)), Stop_propagation, Prevent_default])
  | D("ArrowDown") =>
    switch (fold_nav(`Down)) {
    | Some(eff) => eff
    | None =>
      let skip = Settings.skip_unaligned_nav;
      let effect =
        switch (
          JsUtil.navigate_probes(~skip_unaligned=skip, Id.cls(id), `Down)
        ) {
        | Some(target_id) => parent(FocusById(target_id))
        | None => Ignore
        };
      Many([effect, Stop_propagation, Prevent_default]);
    }
  | D("ArrowUp") =>
    switch (fold_nav(`Up)) {
    | Some(eff) => eff
    | None =>
      let skip = Settings.skip_unaligned_nav;
      let effect =
        switch (
          JsUtil.navigate_probes(~skip_unaligned=skip, Id.cls(id), `Up)
        ) {
        | Some(target_id) => parent(FocusById(target_id))
        | None => Ignore
        };
      Many([effect, Stop_propagation, Prevent_default]);
    }
  | D(" ") =>
    Many([local(ToggleWindowMode), Stop_propagation, Prevent_default])
  | D("p" | "P") when key.meta == Down || key.ctrl == Down => Ignore /* Defer to page-level handler for auto-probe toggle */
  | D("k" | "K") when key.meta == Down || key.ctrl == Down => Ignore /* Command palette (document-level hotkey) */
  | D("p") =>
    /* Pin/Unpin the indicated sample, or Focus/Unfocus for non-ap probes */
    switch (indicated_sample(ctx), ap_id) {
    | (Some(_), Some(_)) =>
      Many([pin_call(ctx), Stop_propagation, Prevent_default])
    | (Some(_), None) =>
      Many([focus_call(ctx), Stop_propagation, Prevent_default])
    | _ => Many([Stop_propagation, Prevent_default])
    }
  | D("Enter") =>
    switch (fold_nav(`Enter)) {
    | Some(eff) => eff
    | None =>
      /* Step into the indicated sample */
      switch (indicated_sample(ctx), ap_id) {
      | (Some(sample), Some(ap_id)) =>
        Many([
          Stop_propagation,
          Prevent_default,
          step_into_sample(~parent, ~local, ~sample, ~ap_id),
        ])
      | _ => Many([Stop_propagation, Prevent_default])
      }
    }
  | D("/") =>
    /* Toggle sticky mode (web/Settings owns it). */
    Many([Settings.on_sticky_toggle^(), Stop_propagation, Prevent_default])
  | D("c" | "C") when Key.meta_held(evt) || Key.ctrl_held(evt) =>
    switch (indicated_sample(ctx)) {
    | Some(sample) =>
      let seg = ctx.utility.term_to_seg(~inline=true, Exp(sample.value));
      let str = ctx.utility.seg_to_string(seg);
      let _ =
        Js.Unsafe.global##.navigator##.clipboard##writeText(Js.string(str));
      Many([Stop_propagation, Prevent_default]);
    | None => Many([Stop_propagation, Prevent_default])
    }
  | D("z" | "Z") when Key.ctrl_held(evt) || Key.meta_held(evt) => Ignore // Defer to parent editor undo for now
  | _ => Many([Stop_propagation])
  };
};

let empty_view = (~id: Id.t, ~settings: settings) =>
  Node.div(
    ~attrs=[
      Attr.id(Id.cls(id)),
      Attr.create("data-cursor-aligned", "false"),
      Attr.classes([
        "live-offside",
        settings.window |> Sample.Window.show_mode,
      ]),
    ],
    [
      div(
        ~attrs=[
          Attr.classes(["empty-status", "no-samples"]),
          Attr.title("This expression was never evaluated"),
        ],
        [text("∅")],
      ),
    ],
  );

/* Pre-computed data shared by every offside-view renderer (full
 * live-offside, nav-only wrapper, drawer below). Built once per
 * render so we don't redo selection/filter work for both slots. */
type offside_data = {
  ctx: probe_ctx,
  id: Id.t,
  num_total: int,
  num_shown: int,
  groups: list(list(Sample.t)),
  is_cursor_aligned: bool,
  empty_status: option(Sample.Selection.empty_status),
};

let prepare_offside =
    (
      info: info,
      local,
      parent,
      ~settings: settings,
      ~sort: Sort.t,
      ~model: probe_model,
      ~indicated: bool,
    )
    : option(offside_data) =>
  switch (info.dynamics, info.statics) {
  | (Some(dynamics), Some(statics)) =>
    let id = info.id;
    let ap_id = Sample.Focus.cur_var_ap(statics);
    let active_renderer_id =
      Option.map(~f=RichProbe.renderer_id_of_model, model.active_renderer);
    let auto_rich_ready =
      (model.auto_rich || settings.auto_rich_default)
      && model.active_renderer == None
      && List.exists(
           ~f=
             (sample: Sample.t) =>
               List.exists(
                 ~f=
                   (r: packed_renderer) =>
                     r.auto_applies(sort, sample.value),
                 renderers,
               ),
           dynamics.samples,
         );
    let ctx = {
      id,
      ap_id,
      statics,
      settings,
      dynamics,
      utility: info.utility,
      parent,
      local,
      sort,
      active_renderer_id,
      auto_rich_ready,
      rich_model: model.active_renderer,
      auto_rich_on:
        (model.auto_rich || settings.auto_rich_default) && !model.rich_off,
      auto_unbounded: model.auto_rich,
      indicated,
      p_info: info,
      model,
      first_sample: None,
    };
    let filtered_samples =
      Sample.Selection.filter_by_pin(
        ~ap_id,
        ~pinned=dynamics.sample_focus.pinned_stack,
        ~pinned_interval=dynamics.pinned_interval,
        dynamics.samples,
      );
    let num_total = List.length(filtered_samples);
    /* Arrow Up/Down probe-navigation reachability. When pinned, this
     * restricts motion to probes that won't silently realign the dynamic
     * cursor. Written to the DOM as `data-cursor-aligned`, read back by
     * `JsUtil.navigate_probes` when walking visually-adjacent probes.
     *
     * Short-form logic (pinned case):
     *
     *   A probe is reachable iff it has a (pin-filter-visible) sample
     *   whose call_stack either:
     *     (a) equals the cursor's effective_stack — same invocation, no
     *         state change on arrow, OR
     *     (b) is stack-related (one is a suffix of the other) AND the
     *         target's enclosing fn_def_id differs from the cursor's —
     *         walking up the call chain or back down across a function
     *         body boundary. Bidirectional so walking up has an inverse.
     *
     *   fn_def_id is the dynamic "which function body am I in" test, read
     *   from the innermost frame of effective_stack for the cursor and
     *   from any sample's innermost frame for the target (all samples of
     *   a probe share an enclosing fn).
     *
     * Principles upheld:
     *   1. Reachable ⊆ Visible (filtered_samples is already pinned).
     *   2. No silent realignment: moves never change which sample other
     *      probes display (rule (a) is strict equality; rule (b) crosses
     *      a fn boundary, which is a legitimate semantic step-out/in).
     *   3. Cycle / no traps: bidirectional rule (b) means walking up
     *      always has a walk-back-down inverse in the reachable set.
     *   4. Pin-gated: unpinned retains legacy `most_aligned_index`.
     *
     * Recursion compromise: because rule (b) requires a different fn
     * body, same-fn-body ancestor ap probes (i.e., recursive self-call
     * sites from inside a recursive function) are not arrow-reachable.
     * To switch recursion levels, navigate up to the function parameter
     * and use the focus bar's left/right (call-stack axis). Rationale:
     * within a recursive function, lexical and dynamic geometry diverge,
     * and blocking cross-invocation same-fn moves is the minimal fix
     * that keeps (2) — no realignment — intact.
     *
     * Orientation note: step_end order over reachable samples coincides
     * with visual (top/left) order in Hazel's top-down source, because a
     * computation always finishes before its enclosing computation does.
     * That's why `JsUtil.navigate_probes` can sort visually and get the
     * same answer a pure-dynamic step_end formulation would give. */
    let is_cursor_aligned =
      switch (dynamics.sample_focus.pinned_stack) {
      | None =>
        /* Unpinned: legacy alignment (looser, has fallback tiers). */
        Sample.Selection.most_aligned_index(
          ~ap_id,
          dynamics.sample_focus,
          filtered_samples,
        )
        != None
      | Some(_) =>
        Sample.Selection.is_reachable_pinned(
          ~cursor=dynamics.sample_focus,
          filtered_samples,
        )
      };
    let samples =
      select_samples(
        ~settings,
        ~id,
        ~ap_id,
        ~filtered=filtered_samples,
        dynamics,
      );
    let (num_shown, groups) = Sample.Selection.collate(samples);
    let ctx = {
      ...ctx,
      first_sample: DrawerHeight.first_shown(samples),
    };
    let is_evaluating =
      switch (dynamics.sample_focus.pending_focus) {
      | Some({probe_id, _}) => probe_id == id
      | None => false
      };
    let empty_status =
      Sample.Selection.get_empty_status(
        ~num_total,
        ~num_shown,
        ~is_evaluating,
        (),
      );
    Some({
      ctx,
      id,
      num_total,
      num_shown,
      groups,
      is_cursor_aligned,
      empty_status,
    });
  | _ => None
  };

/* In drawer mode the inline slot holds just the nav-bar (so controls don't jump
 * when toggling); the focusable .live-offside lives in the `below` slot. */
let nav_bar_wrapper_view = (data: offside_data, ~settings: settings): Node.t => {
  let has_overflow = data.num_shown > 0 && data.num_shown < data.num_total;
  Node.div(
    ~attrs=[
      Attr.classes([
        "live-offside",
        "nav-only",
        "drawer-mode",
        settings.window |> Sample.Window.show_mode,
      ]),
    ],
    [
      nav_bar_view(
        data.ctx,
        ~num_total=data.num_total,
        ~show_arrows=has_overflow,
      ),
    ],
  );
};

let live_offside_view =
    (
      ~display: sample_display,
      ~include_nav_bar: bool,
      ~drawer_mode_active: bool,
      /* When set (drawer mode, rich renderer active), replaces the sample
       * views entirely — the drawer shows the rich rendering instead. */
      ~rich_content: option(Node.t)=None,
      /* Content taller than the drawer cap; gates the wrapper's
       * scroll-affordance fade via the drawer-overflow class. */
      ~scrollable: bool=false,
      data: offside_data,
      local,
      view_seg: View.seg,
      ~settings: settings,
    )
    : Node.t => {
  let {ctx, id, num_total, num_shown, groups, is_cursor_aligned, empty_status} = data;
  let base_classes =
    ["live-offside", settings.window |> Sample.Window.show_mode]
    @ (Settings.sticky^ ? ["sticky"] : [])
    @ (scrollable ? ["drawer-overflow"] : []);
  /* on_close is a thunk: a bare local(SetDropdown(None)) would fire every render. */
  SampleMenuListener.sync(
    ~menu_open=Settings.open_dropdown^ != None,
    ~on_close=() => local(SetDropdown(None)),
    (),
  );
  let indicated_sample_opt = indicated_sample(ctx);
  let all_shown = List.concat(groups);
  let active_drawer_sample =
    if (drawer_mode_active && Option.is_none(rich_content)) {
      switch (indicated_sample_opt) {
      | Some(s) when List.exists(all_shown, ~f=(x: Sample.t) => x.id == s.id) =>
        Some(s)
      | _ => ListUtil.hd_opt(all_shown)
      };
    } else {
      Stdlib.Option.None;
    };
  let drawer_heads =
    switch (active_drawer_sample) {
    | Some(s) =>
      DrawerHeight.outline(
        ~id=ctx.id,
        ctx.model,
        ctx.utility,
        ~first=ctx.first_sample,
        s,
      )
      |> ValueOutline.heads
    | None => []
    };
  let clamped_fold_cursor =
    DrawerNav.clamp(drawer_heads, ctx.model.fold_cursor);
  let active_drawer_sample_id =
    Option.map(active_drawer_sample, ~f=(s: Sample.t) => s.id);
  Node.div(
    ~attrs=[
      Attr.id(Id.cls(id)),
      Attr.create("data-probe-id", Id.to_string(id)),
      Attr.create(
        "data-cursor-aligned",
        is_cursor_aligned ? "true" : "false",
      ),
      Attr.tabindex(0),
      Attr.on_keydown(
        key_handler(ctx, ~id, ~drawer_mode_active, ~drawer_heads, local),
      ),
      Attr.classes(
        base_classes @ (drawer_mode_active ? ["drawer-mode"] : []),
      ),
    ],
    switch (empty_status, rich_content) {
    | (Some(status), _) => [empty_status_view(ctx, ~status, local)]
    | (None, Some(content)) => [content]
    | (None, None) =>
      let view_seg_line = (~text_only, segment) =>
        view_seg(~background=false, ~text_only, Sort.Exp, segment);
      let indicated_sample_id =
        indicated_sample_opt |> Option.map(~f=(s: Sample.t) => s.id);
      let fold_cursor_for = (sid: int): option(string) =>
        active_drawer_sample_id == Some(sid)
          ? clamped_fold_cursor : Stdlib.Option.None;
      let sample_view =
        sample_view(
          ~display,
          ~fold_cursor_for,
          ctx,
          ~indicated_sample_id,
          ~num_total,
          view_seg_line,
          local,
        );
      let group_views =
        List.map(
          ~f=
            samples =>
              Node.div(
                ~attrs=[Attr.classes(["sample-group"])],
                List.map(~f=sample_view, samples),
              ),
          groups,
        );
      /* Sample-count circle at the start of the samples row. */
      let count_badge = count_badge_nodes(~count=num_total);
      let samples_part =
        group_views == []
          ? []
          : [
            div(
              ~attrs=[Attr.classes(["sample-groups"])],
              count_badge @ group_views,
            ),
          ];
      let has_overflow = num_shown > 0 && num_shown < num_total;
      let nav_bar_part =
        include_nav_bar
          ? [nav_bar_view(ctx, ~num_total, ~show_arrows=has_overflow)] : [];
      let overflow_indicator = has_overflow ? [ellipsis_view(local)] : [];
      nav_bar_part @ samples_part @ overflow_indicator;
    },
  );
};

let get_current = (~settings, info: info) => {
  switch (info.dynamics, info.statics) {
  | (Some(di), Some(statics)) =>
    let ap_id = Sample.Focus.cur_var_ap(statics);
    switch (Dynamics.Info.most_aligned_sample(ap_id, di)) {
    | Some(closure) => Some(closure.value)
    | None =>
      let samples = select_samples(~settings, ~id=info.id, ~ap_id, di);
      ListUtil.hd_opt(samples) |> Option.map(~f=(s: Sample.t) => s.value);
    };
  | _ => None
  };
};

/* In Many mode with more than one sample, the drawer shows each sample's
   rich view side by side: these samples' values. */
let many_values = (~settings, info: info): option(list(Exp.t)) =>
  switch (settings.window, info.dynamics, info.statics) {
  | (Many, Some(di), Some(statics)) =>
    let ap_id = Sample.Focus.cur_var_ap(statics);
    switch (select_samples(~settings, ~id=info.id, ~ap_id, di)) {
    | [_, _, ..._] as samples =>
      Some(List.map(~f=(s: Sample.t) => s.value, samples))
    | _ => None
    };
  | _ => None
  };

/* The active rich renderer's rendering of `exp` (by default the indicated
 * sample's value), if that renderer still applies to it. A preview gets the
 * renderer's empty model, so it shows none of the live view's open menus. */
let rich_content =
    (
      ~settings,
      ~exp=?,
      ~scope="",
      ~preview=false,
      model: probe_model,
      info: info,
      ~local: action => Ui_effect.t(unit),
      ~parent,
      ~view_seg,
      ~sort,
    )
    : option(Node.t) =>
  switch (
    model.active_renderer,
    exp == None ? get_current(~settings, info) : exp,
  ) {
  | (Some(pm), Some(exp)) =>
    switch (find(RichProbe.renderer_id_of_model(pm))) {
    | Some(renderer) when renderer.can_handle(sort, exp) =>
      renderer.render_model(
        preview ? renderer.empty_model : pm,
        ~scope,
        ~info,
        ~exp,
        ~view_seg,
        ~local=pa => local(RendererAction(pa)),
        ~parent,
        ~sort,
        (),
      )
    | _ => None
    }
  | _ => None
  };

/* Chrome around a rich rendering replacing the drawer's sample view.
 * `overflowing` marks content taller than the reserved rows, letting CSS
 * keep `.below-wrapper`'s overflow clip (for scrolling) only when needed —
 * otherwise the clip would cut off the table's column menus. */
let rich_drawer_view =
    (
      ~local: action => Ui_effect.t(unit),
      ~overflowing: bool,
      ~closable: bool=true,
      content: Node.t,
    )
    : Node.t =>
  div(
    ~attrs=[
      Attr.classes(["rich-drawer"] @ (overflowing ? ["overflowing"] : [])),
    ],
    (
      closable
        ? [
          div(
            ~attrs=[
              Attr.classes(["rich-drawer-close"]),
              Attr.title("Close"),
              Attr.on_click(_ => local(ToggleModal(None))),
            ],
            [text("×")],
          ),
        ]
        : []
    )
    @ [content],
  );

/* The rich renderer in use (picked, or the automatic pick) and the rows
 * it wants in the drawer, when it applies to the indicated value (in Many
 * mode, the tallest of the samples' views). */
let rich_renderer_rows =
    (model: probe_model, info: info): option((packed_renderer, int)) => {
  let sort =
    switch (info.statics) {
    | Some(statics) => Language.Statics.Info.sort_of(statics)
    | None => Sort.Exp
    };
  let rows_of = (r: packed_renderer, rows: option(int)) =>
    rows |> Option.map(~f=n => (r, n));
  switch (model.active_renderer) {
  | Some(pm) =>
    switch (
      find(RichProbe.renderer_id_of_model(pm)),
      many_values(~settings=Settings.s^, info),
      get_current(~settings=Settings.s^, info),
    ) {
    | (Some(r), Some(values), _) =>
      switch (List.filter_map(~f=r.drawer_rows(sort), values)) {
      | [] => None
      | rows => Some((r, List.fold(~f=max, ~init=0, rows)))
      }
    | (Some(r), None, Some(exp)) => rows_of(r, r.drawer_rows(sort, exp))
    | _ => None
    }
  | None when model.auto_rich =>
    switch (get_current(~settings=Settings.s^, info)) {
    | Some(exp) =>
      List.find(renderers, ~f=(r: packed_renderer) =>
        r.auto_applies(sort, exp)
      )
      |> Option.bind(~f=(r: packed_renderer) =>
           rows_of(r, r.drawer_rows(sort, exp))
         )
    | None => None
    }
  | None => None
  };
};

let rich_drawer_rows = (model: probe_model, info: info): option(int) =>
  rich_renderer_rows(model, info) |> Option.map(~f=snd);

/* Whether the probe's rich view lives in the drawer (see in_drawer) */
let rich_in_drawer = (model: probe_model, info: info): bool =>
  switch (rich_renderer_rows(model, info)) {
  | Some((r, n)) => in_drawer(r, n)
  | None => false
  };

/* Leaving the drawer hides a rich view that only fits there, so drop the
   renderer with it: the menu then offers `View as` again and choosing it
   reopens the drawer (#2519). Views that fit inline stay active and keep
   embedding in the chip. */
let set_drawer_mode =
    (model: probe_model, info: info, drawer_mode: bool): probe_model => {
  let needs_drawer =
    Option.is_some(model.active_renderer) && rich_in_drawer(model, info);
  {
    ...model,
    drawer_mode,
    active_renderer:
      !drawer_mode && needs_drawer ? None : model.active_renderer,
    fold_cursor: drawer_mode ? model.fold_cursor : Stdlib.Option.None,
  };
};

/* Rows the drawer takes: the rich view's, or the samples', within the cap. */
let drawer_rows = (model: probe_model, info: info): int =>
  switch (rich_drawer_rows(model, info)) {
  | Some(n) => min(DrawerHeight.cap(~id=info.id, model), n)
  | None => DrawerHeight.compute(model, info)
  };

module DrawerEdge = {
  /* The drawer's bottom edge. Dragging it previews the probe's height cap
     outside the undo snapshot and commits one SetDrawerRows on release, so
     each drag is a single undo step; the fit opens or folds groups to use
     the previewed rows. Moves are tracked on the document, since a captured
     pointer sends no mousemove. */
  /* the document listeners of the drag in progress; a pointerup lost
     outside the window leaves them here until the next drag starts */
  let listeners = ref([]);
  let on_stop: ref(unit => unit) = ref(() => ());
  let stop = () => {
    List.iter(listeners^, ~f=Dom_html.removeEventListener);
    listeners := [];
    let finish = on_stop^;
    on_stop := (() => ());
    finish();
  };
  let view =
      (~id: Id.t, ~model: probe_model, ~focus: unit => Effect.t(unit), local)
      : Node.t => {
    let start = (e: Js.t(Dom_html.pointerEvent)) => {
      stop();
      let wrapper: option(Js.t(Dom_html.element)) =
        Js.Opt.to_option(e##.currentTarget)
        |> Option.bind(~f=edge =>
             Js.Opt.to_option(
               Js.Unsafe.meth_call(
                 edge,
                 "closest",
                 [|Js.Unsafe.inject(Js.string(".below-wrapper"))|],
               ),
             )
           );
      switch (wrapper) {
      | None => ()
      | Some(w) =>
        let top = w##getBoundingClientRect##.top;
        let (_, row_height) = JsUtil.font_metrics_from_specimen();
        let start_rows = DrawerHeight.cap(~id, model);
        let last = ref(start_rows);
        on_stop :=
          (
            () => {
              DrawerHeight.preview_rows := None;
              if (last^ != start_rows) {
                Ui_effect.Expert.handle(local(SetDrawerRows(last^)));
              };
            }
          );
        let move = (ev: Js.t(Dom_html.pointerEvent)) => {
          let buttons: int = Js.Unsafe.get(ev, "buttons");
          /* no button held: the pointerup was lost outside the window */
          if (buttons == 0) {
            stop();
          } else {
            let y = float_of_int(ev##.clientY) -. top;
            let r =
              max(
                DrawerHeight.min_rows,
                min(
                  DrawerHeight.most_rows,
                  int_of_float(Float.round(y /. row_height)),
                ),
              );
            if (r != last^) {
              last := r;
              DrawerHeight.preview_rows := Some((id, r));
              Ui_effect.Expert.handle(local(Repaint));
            };
          };
          Js._false;
        };
        let doc = Dom_html.document;
        listeners :=
          [
            Dom_html.addEventListener(
              doc,
              Dom_html.Event.make("pointermove"),
              Dom_html.handler(move),
              Js._true,
            ),
            Dom_html.addEventListener(
              doc,
              Dom_html.Event.make("pointerup"),
              Dom_html.handler(_ => {
                stop();
                Js._true;
              }),
              Js._true,
            ),
            Dom_html.addEventListener(
              doc,
              Dom_html.Event.make("pointercancel"),
              Dom_html.handler(_ => {
                stop();
                Js._true;
              }),
              Js._true,
            ),
          ];
      };
      /* focusing the probe brings the caret here, so caret anchoring
         doesn't scroll the editor while the drawer grows */
      Effect.Many([focus(), Effect.Stop_propagation, Effect.Prevent_default]);
    };
    div(
      ~attrs=[
        Attr.classes(["drawer-edge"]),
        Attr.title("Drag to resize the drawer"),
        Attr.on_pointerdown(start),
      ],
      [],
    );
  };
};

[@deriving (show({with_path: false}), sexp, yojson)]
type a = action;

module M: Projector = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type model = probe_model;
  let init_model: model = init_probe_model;
  /* Fall back to defaults on any sexp parse failure (old serialized models). */
  let model_of_sexp = sexp =>
    try(model_of_sexp(sexp)) {
    | _ => init_model
    };
  [@deriving (show({with_path: false}), sexp, yojson)]
  type action = a;

  let init = (any: Any.t) => {
    switch (any) {
    | Exp(_)
    | Pat(_) => Some(init_model)
    | Any(_) => Some(init_model) /* Grout don't have sorts */
    | _ => None
    };
  };

  let elaborate_syntax = false;

  let focusable =
    Focusable.{
      pointer:
        Some(
          id =>
            /* A stale Focus idx may resolve to a probe with no DOM; a missed
               focus beats a crash. */
            switch (JsUtil.get_elem_by_id_opt(Id.cls(id))) {
            | Some(elem) => elem##focus
            | None => ()
            },
        ),
      keyboard: None,
    };

  let placeholder = (model: model, info) =>
    if (model.drawer_mode) {
      let rows = drawer_rows(model, info);
      ProjectorCore.Shape.{
        horizontal: 0,
        vertical: Tab(rows),
      };
    } else {
      ProjectorCore.Shape.default;
    };

  let update = (model: model, info: info, a: action): model => {
    switch (a) {
    | ChangeLength(id, len) => {
        ...model,
        widths: SampleWidth.set(model, id, len),
      }
    | ToggleWindowMode =>
      Settings.go(ToggleWindow);
      model;
    | ToggleAutoRich => {
        ...model,
        rich_off: !model.rich_off,
      }
    | ToggleDrawerMode =>
      Settings.version := Settings.version^ + 1;
      /* the chevron's handler schedules the focus restore (nav_bar_view) */
      set_drawer_mode(model, info, !model.drawer_mode);
    | SetDrawerMode(b) =>
      Settings.version := Settings.version^ + 1;
      FocusEffect.schedule(info.id);
      set_drawer_mode(model, info, b);
    | SetFold(key, b) => {
        ...model,
        folds: [
          (key, b),
          ...List.Assoc.remove(model.folds, ~equal=String.equal, key),
        ],
      }
    | ShowItems(key, n) => {
        ...model,
        shown: [
          (key, n),
          ...List.Assoc.remove(model.shown, ~equal=String.equal, key),
        ],
      }
    | SetFoldCursor(fold_cursor) => {
        ...model,
        fold_cursor,
      }
    | SetDrawerRows(n) => {
        ...model,
        drawer_rows: Some(max(DrawerHeight.min_rows, n)),
      }
    | SetDrawerWidth(w) =>
      Settings.version := Settings.version^ + 1;
      {
        ...model,
        drawer_width: Some(max(ValueOutline.min_width, w)),
      };
    | Repaint => {
        ...model,
        dropdown_redraw: model.dropdown_redraw + 1,
      }
    | ToggleDropdown(did) =>
      Settings.set_open_dropdown(
        Settings.open_dropdown^ == Some(did) ? None : Some(did),
      );
      {
        ...model,
        dropdown_redraw: model.dropdown_redraw + 1,
      };
    | SetDropdown(o) =>
      Settings.set_open_dropdown(o);
      {
        ...model,
        dropdown_redraw: model.dropdown_redraw + 1,
      };
    | ResetSettings =>
      Settings.reset_mode();
      {
        ...model,
        folds: init_model.folds,
        shown: init_model.shown,
        drawer_rows: init_model.drawer_rows,
        drawer_width: init_model.drawer_width,
        widths: init_model.widths,
        fold_cursor: init_model.fold_cursor,
      };
    | ToggleModal(pm) =>
      /* activation: a view that lives in the drawer opens it (chevron /
         Cmd+ArrowUp toggles back) */
      let activate = () => {
        let wants_drawer =
          rich_in_drawer(
            {
              ...model,
              active_renderer: pm,
            },
            info,
          );
        {
          ...model,
          active_renderer: pm,
          drawer_mode: model.drawer_mode || wants_drawer,
        };
      };
      switch (model.active_renderer, pm) {
      | (None, _) => activate()
      | (Some(active), Some(next))
          when
            RichProbe.renderer_id_of_model(active)
            != RichProbe.renderer_id_of_model(next) =>
        /* a different renderer switches rather than toggling off */
        activate()
      | (Some(_), _) => {
          ...model,
          active_renderer: None,
        }
      };
    | RendererAction(pa) =>
      switch (
        model.active_renderer,
        find(RichProbe.renderer_id_of_action(pa)),
      ) {
      | (Some(pm), Some(r)) => {
          ...model,
          active_renderer: Some(r.update_model(pm, pa)),
        }
      | _ => model
      }
    };
  };

  let error = (_, _): option(ProjectorBase.error) => None;

  let view =
      (
        {info, local, parent, view_seg, model, status, _}:
          View.args(model, action),
      ) => {
    let settings = Settings.s^;
    let sort = status.sort;
    /* Inline mode: offside = .live-offside (nav-bar + samples), below = none.
     * Drawer mode: offside = nav-bar wrapper, below = .live-offside (samples).
     * The focusable .live-offside always goes wherever the samples live. */
    let data_opt =
      prepare_offside(
        info,
        local,
        parent,
        ~settings,
        ~sort,
        ~model,
        ~indicated=status.indication != None,
      );
    let drawer = model.drawer_mode;
    let offside_main =
      switch (data_opt, drawer) {
      | (None, _) => empty_view(~id=info.id, ~settings)
      | (Some(data), false) =>
        /* rich content embeds inside each sample chip (value_view);
           no whole-row replacement in inline mode */
        live_offside_view(
          ~display=Inline,
          ~include_nav_bar=true,
          ~drawer_mode_active=false,
          data,
          local,
          view_seg,
          ~settings,
        )
      | (Some(data), true) => nav_bar_wrapper_view(data, ~settings)
      };
    /* Content taller than the drawer cap → the drawer scrolls; gates the
     * wrapper's scroll-affordance fade and the rich view's overflow clip. */
    let drawer_overflow =
      drawer
      && (
        switch (rich_drawer_rows(model, info)) {
        | Some(n) => n > DrawerHeight.cap(~id=info.id, model)
        | None =>
          DrawerHeight.content_rows(model, info)
          > DrawerHeight.cap(~id=info.id, model)
        }
      );
    /* In drawer mode an active rich renderer replaces the sample view in
     * the drawer itself; inline mode embeds small rich views in the chip. */
    let rich_of = (~exp=?, ~scope=?, ~preview=?, ()) =>
      rich_content(
        ~settings,
        ~exp?,
        ~scope?,
        ~preview?,
        model,
        info,
        ~local,
        ~parent,
        ~view_seg,
        ~sort,
      );
    /* Many mode: each sample's view side by side. The indicated sample's is
       live; the others are previews, and a click focuses their sample. */
    let rich_samples = (data: offside_data): option(Node.t) => {
      let samples = List.concat(data.groups);
      let live_id =
        switch (indicated_sample(data.ctx)) {
        | Some(s) when List.exists(~f=(x: Sample.t) => x.id == s.id, samples) =>
          Some(s.id)
        | _ =>
          ListUtil.hd_opt(samples) |> Option.map(~f=(s: Sample.t) => s.id)
        };
      let view = (sample: Sample.t) => {
        let live = Some(sample.id) == live_id;
        rich_of(
          ~exp=sample.value,
          ~scope=string_of_int(sample.id),
          ~preview=!live,
          (),
        )
        |> Option.map(~f=node =>
             live
               ? div(
                   ~attrs=[Attr.classes(["rich-sample", "live"])],
                   [node],
                 )
               : div(
                   ~attrs=[
                     Attr.classes(["rich-sample"]),
                     Attr.title("Focus this sample"),
                     Attr.on_pointerdown(_ =>
                       data.ctx.parent(
                         SampleFocus(
                           Capture(
                             Sample.capture_of_sample(sample),
                             data.ctx.ap_id,
                           ),
                         ),
                       )
                     ),
                   ],
                   [node],
                 )
           );
      };
      switch (List.filter_map(~f=view, samples)) {
      | [] => None
      | views => Some(div(~attrs=[Attr.classes(["rich-samples"])], views))
      };
    };
    let rich_drawer =
      drawer && rich_in_drawer(model, info)
        ? (
            switch (data_opt) {
            | Some(data)
                when
                  settings.window == Many
                  && List.length(List.concat(data.groups)) > 1 =>
              rich_samples(data)
            | _ => rich_of()
            }
          )
          |> Option.map(~f=content =>
               rich_drawer_view(
                 ~local,
                 ~overflowing=drawer_overflow,
                 /* auto-rich (no explicit renderer) has nothing to close:
                    dismissal would just re-trigger */
                 ~closable=model.active_renderer != None,
                 content,
               )
             )
        : None;
    View.{
      inline: Node.div([]),
      overlay: None,
      offside: Some(offside_main),
      below:
        switch (data_opt, drawer) {
        | (Some(data), true) =>
          Some(
            div(
              ~attrs=[Attr.classes(["drawer-body"])],
              [
                live_offside_view(
                  ~display=Block,
                  ~include_nav_bar=false,
                  ~drawer_mode_active=true,
                  ~rich_content=rich_drawer,
                  ~scrollable=drawer_overflow,
                  data,
                  local,
                  view_seg,
                  ~settings,
                ),
                DrawerEdge.view(
                  ~id=info.id,
                  ~model,
                  ~focus=() => parent(FocusById(info.id)),
                  local,
                ),
              ],
            ),
          )
        | _ => None
        },
      below_rows: drawer ? Some(drawer_rows(model, info)) : None,
      error: false,
    };
  };
};

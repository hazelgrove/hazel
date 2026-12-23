/* Uses Effect.Prevent_default, deprecated in virtual_dom v0.18 (#3124). */
[@alert "-deprecated"];

open Util;
open ProjectorBase;
open Poly;
open Virtual_dom.Vdom;

open Js_of_ocaml;
open Language;
open RichProbe;
open RichProbeRegistry;

/* Global, UI-only probe display state (mutable refs). See ZipperBase.re. */

/* The drawer's sizes that a drag or a key sets. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type drawer_sizes = {
  rows: option(int),
  width: option(int),
  samples: list((int, int)),
};

/* A drag, and the sizes from before it. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type drag = {
  id: Id.t,
  start: drawer_sizes,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_model = {
  active_renderer: option(packed_model),
  drawer_mode: bool,
  /* When no renderer is explicitly active, render the first applicable
   * one automatically (canvas value wells). Off for editor probes. */
  auto_rich: bool,
  /* dbl-click toggles the auto rendering back to the text view */
  rich_off: bool,
  /* Drawer folds, by path into the value, shared by the probe's samples:
     a group the user opened (true) or folded (false), and the items a
     sequence shows after `…+N` clicks. See ValueOutline. */
  folds: list((string, bool)),
  shown: list((string, int)),
  /* the drawer's height cap in rows, once its edge is dragged */
  drawer_rows: option(int),
  /* the probe's sample width in the drawer (DrawerWidth), once resized */
  drawer_width: option(int),
  /* the widths of samples resized by themselves, by id (DrawerWidth) */
  sample_widths: list((int, int)),
  /* the drag that last set a size, so that undo can treat all those it passes
     through as one step (history_step) */
  drag: option(drag),
};

let init_probe_model: probe_model = {
  active_renderer: None,
  drawer_mode: false,
  auto_rich: false,
  rich_off: false,
  folds: [],
  shown: [],
  drawer_rows: None,
  drawer_width: None,
  sample_widths: [],
  drag: None,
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

let sizes_of = (m: probe_model): drawer_sizes => {
  rows: m.drawer_rows,
  width: m.drawer_width,
  samples: m.sample_widths,
};
let with_sizes = (m: probe_model, sizes: drawer_sizes): probe_model => {
  ...m,
  drawer_rows: sizes.rows,
  drawer_width: sizes.width,
  sample_widths: sizes.samples,
};

/* What replacing a model with another is to undo. */
type history_step =
  /* nothing: undo would have nothing to show for it */
  | Same
  /* a step, of a drag if it is one's first change */
  | Step(option(Id.t))
  /* the end of the drag's step: its sizes are again those from before it */
  | Back(Id.t);

let history_step = (a: string, b: string): history_step => {
  let read = s =>
    switch (probe_model_of_sexp(Sexplib.Sexp.of_string(s))) {
    | m => Some(m)
    | exception _ => None
    };
  let same = (a, b) => {
    let key = m =>
      sexp_of_probe_model({
        ...m,
        drag: None,
      });
    Sexplib.Sexp.equal(key(a), key(b));
  };
  switch (read(a), read(b)) {
  | _ when String.equal(a, b) => Same
  | (Some(a), Some(b)) when same(a, b) => Same
  | (Some(a), Some({ drag: Some({ id, start }), _ } as b))
      when
        Option.exists(a.drag, ~f=d => Id.equal(d.id, id))
        && same(with_sizes(a, start), with_sizes(b, start)) =>
    /* a drag that goes on: from its start, a step again */
    same(a, with_sizes(a, start))
      ? Step(Some(id)) : same(b, with_sizes(b, start)) ? Back(id) : Same
  | (Some(_), Some(b)) => Step(Option.map(b.drag, ~f=d => d.id))
  | (Some(_), None)
  | (None, Some(_))
  | (None, None) => Step(None)
  };
};

let renderer_of_model_string = (model: string): option(string) =>
  switch (probe_model_of_sexp(Sexplib.Sexp.of_string(model))) {
  | { active_renderer: Some(PModel(rid, _, _)), _ } => Some(rid)
  | { active_renderer: None, drawer_mode: true, _ } => Some("drawer")
  | { active_renderer: None, _ } => None
  | exception _ => None
  };

[@deriving (show({ with_path: false }), sexp, yojson)]
type action =
  | ChangeLength(int, int)
  | ToggleRenderer(option(packed_model))
  | RendererAction(packed_action)
  | ToggleWindowMode
  | ToggleAutoRich
  | ToggleDrawerMode
  | SetDrawerMode(bool)
  | SetFold(string, bool)
  | ShowItems(string, int)
  /* a size, and the drag it is part of, if any */
  | SetDrawerRows(int, option(Id.t))
  /* a sample's own width in the drawer (DrawerWidth) */
  | SetSampleWidth(int, int, option(Id.t))
  | SetDrawerWidth(int, option(Id.t))
  | ResetSettings;

type sample_display =
  | Inline
  | Block;

module Settings = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type sample_base =
    | Calls
    | Hybrid
    | StepRange
    | Simple;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type drawer_settings = {width: int};

  [@deriving (show({ with_path: false }), sexp, yojson)]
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

  let init_drawer: drawer_settings = { width: 80 };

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
        before_cutoff:
          Option.is_none(settings.before_cutoff) ? Some(1) : None,
      }
    | ToggleAfterCutoff => {
        ...settings,
        after_cutoff: Option.is_none(settings.after_cutoff) ? Some(1) : None,
      }
    | ToggleCallerCutoff => {
        ...settings,
        caller_cutoff:
          Option.is_none(settings.caller_cutoff) ? Some(1) : None,
      }
    | ToggleCalleeCutoff => {
        ...settings,
        callee_cutoff:
          Option.is_none(settings.callee_cutoff) ? Some(1) : None,
      }
    };

  let offset = Hashtbl.create(~size=100, (module Id.Key));

  let s = ref(init);
  let version = ref(0);

  /* '/' keyboard mode (orthogonal to the open menu, OpenMenu): the focused sample's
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

  let reset_mode = () => {
    Hashtbl.clear(offset);
    s := init;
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
  /* the parent editor is the selected one (ProjectorBase.View.status) */
  editor_active: bool,
  /* the parent editor's caret is on this probe's term */
  indicated: bool,
  p_info: info,
  /* drawer folds, height and width live in the model */
  model: probe_model,
  /* the first sample shown, for DrawerWidth.drag */
  first_sample: option(int),
  /* the one the drawer shows whole (whole_sample) */
  whole_sample: option(int),
};

module WindowState = {
  let get_offset = (k: Id.t): int =>
    switch (Hashtbl.find(offset, k)) {
    | Some(v) => v
    | None => 0
    };

  let set_offset = (k: Id.t, v: int) => Hashtbl.set(offset, ~key=k, ~data=v);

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

module SampleLength = {
  let lengths: Hashtbl.t(int, int) = Hashtbl.create(~size=100, (module Int));

  let reset = () => {
    Hashtbl.clear(lengths);
  };

  let is_explicit = (sample: Sample.t): bool =>
    Hashtbl.mem(lengths, sample.id);

  let get = (window: Sample.Window.mode, sample: Sample.t): int =>
    Hashtbl.find(lengths, sample.id)
    |> Option.value(~default=window == Single ? 150 : 12);

  let set = (id: int, length: int): unit =>
    Hashtbl.set(lengths, ~key=id, ~data=length);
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
  if (Option.is_none(first_idx) && settings.window == Single) {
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

/* Whose width a sample in the drawer has. The probe has one, which is every
   sample's until that sample is resized by itself; its own width then goes
   with it, whether it is shown first, later or alone. A resize changes:
   - by Shift+Left/Right, the width that the indicated sample has;
   - by a drag, the same, but a sample shown after others, which has the
     probe's, gets its own: resizing them all would move it out from under
     the pointer.
   Resetting the probe leaves the samples no widths of their own.

   What a sample's chip in the line has room for (SampleLength) is another
   matter: a few columns there would be too few for the drawer. */
module DrawerWidth = {
  type owner =
    | Probe
    | Sample(int);

  let own = (model: probe_model, id: int): option(int) =>
    List.Assoc.find(model.sample_widths, id, ~equal=Int.equal);

  let owner = (model: probe_model, sample: Sample.t): owner =>
    Option.is_some(own(model, sample.id)) ? Sample(sample.id) : Probe;

  let width = (model: probe_model, owner: owner): int => {
    let probes =
      Option.value(model.drawer_width, ~default=Settings.s^.drawer.width);
    max(
      ValueOutline.min_width,
      switch (owner) {
      | Probe => probes
      | Sample(id) => own(model, id) |> Option.value(~default=probes)
      },
    );
  };

  let of_sample = (model: probe_model, sample: Sample.t): int =>
    width(model, owner(model, sample));

  let resize = (owner: owner, ~drag: option(Id.t)=?, width: int): action => {
    let width = max(ValueOutline.min_width, width);
    switch (owner) {
    | Probe => SetDrawerWidth(width, drag)
    | Sample(id) => SetSampleWidth(id, width, drag)
    };
  };

  /* What Shift+Left/Right does, by columns. */
  let step =
      (model: probe_model, ~indicated: option(Sample.t), columns: int)
      : action => {
    let owner = Option.value_map(indicated, ~default=Probe, ~f=owner(model));
    resize(owner, width(model, owner) + columns);
  };

  let first_shown = (samples: list(Sample.t)): option(int) =>
    switch (Sample.Selection.collate(samples) |> snd |> List.concat) {
    | [s, ..._] => Some(s.id)
    | [] => None
    };

  /* What a drag of the sample to this width does. */
  let drag =
      (
        model: probe_model,
        ~first: option(int),
        ~drag: option(Id.t),
        sample: Sample.t,
        width: int,
      )
      : action => {
    let is_first = Option.equal(Int.equal, first, Some(sample.id));
    let owner =
      switch (owner(model, sample)) {
      | Probe when !is_first => Sample(sample.id)
      | (Probe | Sample(_)) as owner => owner
      };
    resize(owner, ~drag?, width);
  };
};

/* Of several samples in a drawer one is whole, the one with the focus. The
   others are previews, as tall as the drawer and no taller, so that it costs
   as much to draw as they are many, however long they are. */
let whole_sample =
    (~ap_id, dynamics: Dynamics.Info.t, samples: list(Sample.t))
    : option(int) =>
  switch (Dynamics.Info.most_aligned_sample(ap_id, dynamics)) {
  | Some(s) when List.exists(samples, ~f=(x: Sample.t) => x.id == s.id) =>
    Some(s.id)
  | Some(_)
  | None => DrawerWidth.first_shown(samples)
  };

module DrawerHeight = {
  /* Cap until the drawer's edge is dragged; taller content scrolls
     inside `.below-wrapper`. */
  let max_rows = 15;
  /* the range a drag of the edge sets */
  let min_rows = 2;
  let most_rows = 60;

  let cap = (model: probe_model): int =>
    Option.value(model.drawer_rows, ~default=max_rows);

  /* A drag of the drawer's bottom edge. The height is where the pointer is in
     the drawer now, as pressing the edge can scroll the page under it. */
  type drag = {
    pressed: float, /* the pointer's y */
    moved: bool,
    rows: int /* as drawn, at first: the cap can be more */
  };
  /* A press whose pointer trembles is no drag. */
  let slack = 4.;
  /* The drag with the pointer at `y` and the drawer's top at `top`. */
  let drag_to = (drag: drag, ~y: float, ~top: float, ~row_height: float): drag =>
    if (drag.moved || Float.(abs(y -. drag.pressed) >= slack)) {
      let rows = Float.iround_nearest_exn((y -. top) /. row_height);
      {
        ...drag,
        moved: true,
        rows: max(min_rows, min(most_rows, rows)),
      };
    } else {
      drag;
    };

  let folds = (model: probe_model): ValueOutline.folds => {
    opened: model.folds,
    shown: model.shown,
  };

  let outline =
      (model: probe_model, utility, ~whole: option(int), sample: Sample.t)
      : ValueOutline.out => {
    let outline =
      ValueOutline.layout(
        utility,
        sample.value,
        ~width=DrawerWidth.of_sample(model, sample),
        ~rows=cap(model),
        ~folds=folds(model),
      );
    whole == Some(sample.id)
      ? outline
      : ValueOutline.preview(utility, outline, ~max_rows=cap(model));
  };

  /* The rows of one sample's outline: uncapped, if it is the whole one. */
  let sample_rows =
      (model: probe_model, utility, ~whole, sample: Sample.t): int =>
    ValueOutline.rows(outline(model, utility, ~whole, sample));

  /* Uncapped content height in rows. */
  let content_rows = (model: probe_model, info: info): int =>
    switch (info.dynamics, info.statics) {
    | (Some(dynamics), Some(statics)) =>
      let settings = Settings.s^;
      let ap_id = Sample.Focus.cur_var_ap(statics);
      let samples = select_samples(~settings, ~id=info.id, ~ap_id, dynamics);
      let whole = whole_sample(~ap_id, dynamics, samples);
      List.fold_left(
        ~f=
          (acc, sample) =>
            max(acc, sample_rows(model, info.utility, ~whole, sample)),
        ~init=1,
        samples,
      );
    | _ => 1
    };

  let compute = (model: probe_model, info: info): int =>
    min(cap(model), content_rows(model, info));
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
    let x_rel =
      Js.to_float(e##.clientX)
      -. Js.to_float(text_box##getBoundingClientRect##.left);
    let y_rel =
      Js.to_float(e##.clientY)
      -. Js.to_float(text_box##getBoundingClientRect##.top);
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
      when Option.for_all(settings.before_cutoff, ~f=cutoff => n <= cutoff) => [
      "depth-below",
      "depth-" ++ string_of_int(n),
    ]
  | Above(n)
      when Option.for_all(settings.after_cutoff, ~f=cutoff => n <= cutoff) => [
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
    | (_, Some(_), _) when Option.is_none(settings.caller_cutoff) => [
        "related-before",
      ]
    | (_, _, Some(0)) => ["related-after"]
    | (_, _, Some(_)) when Option.is_none(settings.callee_cutoff) => [
        "related-after",
      ]
    | (_, _, _) =>
      switch (relation.relative_level_to_cursor) {
      | Above(n)
          when Option.for_all(settings.after_cutoff, ~f=cutoff => n <= cutoff) => [
          "tangent-before",
        ]
      | Below(n)
          when Option.for_all(settings.before_cutoff, ~f=cutoff => n <= cutoff) => [
          "tangent-after",
        ]
      | _ => ["unrelated"]
      }
    };
  | StepRange => step_range_clss()
  | Hybrid =>
    if (List.is_empty(sample.call_stack)) {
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
      | Some([{ id: ap_id, _ }, ..._]) => Id.str3(ap_id)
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
 * its stack. toggle_pin_call takes the pin's span from that call; the
 * sample's own span would pin just the sample's evaluation and hide (⍟)
 * the rest of the call. */
let enclosing_call_pin = (sample: Sample.t): option(Action.sample_focus) =>
  switch (sample.call_stack) {
  | [] => None
  | call_stack => Some(TogglePin(call_stack))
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
  /* the shift-drag in progress */
  let drag = ref(None: option(Id.t));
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
        ValueState.drag := None;
        dragging(false);
      };
      listen(Dom_html.document, "keydown", on_key(true));
      listen(Dom_html.document, "keyup", on_key(false));
      /* The chip's own pointerup misses a drag that ends after the chip is
         gone (Cmd+E mid-drag) or that the browser cancels */
      List.iter(["pointerup", "pointercancel"], ~f=name =>
        listen(
          Dom_html.document,
          name,
          _ => {
            end_drag();
            Js._true;
          },
        )
      );
      /* bubbling, so only the window's own blur: in the capture phase it
         would also see every element losing focus */
      listen(
        ~capture=false,
        Dom_html.window,
        "blur",
        _ => {
          set_class("shift-held", false);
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
      ctx: probe_ctx,
      ~num_total,
      view_seg,
      local,
      sample: Sample.t,
    ) => {
  let { settings, ap_id, utility, _ } = ctx;
  let val_pointerdown = (e: Js.t(Dom_html.pointerEvent)) => {
    if (Js.to_bool(e##.shiftKey)) {
      let target =
        e##.currentTarget |> Js.Opt.get(_, _ => failwith("no target"));
      JsUtil.setPointerCapture(target, e##.pointerId);
      ValueState.drag := Some(Id.mk());
      ResizeCursor.dragging(true);
    };
    ctx.parent(
      SampleFocus(Capture(Sample.capture_of_sample(sample), ap_id)),
    );
  };

  let val_pointerup = (e: Js.t(Dom_html.pointerEvent)) => {
    let target =
      e##.currentTarget |> Js.Opt.get(_, _ => failwith("no target"));
    if (JsUtil.hasPointerCapture(target, e##.pointerId)) {
      JsUtil.releasePointerCapture(target, e##.pointerId);
    };
    ValueState.drag := None;
    ResizeCursor.dragging(false);
    Effect.Ignore;
  };

  let val_mousemove = (e: Js.t(Dom_html.mouseEvent)) => {
    /* buttons > 0 guards a stale drag flag: capture can be lost without a
       pointerup, which would otherwise resize on shift-hover with no button. */
    let buttons: int = Js.Unsafe.get(e, "buttons");
    switch (
      ValueState.drag^,
      Js.to_bool(e##.shiftKey) && buttons > 0 ? pos_rel_to_target(e) : None,
    ) {
    | (Some(_) as drag, Some(goal)) =>
      let target_width = max(1, goal.col);
      /* Inline: width isn't linear in budget (Abbreviate is discrete), so
       * bisect. Block: wrap width is target_width directly. */
      switch (display) {
      | Inline =>
        let width_at = (b: int): int =>
          abbreviated_seg_of(utility, b, sample.value) |> snd;
        let budget = find_best_budget(width_at, target_width);
        local(ChangeLength(sample.id, budget));
      | Block =>
        local(
          DrawerWidth.drag(
            ctx.model,
            ~first=ctx.first_sample,
            ~drag,
            sample,
            target_width,
          ),
        )
      };
    | _ => Effect.Ignore
    };
  };

  let (seg, length_class) =
    switch (display) {
    | Inline =>
      let length =
        if (!SampleLength.is_explicit(sample) && num_total == 1) {
          150;
        } else {
          SampleLength.get(settings.window, sample);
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
        ~tabbable=ctx.indicated,
        ~on_fold=(key, b) => local(SetFold(key, b)),
        ~on_show=(key, n) => local(ShowItems(key, n)),
        ~view_seg=view_seg(~text_only=false),
        DrawerHeight.outline(
          ctx.model,
          utility,
          ~whole=ctx.whole_sample,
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
      Attr.on_double_click_js_of_ocaml(_ =>
        ctx.auto_rich_ready ? local(ToggleAutoRich) : local(ToggleWindowMode)
      ),
      /* Suppress the native menu (Ctrl is the escape hatch to it). */
      Attr.on_contextmenu_js_of_ocaml(evt =>
        Key.ctrl_held(evt)
          ? Effect.Ignore
          : Effect.Many([Effect.Stop_propagation, Effect.Prevent_default])
      ),
      Attr.on_pointerdown_js_of_ocaml(evt => {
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
      Attr.on_pointerup_js_of_ocaml(val_pointerup),
      Attr.on_mousemove_js_of_ocaml(val_mousemove),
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
          ~max_rows=None,
          ~editor_active=ctx.editor_active,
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
                && Option.for_all(r.drawer_rows(ctx.sort, sample.value), ~f=n =>
                     !in_drawer(r, n)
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
                || Option.for_all(r.drawer_rows(ctx.sort, sample.value), ~f=n =>
                     n <= inline_rows_cap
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

/* sample.id is collision-resistant + stable across re-eval, so an open menu keeps its identity. */
let sample_menu = (probe: Id.t, sample: Sample.t): OpenMenu.owner => {
  probe,
  element:
    Printf.sprintf("sample-menu-%s-%d", Id.to_string(probe), sample.id),
};

let step_into_sample =
    (~id: Id.t, ~parent, ~sample: Sample.t, ~ap_id: Id.t): Ui_effect.t(unit) => {
  /* ap_id (from statics) enriched with the sample's recorded fn_name/def_id. */
  let dyn = sample.frame;
  let frame: CallStack.frame = {
    id: ap_id,
    name: Option.bind(dyn, ~f=(f: CallStack.frame) => f.name),
    fn_def_id: Option.bind(dyn, ~f=(f: CallStack.frame) => f.fn_def_id),
  };
  Effect.Many([
    OpenMenu.close(sample_menu(id, sample)),
    parent(Probe(StepInto(sample.call_stack, frame))),
  ]);
};

/* Step-into possible when: (static) the call is a named non-builtin var, or
 * (dynamic) the sample recorded a navigable fn_def_id from user code — the
 * latter covers higher-order and partial-application calls. */
let can_step_into = (statics: Language.Statics.Info.t, sample: Sample.t): bool => {
  let fn_var_name =
    switch (statics) {
    | InfoExp({
        user_term: { term: Ap(_, { term: Var(name), _ }, _), _ },
        _,
      }) =>
      Some(name)
    | _ => None
    };
  let is_builtin = name =>
    Option.is_some(Environment.lookup(Builtins.env_init, name));
  let static_ok = Option.exists(fn_var_name, ~f=name => !is_builtin(name));
  /* Suppress the dynamic offer for direct builtin call sites: their fn_def_id
     points to library code with nowhere to step. */
  let static_fn_is_builtin = Option.exists(fn_var_name, ~f=is_builtin);
  let dynamic_ok =
    !static_fn_is_builtin
    && Option.exists(sample.frame, ~f=f => Option.is_some(f.fn_def_id));
  static_ok || dynamic_ok;
};

let pin_action = (ctx: probe_ctx, sample: Sample.t) => {
  let is_pinned = show_pin(ctx, sample);
  div(
    ~attrs=[
      Attr.classes(
        ["action-item", "pin-action"] @ (is_pinned ? ["pinned"] : []),
      ),
      Attr.on_pointerdown_js_of_ocaml(_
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
      Attr.on_pointerdown_js_of_ocaml(_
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
      Attr.on_pointerdown_js_of_ocaml(_
        /* Stop propagation so the wrapper's Focus doesn't move the cursor
           back after we jump. */
        =>
          Effect.Many([
            Effect.Stop_propagation,
            step_into_sample(~id=ctx.id, ~parent=ctx.parent, ~sample, ~ap_id),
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
      Attr.on_pointerdown_js_of_ocaml(_
        /* Stop propagation so the wrapper's Focus doesn't also fire. */
        =>
          Effect.Many([
            Effect.Stop_propagation,
            ctx.local(ToggleRenderer(r.init_model(ctx.sort, sample.value))),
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
  | None when !List.is_empty(sample.call_stack) =>
    [focus_action(ctx, sample)] @ rich_items
  | None => rich_items
  };
};

let get_fn_name_from_statics =
    (statics: Language.Statics.Info.t): option(string) =>
  switch (statics) {
  | InfoExp({ user_term: { term: Ap(_, fn_exp, _), _ }, _ }) =>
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
  | InfoExp({ user_term: { term: Ap(_, _, arg), _ }, _ }) =>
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
  List.is_empty(elems)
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
  | InfoExp({ user_term: { term: Var(_), _ }, _ }) => true
  | InfoPat(_) => true
  | _ => false
  };

let sample_context_sections =
    (ctx: probe_ctx, ~include_rich: bool=true, view_seg, sample: Sample.t)
    : (bool, bool, list(Node.t)) => {
  let filter_vars =
    List.filter_map(~f=Fun.id, get_arg_var_info(ctx.statics));
  let env_elems = filtered_env_entries(~filter_vars, sample);
  let has_env = !List.is_empty(env_elems);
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
    List.is_empty(primary)
    && List.is_empty(call_display)
    && List.is_empty(env)
      ? []
      : [div(~attrs=[Attr.classes(["context-actions"])], primary)]
        @ call_display
        @ env;
  (has_env, has_call, nodes);
};

let sample_context_menu =
    (~show_env, ctx: probe_ctx, view_seg, sample: Sample.t): list(Node.t) => {
  let (has_env, has_call, nodes) =
    sample_context_sections(ctx, view_seg, sample);
  /* A FloatingElement (position: fixed, tracked to its sample), as the
   * boxes around a sample clip vertically: the box a cell's code scrolls
   * in (cell.css) and, in drawer mode, `.below-wrapper`. */
  let float_attrs = [
    Attr.create("data-float-anchor-class", "sample"),
    Attr.create("data-float-anchor-edge", "bottom"),
    Attr.create("data-float-local-top", "0"),
    Attr.create("data-float-local-left", "3"),
    /* Up and/or left when out of room */
    Attr.create("data-float-flip", "true"),
    /* Start hidden; update_all() positions + reveals after measuring. */
    Attr.create(
      "style",
      "position: fixed; visibility: hidden; top: 0; left: 0;",
    ),
  ];
  switch (nodes) {
  | [] => []
  | _ => [
      div(
        ~attrs=
          [
            Attr.classes(
              ["sample-context-menu", "floating-fixed"]
              @ (has_env || has_call ? [] : ["no-env"])
              @ (show_env ? ["dropdown-active"] : []),
            ),
            Attr.id(sample_menu(ctx.id, sample).element),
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
      ctx: probe_ctx,
      ~indicated_sample_id,
      ~num_total,
      view_seg,
      local,
      sample: Sample.t,
    ) => {
  let is_indicated = indicated_sample_id == Some(sample.id);
  let menu = sample_menu(ctx.id, sample);
  let show_env = ctx.editor_active && OpenMenu.is_open(menu);
  let close_menu = () => OpenMenu.close(menu);
  if (ctx.editor_active) {
    SampleMenuListener.sync(
      ~owner=menu.element,
      ~menu_open=show_env,
      ~on_close=close_menu,
      ~handle_key=
        key => String.equal(key, "Escape") ? Some(close_menu()) : None,
      (),
    );
  };
  /* Only build the dropdown when something can reveal it (open or sticky):
   * building it for every sample dominated render cost in auto-probe All
   * mode. */
  let render_dropdown =
    show_env
    || Settings.sticky^
    && {
      let hide_env = hide_env(ctx.statics);
      let has_rich =
        Dynamics.Info.most_aligned_sample(ctx.ap_id, ctx.dynamics)
        |> Option.exists(~f=(indicated: Sample.t) =>
             List.exists(
               ~f=r => r.can_handle(ctx.sort, indicated.value),
               renderers,
             )
           );
      !(hide_env && Option.is_none(ctx.ap_id))
      || !List.is_empty(sample.call_stack)
      || has_rich;
    };
  /* `indicated-sample` marks the most-aligned sample, SampleAnchor's
   * fallback target on Left/Right.
   * NB: samples are deliberately NOT `menu-trigger` — that would exempt them
   * from click-outside dismissal and break closing a dropdown by clicking
   * another sample; the opening click is protected by the listener instead. */
  let sample_classes =
    ["sample"]
    @ (is_indicated ? ["indicated-sample"] : [])
    @ (
      display == Block && ctx.whole_sample != Some(sample.id)
        ? ["preview"] : []
    );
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
        ~alt_toggle=() => OpenMenu.toggle(menu),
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
        ? sample_context_menu(~show_env, ctx, view_seg, sample) : []
    ),
  );
};

/* Select a default sample by preferring the closest match to the current
 * sample focus. */
let mv_least_distant_sample = (ctx: probe_ctx, _evt): Effect.t(unit) => {
  let { ap_id, dynamics, parent, _ } = ctx;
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
      Attr.on_double_click_js_of_ocaml(_ => local(ToggleWindowMode)),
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
        Attr.on_pointerdown_js_of_ocaml(_ => ctx.parent(SampleFocus(Reset))),
      ],
      [text("⍟")] //📌◌🔒
    )
  | NotAligned =>
    div(
      ~attrs=[
        Attr.classes(["empty-status", "not-aligned"]),
        Attr.title("Samples not aligned with focus — click to align"),
        Attr.on_pointerdown_js_of_ocaml(mv_least_distant_sample(ctx)),
        Attr.on_double_click_js_of_ocaml(_ =>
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
  let { ap_id, dynamics, parent, _ } = ctx;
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
        ? [Attr.on_pointerdown_js_of_ocaml(_ => Effect.Stop_propagation)]
        : [Attr.on_click_js_of_ocaml(_ => move_cursor(ctx, offset))];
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
        Attr.on_pointerdown_js_of_ocaml(evt => {
          /* Focus stays with what has it: the editor (even with its caret on
           * this probe), another probe, a text field, or this probe. This
           * one's focusable .live-offside moves between DOM slots, which
           * drops focus, so it is found again after the render. */
          let has_focus =
            Js.Opt.to_option(evt##.target)
            |> Option.exists(~f=FocusEffect.is_on(ctx.id));
          if (has_focus) {
            FocusEffect.schedule(ctx.id);
          } else {
            FocusEffect.schedule_stay();
          };
          Effect.Many([
            Effect.Stop_propagation,
            ctx.local(ToggleDrawerMode),
          ]);
        }),
        /* The browser would focus this probe's editor */
        Attr.on_mousedown_js_of_ocaml(_ => Effect.Prevent_default),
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
      SampleLength.get(ctx.settings.window, sample),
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
      SampleLength.get(ctx.settings.window, sample),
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
      ~rich_live: bool,
      local,
      evt,
    ) => {
  let { ap_id, parent, _ } = ctx;
  open Effect;
  let key = Key.mk(KeyDown, evt);
  /* expect_blur stops the focus keeper re-grabbing the probe; blur drops focus; schedule_editor restores it to .code-editor after render. */
  let blur_to_editor = () => {
    FocusEffect.expect_blur();
    Js.Opt.iter(Dom_html.document##.activeElement, el => el##blur);
    FocusEffect.schedule_editor();
  };
  switch (key.key) {
  | D("E" | "e") when key.meta == Down || key.ctrl == Down =>
    /* the focused sample goes with the probe */
    blur_to_editor();
    parent(Remove);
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
  | D("ArrowRight" | "ArrowLeft") when key.shift == Down && rich_live =>
    /* a rich view has its own width: setting the samples' would show nothing
       and still be an undo step */
    Many([Stop_propagation, Prevent_default])
  | D(("ArrowRight" | "ArrowLeft") as dir)
      when key.shift == Down && drawer_mode_active =>
    /* in the drawer, 4 columns a step */
    let step = dir == "ArrowRight" ? 4 : (-4);
    Many([
      local(
        DrawerWidth.step(ctx.model, ~indicated=indicated_sample(ctx), step),
      ),
      Stop_propagation,
      Prevent_default,
    ]);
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
    /* Prevent_default stops aggressive horizontal scroll. */
    Many([move_cursor(ctx, -1), Stop_propagation, Prevent_default])
  | D("ArrowLeft") =>
    Many([move_cursor(ctx, 1), Stop_propagation, Prevent_default])
  | D("ArrowDown") when key.meta == Down || key.ctrl == Down =>
    /* Enter drawer mode (Cmd/Ctrl+ArrowUp exits). */
    Many([local(SetDrawerMode(true)), Stop_propagation, Prevent_default])
  | D("ArrowUp") when key.meta == Down || key.ctrl == Down =>
    /* Exit drawer mode. */
    Many([local(SetDrawerMode(false)), Stop_propagation, Prevent_default])
  | D("ArrowDown") =>
    let skip = Settings.skip_unaligned_nav;
    let effect =
      switch (JsUtil.navigate_probes(~skip_unaligned=skip, `Down)) {
      | Some(target_id) => parent(FocusById(target_id))
      | None => Ignore
      };
    Many([effect, Stop_propagation, Prevent_default]);
  | D("ArrowUp") =>
    let skip = Settings.skip_unaligned_nav;
    let effect =
      switch (JsUtil.navigate_probes(~skip_unaligned=skip, `Up)) {
      | Some(target_id) => parent(FocusById(target_id))
      | None => Ignore
      };
    Many([effect, Stop_propagation, Prevent_default]);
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
    /* Step into the indicated sample */
    switch (indicated_sample(ctx), ap_id) {
    | (Some(sample), Some(ap_id)) =>
      Many([
        Stop_propagation,
        Prevent_default,
        step_into_sample(~id, ~parent, ~sample, ~ap_id),
      ])
    | _ => Many([Stop_propagation, Prevent_default])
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

/* Tab moves the page's focus alone. This moves the caret along with it, so
   that the probe the keys act on is the one shown as indicated, whose folds
   are the next Tab stops. A press moves the caret itself (view_wrapper), and
   a Cmd-click pins without moving it, so only focus from the keyboard, which
   browsers show as :focus-visible, counts. */
let indicate_on_focus =
    (~indicated: bool, ~indicate: Effect.t(unit), evt): Effect.t(unit) => {
  let by_keyboard =
    Js.Opt.case(
      evt##.currentTarget,
      () => false,
      el =>
        Js.to_bool(
          Js.Unsafe.meth_call(
            el,
            "matches",
            [|Js.Unsafe.inject(Js.string(":focus-visible"))|],
          ),
        ),
    );
  by_keyboard && !indicated ? indicate : Effect.Ignore;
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
      ~editor_active: bool,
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
      && Option.is_none(model.active_renderer)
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
      editor_active,
      indicated,
      p_info: info,
      model,
      first_sample: None,
      whole_sample: None,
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
        Option.is_some(
          Sample.Selection.most_aligned_index(
            ~ap_id,
            dynamics.sample_focus,
            filtered_samples,
          ),
        )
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
      first_sample: DrawerWidth.first_shown(samples),
      whole_sample: whole_sample(~ap_id, dynamics, samples),
    };
    let is_evaluating =
      Option.exists(
        dynamics.sample_focus.pending_focus, ~f=({ probe_id, _ }) =>
        probe_id == id
      );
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

/* A sample as a chip: its text, or a rich view small enough for one. */
let sample_chip =
    (
      ~display: sample_display,
      ~indicated_sample_id: option(int),
      data: offside_data,
      local,
      view_seg: View.seg,
    )
    : (Sample.t => Node.t) =>
  sample_view(
    ~display,
    data.ctx,
    ~indicated_sample_id,
    ~num_total=data.num_total,
    (~text_only, segment) =>
      view_seg(~background=false, ~text_only, Sort.Exp, segment),
    local,
  );

let live_offside_view =
    (
      ~display: sample_display,
      ~include_nav_bar: bool,
      ~drawer_mode_active: bool,
      /* When set (drawer mode, rich renderer active), replaces the sample
       * views entirely — the drawer shows the rich rendering instead. */
      ~rich_content: option(Node.t)=None,
      /* Whether the live sample is drawn by the rich view, not as text. */
      ~rich_live: bool=false,
      /* Content taller than the drawer cap; gates the wrapper's
       * scroll-affordance fade via the drawer-overflow class. */
      ~scrollable: bool=false,
      data: offside_data,
      local,
      view_seg: View.seg,
      ~settings: settings,
    )
    : Node.t => {
  let {
    ctx,
    id,
    num_total,
    num_shown,
    groups,
    is_cursor_aligned,
    empty_status,
  } = data;
  let base_classes =
    ["live-offside", settings.window |> Sample.Window.show_mode]
    @ (Settings.sticky^ ? ["sticky"] : [])
    @ (scrollable ? ["drawer-overflow"] : []);
  Node.div(
    ~attrs=[
      Attr.id(Id.cls(id)),
      Attr.create("data-probe-id", Id.to_string(id)),
      Attr.create(
        "data-cursor-aligned",
        is_cursor_aligned ? "true" : "false",
      ),
      Attr.tabindex(0),
      Attr.on_keydown_js_of_ocaml(
        key_handler(ctx, ~id, ~drawer_mode_active, ~rich_live, local),
      ),
      Attr.on_focus_js_of_ocaml(
        indicate_on_focus(
          ~indicated=ctx.indicated,
          ~indicate=ctx.parent(FocusById(id)),
        ),
      ),
      Attr.classes(
        base_classes @ (drawer_mode_active ? ["drawer-mode"] : []),
      ),
    ],
    switch (empty_status, rich_content) {
    | (Some(status), _) => [empty_status_view(ctx, ~status, local)]
    | (None, Some(content)) => [content]
    | (None, None) =>
      let indicated_sample_id =
        indicated_sample(ctx) |> Option.map(~f=(s: Sample.t) => s.id);
      let sample_view =
        sample_chip(~display, ~indicated_sample_id, data, local, view_seg);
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
        List.is_empty(group_views)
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
      List.hd(samples) |> Option.map(~f=(s: Sample.t) => s.value);
    };
  | _ => None
  };
};

/* A new evaluation makes every value anew, though most come out as they were.
   This gives a probe's samples the values they had if those are equal, so that
   what is kept for a value (TableRenderer) lasts beyond a letter typed. */
module SteadyValues = {
  /* By probe, the values it had, the latest first: two sets, as two cells of
     an exercise may draw one probe, with values of their own. */
  let last: Hashtbl.t(Id.t, list(list((int, Exp.t)))) =
    Hashtbl.create((module Id.Key));
  let steady: PhysMemo.t(Exp.t, Exp.t) = PhysMemo.create();

  let of_samples = (probe: Id.t, samples: list(Sample.t)): list(Sample.t) => {
    let before = Hashtbl.find(last, probe) |> Option.value(~default=[]);
    let samples =
      List.map(samples, ~f=(sample: Sample.t) =>
        {
          ...sample,
          value:
            PhysMemo.find_or_add(steady, sample.value, ~compute=() =>
              before
              |> List.filter_map(~f=values =>
                   List.Assoc.find(values, ~equal=Int.equal, sample.id)
                 )
              |> List.find(
                   ~f=
                     Equality.syntactic_with_annotations.exp(_, sample.value),
                 )
              |> Option.value(~default=sample.value)
            ),
        }
      );
    let values = List.map(samples, ~f=s => (s.id, s.value));
    let same =
      List.equal(((id, value), (other_id, other)) =>
        Int.equal(id, other_id) && phys_equal(value, other)
      );
    let others = List.filter(before, ~f=other => !same(values, other));
    Hashtbl.set(last, ~key=probe, ~data=[values, ...List.take(others, 1)]);
    samples;
  };
};

/* In Many mode with more than one sample, the drawer shows these samples
   side by side. */
let many_samples = (~settings, info: info): option(list(Sample.t)) =>
  switch (settings.window, info.dynamics, info.statics) {
  | (Many, Some(di), Some(statics)) =>
    let ap_id = Sample.Focus.cur_var_ap(statics);
    switch (select_samples(~settings, ~id=info.id, ~ap_id, di)) {
    | [_, _, ..._] as samples =>
      Some(SteadyValues.of_samples(info.id, samples))
    | []
    | [_] => None
    };
  | (Single, _, _)
  | (Many, None, _)
  | (Many, Some(_), None) => None
  };

/* The active rich renderer's rendering of `exp` (by default the indicated
 * sample's value), if that renderer still applies to it. A preview gets the
 * renderer's empty model, and draws no menu, as in a cell that isn't active. */
let rich_content =
    (
      ~settings,
      ~editor_active,
      ~exp=?,
      ~scope="",
      ~max_rows: option(int)=?,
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
        ~max_rows,
        ~editor_active=editor_active && !preview,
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
              Attr.on_click_js_of_ocaml(_ => local(ToggleRenderer(None))),
            ],
            [text("×")],
          ),
        ]
        : []
    )
    @ [content],
  );

let probed_sort = (info: info): Sort.t =>
  switch (info.statics) {
  | Some(statics) => Language.Statics.Info.sort_of(statics)
  | None => Sort.Exp
  };

/* The rich renderer in use (picked, or the automatic pick) and the rows
 * it wants in the drawer, when it applies to the indicated value (in Many
 * mode, the tallest of the samples' views). */
let rich_renderer_rows =
    (model: probe_model, info: info): option((packed_renderer, int)) => {
  let sort = probed_sort(info);
  let rows_of = (r: packed_renderer, rows: option(int)) =>
    rows |> Option.map(~f=n => (r, n));
  switch (model.active_renderer) {
  | Some(pm) =>
    switch (
      find(RichProbe.renderer_id_of_model(pm)),
      many_samples(~settings=Settings.s^, info),
      get_current(~settings=Settings.s^, info),
    ) {
    | (Some(r), Some(samples), _) =>
      let rows = (s: Sample.t) => r.drawer_rows(sort, s.value);
      switch (List.filter_map(~f=rows, samples)) {
      | [] => None
      | rows => Some((r, List.fold(~f=max, ~init=0, rows)))
      };
    | (Some(r), None, Some(exp)) => rows_of(r, r.drawer_rows(sort, exp))
    | (None, _, _)
    | (Some(_), None, None) => None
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

/* The rows of a drawer with rich views in it. Many mode also shows the
   samples that the renderer can't draw, as text, which may be the tallest.
   (Apart from rich_renderer_rows, since tall text doesn't make a small view
   one that lives in the drawer.) */
let rich_drawer_rows = (model: probe_model, info: info): option(int) =>
  rich_renderer_rows(model, info)
  |> Option.map(~f=((r: packed_renderer, rows)) =>
       switch (
         many_samples(~settings=Settings.s^, info),
         info.dynamics,
         info.statics,
       ) {
       | (Some(samples), Some(dynamics), Some(statics)) =>
         let ap_id = Sample.Focus.cur_var_ap(statics);
         let whole = whole_sample(~ap_id, dynamics, samples);
         let rows_of = (s: Sample.t): int =>
           switch (r.drawer_rows(probed_sort(info), s.value)) {
           | Some(n) =>
             whole == Some(s.id) ? n : min(n, DrawerHeight.cap(model))
           | None => DrawerHeight.sample_rows(model, info.utility, ~whole, s)
           };
         List.fold(samples, ~init=1, ~f=(rows, s) => max(rows, rows_of(s)));
       | (Some(_) | None, _, _) => rows
       }
     );

/* Whether the probe's rich view lives in the drawer (see in_drawer) */
let rich_in_drawer = (model: probe_model, info: info): bool =>
  switch (rich_renderer_rows(model, info)) {
  | Some((r, n)) => in_drawer(r, n)
  | None => false
  };

/* Leaving the drawer hides a rich view that only fits there, so drop the
   renderer with it: the menu then offers `View as` again and choosing it
   reopens the drawer (#2519). A drawer-only renderer goes even when it
   doesn't apply to the current value, or it would stay picked with nowhere
   to draw once it does. Views that fit inline stay active and keep
   embedding in the chip. */
let set_drawer_mode =
    (model: probe_model, info: info, drawer_mode: bool): probe_model => {
  let needs_drawer =
    switch (model.active_renderer) {
    | None => false
    | Some(pm) =>
      find(RichProbe.renderer_id_of_model(pm))
      |> Option.exists(~f=(r: packed_renderer) => r.drawer_only)
      || rich_in_drawer(model, info)
    };
  {
    ...model,
    drawer_mode,
    active_renderer:
      !drawer_mode && needs_drawer ? None : model.active_renderer,
  };
};

/* Rows the drawer takes: the rich view's, or the samples', within the cap. */
let drawer_rows = (model: probe_model, info: info): int =>
  switch (rich_drawer_rows(model, info)) {
  | Some(n) => min(DrawerHeight.cap(model), n)
  | None => DrawerHeight.compute(model, info)
  };

/* Gives the drawer a size. One that it has already changes nothing. A drag
   changes the sizes from before it, so back where it began they are the same
   again, to the sample that has no width of its own. */
let set_size =
    (
      model: probe_model,
      ~drag: option(Id.t),
      ~size: probe_model => int,
      ~set: (probe_model, int) => probe_model,
      n: int,
    )
    : probe_model => {
  let before =
    switch (model.drag, drag) {
    | (Some({ id, start }), Some(id')) when Id.equal(id, id') =>
      with_sizes(model, start)
    | (Some(_), Some(_))
    | (Some(_), None)
    | (None, _) => model
    };
  if (n == size(model)) {
    model;
  } else {
    Settings.version := Settings.version^ + 1;
    {
      ...n == size(before) ? before : set(before, n),
      drag:
        Option.map(drag, ~f=id =>
          {
            id,
            start: sizes_of(before),
          }
        ),
    };
  };
};

module DrawerEdge = {
  /* The drawer's bottom edge. Dragging it sets the probe's height cap; the
     fit then opens or folds groups to use the rows. The edge captures the
     pointer and handles its moves itself, so that each render renews the
     handlers and `local` acts on the probe as it is now, not as it was when
     the edge was pressed. */
  /* the drag in progress; a pointerup lost outside the window leaves it here
     until the next move */
  let dragged = ref(None: option((Id.t, DrawerHeight.drag)));

  let view = (~focus: unit => Effect.t(unit), local): Node.t => {
    let edge_and_drawer = (e: Js.t(Dom_html.pointerEvent)) => {
      open OptUtil.Syntax;
      let* edge = Js.Opt.to_option(e##.currentTarget);
      let+ drawer =
        Js.Opt.to_option(edge##closest(Js.string(".below-wrapper")));
      (edge, drawer##getBoundingClientRect);
    };
    let row_height = () => snd(JsUtil.font_metrics_from_specimen());
    let start = (e: Js.t(Dom_html.pointerEvent)) => {
      switch (edge_and_drawer(e)) {
      | None => ()
      | Some((edge, box)) =>
        JsUtil.setPointerCapture(edge, e##.pointerId);
        let height = Js.to_float(box##.bottom) -. Js.to_float(box##.top);
        dragged :=
          Some((
            Id.mk(),
            {
              pressed: Js.to_float(e##.clientY),
              moved: false,
              rows: Float.iround_nearest_exn(height /. row_height()),
            },
          ));
      };
      /* focusing the probe brings the caret here, so caret anchoring
         doesn't scroll the editor while the drawer grows */
      Effect.Many([focus(), Effect.Stop_propagation, Effect.Prevent_default]);
    };
    let move = (e: Js.t(Dom_html.pointerEvent)) => {
      let buttons: int = Js.Unsafe.get(e, "buttons");
      switch (dragged^, edge_and_drawer(e)) {
      | (Some((id, before)), Some((_, box))) when buttons > 0 =>
        let now =
          DrawerHeight.drag_to(
            before,
            ~y=Js.to_float(e##.clientY),
            ~top=Js.to_float(box##.top),
            ~row_height=row_height(),
          );
        dragged := Some((id, now));
        now.rows == before.rows
          ? Effect.Ignore : local(SetDrawerRows(now.rows, Some(id)));
      /* no button held: the pointerup was lost outside the window */
      | (Some(_), _) =>
        dragged := None;
        Effect.Ignore;
      | (None, _) => Effect.Ignore
      };
    };
    /* the browser lets go of the pointer by itself */
    let stop = _ => {
      dragged := None;
      Effect.Ignore;
    };
    div(
      ~attrs=[
        Attr.classes(["drawer-edge"]),
        Attr.title("Drag to resize the drawer"),
        Attr.on_pointerdown_js_of_ocaml(start),
        Attr.on_pointermove_js_of_ocaml(move),
        Attr.on_pointerup_js_of_ocaml(stop),
        Attr.on_pointercancel_js_of_ocaml(stop),
      ],
      [],
    );
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type a = action;

module M: Projector = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = probe_model;
  let init_model: model = init_probe_model;
  /* Fall back to defaults on any sexp parse failure (old serialized models). */
  let model_of_sexp = sexp =>
    try(model_of_sexp(sexp)) {
    | _ => init_model
    };
  [@deriving (show({ with_path: false }), sexp, yojson)]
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
      pointer: Some(FocusEffect.schedule),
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
    | ChangeLength(id, len) =>
      SampleLength.set(id, len);
      Settings.version := Settings.version^ + 1;
      model;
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
    | SetDrawerRows(n, drag) =>
      set_size(
        model,
        ~drag,
        ~size=DrawerHeight.cap,
        ~set=
          (m, n) =>
            {
              ...m,
              drawer_rows: Some(n),
            },
        max(DrawerHeight.min_rows, n),
      )
    | SetSampleWidth(id, w, drag) =>
      set_size(
        model,
        ~drag,
        ~size=DrawerWidth.width(_, Sample(id)),
        ~set=
          (m, w) =>
            {
              ...m,
              sample_widths:
                List.Assoc.add(m.sample_widths, id, w, ~equal=Int.equal),
            },
        max(ValueOutline.min_width, w),
      )
    | SetDrawerWidth(w, drag) =>
      set_size(
        model,
        ~drag,
        ~size=DrawerWidth.width(_, Probe),
        ~set=
          (m, w) =>
            {
              ...m,
              drawer_width: Some(w),
            },
        max(ValueOutline.min_width, w),
      )
    | ResetSettings =>
      Settings.reset_mode();
      SampleLength.reset();
      {
        ...model,
        folds: init_model.folds,
        shown: init_model.shown,
        drawer_rows: init_model.drawer_rows,
        drawer_width: init_model.drawer_width,
        sample_widths: init_model.sample_widths,
        drag: init_model.drag,
      };
    | ToggleRenderer(pm) =>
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
        { info, local, parent, view_seg, model, status, _ }:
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
        ~editor_active=status.editor_active,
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
        | Some(n) => n > DrawerHeight.cap(model)
        | None =>
          DrawerHeight.content_rows(model, info) > DrawerHeight.cap(model)
        }
      );
    /* In drawer mode an active rich renderer replaces the sample view in
     * the drawer itself; inline mode embeds small rich views in the chip. */
    let rich_of = (~exp=?, ~scope=?, ~max_rows=?, ~preview=?, ()) =>
      rich_content(
        ~settings,
        ~editor_active=status.editor_active,
        ~exp?,
        ~scope?,
        ~max_rows?,
        ~preview?,
        model,
        info,
        ~local,
        ~parent,
        ~view_seg=(sort, seg) => view_seg(~bare=true, sort, seg),
        ~sort,
      );
    /* Many mode: every sample side by side, those the renderer can't draw as
       they are without it, folds and all. The indicated sample is live; the
       others are previews, and a click focuses their sample. Also whether the
       live one is a rich view. None when the renderer can draw none of them:
       the drawer is then the one without a renderer.
       A preview is no taller than the drawer, so that a drawer costs as much
       to draw as its samples are many, however long they are; the live view
       is whole, for scrolling, Cmd+F and copying. */
    let rich_samples = (data: offside_data): option((Node.t, bool)) => {
      let samples =
        SteadyValues.of_samples(info.id, List.concat(data.groups));
      let live_id = data.ctx.whole_sample;
      let is_live = (sample: Sample.t) => Some(sample.id) == live_id;
      let rich_view = (sample: Sample.t) =>
        rich_of(
          ~exp=sample.value,
          ~scope=string_of_int(sample.id),
          ~max_rows=?is_live(sample) ? None : Some(DrawerHeight.cap(model)),
          ~preview=!is_live(sample),
          (),
        );
      let chip =
        sample_chip(
          ~display=Block,
          ~indicated_sample_id=live_id,
          data,
          local,
          view_seg,
        );
      let place = (sample: Sample.t, view: option(Node.t)) => {
        let live = is_live(sample);
        div(
          ~attrs=
            [
              Attr.classes(
                ["rich-sample"]
                @ (
                  live
                    ? ["live", "indicated-sample"]
                    : Option.is_some(view) ? ["preview"] : []
                ),
              ),
              /* for SampleAnchor, as on a sample chip */
              Attr.create("data-sample-id", string_of_int(sample.id)),
            ]
            /* a chip has its own handlers, which focus its sample too */
            @ (
              live || Option.is_none(view)
                ? []
                : [
                  Attr.title("Focus this sample"),
                  Attr.on_pointerdown_js_of_ocaml(_ =>
                    data.ctx.parent(
                      SampleFocus(
                        Capture(
                          Sample.capture_of_sample(sample),
                          data.ctx.ap_id,
                        ),
                      ),
                    )
                  ),
                ]
            ),
          [
            switch (view) {
            | Some(node) => node
            | None => chip(sample)
            },
          ],
        );
      };
      let views = List.map(~f=s => (s, rich_view(s)), samples);
      let rich =
        List.filter(~f=((_, view)) => Option.is_some(view), views);
      List.is_empty(rich)
        ? None
        : Some((
            div(
              ~attrs=[Attr.classes(["rich-samples"])],
              List.map(~f=((s, view)) => place(s, view), views),
            ),
            List.exists(~f=((s, _)) => is_live(s), rich),
          ));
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
            | Some(_)
            | None => rich_of() |> Option.map(~f=view => (view, true))
            }
          )
          |> Option.map(~f=((content, live)) =>
               (
                 rich_drawer_view(
                   ~local,
                   ~overflowing=drawer_overflow,
                   /* auto-rich (no explicit renderer) has nothing to close:
                      dismissal would just re-trigger */
                   ~closable=Option.is_some(model.active_renderer),
                   content,
                 ),
                 live,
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
                  ~rich_content=Option.map(~f=fst, rich_drawer),
                  ~rich_live=Option.exists(~f=snd, rich_drawer),
                  ~scrollable=drawer_overflow,
                  data,
                  local,
                  view_seg,
                  ~settings,
                ),
                DrawerEdge.view(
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

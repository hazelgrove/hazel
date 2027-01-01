open Virtual_dom.Vdom;
open Node;
open Util;
open Util.WebUtil;
open Haz3lcore;
open Language;
open Poly;

/* Check if an ID is in user code (present in info_map) */
let is_in_user_code = (~info_map: Statics.Map.t, id: Id.t): bool =>
  Option.is_some(Statics.Map.lookup(id, info_map));

/* Extract function info from an application ID by looking up in statics.
 *
 * Returns (name_opt, body_id_opt) where:
 * - name_opt: Display name for the function (None for unknown)
 * - body_id_opt: ID of the function body/definition for "go to definition"
 *
 * Note: Returns (None, None) for applications inside built-in function implementations
 * (e.g., recursive calls within `map`). These app_ids aren't in info_map because
 * statics only runs on user surface syntax, not internalized built-in code.
 */
let get_fn_info =
    (~info_map: Statics.Map.t, app_id: Id.t)
    : (option(string), option(Id.t)) =>
  switch (Statics.Map.lookup(app_id, info_map)) {
  | Some(InfoExp({ user_term: { term: Ap(_, fn_exp, _), _ }, _ })) =>
    let fn_id = Exp.rep_id(fn_exp);
    switch (fn_exp.term) {
    | Var(name) =>
      /* Look up binding site for the variable.
       * Skip for built-in names: their FixF patterns create context entries
       * with fresh IDs that aren't navigable tiles in the user's zipper. */
      let body_id: option(Id.t) =
        if (Option.is_some(Environment.lookup(Builtins.env_init, name))) {
          None;
        } else {
          Statics.Map.lookup(fn_id, info_map)
          |> Option.bind(~f=Info.get_binding_site);
        };
      (Some(name), body_id);
    | Constructor(name, _) =>
      let body_id =
        Statics.Map.lookup(fn_id, info_map)
        |> Option.bind(~f=Info.get_binding_site);
      (Some(name), body_id);
    | Fun(_) =>
      /* Anonymous function - the fn_exp itself is the body */
      (Some({js|λ|js}), Some(fn_id))
    | BuiltinFun(name) =>
      /* Built-in functions have no user-visible body */
      (Some(name), None)
    | _ => (Some("fn"), None)
    };
  | _ => (None, None)
  };

/* Jump to syntax location */
let jump_to = (~globals: Globals.t, id: Id.t, _) =>
  globals.inject_global(ActiveEditor(Move(Goal(TileId(id)))));

/* Be in the call at this index of the bar */
let move_to = (~globals: Globals.t, ~shown: Shown.t, i: int, _) => {
  let bar = CallStack.ids_of_stack(shown.bar);
  let call = List.drop(bar, List.length(bar) - i - 1);
  globals.inject_global(ActiveEditor(Project(SampleFocus(MoveTo(call)))));
};

/* Remove a pin by toggling it off */
let unpin = (~globals: Globals.t, pinned: list(Id.t), _) =>
  globals.inject_global(
    ActiveEditor(Project(SampleFocus(TogglePin(pinned)))),
  );

/* Walk up the call stack from a given index to find the nearest frame
 * whose app_id is in user code. Used as a fallback for separator clicks
 * when the separator's own app_id comes from built-in internal code. */
let find_nearest_user_app =
    (~info_map: Statics.Map.t, ~call_stack: CallStack.t, ~from_index: int)
    : option(Id.t) => {
  let rec search = (i: int): option(Id.t) =>
    if (i < 0) {
      None;
    } else {
      let frame: CallStack.frame = List.nth_exn(call_stack, i);
      is_in_user_code(~info_map, frame.id) ? Some(frame.id) : search(i - 1);
    };
  search(from_index);
};

/* Get the call-site jump target for a breadcrumb entry.
 * If the app_id is in user code, use it directly.
 * Otherwise, walk up the call stack to find the nearest user-visible
 * call site (e.g., for built-in internal calls). */
let get_call_site_target =
    (~info_map: Statics.Map.t, ~call_stack: CallStack.t, ~index: int)
    : option(Id.t) => {
  let frame: CallStack.frame = List.nth_exn(call_stack, index);
  is_in_user_code(~info_map, frame.id)
    ? Some(frame.id)
    : find_nearest_user_app(~info_map, ~call_stack, ~from_index=index - 1);
};

/* Whether a call-stack name (possibly suffixed with "+") names a builtin. */
let is_builtin_stack_name = (stack_name: option(string)): bool =>
  Option.exists(stack_name, ~f=n =>
    Option.is_some(
      Environment.lookup(
        Builtins.env_init,
        String.chop_suffix_if_exists(n, ~suffix="+"),
      ),
    )
  );

/* Get the definition jump target for a breadcrumb entry.
 * Used for the "body" icon at the end of the bar.
 * Tier 1: body_id from statics. Tier 2: fn_def_id from Closure.
 * Skips built-in names (non-navigable IDs). */
let get_definition_target =
    (
      ~info_map: Statics.Map.t,
      ~app_id: Id.t,
      ~fn_def_id: option(Id.t),
      ~stack_name: option(string),
    )
    : option(Id.t) =>
  if (is_builtin_stack_name(stack_name)) {
    None;
  } else {
    let (_, body_id_opt) = get_fn_info(~info_map, app_id);
    Option.first_some(body_id_opt, fn_def_id);
  };

/* Get the parameter pattern target for a breadcrumb's body icon.
 * Looks up the function literal in info_map and extracts the
 * parameter pattern ID from Fun(pat, _, _, _). */
let get_param_target =
    (
      ~info_map: Statics.Map.t,
      ~app_id: Id.t,
      ~fn_def_id: option(Id.t),
      ~stack_name: option(string),
    )
    : option(Id.t) =>
  if (is_builtin_stack_name(stack_name)) {
    None;
  } else {
    /* First, find the function definition ID */
    let fn_id_opt =
      switch (fn_def_id) {
      | Some(_) => fn_def_id
      | None =>
        let (_, body_id_opt) = get_fn_info(~info_map, app_id);
        body_id_opt;
      };
    switch (fn_id_opt) {
    | None => None
    | Some(fn_id) =>
      switch (Statics.Map.lookup(fn_id, info_map)) {
      | Some(InfoExp({ user_term: { term: Fun(pat, _, _, _), _ }, _ })) =>
        Some(Pat.rep_id(pat))
      | _ => None
      }
    };
  };

/* Windowed breadcrumb display: when the call stack has more entries than
 * fit in the available space, we show entry 0 (outermost call), a sliding
 * window around the focused entry, and ellipsis markers for collapsed ranges.
 * If even that is too wide, keep the focused call alone.
 *
 * The window slides as the user navigates with arrow keys or clicks. */
type visible_item =
  | Entry(int)
  | Ellipsis;

/* Resolve the display name for a call stack frame */
let resolve_display_name =
    (~info_map: Statics.Map.t, frame: CallStack.frame): string =>
  switch (frame.name) {
  | Some(name) => name
  | None =>
    let (name_opt, _) = get_fn_info(~info_map, frame.id);
    Option.value(name_opt, ~default={js|λ|js});
  };

/* Character cost of a separator (❯ + surrounding gaps) */
let separator_chars = 3;

/* Total character cost of a visible item set */
let visible_char_cost =
    (items: list(visible_item), names: array(string)): int =>
  List.sum((module Int), items, ~f=item =>
    switch (item) {
    | Entry(i) => separator_chars + Unicode.length(names[i])
    | Ellipsis => separator_chars + 1 /* ❯ + ⋯ */
    }
  );

/* Fixed character overhead for non-entry elements in the bar:
 * top-level icon (2) + body icon (3) + clear-all button (~12) + padding (3) */
let bar_overhead_chars = 20;

let compute_visible = (~n: int, ~focus: int, ~cap: int): list(visible_item) =>
  if (n <= cap) {
    List.init(n, ~f=i => Entry(i));
  } else {
    let effective_focus = min(n - 1, max(focus, 0));
    if (cap < 3) {
      [Entry(effective_focus)];
    } else if (effective_focus <= cap - 2) {
      /* Case A: Focus near start — right ellipsis only */
      List.init(cap - 1, ~f=i => Entry(i)) @ [Ellipsis];
    } else if (effective_focus >= n - (cap - 2)) {
      /* Case B: Focus near end — entry 0, left ellipsis, tail */
      let window_start = n - (cap - 2);
      [Entry(0), Ellipsis]
      @ List.init(cap - 2, ~f=i => Entry(window_start + i));
    } else if (cap == 3) {
      [
        /* Case C special: cap=3 middle — can only show entry 0 + focus */
        Entry(0),
        Ellipsis,
        Entry(effective_focus),
      ];
    } else {
      /* Case C general: both ellipses, window centered on focus */
      let window_size = cap - 3;
      let half_left = (window_size - 1) / 2;
      let window_start = effective_focus - half_left;
      let window_end = window_start + window_size - 1;
      /* Safety clamps */
      let (window_start, window_end) =
        if (window_start <= 1) {
          (2, 1 + window_size);
        } else if (window_end >= n - 1) {
          (n - 1 - window_size, n - 2);
        } else {
          (window_start, window_end);
        };
      [Entry(0), Ellipsis]
      @ List.init(window_end - window_start + 1, ~f=i =>
          Entry(window_start + i)
        )
      @ [Ellipsis];
    };
  };

/* Try the whole stack, then shorter windows. A partial path needs at
   least three slots for the outer call, an ellipsis and the focus.
   At top level (focus -1) the outer call is the first jump target. */
let fit_calls = (~names, ~focus, ~budget) => {
  let n = Array.length(names);
  let rec fit = cap => {
    let items = compute_visible(~n, ~focus, ~cap);
    if (cap <= 1 || visible_char_cost(items, names) <= budget) {
      items;
    } else {
      fit(cap - 1);
    };
  };
  /* Every item costs at least its separator. Bound the search by the
     pane even for a recursive call stack thousands of frames deep. */
  fit(min(n, max(1, budget / separator_chars)));
};

/* Keyboard handler for navigation */
let key_handler =
    (
      ~globals: Globals.t,
      ~shown: Shown.t,
      ~index: int,
      ~max_index: int,
      ~call_stack: CallStack.t,
      ~info_map: Statics.Map.t,
      evt: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.keyboardEvent),
    ) => {
  open Effect;
  let key = Key.mk(KeyDown, evt);
  let move = new_index =>
    if (new_index == index) {
      Stop_propagation;
    } else {
      /* follow the indicated sample after the render */
      SampleAnchor.capture();
      Many([move_to(~globals, ~shown, new_index, evt), Stop_propagation]);
    };
  switch (key.key) {
  | D("ArrowLeft") =>
    /* Move to shallower level (toward top-level) */
    move(max(shown.bar_from, index - 1))
  | D("ArrowRight") =>
    /* Move to deeper level (toward innermost call) */
    move(min(max_index, index + 1))
  | D("Enter") =>
    FocusEffect.schedule_editor();
    if (index >= 0 && index < List.length(call_stack)) {
      let target = get_call_site_target(~info_map, ~call_stack, ~index);
      switch (target) {
      | Some(target_id) =>
        Many([jump_to(~globals, target_id, evt), Stop_propagation])
      | None => Stop_propagation
      };
    } else {
      Stop_propagation;
    };
  | _ => Ignore
  };
};

/* The measured bar can change width without another editor action.
   Only a rendered stack has a window of calls to fit again. */
let fitted_at = ref(None: option(int));
let needs_reflow = () =>
  Option.exists(fitted_at^, ~f=width => width != JsUtil.focus_bar_width());

/* Main view function */
let view =
    (~globals: Globals.t, ~shown: Shown.t, ~info_map: Statics.Map.t): Node.t => {
  fitted_at := None;
  /* Hide when call stack is empty, unless auto-probe mode keeps bar visible */
  if (List.is_empty(shown.bar)
      && globals.settings.autoprobe_mode == AutoProbe.Off) {
    div(~attrs=[Attr.id("sample-focus-bar"), Attr.class_("hidden")], []);
  } else {
    let index = List.length(shown.here) - 1;
    let call_stack = List.rev(shown.bar);

    let pin_icon =
      switch (shown.focus.pinned) {
      | Some(pinned) => [
          span(
            ~attrs=[
              Attr.class_("pin-icon"),
              Attr.title("Click to unpin"),
              Attr.on_pointerdown_js_of_ocaml(evt =>
                Effect.Many([
                  Effect.Stop_propagation,
                  unpin(~globals, pinned, evt),
                ])
              ),
            ],
            [],
          ),
        ]
      | None => []
      };

    /* Top-level entry (always present when bar is shown)
     * Clicking resets cursor to top level (index -1) */

    /* Pre-compute display names for width calculation and rendering */
    let names =
      Array.of_list(
        List.map(~f=resolve_display_name(~info_map), call_stack),
      );

    /* Compute dynamic capacity based on actual bar width and entry names */
    let bar_width_px = Util.JsUtil.focus_bar_width();
    let available_chars =
      int_of_float(
        float_of_int(bar_width_px) /. globals.live.font_metrics.col_width,
      );
    let budget = available_chars - bar_overhead_chars;

    /* Build a single breadcrumb entry (separator + entry node) for stack index i */
    let build_single_entry = (i: int): list(Node.t) => {
      let frame: CallStack.frame = List.nth_exn(call_stack, i);
      let app_id = frame.id;
      let display_text = names[i];
      let is_unknown =
        switch (frame.name) {
        | Some(_) => false
        | None =>
          let (name_opt, _) = get_fn_info(~info_map, app_id);
          Option.is_none(name_opt);
        };
      let is_focused = i == index;
      let is_ghost = i > index;
      let position_class = i < index ? "above" : i > index ? "below" : "";

      let call_site_target =
        is_in_user_code(~info_map, app_id)
          ? Some(app_id)
          : find_nearest_user_app(~info_map, ~call_stack, ~from_index=i - 1);

      let entry_classes =
        ["breadcrumb-entry"]
        @ (is_focused ? ["focused"] : [])
        @ (is_ghost ? ["ghost"] : [])
        @ (is_unknown ? ["unknown"] : [])
        @ (!String.equal(position_class, "") ? [position_class] : []);

      let on_entry_click = evt => {
        /* clicking focuses the bar; restore editor focus so the caret stays visible */
        FocusEffect.schedule_editor();
        Effect.Many(
          (i >= shown.bar_from ? [move_to(~globals, ~shown, i, evt)] : [])
          @ (
            switch (call_site_target) {
            | Some(target_id) => [jump_to(~globals, target_id, evt)]
            | None => []
            }
          ),
        );
      };

      let entry_tooltip =
        if (is_in_user_code(~info_map, app_id)) {
          "Jump to call site";
        } else {
          switch (call_site_target) {
          | Some(_) => {js|Internal call — jump to enclosing call site|js}
          | None => "Internal call"
          };
        };

      let entry =
        div(
          ~attrs=[
            Attr.classes(entry_classes),
            Attr.title(display_text ++ " — " ++ entry_tooltip),
            Attr.on_pointerdown_js_of_ocaml(on_entry_click),
          ],
          (Option.equal(Int.equal, shown.bar_pin, Some(i)) ? pin_icon : [])
          @ [
            span(
              ~attrs=[Attr.class_("breadcrumb-name")],
              [text(display_text)],
            ),
          ],
        );

      let sep_ghost = i > index + 1;
      let sep_classes =
        ["breadcrumb-separator"]
        @ (sep_ghost ? ["ghost"] : [])
        @ (!String.equal(position_class, "") ? [position_class] : []);
      let sep =
        span(~attrs=[Attr.classes(sep_classes)], [text({js|❯|js})]);

      [sep, entry];
    };

    /* Ellipsis node for collapsed breadcrumb ranges */
    let ellipsis_node = [
      span(
        ~attrs=[Attr.classes(["breadcrumb-separator"])],
        [text({js|❯|js})],
      ),
      span(
        ~attrs=[Attr.classes(["breadcrumb-ellipsis"])],
        [text({js|⋯|js})],
      ),
    ];

    /* Windowed if the stack is too long */
    let visible = fit_calls(~names, ~focus=index, ~budget);
    let entries =
      if (List.is_empty(call_stack)) {
        [
          span(
            ~attrs=[Attr.classes(["breadcrumb-separator"])],
            [text({js|❯|js})],
          ),
        ];
      } else {
        fitted_at := Some(bar_width_px);
        List.concat_map(
          ~f=
            item =>
              switch (item) {
              | Entry(i) => build_single_entry(i)
              | Ellipsis => ellipsis_node
              },
          visible,
        );
      };

    let is_pin_on_entry =
      Option.exists(shown.bar_pin, ~f=i =>
        List.exists(
          visible,
          ~f=
            fun
            | Entry(j) => Int.equal(i, j)
            | Ellipsis => false,
        )
      );

    let max_index = List.length(call_stack) - 1;

    /* Body icon (●) at end of breadcrumbs: jumps to definition of the
     * deepest function in the call stack, also of a call that was clicked where
     * it is called. */
    let body_icon =
      switch (List.last(call_stack)) {
      | Some(last_frame) =>
        let param_target =
          get_param_target(
            ~info_map,
            ~app_id=last_frame.id,
            ~fn_def_id=last_frame.fn_def_id,
            ~stack_name=last_frame.name,
          );
        let def_target =
          switch (param_target) {
          | Some(_) => param_target
          | None =>
            get_definition_target(
              ~info_map,
              ~app_id=last_frame.id,
              ~fn_def_id=last_frame.fn_def_id,
              ~stack_name=last_frame.name,
            )
          };
        switch (def_target) {
        | Some(target_id) =>
          let on_body_click = evt => {
            FocusEffect.schedule_editor();
            jump_to(~globals, target_id, evt);
          };
          let body_sep_ghost = max_index > index;
          let body_sep_classes =
            ["breadcrumb-separator"] @ (body_sep_ghost ? ["ghost"] : []);
          [
            span(
              ~attrs=[Attr.classes(body_sep_classes)],
              [text({js|❯|js})],
            ),
            span(
              ~attrs=[
                Attr.classes(["breadcrumb-body", "ghost"]),
                Attr.title("Jump to function body"),
                Attr.on_pointerdown_js_of_ocaml(on_body_click),
              ],
              [text({js|●|js})],
            ),
          ];
        | None => []
        };
      | None => []
      };

    let clear_all_button =
      span(
        ~attrs=[
          Attr.classes(["clear-all"]),
          Attr.title("Remove all probes"),
          Attr.on_pointerdown_js_of_ocaml(_
            /* also switch auto-probe off, else the auto system repopulates
               the probes we just cleared */
            =>
              Effect.Many([
                globals.inject_global(Set(SetAutoprobe(AutoProbe.Off))),
                globals.inject_global(ActiveEditor(Probe(RemoveAll))),
              ])
            ),
        ],
        [text("Clear all")],
      );

    div(
      ~attrs=[
        Attr.id("sample-focus-bar"),
        Attr.tabindex(0),
        Attr.on_keydown_js_of_ocaml(
          key_handler(
            ~globals,
            ~shown,
            ~index,
            ~max_index,
            ~call_stack,
            ~info_map,
          ),
        ),
      ],
      [
        div(
          ~attrs=[
            Attr.class_("title"),
            Attr.title("Call stack of the focused probe sample"),
          ],
          /* here if the pinned call has no entry: you are in a call of its
             arguments, or the bar is too short */
          (is_pin_on_entry ? [] : pin_icon) @ [text("stack focus")],
        ),
        div(~attrs=[Attr.class_("breadcrumbs")], entries @ body_icon),
        clear_all_button,
      ],
    );
  };
};

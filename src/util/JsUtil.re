open Js_of_ocaml;
open Virtual_dom.Vdom;
open Js_of_ocaml.Url;

let get_elem_by_id = id => {
  let doc = Dom_html.document;
  Js.Opt.get(doc##getElementById(Js.string(id)), () => {assert(false)});
};

let get_elem_by_id_opt = id =>
  switch (get_elem_by_id(id)) {
  | exception _ => None
  | e => Some(e)
  };

/* Projectors take their DOM ids from the syntax, and Exercises draw the same
 * syntax in two cells. So the id of one is looked up in the selected cell,
 * which is the one the user works in. Not for use before the render that
 * follows a click, which may select another cell: see FocusEffect.schedule. */
let get_elem_in_selected_cell = (id: string): option(Js.t(Dom_html.element)) =>
  Dom_html.document##querySelector(
    Js.string(Printf.sprintf(".code-editor.selected [id='%s']", id)),
  )
  |> Js.Opt.to_option;

let get_child_with_class = (element: Js.t(Dom_html.element), className) => {
  let rec loop = (sibling: option(Js.t(Dom_html.element))) =>
    switch (sibling) {
    | None => None
    | Some(s) =>
      if (Js.to_bool(s##.classList##contains(Js.string(className)))) {
        Some(s);
      } else {
        loop(
          Js.Opt.to_option(s##.nextSibling)
          |> Option.map(~f=Js.Unsafe.coerce),
        );
      }
    };
  loop(
    Js.Opt.to_option(element##.firstChild) |> Option.map(~f=Js.Unsafe.coerce),
  );
};

let date_now = () => {
  [%js new Js.date_now];
};

let timestamp = () => Js.to_float(date_now()##valueOf);

let precise_timestamp = () => Js.Unsafe.global##.performance##now()##valueOf;

let print_timestamp = (ts: float): string => {
  let date =
    Js.Unsafe.new_obj(Js.date_fromTimeValue, [|Js.Unsafe.inject(ts)|]);
  let date_str = date##toLocaleString(Js.undefined, Js.undefined);
  date_str;
};

let download_string_file =
    (~filename: string, ~content_type: string, ~contents: string) => {
  let blob = File.blob_from_string(~contentType=content_type, contents);
  let url = Dom_html.window##._URL##createObjectURL(blob);

  let link = Dom_html.createA(Dom_html.document);
  link##.href := url;
  link##setAttribute(Js.string("download"), Js.string(filename));
  link##.onclick := Dom_html.handler(_ => {Js._true});
  link##click;
};

let download_json = (filename, contents): unit =>
  download_string_file(
    ~filename=filename ++ ".json",
    ~content_type="application/json",
    ~contents=contents |> Yojson.Safe.to_string,
  );

let read_file = (file, k) => {
  let reader = [%js new File.fileReader];
  reader##readAsText(file);
  reader##.onload :=
    Dom.handler(_ => {
      let result = reader##.result;
      let option = Js.Opt.to_option(File.CoerceTo.string(result));
      let data = Option.map(~f=Js.to_string, option);
      k(data);
      Js._true;
    });
};

let reset_file_input = (input_id: string): unit => {
  switch (get_elem_by_id_opt(input_id)) {
  | Some(elem) => Js.Unsafe.set(elem, "value", Js.string(""))
  | None => ()
  };
};

let confirm = message => {
  Js.to_bool(Dom_html.window##confirm(Js.string(message)));
};

/* Where keyboard focus rests when nothing more specific holds it: incr_dom
   makes the app root focusable, so page-level key handlers still see keys. */
let focus_page = () =>
  switch (get_elem_by_id_opt("page")) {
  | Some(el) =>
    Js.Unsafe.coerce(el)##focus(
      Js.Unsafe.obj([|("preventScroll", Js.Unsafe.inject(Js._true))|]),
    )
  | None => ()
  };

/* Page text selection vs. presses, in the capture phase (projectors stop
   pointerdown propagation):
   - A press in an editable code editor hands selection over to the editor,
     so drop any page selection (the browser keeps it when the press lands
     on unselectable content).
   - A press that selected text (a drag, a double-click) doesn't also click,
     so selecting a row or section header doesn't jump or toggle.
   - Code views pad lines with U+200B; keep it out of copied text. */
let install_text_selection_guards = (): unit =>
  Js.Unsafe.fun_call(
    Js.Unsafe.pure_js_expr(
      {|(function(){
        var sig = function(s){
          return s.rangeCount ? [s.anchorNode, s.anchorOffset, s.focusNode, s.focusOffset] : [];
        };
        var at_press = [];
        var in_field = function(t){ return t.closest('input, textarea, [contenteditable]'); };
        document.addEventListener('pointerdown', function(e){
          var t = e.target, s = window.getSelection();
          if (t instanceof Element && !in_field(t)
              && t.closest('.code-editor:not(.read-only)') && !s.isCollapsed)
            s.removeAllRanges();
          at_press = sig(s);
        }, true);
        document.addEventListener('click', function(e){
          var t = e.target, s = window.getSelection();
          if (!(t instanceof Element) || in_field(t) || s.isCollapsed
              || !s.containsNode(t, true)) return;
          var now = sig(s);
          if (now.every(function(x, i){ return x === at_press[i]; })) return;
          e.preventDefault();
          e.stopPropagation();
        }, true);
        document.addEventListener('copy', function(e){
          var text = String(window.getSelection());
          if (!e.clipboardData || text.indexOf('\u200b') < 0) return;
          e.clipboardData.setData('text/plain', text.replace(/\u200b/g, ''));
          e.preventDefault();
        }, true);
      })|},
    ),
    [||],
  );

/* The caret is CSS-gated on `.code-editor:focus`, so the .code-editor element
   itself must hold DOM focus. preventScroll: don't fight an in-progress
   jump/scroll. */
let focus_active_editor = () =>
  switch (
    Js.Opt.to_option(
      Dom_html.document##querySelector(Js.string(".code-editor.selected")),
    )
  ) {
  | Some(el) =>
    Js.Unsafe.coerce(el)##focus(
      Js.Unsafe.obj([|("preventScroll", Js.Unsafe.inject(Js._true))|]),
    )
  | None => focus_page()
  };

/* The id carried by whichever code-editor cell is currently the active
   (model-selected) one. Used to move DOM focus to a cell after a sidebar
   jump, so the editor receives keystrokes and the caret (gated on :focus)
   shows there. */
let active_cell_id = "active-code-editor";

/* Focus the active cell without scrolling it into view — scroll is handled
   separately (scroll_cursor_into_view_if_needed), and the browser's default
   focus scroll would fight it. */
let focus_active_cell = (): bool =>
  switch (get_elem_by_id_opt(active_cell_id)) {
  | Some(elem) =>
    let _: unit =
      Js.Unsafe.meth_call(
        elem,
        "focus",
        [|
          Js.Unsafe.obj([|("preventScroll", Js.Unsafe.inject(Js._true))|]),
        |],
      );
    true;
  | None => false
  };

/* Without the async Clipboard API (insecure contexts), copy through a
   throwaway textarea and hand focus back. */
let copy_text = (str: string): unit =>
  Js.Unsafe.fun_call(
    Js.Unsafe.pure_js_expr(
      {|(function(s){
        if (typeof navigator.clipboard !== 'undefined') {
          navigator.clipboard.writeText(s);
          return;
        }
        var prev = document.activeElement;
        var ta = document.createElement('textarea');
        ta.value = s;
        ta.setAttribute('readonly', '');
        ta.style.cssText = 'position:fixed;top:-100px;opacity:0';
        document.body.appendChild(ta);
        ta.focus({preventScroll: true});
        ta.select();
        try { document.execCommand('copy'); } catch (e) {}
        document.body.removeChild(ta);
        if (prev && prev.focus) prev.focus({preventScroll: true});
      })|},
    ),
    [|Js.Unsafe.inject(Js.string(str))|],
  );

let show_copy_toast = (): unit => {
  Js.Opt.iter(
    Dom_html.document##getElementById(Js.string("copy-toast")),
    toast => {
      toast##.classList##add(Js.string("show"));
      ignore(
        Dom_html.window##setTimeout(
          Js.wrap_callback(() => {
            toast##.classList##remove(Js.string("show"))
          }),
          Js.float(2000.0),
        ),
      );
    },
  );
};
/* Clipboard access as Effects. Both directions go through the async
   Clipboard API, because the editor's key handlers run with focus on a
   non-editable div and Firefox refuses to dispatch native copy/paste
   events there.

   Defined with Ui_effect.Define1 — the same mechanism Bonsai builds
   Effect.of_deferred_fun from — so callers compose these like any other
   Effect rather than side-effecting on their own and scheduling the
   result by hand. Both must be dispatched from an event handler: the
   Clipboard API only grants access under a user gesture. */
let has_clipboard_api = (): bool =>
  Js.to_bool(
    Js.Unsafe.fun_call(
      Js.Unsafe.pure_js_expr(
        "(function(){return typeof navigator.clipboard !== 'undefined';})",
      ),
      [||],
    ),
  );

module ClipboardHandler = {
  module Action = {
    type t(_) =
      | Read_text: t(string)
      | Write_text(string): t(unit);
  };
  let handle =
      (type a, action: Action.t(a), ~on_response: a => unit, ~on_exn as _) =>
    switch (action) {
    | Read_text =>
      let cb = Js.wrap_callback(text => on_response(Js.to_string(text)));
      Js.Unsafe.fun_call(
        Js.Unsafe.pure_js_expr(
          "(function(cb){navigator.clipboard.readText().then(cb);})",
        ),
        [|Js.Unsafe.inject(cb)|],
      );
    | Write_text(str) =>
      copy_text(str);
      on_response();
    };
};
module Clipboard = Ui_effect.Define1(ClipboardHandler);

let write_clipboard = (str: string): Effect.t(unit) =>
  Clipboard.inject(Write_text(str));

/* Never completes when the browser has no Clipboard API — there is no
   text to deliver, so there is no Paste to dispatch. */
let read_clipboard = (): Effect.t(string) =>
  has_clipboard_api() ? Clipboard.inject(Read_text) : Effect.never;

/* Maintains an `at-bottom` class on a scroll container from its scroll
 * events. Direct classList mutation, no vdom round-trip; used by the probe
 * drawer's scroll-affordance fade (proj-probe.css). */
let sync_at_bottom_class = (evt: Js.t(Dom_html.event)): unit =>
  switch (Js.Opt.to_option(evt##.currentTarget)) {
  | None => ()
  | Some(el) =>
    /* currentTarget belongs to the event. Read the element itself
       after any scroll that reveals a newly opened group. */
    AfterLayout.schedule(() => {
      /* Tolerance for a sub-pixel scroll position. */
      let at_bottom =
        int_of_float(Js.to_float(el##.scrollTop))
        +
        el##.clientHeight >=
        el##.scrollHeight
        - 2;
      (
        () =>
          if (at_bottom) {
            el##.classList##add(Js.string("at-bottom"));
          } else {
            el##.classList##remove(Js.string("at-bottom"));
          }
      );
    })
  };

let element_to_node = (element: Js.t(Dom_html.element)): Js.t(Dom.node) =>
  Js.Unsafe.coerce(element);

let connected = (el: Js.t(Dom_html.element)): bool =>
  Js.to_bool(Js.Unsafe.get(el, "isConnected"));

let by_class =
    (el: Js.t(Dom_html.element), cls: string)
    : Js.t(Dom.nodeList(Dom_html.element)) =>
  Js.Unsafe.meth_call(
    el,
    "getElementsByClassName",
    [|Js.Unsafe.inject(Js.string(cls))|],
  );

/* The computed `overflow-x` / `overflow-y` of el. */
let computed_overflow = (el: Js.t(Dom_html.element), axis: string): string =>
  Js.Unsafe.get(Dom_html.window##getComputedStyle(el), "overflow" ++ axis)
  |> Js.to_string;

/* The nearest ancestor that overflows vertically and that the user can
 * scroll that way. Overflow alone isn't enough: an `overflow: visible` or
 * `clip` element reports the scrollHeight of what spills out of it, and
 * nobody scrolls an `overflow-y: hidden` one (a cell's code box). */
let rec find_scroll_container_node =
        (node: Js.t(Dom.node)): option(Js.t(Dom_html.element)) =>
  switch (Js.Opt.to_option(node##.parentNode)) {
  | None => None
  | Some(parent_node) =>
    switch (Dom_html.CoerceTo.element(parent_node) |> Js.Opt.to_option) {
    | Some(parent_element) =>
      let scroll_height = parent_element##.scrollHeight;
      let client_height = parent_element##.clientHeight;
      if (scroll_height
          - client_height > 1
          && (
            switch (computed_overflow(parent_element, "Y")) {
            | "auto"
            | "scroll" => true
            | _ => false
            }
          )) {
        Some(parent_element);
      } else {
        find_scroll_container_node(parent_node);
      };
    | None => find_scroll_container_node(parent_node)
    }
  };

let find_scroll_container =
    (element: Js.t(Dom_html.element)): option(Js.t(Dom_html.element)) =>
  find_scroll_container_node(element_to_node(element));

/* Viewport-culling geometry for the active code editor: (scroll_top,
 * client_height), scroll_top measured from the editor's OWN row 0 (feed into
 * VisibleRows.compute) so it's correct however the editor is nested. None if
 * not mounted / no scroll container. Measures the first cell that has not
 * opted out of culling (CodeWithStatics `cull-scope`, CellEditor ~cull). */
let viewports = PhysMemo.create();

let code_viewport_geometry =
    (~scrolled: option(Js.t(Dom_html.element))=?, ())
    : option((float, float)) =>
  switch (
    Js.Opt.to_option(
      Dom_html.document##querySelector(
        Js.string(".code-container.cull-scope"),
      ),
    )
  ) {
  | None => None
  | Some(code) =>
    /* A scroll can arrive in the resize frame. Only the origin is
       reused until the layout pass. Read the scrolling pane's current
       height along with its scroll position for the first paint. */
    let viewport = (pane, top) => (
      Float.max(0., top),
      float_of_int(pane##.clientHeight),
    );
    let last =
      PhysMemo.find_or_add(viewports, code, ~compute=() => ref(None));
    switch (scrolled, last^) {
    | (Some(pane), Some((owner, origin))) when phys_equal(pane, owner) =>
      Some(viewport(pane, Js.to_float(pane##.scrollTop) -. origin))
    | (Some(_), Some(_))
    | (Some(_), None)
    | (None, Some(_))
    | (None, None) =>
      let measured = find_scroll_container(code);
      last := None;
      Option.map(
        measured,
        ~f=container => {
          let pane = AfterLayout.bounds(container);
          let top =
            Js.to_float(pane##.top)
            -. Js.to_float(AfterLayout.bounds(code)##.top);
          last :=
            Some((container, Js.to_float(container##.scrollTop) -. top));
          viewport(container, top);
        },
      );
    };
  };

/* Find the nearest ancestor element with the given class */
let find_ancestor_with_class =
    (el: Js.t(Dom_html.element), class_name: string)
    : option(Js.t(Dom_html.element)) => {
  let class_js = Js.string(class_name);
  let rec loop = (node: Js.t(Dom.node)): option(Js.t(Dom_html.element)) =>
    switch (Js.Opt.to_option(node##.parentNode)) {
    | None => None
    | Some(parent_node) =>
      switch (Dom_html.CoerceTo.element(parent_node) |> Js.Opt.to_option) {
      | None => loop(parent_node)
      | Some(parent_el) =>
        if (Js.to_bool(parent_el##.classList##contains(class_js))) {
          Some(parent_el);
        } else {
          loop(parent_node);
        }
      }
    };
  loop(element_to_node(el));
};

let adjust_scroll = (container: Js.t(Dom_html.element), delta: float) =>
  if (Float.(delta != 0.)) {
    let current = Js.to_float(container##.scrollTop);
    let target = current +. delta;
    container##.scrollTop := Js.float(target);
  };

type reveal =
  | Minimal
  | WithMargin;

/* Give up padding before hiding part of a row. If even the unpadded
   row cannot fit, keep its start in view on every request. */
let reveal_delta =
    (mode, ~viewport as (lo, hi), ~element as (first, last)): float => {
  let size = hi -. lo;
  let spare = size -. (last -. first);
  let margin =
    switch (mode) {
    | Minimal => 0.
    | WithMargin => Float.min(size *. 0.10, Float.max(0., spare /. 2.))
    };
  let before = first -. (lo +. margin);
  let after = last -. (hi -. margin);
  if (Float.(before < 0. || spare < 0.)) {
    before;
  } else if (Float.(after > 0.)) {
    after;
  } else {
    0.;
  };
};

/* A cell's code scrolls sideways in a box of its own (CellEditor.View),
 * with any line numbers stuck to the box's left edge. */
module CodeScroll = {
  let class_name = "code-scroll";

  let containing =
      (el: Js.t(Dom_html.element)): option(Js.t(Dom_html.element)) =>
    find_ancestor_with_class(el, class_name);

  /* The viewport x-range in which the scroller shows code: its box, less
   * the line numbers. */
  let visible_x = (scroller: Js.t(Dom_html.element)): (float, float) => {
    let rect = scroller##getBoundingClientRect;
    let line_numbers =
      scroller##querySelector(
        Js.string(":scope > .code-editor > .line-numbers"),
      )
      |> Js.Opt.to_option;
    let left =
      switch (line_numbers) {
      | Some(line_numbers) =>
        Js.to_float(line_numbers##getBoundingClientRect##.right)
      | None => Js.to_float(rect##.left)
      };
    (left, Js.to_float(rect##.right));
  };

  /* Float arithmetic, as scrollLeft is sub-pixel: see
   * setup_focus_bar_scroll_compensation. */
  let scroll_by = (scroller: Js.t(Dom_html.element), delta: float): unit =>
    if (Float.(delta != 0.)) {
      let current: float = Js.Unsafe.get(scroller, Js.string("scrollLeft"));
      Js.Unsafe.set(scroller, Js.string("scrollLeft"), current +. delta);
    };
};

let scroll_vertically_into_view =
    (container: Js.t(Dom_html.element), el: Js.t(Dom_html.element)) => {
  let edges = (e: Js.t(Dom_html.element)) => {
    let rect = e##getBoundingClientRect;
    (Js.to_float(rect##.top), Js.to_float(rect##.bottom));
  };
  adjust_scroll(
    container,
    reveal_delta(
      WithMargin,
      ~viewport=edges(container),
      ~element=edges(el),
    ),
  );
};

/* Scroll every vertical-scroll ancestor of `el`, not just the nearest: a
 * drawer-mode `.live-offside` sits inside `.below-wrapper` (overflow-y:auto),
 * which would otherwise swallow the scroll and leave #main unmoved. Vertical-
 * only, to avoid the horizontal jumps that motivated dropping scrollIntoView. */
let scroll_vertically_into_view_ancestors =
    (el: Js.t(Dom_html.element)): unit => {
  let rec go = (node: Js.t(Dom.node)): unit =>
    switch (find_scroll_container_node(node)) {
    | None => ()
    | Some(container) =>
      scroll_vertically_into_view(container, el);
      go(element_to_node(container));
    };
  go(element_to_node(el));
};

/* Whether any of the caret shows in its scroll container (the viewport, if
 * it has none) and, sideways, in its code scroller. Read before a
 * re-render, this is what the user sees now, not what the coming layout
 * will show. */
let caret_in_view = (): bool =>
  switch (get_elem_by_id_opt("caret")) {
  | None => false
  | Some(caret) =>
    let rect = caret##getBoundingClientRect;
    let (top, bottom) =
      switch (find_scroll_container(caret)) {
      | Some(container) =>
        let c = container##getBoundingClientRect;
        (Js.to_float(c##.top), Js.to_float(c##.bottom));
      | None => (0., Float.of_int(Dom_html.window##.innerHeight))
      };
    let in_code_scroll =
      switch (CodeScroll.containing(caret)) {
      | Some(scroller) =>
        let (left, right) = CodeScroll.visible_x(scroller);
        Float.(
          Js.to_float(rect##.right) > left
          && Js.to_float(rect##.left) < right
        );
      | None => true
      };
    Float.(
      Js.to_float(rect##.bottom) > top && Js.to_float(rect##.top) < bottom
    )
    && in_code_scroll;
  };

/* During a glide the caret's rect is between rows. DecUtil.position puts
   the destination, in pixels relative to the code container, on the caret
   itself. Its inline position and size are unaffected by the transform. */
let reveal_caret =
    (
      ~row_height,
      mode,
      caret: Js.t(Dom_html.element),
      code: Js.t(Dom_html.element),
    ) => {
  let origin = code##getBoundingClientRect;
  let style = caret##.style;
  let span = (start, offset, size) => {
    let first = Js.to_float(start) +. Js.to_float(Js.parseFloat(offset));
    (first, first +. Js.to_float(Js.parseFloat(size)));
  };
  Option.iter(CodeScroll.containing(caret), ~f=scroller =>
    CodeScroll.scroll_by(
      scroller,
      reveal_delta(
        WithMargin,
        ~viewport=CodeScroll.visible_x(scroller),
        ~element=span(origin##.left, style##.left, style##.width),
      ),
    )
  );
  Option.iter(
    find_scroll_container(caret),
    ~f=container => {
      let bounds = container##getBoundingClientRect;
      let top = Js.to_float(bounds##.top);
      let bottom = Js.to_float(bounds##.bottom);
      let (first, last) = span(origin##.top, style##.top, style##.height);
      let delta =
        reveal_delta(mode, ~viewport=(top, bottom), ~element=(first, last));
      /* The caret shadow scales with the font. Even a shadow taller
         than the one-pixel edge tolerance must not move a visible row. */
      let fits = Float.(row_height <= bottom - top);
      let visible = Float.(first >= top && first + row_height <= bottom);
      switch (mode) {
      | Minimal when visible || fits && Float.(abs(delta) <= 1.) => ()
      | Minimal
      | WithMargin => adjust_scroll(container, delta)
      };
    },
  );
};

/* Resolve the caret in the selected cell after layout. */
let scroll_cursor_into_view_if_needed = (~row_height, mode, ()) => {
  let caret =
    switch (get_elem_in_selected_cell("caret")) {
    | Some(_) as el => el
    | None => get_elem_by_id_opt("caret")
    };
  Option.iter(caret, ~f=caret =>
    Option.iter(
      find_ancestor_with_class(caret, "code-container"),
      ~f=reveal_caret(~row_height, mode, caret),
    )
  );
};

/* main editor container scrollTop (read/write) — tutorial per-slide scroll memory */
let main_scroll_top = (): float =>
  try({
    let main = get_elem_by_id("main");
    Js.to_float(main##.scrollTop);
  }) {
  | Assert_failure(_) => 0.
  };

let set_main_scroll_top = (top: float) =>
  try({
    let main = get_elem_by_id("main");
    main##.scrollTop := Js.float(top);
  }) {
  | Assert_failure(_) => ()
  };

let when_browser_ready = (boot: unit => unit): unit => {
  let gate = Js.Unsafe.get(Js.Unsafe.global, "__hazelWhenReady");
  if (String.equal(Js.to_string(Js.typeof(gate)), "function")) {
    ignore(
      Js.Unsafe.fun_call(
        gate,
        [|Js.Unsafe.inject(Js.wrap_callback(boot))|],
      ),
    );
  } else {
    boot();
  };
};

module Fragment = {
  let get_current = () => {
    let fragment_of_url = (url: Url.url): string =>
      switch (url) {
      | Http({ hu_fragment: str, _ })
      | Https({ hu_fragment: str, _ })
      | File({ fu_fragment: str, _ }) => str
      };
    Url.Current.get() |> Option.map(~f=fragment_of_url);
  };
};

let setPointerCapture = (e: Js.t(Dom_html.element), pointerId: int): unit =>
  Js.Unsafe.meth_call(
    e,
    "setPointerCapture",
    [|Js.Unsafe.inject(pointerId)|],
  );

let releasePointerCapture = (e: Js.t(Dom_html.element), pointerId: int) =>
  Js.Unsafe.meth_call(
    e,
    "releasePointerCapture",
    [|Js.Unsafe.inject(pointerId)|],
  );

let hasPointerCapture = (e: Js.t(Dom_html.element), pointerId: int) =>
  Js.Unsafe.meth_call(
    e,
    "hasPointerCapture",
    [|Js.Unsafe.inject(pointerId)|],
  );

let set_css_custom_property = (name: string, value: string): unit =>
  Js.Unsafe.meth_call(
    Dom_html.document##.documentElement##.style,
    "setProperty",
    [|
      Js.Unsafe.inject(Js.string(name)),
      Js.Unsafe.inject(Js.string(value)),
    |],
  );

let delay = (delay: float, callback: unit => unit) => {
  let _ =
    Js_of_ocaml.Dom_html.window##setTimeout(
      Js.wrap_callback(callback),
      Js.float(delay),
    );
  ();
};

/* Scroll #main by dy to cancel a layout shift. scrollTop lands on whole px
 * and x.5 rounds up, so the remainder carries into the next call; dropping
 * it left code a pixel low under the focus bar and crept the page across
 * drawer round trips. */
let main_scroll_carry = ref(0.);
let scroll_main_by = (dy: float): unit =>
  Js.Opt.iter(
    Dom_html.document##getElementById(Js.string("main")),
    main => {
      let st: float = Js.Unsafe.get(main, Js.string("scrollTop"));
      let target = st +. dy +. main_scroll_carry^;
      Js.Unsafe.set(main, Js.string("scrollTop"), target);
      let landed: float = Js.Unsafe.get(main, Js.string("scrollTop"));
      /* rounding only; a clamp at either scroll end isn't carried */
      main_scroll_carry :=
        Float.(abs(target -. landed) < 1.) ? target -. landed : 0.;
    },
  );

/* Scroll compensation for sample focus bar:
 * When the bar's height changes (appearing/disappearing), adjust #main's
 * scrollTop so visible code doesn't shift. Only compensates when scrolled
 * down (at scroll 0, the shift is unavoidable).
 *
 * Uses float arithmetic throughout: scrollTop is sub-pixel (especially with
 * trackpad scrolling), and OCaml int ops compile to JS `| 0` which truncates
 * the fractional part, causing visible drift on each toggle. */
let bar_width = ref(None);
let focus_bar_width = () => Option.value(bar_width^, ~default=600);
let setup_focus_bar_scroll_compensation = {
  let current = ref(None);
  let height = ref(None);
  let measure = (bar: Js.t(Dom_html.element)) => {
    let rect = AfterLayout.bounds(bar);
    bar_width := Some(int_of_float(Js.to_float(rect##.width)));
    let h = Js.to_float(rect##.height);
    let delta = h -. Option.value(height^, ~default=h);
    height := Some(h);
    if (!Float.equal(delta, 0.) && Float.(main_scroll_top() > 0.)) {
      () => scroll_main_by(delta);
    } else {
      () => ();
    };
  };
  let watcher =
    AfterLayout.watcher(Compensate, els =>
      switch (current^) {
      | Some(bar) when List.mem(els, bar, ~equal=phys_equal) => measure(bar)
      | Some(_)
      | None => (() => ())
      }
    );
  /* A hidden bar can start at 0 by 0, with no initial size report. */
  let baseline =
    AfterLayout.prepare(Compensate, () =>
      switch (current^, height^) {
      | (Some(bar), None) => measure(bar)
      | (Some(_), Some(_))
      | (None, Some(_))
      | (None, None) => (() => ())
      }
    );
  () => {
    let bar = get_elem_by_id_opt("sample-focus-bar");
    if (!Option.equal(phys_equal, bar, current^)) {
      Option.iter(current^, ~f=AfterLayout.unwatch(watcher));
      current := bar;
      bar_width := None;
      height := None;
      Option.iter(
        bar,
        ~f=el => {
          AfterLayout.watch(watcher, el);
          baseline();
        },
      );
    };
  };
};

/* localStorage rather than the IndexedDB store: the color theme has to be
   readable synchronously from an inline <head> script, before the first
   paint, and IndexedDB only opens asynchronously. */
let set_local_storage = (key: string, value: string): unit =>
  try({
    let store =
      Dom_html.window##.localStorage |> Js.Optdef.get(_, () => assert(false));
    store##setItem(Js.string(key), Js.string(value));
  }) {
  | _ => ()
  };

let get_local_storage = (key: string): option(string) =>
  try({
    let store =
      Dom_html.window##.localStorage |> Js.Optdef.get(_, () => assert(false));
    store##getItem(Js.string(key))
    |> (x => Js.Opt.to_option(x) |> Option.map(~f=Js.to_string));
  }) {
  | _ => None
  };

let prompt = (message: string, default: string): option(string) => {
  Js.Opt.to_option(
    Dom_html.window##prompt(Js.string(message), Js.string(default)),
  )
  |> Option.map(~f=Js.to_string);
};

/* Measure actual font metrics from the #font-specimen element.
 * Falls back to 10.0 if the element isn't available. */
let font_metrics_from_specimen = (): (float, float) =>
  switch (get_elem_by_id_opt("font-specimen")) {
  | Some(specimen) =>
    let rect = AfterLayout.bounds(specimen);
    let col_width =
      Float.max(1.0, Js.to_float(rect##.right) -. Js.to_float(rect##.left));
    let row_height =
      Float.max(1.0, Js.to_float(rect##.bottom) -. Js.to_float(rect##.top));
    (col_width, row_height);
  | None => (10.0, 10.0)
  };

let pixel_ratio = () =>
  Js.Unsafe.get(Dom_html.window, "devicePixelRatio") |> Js.float_of_number;

/* Listen for devicePixelRatio changes (triggered by browser zoom).
 * Uses matchMedia to detect when the current DPR no longer matches,
 * then re-registers for the next change. */
let on_dpr_change = (callback: unit => unit): unit => {
  let rec listen = () => {
    let query = sprintf("(resolution: %fdppx)", pixel_ratio());
    let mql =
      Js.Unsafe.meth_call(
        Dom_html.window,
        "matchMedia",
        [|Js.Unsafe.inject(Js.string(query))|],
      );
    let handler =
      Js.wrap_callback((_: Js.t({..})) => {
        callback();
        listen();
      });
    ignore(
      Js.Unsafe.meth_call(
        mql,
        "addEventListener",
        [|
          Js.Unsafe.inject(Js.string("change")),
          Js.Unsafe.inject(handler),
          Js.Unsafe.inject([%js { val once = Js._true }]),
        |],
      ),
    );
  };
  listen();
};

/* Rounding can change at a new zoom without a size report. If layout
   already saw the new resolution, the later media event is redundant.
   Size watchers also run first when both arrive in one pass. */
let watch_font = (specimen, read: AfterLayout.read) => {
  let measured_at = ref(0.);
  let measure = () => {
    measured_at := pixel_ratio();
    read();
  };
  AfterLayout.watch(AfterLayout.watcher(Place, _ => measure()), specimen);
  on_dpr_change(
    AfterLayout.prepare(Place, () =>
      Float.equal(measured_at^, pixel_ratio()) ? () => () : measure()
    ),
  );
};

/* Runs `f` when the window loses focus, after which a key can be released
   unseen. Element blurs don't bubble, so they don't reach this listener. */
let on_window_blur = (f: unit => unit): unit =>
  ignore(
    Dom_html.addEventListener(
      Dom_html.window,
      Dom_html.Event.make("blur"),
      Dom_html.handler(_ => {
        f();
        Js._true;
      }),
      Js._false,
    ),
  );

/* Runs `f` when the page is hidden or unloaded (tab switch, close,
   reload). */
let on_page_leave = (f: unit => unit): unit => {
  let listen = (target, event, run) =>
    ignore(
      Dom_html.addEventListener(
        target,
        Dom_html.Event.make(event),
        Dom_html.handler(_ => {
          run();
          Js._true;
        }),
        Js._false,
      ),
    );
  listen(Dom_html.window, "pagehide", f);
  /* visibilityState is not in js_of_ocaml's Dom_html.document type */
  listen(Dom_html.document, "visibilitychange", () =>
    if (String.equal(
          Js.to_string(Js.Unsafe.get(Dom_html.document, "visibilityState")),
          "hidden",
        )) {
      f();
    }
  );
};

module QueryParams = {
  let get_arguments = (url: Url.url): list((string, string)) =>
    switch (url) {
    | Http({ hu_arguments, _ }) => hu_arguments
    | Https({ hu_arguments, _ }) => hu_arguments
    | File({ fu_arguments, _ }) => fu_arguments
    };

  let set_arguments = (url: Url.url, args: list((string, string))): Url.url =>
    switch (url) {
    | Http(u) =>
      Http({
        ...u,
        hu_arguments: args,
      })
    | Https(u) =>
      Https({
        ...u,
        hu_arguments: args,
      })
    | File(u) =>
      File({
        ...u,
        fu_arguments: args,
      })
    };

  let get_param = (name: string): option(string) => {
    let q_opt =
      Url.Current.get()
      |> Option.map(~f=url =>
           url
           |> get_arguments
           |> List.find(~f=((k, _)) => String.equal(k, name))
         );
    switch (q_opt) {
    | Some(Some((_, v))) => Some(v)
    | _ => None
    };
  };

  let set_param = (name: string, value: option(string)) => {
    Url.Current.get()
    |> Option.iter(~f=url => {
         let others =
           get_arguments(url)
           |> List.filter(~f=((k, _)) => !String.equal(k, name));
         let args =
           switch (value) {
           | Some(value) => [(name, value), ...others]
           | None => others
           };

         let new_url = set_arguments(url, args);
         let href = Url.string_of_url(new_url);

         Dom_html.window##.history##pushState(
           Js.null,
           Js.string(""),
           Js.some(Js.string(href)),
         );
       });
  };

  /* Keep the raw page and fragment, including any escapes and the #. */
  let parts = () => {
    let href = Js.to_string(Dom_html.window##.location##.href);
    let (address, fragment) =
      switch (String.lsplit2(href, ~on='#')) {
      | Some((address, fragment)) => (address, "#" ++ fragment)
      | None => (href, "")
      };
    switch (String.lsplit2(address, ~on='?')) {
    | Some((page, query)) => (page, query, fragment)
    | None => (address, "", fragment)
    };
  };

  /* Re-encoding the query would drop bare flags and rewrite escapes. Decode
     only the keys, just as get_param does. */
  let remove_params = (names: list(string)): unit => {
    let (page, query, fragment) = parts();
    let kept =
      String.split(query, ~on='&')
      |> List.filter(~f=param => {
           let key =
             switch (String.lsplit2(param, ~on='=')) {
             | Some((key, _)) => key
             | None => param
             };
           !List.mem(names, Url.urldecode(key), ~equal=String.equal);
         });
    let href =
      page
      ++ (List.is_empty(kept) ? "" : "?" ++ String.concat(~sep="&", kept))
      ++ fragment;
    /* A sandboxed frame may not change its address. */
    let history = Dom_html.window##.history;
    try(
      history##replaceState(
        history##.state,
        Js.string(""),
        Js.some(Js.string(href)),
      )
    ) {
    | Js_error.Exn(_) => ()
    };
  };
};

/* What has the focus when a probe does. */
let probe_selector = ".live-offside[tabindex]";

let from = (selector: string, evt: Js.t(#Dom_html.event)): bool =>
  Js.Opt.case(
    evt##.target,
    () => false,
    target =>
      Js.Opt.test(Js.Unsafe.coerce(target)##closest(Js.string(selector))),
  );

let from_probe = evt => from(probe_selector, evt);

let probe_id_attr = (el: Js.t(Dom_html.element)): option(Id.t) =>
  el##getAttribute(Js.string("data-probe-id"))
  |> Js.Opt.to_option
  |> Option.bind(~f=s => Id.of_string(Js.to_string(s)));

/* The id of the probe that currently holds DOM focus, if any. */
let focused_probe_id = (): option(Id.t) =>
  /* Tests may run without a document. */
  switch (Js.Optdef.to_option(Js.Unsafe.global##.document)) {
  | None => None
  | Some(document) =>
    open OptUtil.Syntax;
    let* (active: Js.t(Dom_html.element)) =
      Js.Opt.to_option(document##.activeElement);
    let* probe =
      Js.Opt.to_option(active##closest(Js.string(probe_selector)));
    probe_id_attr(probe);
  };

/* A color's text field: what is typed there is in the program only once it is
   entered. */
let color_text_selector = ".cp-text";

/* The same selector is in prebundle.js. */
let text_projector_selector = ".text-projector-input, " ++ color_text_selector;

let from_text_projector = evt => from(text_projector_selector, evt);

/* A dropdown keeps the focus once a slide or a mode is picked from it. */
let from_dropdown = evt => from("select", evt);

let run_in_color_text = (command: string): bool =>
  /* The tests have no document. */
  switch (Js.Optdef.to_option(Js.Unsafe.global##.document)) {
  | None => false
  | Some(document) =>
    let focused =
      Js.Opt.case(
        document##.activeElement,
        () => false,
        el => Js.to_bool(el##matches(Js.string(color_text_selector))),
      );
    if (focused) {
      ignore(document##execCommand(Js.string(command)));
    };
    focused;
  };

/* Navigate between the probe elements of a cell in document order.
   Finds the .live-offside[tabindex] elements in the focused one's editor,
   sorts them by visual position, and focuses the next/previous one.
   When ~skip_unaligned is true, skips probes whose data-cursor-aligned
   attribute is not "true" (i.e. probes with no samples related to
   the current cursor).
   Returns the target probe's Id.t (from data-probe-id attribute)
   and gives it DOM focus. */
let navigate_probes =
    (
      ~skip_unaligned: bool=false,
      direction: [
        | `Up
        | `Down
      ],
    )
    : option(Id.t) => {
  open OptUtil.Syntax;
  let closest = (el: Js.t(Dom_html.element), selector: string) =>
    Js.Opt.to_option(el##closest(Js.string(selector)));
  let* current =
    Js.Opt.to_option(Dom_html.document##.activeElement)
    |> Option.bind(~f=closest(_, probe_selector));
  let* editor = closest(current, ".code-editor");
  let elements = editor##querySelectorAll(Js.string(probe_selector));
  let len = elements##.length;
  /* Collect elements with their bounding rects */
  let items = ref([]);
  for (i in 0 to len - 1) {
    switch (elements##item(i) |> Js.Opt.to_option) {
    | Some(el) =>
      let el = Js.Unsafe.coerce(el);
      let rect = el##getBoundingClientRect;
      items := [(el, rect##.top, rect##.left), ...items^];
    | None => ()
    };
  };
  /* Sort by top, then left */
  let sorted =
    List.sort(
      ~compare=
        ((_, t1, l1), (_, t2, l2)) => {
          let c = Float.compare(t1, t2);
          if (c != 0) {
            c;
          } else {
            Float.compare(l1, l2);
          };
        },
      items^,
    );
  /* Find current index */
  let current_idx = ref(-1);
  List.iteri(
    ~f=
      (i, (el, _, _)) =>
        if (phys_equal(el, Js.Unsafe.coerce(current))) {
          current_idx := i;
        },
    sorted,
  );
  /* Find target, optionally skipping unaligned probes */
  let offset =
    switch (direction) {
    | `Down => 1
    | `Up => (-1)
    };
  let n = List.length(sorted);
  let rec find_target = idx =>
    if (idx < 0 || idx >= n) {
      None;
    } else {
      let (el, _, _) = List.nth_exn(sorted, idx);
      let dominated =
        skip_unaligned
        && {
          let attr =
            el##getAttribute(Js.string("data-cursor-aligned"))
            |> Js.Opt.to_option;
          Option.for_all(attr, ~f=s =>
            !String.equal(Js.to_string(s), "true")
          );
        };
      dominated ? find_target(idx + offset) : Some(el);
    };
  switch (find_target(current_idx^ + offset)) {
  | Some(el) =>
    el##focus(
      Js.Unsafe.obj([|("preventScroll", Js.Unsafe.inject(Js._true))|]),
    );
    scroll_vertically_into_view_ancestors(Js.Unsafe.coerce(el));
    probe_id_attr(Js.Unsafe.coerce(el));
  | None => None
  };
};

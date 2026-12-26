open Virtual_dom.Vdom;
open Js_of_ocaml;
open Util;
open Haz3lcore.EntryEdit;

type element = Js.t(Dom_html.element);
type t = {
  mutable drag: option(element),
  mutable mark: option(element),
  mutable anchor: option(string),
};
let create = () => {
  drag: None,
  mark: None,
  anchor: None,
};
let attr = (el: element, key) =>
  Js.Opt.to_option(el##getAttribute(Js.string(key)))
  |> Option.map(~f=Js.to_string);
let has = (el, key) => Option.is_some(attr(el, key));
let set = (el: element, key, value) =>
  el##setAttribute(Js.string(key), Js.string(value));
let clear = (el: element, key) => el##removeAttribute(Js.string(key));
let id = (el: element) =>
  Id.of_string(
    Js.to_string(el##.id) |> String.chop_prefix_if_exists(~prefix="outline-"),
  );
let row = target =>
  Option.bind(Js.Opt.to_option(target), ~f=t =>
    JsUtil.closest(Js.Unsafe.coerce(t), ".outline-row")
  );
let all = selector => {
  let els = Dom_html.document##querySelectorAll(Js.string(selector));
  List.filter_map(List.init(els##.length, ~f=Fn.id), ~f=i =>
    Js.Opt.to_option(els##item(i))
  );
};
let selected = () => all(".outline-row[aria-selected]");
let reset = () => List.iter(selected(), ~f=r => clear(r, "aria-selected"));
let parent = el => attr(el, "data-parent");
let sibling = (a, b) => Option.equal(String.equal, parent(a), parent(b));
let select = el =>
  if (!has(el, "data-result")) {
    if (has(el, "aria-selected")) {
      clear(el, "aria-selected");
    } else {
      if (!List.for_all(selected(), ~f=sibling(el))) {
        reset();
      };
      set(el, "aria-selected", "true");
    };
    Haz3lcore.FocusEffect.focus_no_scroll(el);
  };
let click = (~jump) =>
  Attr.on_click_js_of_ocaml(evt =>
    switch (Js.Opt.to_option(evt##.currentTarget)) {
    | Some(el)
        when Key.ctrl_held(evt) || Key.meta_held(evt) || Key.shift_held(evt) =>
      Dom.preventDefault(evt);
      select(el);
      Effect.Ignore;
    | _ =>
      reset();
      jump(); /* ordinary click keeps the outline's jump */
    }
  );
let send = (~edit, el, op) => {
  let chosen = has(el, "aria-selected") ? selected() : [el];
  OutlineFollow.after_edit();
  reset();
  edit(List.filter_map(chosen, ~f=id), op);
};

let commands = [
  ("k", "Move up"),
  ("j", "Move down"),
  ("l", "Into module above"),
  ("h", "Move out"),
  ("d", "Duplicate"),
  ("Delete", "Delete"),
  ("x", "Toggle selection"),
];
let command = (~edit, el, key) => {
  let move = (where, other) => Option.map(other, ~f=i => Move(where(i)));
  let nearby = before => {
    /* Scan from the outer edge of the selection even when it has
       gaps. The mounted rows already account for folded subtrees. */
    let rows = all(".outline-row");
    let rows = before ? rows : List.rev(rows);
    let multi = has(el, "aria-selected");
    let rec loop = (prev, rs) =>
      switch (rs) {
      | [] => None
      | [r, ..._] when phys_equal(r, el) || multi && has(r, "aria-selected") => prev
      | [r, ...rest] =>
        loop(
          sibling(el, r) && !has(r, "data-result") ? Some(r) : prev,
          rest,
        )
      };
    loop(None, rows);
  };
  let op =
    switch (key) {
    | "k" => move(i => Before(i), Option.bind(nearby(true), ~f=id))
    | "j" => move(i => After(i), Option.bind(nearby(false), ~f=id))
    | "l" =>
      move(
        i => Into(i),
        Option.bind(nearby(true), ~f=r =>
          has(r, "data-module") ? id(r) : None
        ),
      )
    | "h" =>
      move(i => After(i), Option.bind(parent(el), ~f=p => Id.of_string(p)))
    | "d" => Some(Duplicate)
    | "Delete" => Some(Delete)
    | "x" =>
      select(el);
      None;
    | _ => None /* only keys from commands are dispatched */
    };
  Option.value_map(op, ~default=Effect.Ignore, ~f=op => send(~edit, el, op));
};

let menu_id = "outline-actions";
let popover = (menu: element, method_) =>
  ignore(Js.Unsafe.meth_call(menu, method_, [||]));
let show = (t, el: element) => {
  t.anchor = Some(Js.to_string(el##.id));
  let menu = JsUtil.get_elem_by_id(menu_id);
  let box = el##getBoundingClientRect;
  popover(menu, "showPopover");
  let px = i => Js.string(Int.to_string(max(0, i)) ++ "px");
  menu##.style##.left :=
    px(
      min(
        Int.of_float(Js.to_float(box##.left)) + 12,
        Dom_html.window##.innerWidth - menu##.offsetWidth - 4,
      ),
    );
  menu##.style##.top :=
    px(
      min(
        Int.of_float(Js.to_float(box##.bottom)),
        Dom_html.window##.innerHeight - menu##.offsetHeight - 4,
      ),
    );
  Js.Opt.iter(
    menu##querySelector(Js.string("button")),
    Haz3lcore.FocusEffect.focus_no_scroll,
  );
  Effect.Ignore;
};
let button = (t, i) =>
  Node.button(
    ~attrs=[
      Attr.tabindex(-1),
      Attr.title("Row actions (M)"),
      Attr.create("aria-label", "Row actions"),
      Attr.class_("outline-more"),
      Attr.on_click_js_of_ocaml(evt => {
        Dom_html.stopPropagation(evt);
        show(t, JsUtil.get_elem_by_id(OutlineFollow.row_id(i)));
      }),
    ],
    [Node.text({js|⋯|js})],
  );

let menu = (t, ~edit) =>
  Node.div(
    ~attrs=[
      Attr.id(menu_id),
      Attr.create("popover", "auto"),
      Attr.create("role", "group"),
      Attr.create("aria-label", "Row actions"),
      Attr.on_keydown_js_of_ocaml(evt => {
        Dom_html.stopPropagation(evt);
        Effect.Ignore;
      }),
    ],
    List.map(commands, ~f=((key, title)) =>
      Node.button(
        ~attrs=[
          Attr.on_click(_ => {
            popover(JsUtil.get_elem_by_id(menu_id), "hidePopover");
            Option.value_map(
              Option.bind(t.anchor, ~f=JsUtil.get_elem_by_id_opt),
              ~default=Effect.Ignore,
              ~f=el => {
                Haz3lcore.FocusEffect.focus_no_scroll(el);
                command(~edit, el, key);
              },
            );
          }),
        ],
        [Node.text(title), Node.span([Node.text(String.uppercase(key))])],
      )
    ),
  );

let unmark = t => {
  Option.iter(t.mark, ~f=r => clear(r, "data-drop"));
  t.mark = None;
};
let stop = t => {
  unmark(t);
  t.drag = None;
};
let landing = (t, target, y) => {
  unmark(t);
  switch (t.drag, row(target)) {
  | (Some(from), Some(el)) when !phys_equal(el, from) =>
    let box = el##getBoundingClientRect;
    let f =
      (Js.to_float(y) -. Js.to_float(box##.top))
      /. (Js.to_float(box##.bottom) -. Js.to_float(box##.top));
    Option.map(
      id(el),
      ~f=i => {
        let (mark, place) =
          if (has(el, "data-module") && Float.(f > 0.25 && f < 0.75)) {
            ("into", Into(i));
          } else if (has(el, "data-result") || Float.(f < 0.5)) {
            ("before", Before(i));
          } else {
            ("after", After(i));
          };
        /* For an expanded branch, After is below its children. */
        let marker =
          if (String.equal(mark, "after") && has(el, "aria-expanded")) {
            Option.value(JsUtil.closest(el, "[role=none]"), ~default=el);
          } else {
            el;
          };
        set(marker, "data-drop", mark);
        t.mark = Some(marker);
        (from, place);
      },
    );
  | _ => None /* external drag, same row, or outside the tree */
  };
};
let attrs = (t, ~edit) => [
  Attr.create("aria-multiselectable", "true"),
  Attr.on_keydown_js_of_ocaml(evt => {
    switch (Key.mk(KeyDown, evt), row(evt##.target)) {
    | ({ key: D(key), shift: Up, alt: Up, ctrl: Up, meta: Up, _ }, Some(el))
        when
          !has(el, "data-result")
          && (
            String.equal(key, "m")
            || List.Assoc.mem(commands, key, ~equal=String.equal)
          ) =>
      Dom.preventDefault(evt);
      Dom_html.stopPropagation(evt);
      String.equal(key, "m") ? show(t, el) : command(~edit, el, key);
    | ({ key: D("Escape"), _ }, _) =>
      reset();
      Effect.Ignore;
    | _ => Effect.Ignore /* preserve navigation and page shortcuts */
    }
  }),
  Attr.on_contextmenu_js_of_ocaml(evt =>
    switch (row(evt##.target)) {
    | Some(el) when !has(el, "data-result") =>
      Dom.preventDefault(evt);
      show(t, el);
    | _ => Effect.Ignore /* no actions at a result */
    }
  ),
  Attr.on_dragstart_js_of_ocaml(evt => {
    t.drag = row(evt##.target);
    Js.Opt.iter(evt##.dataTransfer, d =>
      d##setData(Js.string("application/x-hazel-row"), Js.string("move"))
    );
    Effect.Ignore;
  }),
  Attr.on_dragover_js_of_ocaml(evt => {
    if (Option.is_some(landing(t, evt##.target, evt##.clientY))) {
      Dom.preventDefault(evt);
    };
    Effect.Ignore;
  }),
  Attr.on_dragleave_js_of_ocaml(_ => {
    unmark(t);
    Effect.Ignore;
  }),
  Attr.on_dragend_js_of_ocaml(_ => {
    stop(t);
    Effect.Ignore;
  }),
  Attr.on_drop_js_of_ocaml(evt => {
    let at = landing(t, evt##.target, evt##.clientY);
    stop(t);
    Option.value_map(
      at,
      ~default=Effect.Ignore,
      ~f=((from, place)) => {
        Dom.preventDefault(evt);
        Dom_html.stopPropagation(evt);
        send(~edit, from, Move(place));
      },
    );
  }),
];

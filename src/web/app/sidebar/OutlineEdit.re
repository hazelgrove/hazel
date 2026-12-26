open Virtual_dom.Vdom;
open Js_of_ocaml;
open Util;
open Haz3lcore.EntryEdit;

type element = Js.t(Dom_html.element);
module Cmd = OutlineCommand;
type context = {
  root: Haz3lcore.Sort.t,
  program: Haz3lcore.Segment.t,
  paths: Haz3lcore.EntryPath.t,
  entries: Haz3lcore.Outline.t,
};
type handlers = {
  rename: Util.Id.t => Effect.t(unit),
  open_cell: Util.Id.t => Effect.t(unit),
  zoom: Util.Id.t => Effect.t(unit),
  edit: (list(Util.Id.t), Haz3lcore.EntryEdit.op) => Effect.t(unit),
  overrides: list((string, option(string))),
};
type t = {
  mutable context: option(context),
  mutable drag: list(Id.t),
  mutable mark: option(element),
  mutable checked: option((place, Core.result(option(Id.t), string))),
  mutable anchor: option(Id.t),
  mutable menu_row: option(Id.t),
};
let create = () => {
  context: None,
  drag: [],
  mark: None,
  checked: None,
  anchor: None,
  menu_row: None,
};
/* Cached row handlers must consult today's source even when no label
   or diagnostic changed. */
let update = (t, context) => {
  switch (t.context, context) {
  | (Some(old), Some(next))
      when
        phys_equal(old.program, next.program)
        && Haz3lcore.Sort.equal(old.root, next.root) =>
    ()
  | _ => t.checked = None /* new edition, even in the same drop zone */
  };
  t.context = context;
};
let attr = (el: element, key) =>
  Js.Opt.to_option(el##getAttribute(Js.string(key)))
  |> Option.map(~f=Js.to_string);
let has = (el, key) => Option.is_some(attr(el, key));
let set = (el: element, key, value) =>
  el##setAttribute(Js.string(key), Js.string(value));
let clear = (el: element, key) => el##removeAttribute(Js.string(key));
let id = (el: element) => OutlineFollow.id_of_row(Js.to_string(el##.id));
let row = target =>
  Option.bind(Js.Opt.to_option(target), ~f=t =>
    JsUtil.closest(Js.Unsafe.coerce(t), ".outline-row")
  );
module Focus = Haz3lcore.FocusEffect;
let reset = () => Focus.select_page([]);
let selected_ids = () => List.filter_map(Focus.page_selection(), ~f=id);
let mark_selected = ids =>
  Focus.select_page(List.map(ids, ~f=OutlineFollow.row_id));
let block = (ctx, i) => Cmd.block(~entries=ctx.entries, ~paths=ctx.paths, i);
let select = (t, ~range, el) =>
  switch (t.context, id(el)) {
  | (Some(ctx), Some(i)) when !has(el, "data-result") =>
    let ids =
      Cmd.choose(
        ~range,
        ~anchor=t.anchor,
        ~selected=selected_ids(),
        block(ctx, i),
        i,
      );
    mark_selected(ids);
    t.anchor = Some(i);
    Haz3lcore.FocusEffect.focus_no_scroll(el);
  | _ => () /* result or unmounted */
  };
let click = (t, i, ~jump) =>
  Attr.on_click_js_of_ocaml(evt =>
    switch (Js.Opt.to_option(evt##.currentTarget)) {
    | Some(el)
        when Key.ctrl_held(evt) || Key.meta_held(evt) || Key.shift_held(evt) =>
      Dom.preventDefault(evt);
      select(t, ~range=Key.shift_held(evt), el);
      Effect.Ignore;
    | Some(_)
    | None =>
      reset();
      t.anchor = Some(i);
      jump();
    }
  );
let selection = el =>
  has(el, "aria-selected") ? selected_ids() : Option.to_list(id(el));
let send = (t, ~edit, ids, op, target) => {
  OutlineFollow.after_edit(target);
  switch (op) {
  | Move(_) when List.length(ids) > 1 =>
    /* Crossing a module boundary creates new elements. */
    AfterLayout.scroll(() => mark_selected(ids), ())
  | Move(_)
  | Delete
  | Duplicate =>
    /* Let history capture the old selection before clearing it. */
    AfterLayout.scroll(reset, ());
    t.anchor = None;
  };
  edit(ids, op);
};

let check = (t, ids, op) =>
  switch (t.context, ids) {
  | (Some(ctx), [i, ..._]) =>
    Cmd.check(~root=ctx.root, ~program=ctx.program, block(ctx, i), ids, op)
  | (None, _)
  | (_, []) => Error(describe(Missing))
  };
let prepare = (t, ids, cmd) =>
  switch (t.context, ids) {
  | (Some(ctx), [i, ..._]) =>
    switch (Cmd.resolve(block(ctx, i), ids, cmd)) {
    | Ok(Edit(op) as a) =>
      Result.map(check(t, ids, op), ~f=target => (a, target))
    | Ok(a) => Ok((a, None))
    | Error(why) => Error(why)
    }
  | (None, _)
  | (_, []) => Error(describe(Missing))
  };
let key = (h, evt) =>
  switch (Key.mk(KeyDown, evt)) {
  | { key: D(k), shift: Up, alt: Up, ctrl: Up, meta: Up, _ } =>
    Cmd.of_key(~overrides=h.overrides, k)
  | _ => None /* preserve modified shortcuts */
  };

let menu_id = "outline-actions";
let popover = (menu: element, method_) =>
  ignore(Js.Unsafe.meth_call(menu, method_, [||]));
let show = (t, el: element) => {
  t.menu_row = id(el);
  let menu = JsUtil.get_elem_by_id(menu_id);
  let box = el##getBoundingClientRect;
  let ids = selection(el);
  List.iter2_exn(
    JsUtil.query_all("#outline-actions button"), Cmd.commands, ~f=(b, cmd) =>
    switch (prepare(t, ids, cmd)) {
    | Ok(_) =>
      clear(b, "disabled");
      clear(b, "title");
    | Error(why) =>
      set(b, "disabled", "");
      set(b, "title", why);
    }
  );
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
    menu##querySelector(Js.string("button:enabled")),
    Haz3lcore.FocusEffect.focus_no_scroll,
  );
  Effect.Ignore;
};
let button = (t, i) => {
  let (key, title) = Cmd.label(Menu);
  Node.button(
    ~attrs=[
      Attr.tabindex(-1),
      Attr.title(title ++ " (" ++ String.uppercase(key) ++ ")"),
      Attr.create("aria-label", title),
      Attr.class_("outline-more"),
      Attr.on_click_js_of_ocaml(evt => {
        Dom_html.stopPropagation(evt);
        show(t, JsUtil.get_elem_by_id(OutlineFollow.row_id(i)));
      }),
    ],
    [Node.text({js|⋯|js})],
  );
};

let command = (t, h, el, cmd) => {
  let ids = selection(el);
  switch (prepare(t, ids, cmd)) {
  | Ok((Show, _)) => show(t, el)
  | Ok((Select, _)) =>
    select(t, ~range=false, el);
    Effect.Ignore;
  | Ok((RenameAt(i), _)) => h.rename(i)
  | Ok((OpenCell(i), _)) => h.open_cell(i)
  | Ok((ZoomInto(i), _)) => h.zoom(i)
  | Ok((Edit(op), target)) => send(t, ~edit=h.edit, ids, op, target)
  | Error(_) => Effect.Ignore /* Leave the focus and selection alone. */
  };
};
let menu = (t, h) => {
  let run = cmd => {
    popover(JsUtil.get_elem_by_id(menu_id), "hidePopover");
    Option.value_map(
      Option.bind(t.menu_row, ~f=i =>
        JsUtil.get_elem_by_id_opt(OutlineFollow.row_id(i))
      ),
      ~default=Effect.Ignore,
      ~f=el => {
        Haz3lcore.FocusEffect.focus_no_scroll(el);
        command(t, h, el, cmd);
      },
    );
  };
  Node.div(
    ~attrs=[
      Attr.id(menu_id),
      Attr.create("popover", "auto"),
      Attr.create("role", "group"),
      Attr.create("aria-label", snd(Cmd.label(Menu))),
      Attr.on_keydown_js_of_ocaml(evt => {
        Dom_html.stopPropagation(evt);
        switch (key(h, evt)) {
        | Some(cmd) =>
          Dom.preventDefault(evt);
          run(cmd);
        | None => Effect.Ignore
        };
      }),
    ],
    List.map(
      Cmd.commands,
      ~f=cmd => {
        let (key, title) = Cmd.label(~overrides=h.overrides, cmd);
        Node.button(
          ~attrs=[Attr.on_click(_ => run(cmd))],
          [
            Node.text(title),
            Node.span([Node.text(String.uppercase(key))]),
          ],
        );
      },
    ),
  );
};

let unmark = t => {
  Option.iter(t.mark, ~f=r => clear(r, "data-drop"));
  t.mark = None;
};
let stop = t => {
  unmark(t);
  t.drag = [];
  t.checked = None;
};
/* The branch encloses its row and the subtree below it. */
let branch = el =>
  has(el, "aria-expanded")
    ? Option.value(JsUtil.closest(el, "[role=none]"), ~default=el) : el;
let landing = (t, target, y) => {
  unmark(t);
  switch (t.drag, row(target)) {
  | ([_, ..._] as from, Some(el)) =>
    let box = el##getBoundingClientRect;
    let fraction =
      (Js.to_float(y) -. Js.to_float(box##.top))
      /. (Js.to_float(box##.bottom) -. Js.to_float(box##.top));
    Option.bind(
      id(el),
      ~f=i => {
        let (mark, place) =
          Cmd.landing(
            ~module_=has(el, "data-module"),
            ~result=has(el, "data-result"),
            ~fraction,
            i,
          );
        let destination =
          switch (t.checked) {
          | Some((p, result)) when equal_place(p, place) => result
          | None
          | Some(_) =>
            let result = check(t, from, Move(place));
            t.checked = Some((place, result));
            result;
          };
        switch (destination) {
        | Ok(target) =>
          /* For an expanded branch, After is below its children. */
          let marker = String.equal(mark, "after") ? branch(el) : el;
          set(marker, "data-drop", mark);
          t.mark = Some(marker);
          Some((from, place, target));
        | Error(_) => None
        };
      },
    );
  | _ => None /* external drag or outside the tree */
  };
};
let attrs = (t, h) => [
  Attr.create("aria-multiselectable", "true"),
  Attr.on_keydown_js_of_ocaml(evt => {
    switch (key(h, evt), row(evt##.target)) {
    | (Some(cmd), Some(el)) when !has(el, "data-result") =>
      Dom.preventDefault(evt);
      Dom_html.stopPropagation(evt);
      command(t, h, el, cmd);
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
    stop(t);
    Option.iter(
      row(evt##.target),
      ~f=el => {
        Haz3lcore.FocusEffect.focus_no_scroll(el);
        t.drag = selection(el);
      },
    );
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
      ~f=((from, place, target)) => {
        Dom.preventDefault(evt);
        Dom_html.stopPropagation(evt);
        send(t, ~edit=h.edit, from, Move(place), target);
      },
    );
  }),
];

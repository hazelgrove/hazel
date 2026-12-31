open Js_of_ocaml;

/* Document-level listener shared by transient menus (context menu, column
 * menu, sample menu). Each kind of menu is an instance, functorized over a
 * couple of feature flags. Provides:
 *   - capture-phase pointerdown that fires `on_close` when the click lands
 *     outside the open menu's element,
 *   - window blur that fires `on_close`,
 *   - optional capture-phase keydown dispatch to a per-render `handle_key`,
 *     and optionally `on_close` for the keys it doesn't handle,
 *   - optional scrollIntoView on sync while the menu is open.
 *
 * Capture phase is used so a click on a menu item still reaches the item
 * (menu items stop propagation), and so keydown beats the editor's
 * window-level handler.
 *
 * One menu is open at a time on a page, whatever its kind and whoever
 * renders it (each table has a column menu, say). So the page has one state,
 * which names the open menu's owner, by the DOM id of its element. That is how
 * the listener finds the menu: others of its kind may be on the page, hidden
 * (samples have theirs in sticky mode). An owner that opens its menu while
 * another's is open has that one closed; an owner that renders its menu
 * closed leaves another's alone. */

module Effect = Bonsai.Effect;

module type Config = {
  /* When true, attach a capture-phase keydown listener that dispatches to
   * the most-recent `handle_key` supplied to `sync`. */
  let supports_keys: bool;
  /* When true, call `scrollIntoView` on the menu's selected item (falling
   * back to the menu) after every sync where the menu
   * is open. */
  let scroll_into_view: bool;
  /* Dismiss on `#main` scroll — for position:fixed menus (the probe drawer
   * dropdown) that would otherwise lag the content they're anchored to. */
  let close_on_scroll: bool;
  /* When true, a key that `handle_key` has no use for closes the menu, and
   * then does what it does without one. The editor's menu leaves this to the
   * editor, whose actions close it, and whose Cmd+. toggles it. */
  let close_on_other_keys: bool;
};

/* The DOM id of a menu's element. */
type owner = string;
let equal_owner = String.equal;

/* What one `sync` call does, given the owner whose menu is active. */
type transition =
  | Activate
  | Refresh
  | Deactivate
  | Ignore;

let transition =
    (~active: option(owner), ~owner: owner, ~menu_open: bool): transition =>
  switch (menu_open, active) {
  | (true, Some(a)) when equal_owner(a, owner) => Refresh
  | (true, Some(_) | None) => Activate
  | (false, Some(a)) when equal_owner(a, owner) => Deactivate
  | (false, Some(_) | None) => Ignore
  };

/* The listener's state, apart from the DOM, so its life cycle can be tested.
 * `'e` is the effect type. */
module State = {
  type t('e) = {
    /* Whose menu is open, and the closures from its latest render. */
    mutable owner: option(owner),
    /* A thunk, not a prebuilt effect: `local(action)` runs the update
     * eagerly, so defer it to when the menu actually closes. */
    mutable on_close: option(unit => 'e),
    mutable on_key: option(string => option('e)),
    mutable opened_at: float,
    /* Owners whose menu another replaced, until their close effect runs. A
     * render before that still has them open, and must not count as opening
     * them again. */
    mutable replaced: list(owner),
  };

  /* Grace period after open so the same click that opened the menu
   * doesn't immediately close it via the document listener. */
  let grace_ms = 50.0;

  let create = (): t('e) => {
    owner: None,
    on_close: None,
    on_key: None,
    opened_at: 0.0,
    replaced: [],
  };

  let owner = (s: t('e)): option(owner) => s.owner;

  let clear = (s: t('e)): unit => {
    s.owner = None;
    s.on_close = None;
    s.on_key = None;
  };

  /* The effect that closes the menu that is open now, for its owner to
   * give way to another. */
  let replace = (s: t('e)): option(unit => 'e) =>
    switch (s.owner, s.on_close) {
    | (Some(old), Some(on_close)) =>
      s.replaced = [old, ...s.replaced];
      Some(
        () => {
          s.replaced = List.filter(s.replaced, ~f=o => !equal_owner(o, old));
          on_close();
        },
      );
    | (Some(_), None)
    | (None, _) => None
    };

  let sync =
      (
        s: t('e),
        ~now: float,
        ~owner: owner,
        ~menu_open: bool,
        ~on_close: unit => 'e,
        ~handle_key: option(string => option('e)),
      )
      : (transition, option(unit => 'e)) =>
    if (menu_open && List.mem(s.replaced, owner, ~equal=equal_owner)) {
      (Ignore, None);
    } else {
      let t = transition(~active=s.owner, ~owner, ~menu_open);
      let close_other =
        switch (t) {
        | Activate =>
          let close_other = replace(s);
          s.owner = Some(owner);
          s.on_close = Some(on_close);
          s.on_key = handle_key;
          s.opened_at = now;
          close_other;
        | Refresh =>
          /* Still open: refresh closures in case inject changed. */
          s.on_close = Some(on_close);
          s.on_key = handle_key;
          None;
        | Deactivate =>
          clear(s);
          None;
        | Ignore => None
        };
      (t, close_other);
    };

  /* The effect that closes the open menu. The listener lets go at once
   * rather than waiting for the owner to render closed, as the owner may
   * render under another key or not at all; if the menu stays open, its next
   * sync activates it again. A menu that has left the DOM is dropped without
   * its close effect. `menu_in_dom` is a thunk, read only while a menu is
   * open, so idle clicks and keys don't scan the document. */
  let dismiss = (s: t('e), ~menu_in_dom: unit => bool): option('e) =>
    switch (s.on_close) {
    | None => None
    | Some(on_close) =>
      /* asked while the state still names the menu */
      let in_dom = menu_in_dom();
      clear(s);
      in_dom ? Some(on_close()) : None;
    };

  /* As `dismiss`, for an outside click or blur. */
  let close =
      (s: t('e), ~now: unit => float, ~menu_in_dom: unit => bool)
      : option('e) =>
    switch (s.on_close) {
    | None => None
    | Some(_) when Float.(now() -. s.opened_at <= grace_ms) => None
    | Some(_) => dismiss(s, ~menu_in_dom)
    };

  /* A key press: the open menu's effect for it, if it handles the key. A
   * menu that has left the DOM (its owner unmounted while open) is dropped
   * and the key passes through. */
  let key = (s: t('e), ~menu_in_dom: unit => bool, key: string): option('e) =>
    switch (s.on_key) {
    | None => None
    | Some(_) when !menu_in_dom() =>
      clear(s);
      None;
    | Some(handle) => handle(key)
    };
};

module type S = {
  let sync:
    (
      ~owner: owner,
      ~menu_open: bool,
      ~on_close: unit => Effect.t(unit),
      ~handle_key: string => option(Effect.t(unit))=?,
      unit
    ) =>
    unit;
};

/* Whether the element or one around it is as asked. */
let rec within =
        (elem: Js.t(Dom_html.element), ~f: Js.t(Dom_html.element) => bool)
        : bool =>
  f(elem)
  || Js.Opt.to_option(elem##.parentNode)
  |> Option.bind(~f=node =>
       Js.Opt.to_option(Dom_html.CoerceTo.element(node))
     )
  |> Option.exists(~f=within(~f));

/* Keys that do nothing on their own. */
let is_modifier = (key: string): bool =>
  switch (key) {
  | "Shift"
  | "Control"
  | "Alt"
  | "Meta"
  | "CapsLock" => true
  | _ => false
  };

module type Page = {
  let sync:
    (
      ~config: (module Config),
      ~owner: owner,
      ~menu_open: bool,
      ~on_close: unit => Effect.t(unit),
      ~handle_key: option(string => option(Effect.t(unit)))
    ) =>
    transition;
};

/* The state and the listeners of one page. */
module MkPage = () : Page => {
  let state: State.t(Effect.t(unit)) = State.create();
  let listener_attached: ref(bool) = ref(false);
  let scroll_listener_attached: ref(bool) = ref(false);
  let closes_on_scroll: ref(bool) = ref(false);
  let closes_on_other_keys: ref(bool) = ref(false);

  let now = (): float => Js.Unsafe.global##.performance##now();

  let menu_in_dom = (): bool =>
    State.owner(state)
    |> Option.bind(~f=JsUtil.get_elem_in_selected_cell)
    |> Option.is_some;

  let run = (effect: Effect.t(unit)): unit =>
    Effect.Expert.handle(~on_exn=raise, effect);

  let execute_close = () =>
    Option.iter(State.close(state, ~now, ~menu_in_dom), ~f=run);

  let setup = (): unit =>
    if (! listener_attached^) {
      listener_attached := true;
      let doc = Js.Unsafe.coerce(Dom_html.document);
      let capture =
        Js.Unsafe.obj([|("capture", Js.Unsafe.inject(Js._true))|]);

      let click_handler =
        Js.wrap_callback((evt: Js.t(Dom_html.mouseEvent)) => {
          let target =
            Js.Opt.to_option(evt##.target)
            |> Option.map(~f=t => Js.Unsafe.coerce(t));
          /* The open menu is the selected cell's. A press in another cell,
           * which may draw the same menu, ends it, whatever it is on. */
          let in_its_cell =
            Option.exists(
              target,
              ~f=
                within(~f=el =>
                  Js.to_bool(
                    el##.classList##contains(Js.string("code-editor")),
                  )
                  && Js.to_bool(
                       el##.classList##contains(Js.string("selected")),
                     )
                ),
            );
          OpenMenu.press(~in_its_cell);
          /* Clicks inside the menu, or on an element explicitly tagged
           * as a menu trigger (the ⋮ button), are handled by the menu
           * itself — skip the close-on-outside path so the trigger can
           * implement open/close as a toggle. A trigger of another menu
           * closes this one by opening its own (State.sync). */
          let owned_by = (owner: owner): bool =>
            Option.exists(
              target,
              ~f=
                within(~f=el =>
                  String.equal(Js.to_string(el##.id), owner)
                  || Js.to_bool(
                       el##.classList##contains(Js.string("menu-trigger")),
                     )
                ),
            );
          switch (State.owner(state)) {
          | Some(owner) when !(in_its_cell && owned_by(owner)) =>
            execute_close()
          | Some(_)
          | None => ()
          };
        });
      let _ =
        doc##addEventListener(
          Js.string("pointerdown"),
          click_handler,
          capture,
        );

      let key_handler =
        Js.wrap_callback((evt: Js.t(Dom_html.keyboardEvent)) =>
          switch (evt##.key |> Js.Optdef.to_option) {
          | None => ()
          | Some(k) =>
            switch (State.key(state, ~menu_in_dom, Js.to_string(k))) {
            | Some(effect) =>
              Dom.preventDefault(evt);
              Dom_html.stopPropagation(evt);
              run(effect);
            | None =>
              if (closes_on_other_keys^ && !is_modifier(Js.to_string(k))) {
                Option.iter(State.dismiss(state, ~menu_in_dom), ~f=run);
              }
            }
          }
        );
      let _ =
        doc##addEventListener(Js.string("keydown"), key_handler, capture);

      let blur_handler =
        Js.wrap_callback((_: Js.t(Dom_html.event)) => execute_close());
      let win = Js.Unsafe.coerce(Dom_html.window);
      let _ =
        win##addEventListener(Js.string("blur"), blur_handler, Js._false);
      ();
    };

  /* Apart from setup, as `#main` isn't there yet for the first render. */
  let setup_scroll = (): unit =>
    if (! scroll_listener_attached^) {
      switch (JsUtil.get_elem_by_id_opt("main")) {
      | None => ()
      | Some(main) =>
        scroll_listener_attached := true;
        let scroll_handler =
          Js.wrap_callback((_: Js.t(Dom_html.event)) =>
            if (closes_on_scroll^) {
              execute_close();
            }
          );
        /* `wheel`, not `scroll`: wheel fires before the browser scrolls/
         * repaints so the menu closes immediately; `scroll` fires after the
         * paint — the lag we saw here. */
        let main = Js.Unsafe.coerce(main);
        let _ = main##addEventListener(Js.string("wheel"), scroll_handler);
        ();
      };
    };

  let sync =
      (
        ~config as module C: Config,
        ~owner: owner,
        ~menu_open: bool,
        ~on_close: unit => Effect.t(unit),
        ~handle_key: option(string => option(Effect.t(unit))),
      )
      : transition => {
    setup();
    let (transition, close_other) =
      State.sync(
        state,
        ~now=now(),
        ~owner,
        ~menu_open,
        ~on_close,
        ~handle_key=C.supports_keys ? handle_key : None,
      );
    switch (transition) {
    | Activate =>
      closes_on_scroll := C.close_on_scroll;
      closes_on_other_keys := C.close_on_other_keys;
      if (C.close_on_scroll) {
        setup_scroll();
      };
    | Refresh
    | Deactivate
    | Ignore => ()
    };
    /* Once this render, which `sync` is part of, is over */
    Option.iter(
      close_other,
      ~f=close => {
        let _ =
          Dom_html.window##setTimeout(
            Js.wrap_callback(() => run(close())),
            Js.float(0.0),
          );
        ();
      },
    );
    transition;
  };
};

module App = MkPage();

module Make = (P: Page, C: Config) => {
  let scroll_selected_into_view = (owner: owner) => {
    let _ =
      Dom_html.window##setTimeout(
        Js.wrap_callback(() => {
          let menu = JsUtil.get_elem_in_selected_cell(owner);
          let selected =
            Option.bind(menu, ~f=menu =>
              Js.Opt.to_option(
                menu##querySelector(Js.string(".menu-item.selected")),
              )
            );
          let target = Option.first_some(selected, menu);
          switch (target) {
          | None => ()
          | Some(elem) =>
            let opts =
              Js.Unsafe.obj([|
                ("block", Js.Unsafe.inject(Js.string("nearest"))),
              |]);
            let _ =
              Js.Unsafe.meth_call(
                elem,
                "scrollIntoView",
                [|Js.Unsafe.inject(opts)|],
              );
            ();
          };
        }),
        Js.float(0.0),
      );
    ();
  };

  let sync =
      (
        ~owner: owner,
        ~menu_open: bool,
        ~on_close: unit => Effect.t(unit),
        ~handle_key: option(string => option(Effect.t(unit)))=?,
        (),
      )
      : unit =>
    switch (
      P.sync(~config=(module C), ~owner, ~menu_open, ~on_close, ~handle_key)
    ) {
    | Activate
    | Refresh when C.scroll_into_view => scroll_selected_into_view(owner)
    | Activate
    | Refresh
    | Deactivate
    | Ignore => ()
    };
};

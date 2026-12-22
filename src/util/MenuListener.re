open Js_of_ocaml;

/* Document-level listener shared by transient menus (context menu, column
 * menu). Each instance is functorized over its menu-class string and a
 * couple of feature flags. Provides:
 *   - capture-phase pointerdown that fires `on_close` when the click lands
 *     outside any ancestor with `Config.menu_class`,
 *   - window blur that fires `on_close`,
 *   - optional capture-phase keydown dispatch to a per-render `handle_key`,
 *   - optional scrollIntoView on sync while the menu is open.
 *
 * Capture phase is used so a click on a menu item still reaches the item
 * (menu items stop propagation), and so keydown beats the editor's
 * window-level handler.
 *
 * Each instantiation owns its own private state cell — multiple menus can
 * be wired up independently without colliding.
 *
 * One instantiation can serve many renderings of the same kind of menu (a
 * column menu per table on the page). Each passes an `owner`, and only the
 * owner whose menu is open drives the listener: a rendering with its menu
 * closed leaves another owner's open menu alone. */

module Effect = Bonsai.Effect;

module type Config = {
  /* CSS class identifying ancestors of the menu (used to detect
   * "click outside"). */
  let menu_class: string;
  /* When true, attach a capture-phase keydown listener that dispatches to
   * the most-recent `handle_key` supplied to `sync`. */
  let supports_keys: bool;
  /* When true, call `scrollIntoView` on `.{menu_class} .menu-item.selected`
   * (falling back to the menu container) after every sync where the menu
   * is open. */
  let scroll_into_view: bool;
  /* Dismiss on `#main` scroll — for position:fixed menus (the probe drawer
   * dropdown) that would otherwise lag the content they're anchored to. */
  let close_on_scroll: bool;
};

/* What one `sync` call does, given the owner whose menu is active. */
type transition =
  | Activate
  | Refresh
  | Deactivate
  | Ignore;

let transition =
    (~active: option(string), ~owner: string, ~menu_open: bool): transition =>
  switch (menu_open, active) {
  | (true, Some(a)) when String.equal(a, owner) => Refresh
  | (true, Some(_) | None) => Activate
  | (false, Some(a)) when String.equal(a, owner) => Deactivate
  | (false, Some(_) | None) => Ignore
  };

/* The listener's state, apart from the DOM, so its life cycle can be tested.
 * `'e` is the effect type. */
module State = {
  type t('e) = {
    /* Whose menu is open, and the closures from its latest render. */
    mutable owner: option(string),
    /* A thunk, not a prebuilt effect: `local(action)` runs the update
     * eagerly, so defer it to when the menu actually closes. */
    mutable on_close: option(unit => 'e),
    mutable on_key: option(string => option('e)),
    mutable opened_at: float,
  };

  /* Grace period after open so the same click that opened the menu
   * doesn't immediately close it via the document listener. */
  let grace_ms = 50.0;

  let create = (): t('e) => {
    owner: None,
    on_close: None,
    on_key: None,
    opened_at: 0.0,
  };

  let owner = (s: t('e)): option(string) => s.owner;

  let is_open = (s: t('e)): bool => Option.is_some(s.owner);

  let clear = (s: t('e)): unit => {
    s.owner = None;
    s.on_close = None;
    s.on_key = None;
  };

  let sync =
      (
        s: t('e),
        ~now: float,
        ~owner: string,
        ~menu_open: bool,
        ~on_close: unit => 'e,
        ~handle_key: option(string => option('e)),
      )
      : transition => {
    let t = transition(~active=s.owner, ~owner, ~menu_open);
    switch (t) {
    | Activate =>
      s.owner = Some(owner);
      s.on_close = Some(on_close);
      s.on_key = handle_key;
      s.opened_at = now;
    | Refresh =>
      /* Still open: refresh closures in case inject changed. */
      s.on_close = Some(on_close);
      s.on_key = handle_key;
    | Deactivate => clear(s)
    | Ignore => ()
    };
    t;
  };

  /* An outside click or blur: the effect that closes the open menu. The
   * listener lets go at once rather than waiting for the owner to render
   * closed, as the owner may render under another key or not at all; if
   * the menu stays open, its next sync activates it again. A menu that has
   * left the DOM is dropped without its close effect. `now` and
   * `menu_in_dom` are thunks, read only while a menu is open, so idle
   * clicks and keys don't scan the document. */
  let close =
      (s: t('e), ~now: unit => float, ~menu_in_dom: unit => bool)
      : option('e) =>
    switch (s.on_close) {
    | None => None
    | Some(_) when Float.(now() -. s.opened_at <= grace_ms) => None
    | Some(on_close) =>
      clear(s);
      menu_in_dom() ? Some(on_close()) : None;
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
      ~owner: string=?,
      ~menu_open: bool,
      ~on_close: unit => Effect.t(unit),
      ~handle_key: string => option(Effect.t(unit))=?,
      unit
    ) =>
    unit;
};

let has_ancestor_with_class =
    (elem: Js.t(Dom_html.element), class_name: string): bool => {
  let class_js = Js.string(class_name);
  let rec check = (el: Js.t(Dom_html.element)): bool =>
    if (Js.to_bool(el##.classList##contains(class_js))) {
      true;
    } else {
      switch (Js.Opt.to_option(el##.parentNode)) {
      | Some(parent_node) =>
        switch (Dom_html.CoerceTo.element(parent_node) |> Js.Opt.to_option) {
        | Some(parent) => check(parent)
        | None => false
        }
      | None => false
      };
    };
  check(elem);
};

module Make = (C: Config) => {
  let state: State.t(Effect.t(unit)) = State.create();
  let listener_attached: ref(bool) = ref(false);

  let now = (): float => Js.Unsafe.global##.performance##now();

  let menu_in_dom = (): bool =>
    Js.Opt.test(
      Dom_html.document##querySelector(Js.string("." ++ C.menu_class)),
    );

  let execute_close = () =>
    switch (State.close(state, ~now, ~menu_in_dom)) {
    | Some(effect) => Effect.Expert.handle(~on_exn=raise, effect)
    | None => ()
    };

  let scroll_selected_into_view = () => {
    let _ =
      Dom_html.window##setTimeout(
        Js.wrap_callback(() => {
          let selected_sel = "." ++ C.menu_class ++ " .menu-item.selected";
          let container_sel = "." ++ C.menu_class;
          let target =
            switch (
              Js.Opt.to_option(
                Dom_html.document##querySelector(Js.string(selected_sel)),
              )
            ) {
            | Some(_) as found => found
            | None =>
              Js.Opt.to_option(
                Dom_html.document##querySelector(Js.string(container_sel)),
              )
            };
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
          /* Clicks inside the menu, or on an element explicitly tagged
           * as a menu trigger (the ⋮ button), are handled by the menu
           * itself — skip the close-on-outside path so the trigger can
           * implement open/close as a toggle. */
          let owned_by_menu = () =>
            switch (target) {
            | Some(elem) =>
              has_ancestor_with_class(elem, C.menu_class)
              || has_ancestor_with_class(elem, "menu-trigger")
            | None => false
            };
          if (State.is_open(state) && !owned_by_menu()) {
            execute_close();
          };
        });
      let _ =
        doc##addEventListener(
          Js.string("pointerdown"),
          click_handler,
          capture,
        );

      if (C.supports_keys) {
        let key_handler =
          Js.wrap_callback((evt: Js.t(Dom_html.keyboardEvent)) =>
            switch (evt##.key |> Js.Optdef.to_option) {
            | None => ()
            | Some(k) =>
              switch (State.key(state, ~menu_in_dom, Js.to_string(k))) {
              | Some(effect) =>
                Dom.preventDefault(evt);
                Dom_html.stopPropagation(evt);
                Effect.Expert.handle(~on_exn=raise, effect);
              | None => ()
              }
            }
          );
        let _ =
          doc##addEventListener(Js.string("keydown"), key_handler, capture);
        ();
      };

      let blur_handler =
        Js.wrap_callback((_: Js.t(Dom_html.event)) => execute_close());
      let win = Js.Unsafe.coerce(Dom_html.window);
      let _ =
        win##addEventListener(Js.string("blur"), blur_handler, Js._false);

      if (C.close_on_scroll) {
        switch (JsUtil.get_elem_by_id_opt("main")) {
        | None => ()
        | Some(main) =>
          let main_coerced = Js.Unsafe.coerce(main);
          let scroll_handler =
            Js.wrap_callback((_: Js.t(Dom_html.event)) => execute_close());
          /* `wheel`, not `scroll`: wheel fires before the browser scrolls/
           * repaints so the menu closes immediately; `scroll` fires after the
           * paint — the lag we saw here. */
          let _ = main_coerced##addEventListener("wheel", scroll_handler);
          ();
        };
      };
      ();
    };

  let sync =
      (
        ~owner: string="",
        ~menu_open: bool,
        ~on_close: unit => Effect.t(unit),
        ~handle_key: option(string => option(Effect.t(unit)))=?,
        (),
      )
      : unit => {
    setup();
    switch (
      State.sync(
        state,
        ~now=now(),
        ~owner,
        ~menu_open,
        ~on_close,
        ~handle_key,
      )
    ) {
    | Activate
    | Refresh when C.scroll_into_view => scroll_selected_into_view()
    | Activate
    | Refresh
    | Deactivate
    | Ignore => ()
    };
  };
};

/* The open menu of the page's probes: a sample's menu, or the menu of a
 * column in a probe's table.
 *
 * - The page has at most one open, so it is one reference here, and not
 *   something each probe's model says: opening a menu closes the other.
 * - Only its owner, the menu's element, can close or change it. A request is
 *   checked against what is open when it runs, not when it was rendered, so
 *   one that comes late does nothing to a menu opened since.
 * - What moves away from a menu closes it for good. MenuListener sees to that
 *   for a press elsewhere and for a key the menu has no use for (an arrow to
 *   the next sample), and `close_undrawn` for the rest: a menu that a render
 *   leaves out does not come back when its sample does.
 *
 * Exercises may draw one program, and so one probe, in two cells: only the
 * selected cell draws its open menu (`status.editor_active`). What opens a menu
 * selects its cell.
 *
 * The editor's own menu is part of its cell's model. MenuListener keeps it and
 * this one from being open together. */

module Effect = Virtual_dom.Vdom.Effect;

type owner = {
  probe: Id.t,
  /* The DOM id of the menu's element */
  element: string,
};

let equal_owner = (a: owner, b: owner): bool =>
  Id.equal(a.probe, b.probe) && String.equal(a.element, b.element);

/* Capture can change both the live sample and the drawer's scroll range.
 * Only its first displayed layout tells us where the click landed. */
type anchor =
  | Client(float, float)
  | Local(float, float);

type entry = {
  owner,
  state: Menu.state,
  anchor: option(anchor),
};

let current: ref(option(entry)) = ref(None);

let redraw: ref(unit => Effect.t(unit)) = ref(() => Effect.Ignore);

let state = (owner: owner): Menu.t =>
  switch (current^) {
  | Some(e) when equal_owner(e.owner, owner) => Some(e.state)
  | Some(_)
  | None => None
  };

let is_open = (owner: owner): bool => Menu.is_open(state(owner));

let local_anchor = (~origin as (left, top), element) =>
  switch (current^) {
  | Some(e) when String.equal(e.owner.element, element) =>
    switch (e.anchor) {
    | Some(Client(x, y)) =>
      let (dx, dy) = (x -. left, y -. top);
      current :=
        Some({
          ...e,
          anchor: Some(Local(dx, dy)),
        });
      Some((dx, dy));
    | Some(Local(x, y)) => Some((x, y))
    | None => None
    }
  | Some(_)
  | None => None
  };

let of_probe = (probe: Id.t): option((string, Menu.state)) =>
  switch (current^) {
  | Some(e) when Id.equal(e.owner.probe, probe) =>
    Some((e.owner.element, e.state))
  | Some(_)
  | None => None
  };

let set = (~anchor=None, owner: owner, menu: Menu.t): unit =>
  current :=
    Option.map(
      ~f=
        state =>
          {
            owner,
            state,
            anchor,
          },
      menu,
    );

/* The menu that was open when the latest press began, if that was in its cell:
 * in another cell, the same menu is still to be opened. A press outside a menu
 * closes it before the pressed element hears of it, which for a menu's own
 * sample would then open it again. */
let at_press: ref(option(owner)) = ref(None);
let press = (~in_its_cell: bool): unit =>
  at_press := in_its_cell ? Option.map(~f=e => e.owner, current^) : None;

let toggle = (~anchor=?, owner: owner): Effect.t(unit) =>
  Effect.bind(
    Effect.of_sync_fun(
      () => {
        let was_open =
          is_open(owner) || Option.exists(at_press^, ~f=equal_owner(owner));
        at_press := None;
        if (was_open) {
          if (is_open(owner)) {
            current := None;
          };
        } else {
          set(
            ~anchor=Option.map(anchor, ~f=((x, y)) => Client(x, y)),
            owner,
            Menu.opened,
          );
        };
      },
      (),
    ),
    ~f=redraw^,
  );

let update = (owner: owner, action: Menu.action): Effect.t(unit) =>
  Effect.bind(
    Effect.of_sync_fun(
      () => {
        switch (current^) {
        | Some(e) when equal_owner(e.owner, owner) =>
          set(~anchor=e.anchor, owner, Menu.update(action, Some(e.state)));
          true;
        | Some(_)
        | None => false
        }
      },
      (),
    ),
    ~f=mine =>
    mine ? redraw^() : Effect.Ignore
  );

let close = (owner: owner): Effect.t(unit) => update(owner, Close);

let close_undrawn = (): unit =>
  switch (current^) {
  | Some({ owner: { element, _ }, _ })
      when Option.is_none(JsUtil.get_elem_in_selected_cell(element)) =>
    current := None
  | Some(_)
  | None => ()
  };

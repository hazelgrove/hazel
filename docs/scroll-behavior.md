# Scroll Behavior

Last updated 2027-01-01

## The Problem

When an editor action moves the caret, the viewport may need to scroll to
keep the caret visible. But "keep the caret visible" means different things
depending on how the user is interacting:

- **Keyboard actions** move the caret to a place the user can't see yet.
  The viewport should follow the caret, because the caret *is* the user's
  point of attention. This applies equally to plain movement (arrow keys),
  selection (Shift+arrow), and jump commands (go-to-definition, next
  hole) — the caret is moving somewhere and the user needs to see where.

- **Mouse clicks** place the caret where the user is already looking. The
  viewport should stay put. If it jumped to the caret's previous position,
  or to wherever the caret logically ends up after the action, the thing
  the user just clicked on would vanish.

- **Mouse drag selection** is a third case. The user is extending a
  selection by dragging, and may drag past the visible area. The viewport
  needs to scroll to follow, but smoothly and continuously — not by
  jumping to the caret position after each selection-resize action.

Two containers scroll. `#main` scrolls the page up and down. A cell's code
scrolls sideways in a box of its own (`.code-scroll`, `JsUtil.CodeScroll`),
so that a long line doesn't widen the cell; any line numbers stick to the
box's left edge. A derivation's conclusion has no such box. It never holds a
probe sample either, so moving between samples (`SampleAnchor`) only ever
scrolls a code box sideways. When a probe with keyboard focus moves
between its line and a drawer, check its sample again after layout. Leave
it alone if it fits and bring it back if the new box clips it. Undo and
redo can move the focused sample without a focus event. They ask for
this check once, leaving a later manual scroll alone.

Each tutorial slide remembers its own scroll position. On a switch, save
the position of the slide the user saw. The restore takes effect after
layout. A second switch before then skips a slide. That slide keeps its
previous position because it never owned the position on screen.

A probe drawer that opens, closes or changes height moves the code below it.
`RefractorShift` scrolls `#main` so that the caret, or the probe that has the
keyboard, stays where it was on screen. The browser's own scroll anchoring may
already have done so (Chromium and Firefox have it, Safari doesn't), so it
measures the position before the first drawer change and again after layout.
Several renders can precede one paint. Only the net movement counts, even if
a drawer opens and closes again. Switching editors cancels a pending correction.
The page scrolls by the part the browser has left uncompensated. If all the
code still fits where it started, it stays there so that its first line
does not scroll away.

Conflating these cases causes scroll jumps: you scroll away from the
caret, click somewhere visible, and the viewport snaps back. Or you start
a drag selection and the viewport lurches. The solution is to handle
keyboard-driven and mouse-driven scrolling as separate systems.

## Scroll-to-Caret (Keyboard, Editing, and Jump Actions)

When you press an arrow key, type a character, extend a selection with
Shift+Down, or jump to a definition with F12, the caret moves to a
position that may be off-screen. The scroll-to-caret system ensures you
can always see where the caret ended up.

### Actions that trigger scroll-to-caret

The `Updated.scroll` request (set per action in `CodeEditable.Update.update`)
controls this. The key rule is: **`Point(_)` actions — those originating
from mouse position — do not scroll.** Everything else does:

- **Local movement:** Arrow keys, Home/End (`Move(Local/Vertical/...)`).
  The caret moves by one character, token, or line — usually staying
  on-screen, but scroll-to-caret catches it when it crosses a viewport
  boundary.

- **Selection resize:** Shift+arrow, Shift+Home/End
  (`Select(Resize(Local/Vertical/...))`). The leading edge of the
  selection extends, and the viewport follows it. Since keyboard actions
  are discrete (one keypress = one movement), the one-shot scroll after
  each action produces smooth line-at-a-time following.

- **Jump commands:** These can move the caret arbitrarily far:
  - Go-to-definition (`Move(Goal(BindingSiteOfIndicatedVar))`) — F12,
    Cmd+click, or context menu. Jumps to wherever the indicated variable
    is bound, which may be hundreds of lines away.
  - Jump to tile (`Move(Goal(TileId(id)))`) — clicking an error in the
    sidebar, a probe link, or an exercise test result. Jumps to a specific
    syntax node by ID.
  - Next/previous problem (`Move(Goal(NextProblem(Right/Left)))`) — Tab key
    or keyboard shortcuts. Jumps to the nearest problem in the given direction.
  - Moving to a hole, stepping into a probe, and moving to the start or end
    of the program. Extending a selection to either program boundary
    counts as a jump too. Tab completing syntax is an edit.

  - **Go Back** (Alt+Left on Windows and Linux, Control+minus on Mac)
    returns to the caret you left. **Go Forward** (Alt+Right on Windows
    and Linux, Control+Shift+minus on Mac) brings you back to the place
    you left with Back. Ctrl+Left and Ctrl+Right still move by token on PC.

  Following a definition, problem, context, probe or test link, stepping
  into a call, switching slides or opening a new scratchpad counts as a
  jump when the slide, cell or caret changes. A new jump clears Forward.
  A failed lookup, another visit to the current problem, ordinary moves,
  typing, scrolling, and same-mode Undo or Redo leave both lists alone.
  Leaving the open mode—directly or through Undo or Redo—empties both
  lists (`JumpHistory.after_transition`).
  Returning clears the selection and reveals the caret in its cell. Hazel
  follows the piece through edits, tries its nearest surviving neighbour
  if deleted, and skips missing cells and slides. The last 50 stops belong
  to the open mode and disappear on reload.

  Jump commands are the most important case for scroll-to-caret because
  the destination is often completely off-screen. (Note: Cmd+click first
  dispatches `Move(Point(_))` to place the caret at the click site, then
  `Move(Goal(BindingSiteOfIndicatedVar))` to jump. The first action
  doesn't scroll; the second does — so the viewport follows the jump,
  not the click.)

- **Editing actions:** Insert, delete, paste, etc. These move the caret
  as a side effect of editing.

- **Actions that do NOT scroll:** `Move(Point(_))` (mouse click),
  `Select(Resize(Point(_)))` (mouse drag), `Select(All)`, projector
  actions, and probe actions other than step-into.

### How scroll-to-caret works

After rendering, `Main.re` calls `EditorLayout.after_display`. It schedules
`JsUtil.scroll_cursor_into_view_if_needed` when the caret should be brought into view. In the
layout pass, display placement and corrections for drawer and focus bar
movement come first. Before menus and the caret glide measure their
destinations, the scroll request takes these steps.

1. Finds the `#caret` SVG element in the selected cell
2. Scrolls the caret's code box sideways, if it has one, by the least that
   brings the caret within the visible code (the box less its line numbers),
   with a **margin** of up to 10% of that width on each side
3. Finds the nearest ancestor that the user can scroll vertically (walks up
   the DOM looking for an element with `scrollHeight > clientHeight` whose
   `overflow-y` is `auto` or `scroll`)
4. Uses zero vertical margin for typing and local movement. Only
   `Updated.Jump` requests up to 10% of the container height at each end.
5. If the caret is above `container.top + margin`, scrolls up just enough
   to place it at that boundary. If below `container.bottom - margin`,
   scrolls down. Otherwise does nothing.

Where requested, the two margins share the spare space equally, up to
10% each. When the caret itself is larger than the pane, align its start
with the near edge. Moving along the same row in a short window then
leaves the vertical scroll still. Each request runs once.

The caret shadow scales with the font. Local moves and edits leave a fully
visible row in place even when its shadow extends below the pane. For a
row that fits, they also ignore corrections of at most one pixel at the
edge. Larger corrections use the full distance.

**Key files:**
- `CodeEditable.re` — `scroll` in `Updated.return`
- `Main.re` — `scroll_to_caret` ref, `after_display` hook
- `EditorLayout.re` — keeps the requests for the selected cell until layout
- `AfterLayout.re` — places displays, scrolls, then measures and writes the final positions
- `JsUtil.re` — `find_scroll_container`, `adjust_scroll`, `reveal_delta`

The maximum margin on each axis lives in `JsUtil.reveal_delta`.

## Edge-Scrolling (Mouse Drag)

During drag-select, we need a different kind of viewport following:
continuous, speed-proportional scrolling driven by pointer position. The
`EdgeScroll` module handles this.

### Why not scroll-to-caret for drag?

Scroll-to-caret fires once per action and scrolls the minimum amount to
show the caret. During a drag, `Select(Resize(Point(...)))` actions fire
on every mousemove — dozens per second — each jumping the viewport to the
caret. The result is jerky and fights with the user's mouse movement.
Worse, when the user holds the mouse stationary at the screen edge, no
mousemove fires, so nothing scrolls at all.

Edge-scrolling solves both problems: a steady timer scrolls at a
predictable speed, and it keeps running even when the mouse isn't moving.

### How it works

When the pointer is near the top or bottom edge of the `#main` container,
or the left or right edge of the code box the drag is in (or past it
entirely), `EdgeScroll` starts a `setInterval` timer. Each tick:

1. Scrolls each container by a delta proportional to how close the pointer
   is to its edge (zero at the inner boundary of the edge zone, maximum
   at the container edge, maximum when past it entirely), and zero once the
   container has no further to scroll that way
2. Invokes an `on_scroll` callback that recomputes the grid position for
   the pointer's pixel coordinates — the new scroll offset changes the
   result of `getBoundingClientRect`, so the same pixel position maps to
   a different line after scrolling — and dispatches a selection update
   via `Bonsai.Effect.Expert.handle`

### Lifecycle

- **Starts** when `drag_select` detects the pointer in the edge zone
  during an active drag
- **Stops** on pointer-up or stuck-state recovery
- **Pauses** when the pointer moves back to the center, or when neither
  container can scroll further (timer cleared; the next pointer move in an
  edge zone restarts it)

**Key files:**
- `EdgeScroll.re` — timer, delta computation, tick, parameters
- `CodeEditable.re` — `drag_select` (calls `EdgeScroll.update`),
  `toggle_button` (calls `EdgeScroll.stop`)

**Tuning** (top of `EdgeScroll.re`):
- `margin_px` — width of the activation zone inside the container edge
- `max_speed_px` — pixels scrolled per tick at maximum
- `interval_ms` — tick interval (lower = smoother but more CPU per drag)

## Pointer Capture and Button Tracking

Drag-select needs to work even when the pointer leaves the editor element
or browser window — for example, flinging the mouse to the screen edge to
trigger edge-scrolling. `setPointerCapture` on the `.code-container`
element ensures pointer events keep flowing to the editor during a drag.

The `buttons` bitmask on `Pointer.Event.t` provides real-time button state
from the DOM, used to guard `drag_select` and to detect stuck state: if
`buttons` says no left button but `MouseState` thinks the button is down
(e.g., a missed pointerup from alt-tab), both `MouseState` and
`EdgeScroll` are reset.

**Key files:**
- `Pointer.re` — `Event.t`, `MkState` (multi-click detection)
- `CodeEditable.re` — `PointerCapture`, `move_or_select`, `drag_select`

## Caret Animation

`Action.should_animate` controls whether the caret animates (smooth
transition) or teleports on each action. Most actions animate. This is
independent of scrolling — animation moves the caret SVG element within
the code layout, while scrolling moves the viewport container.

**Key files:**
- `Action.re` — `should_animate`
- `CodeEditable.re` — `Animation.request` in `Update.update`

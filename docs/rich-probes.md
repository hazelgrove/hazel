# Rich Probes

Rich probes let a probe sample render its value as a domain-specific
interactive view (table, card hand, calculator, …) instead of the default
abbreviated syntax. The system is a thin plug-in layer on top of
`ProbeProj`: each renderer is a module that knows how to recognize a
shape of value, hold per-instance UI state, and render itself; the
projector handles placement (sample chip or drawer), menu integration,
focus, and the elaboration ↔ syntax bridge.

This doc covers what the moving parts are, how to add a new renderer,
and where to look when something doesn't render.

## Where the code lives

| File | Purpose |
| ---- | ------- |
| `src/haz3lcore/projectors/implementations/RichProbe.re` | Module signature `RichProbe`, existential pack types, `pack_renderer` |
| `src/haz3lcore/projectors/implementations/RichProbeRegistry.re` | Registry list + sexp/yojson dispatch for `packed_model` / `packed_action` |
| `src/haz3lcore/projectors/implementations/TableRenderer.re` | Reference implementation (the gradebook-style table view) |
| `src/haz3lcore/projectors/implementations/TableRenderer.rei` | Mandatory interface file (see "Why a `.rei`" below) |
| `src/haz3lcore/projectors/implementations/ProbeProj.re` | Probe projector — owns `active_renderer`, drives `ToggleRenderer` / `RendererAction`, places the view in the sample chip or the drawer, and renders the sample-context-menu entries |

## Showing a value in a fixed number of columns

Use `ProbeUtil.abbreviated_seg_of(utility, columns, value)` for the default
inline display or a cell. It returns the segment to draw and its width in
Unicode columns. Use the same utility for measuring and drawing so the
implicit quantifier setting agrees.

`src/haz3lcore/pretty/Abbreviate.re` chooses which parts to keep. It asks
the inline printer to render candidates in context. For example, replacing
an argument with a hole can also change the space before it. This is why
adding child widths cannot tell you whether the result fits. For a table,
`TableCore.column_widths` takes the maximum of the measured widths in each
column and skips further measurements once a column reaches its limit.

## The `RichProbe` module signature

The full, authoritative signature is in `RichProbe.re` — read it
there. The fields and what each is for:

- **`type value`** — your parsed representation of the probed value
  (e.g., `(headers, rows)` for TableRenderer). The result of `parse`.
- **`type model`** — your per-instance UI state. Should be small and
  serializable; don't store derived data you can recompute from `value`
  at render time.
- **`type action`** — events that mutate `model` (and optionally
  rewrite the surrounding syntax).
- **`parse: (Sort.t, Exp.t) => option(value)`** — the only place that
  defines what shapes your renderer handles. If it returns `Some(_)`,
  the renderer's "View as …" entry appears in the sample context menu
  and `init` / `render` get called. Returning `None` is the standard
  way to opt out for unsupported expressions.
- **`init: value => model`** — fresh state for a newly opened view.
- **`update: (model, action) => model`** — pure state transition. If
  an action wants to *also* rewrite the surrounding syntax, dispatch
  `parent(SetSyntax(seg))` from a UI handler; don't try to thread that
  through `update`.
- **`drawer_rows: value => int`** — the view's height in editor rows. At
  most `ProbeProj.inline_rows_cap` rows are drawn in the sample chip;
  taller views live in the drawer, which reserves this many lines.
- **`drawer_only: bool`** — draw only in the drawer, at any height. Set it
  when the view has controls: content in a sample chip is inert.
- **`badge`** — a small icon `Node.t` (typically an inline SVG) shown
  next to the "View as <id>" entry in the sample context menu.
- **`render`** — your view. The named parameters give you everything
  you need: `scope` (put it in any DOM id you mint: in Many mode the
  drawer draws one view per sample), `info` (carries `info.elaborated` and a `utility` record
  with `term_to_seg` / `seg_to_term` / `lift_syntax` / `seg_to_string`),
  `view_seg` (renders embedded segments without recursive projector
  handling — use for cell contents, sub-expressions, etc.), `local`
  (dispatches your `action`), `parent` (dispatches into the surrounding
  editor — most commonly `SetSyntax`), `max_rows`
  (for a preview, see "What Many mode draws" below; a small view ignores it).

`TableRenderer.re` is the reference implementation; copy its skeleton
when starting a new renderer.

## How a renderer plugs in

`ProbeProj` doesn't import concrete renderers — it goes through the
registry. The flow:

1. **Discovery.** When the sample context menu opens, `ProbeProj`
   iterates `RichProbeRegistry.renderers`, calls `can_handle` on each
   (which under the hood calls `parse`), and renders a "View as <id>"
   entry for every match.
2. **Open.** Clicking the entry dispatches `ToggleRenderer` with a fresh
   packed model from `init_model`. `ProbeProj` stores it in
   `probe_model.active_renderer`, and opens the drawer if the view lives
   there (`ProbeProj.in_drawer`). Clicking the entry of the open renderer
   again closes it.
3. **Render.** Each draw, `ProbeProj` finds the renderer by id and calls
   `render_model`: in `value_view` for a view that fits the sample chip,
   or in `rich_content` for the drawer, which adds a close-X
   (`rich_drawer_view`). In Many mode the drawer shows each sample's view
   side by side, or its text where `parse` returns `None`; only the focused
   view gets the stored model.
4. **Inner actions.** Your `~local` callback delivers your renderer's
   `action`; `ProbeProj` wraps it in `RendererAction` and dispatches
   `update_model`, which casts back to your concrete types via the
   registry's `Type.Id.t` witness.
5. **Close.** The close-X dispatches `ToggleRenderer(None)`, as "Hide <id>"
   in the sample context menu does. Closing the drawer (∨, Escape, Cmd+↑)
   also drops a view that lives only there (`set_drawer_mode`).

## What Many mode draws

The focused sample's view is always whole. The views beside it, up to 29, are
previews: `ProbeProj` passes `render` a `~max_rows`, the height of the drawer,
and a view with more rows than that shows the first ones and says how many it
leaves out ("+85 rows"). So a long table costs what a short one does, except
where the focus is. A preview doesn't scroll: it stays in place while the
focused view does. It must be as wide as the whole view, or the drawer would
jump when the focus moves; `TableCore.table_preview` gets the widths from
`column_widths`. Elsewhere `~max_rows` is `None`: draw it all.

## Existential packs and `Type.Id.t`

`packed_model` / `packed_action` are existential records carrying a
string renderer id, a `Type.Id.t` witness allocated by `pack_renderer`,
and the value itself. `pack_renderer` captures the witness in closures
and exposes `update_model` / `render_model` that recover the concrete
types via `Type.Id.provably_equal` — no `Obj.magic`. Mismatches
(e.g., an action from a different renderer reaching your
`update_model`) become no-ops rather than crashes.

Type.Id witnesses aren't serializable, so after a reload the registry
substitutes the renderer's currently-registered witness when decoding.
That means **the string id is what's durable** — don't rename a
renderer id in `RichProbeRegistry.renderers` without thinking about
existing saved state.

## Adding a new renderer

1. **Implement the module.** Create `MyRenderer.re` + `MyRenderer.rei`
   alongside `TableRenderer.re/.rei` and follow that file's skeleton:
   define `value` / `model` / `action` types with `[@deriving (sexp,
   yojson, show)]`, then `parse` / `init` / `update` / `badge` /
   `render`. The `.rei` exposes the abstract types and `include
   RichProbe.RichProbe with type model = ... and type action = ... and
   type value = ...;`.
2. **Register it.** Add one line to `RichProbeRegistry.renderers`:
   `pack_renderer((module MyRenderer), "<id>")`. The string id is what
   gets serialized — pick something stable.
3. **Styles (optional).** Put renderer-specific CSS in
   `src/web/www/style/projectors/proj-<name>.css` and `@import` it from
   the main projector stylesheet.

That's it. The new renderer appears as "View as <id>" in the sample
context menu of any probe whose value `parse` accepts.

## Why the `.rei` is required

`pack_renderer` takes a first-class module constrained on `type
model` / `type action` / `type value`. To produce a module value with
that constrained type, the implementation has to satisfy a module type
whose abstract types are pinned to your concrete ones — and the
cleanest way is via an `.rei` that exposes those types and `include
RichProbe.RichProbe with type ...`. `TableRenderer.rei` is the
canonical example.

If you skip the `.rei`, the deriving-generated sexp/yojson functions
still exist, but the `pack_renderer` call won't typecheck.

## Interacting with the surrounding syntax

If your renderer modifies the probed expression (e.g., TableRenderer's
"drop column" rewrites the underlying `gradebook |> map (...)`),
dispatch `parent(SetSyntax(seg))` from a click/key handler. Build the
segment via `info.utility.lift_syntax` — see
`TableTransforms.to_segment` for the canonical pattern.

## What `parse` actually sees

Rich-probe renderers run against a probe **sample value** — a runtime
`Exp.t` produced by the evaluator. Auto-labeling and type-driven
rearrangement have already happened upstream, so tuples in the value
carry whatever labels the elaborator could infer.

When the probed value changes shape such that `parse` returns `None`,
`ProbeProj` leaves the existing `model` in place; `render_model`
returns `None` and the sample's text shows instead. If your
renderer should *survive* shape changes, keep enough state in `model`
to render without re-parsing — otherwise the default behavior
(falling back to the text) is usually right.

## Quick troubleshooting

- **"View as …" entry doesn't appear.** `parse` is returning `None`.
  Add a `print_endline` in `parse` to see what `Exp.t` it's getting
  and check whether the shape matches what you're pattern-matching.
- **The sample's text shows instead of the view.** `render_model` returned `None`. Either the
  type-id cast failed (renderer id mismatch?) or `parse` failed at
  render time because the value shape changed. Same fix as above.
- **Persisted state didn't restore.** Check the renderer's string id
  matches what's in `RichProbeRegistry.renderers`. If you renamed it,
  add a migration or accept that old saves lose their state.
- **Actions don't update the model.** Verify that `local` is being
  called with your renderer's `action` type. If it's wrapped in
  something else, the registry's cast returns `None` and `update_model`
  becomes a no-op.

## ProbeProj integration points

`ProbeProj.re` owns the small surface that knows about rich probes at
all — search for `rich_probe_items` (the sample-context-menu entries),
`in_drawer` (chip or drawer), `rich_content` and `rich_drawer_view` (the
view in the drawer and the chrome around it), and
`active_renderer` (the field in `probe_model` holding the open
renderer's packed model). The registry pattern is intentionally kept
thin so `ProbeProj` doesn't depend on any specific renderer.

/* Cause-driven compensation for refractor (probe-drawer) height changes above
 * the caret: when a drawer above the locus grows/shrinks, scroll #main by
 * how far that moved the caret's row, read off the grid before and after so
 * that the block padding a drawer opens or closes between rows counts too.
 * Gated on refractor_rows ref identity (zero work on unrelated frames).
 * Replaces the old symptom-driven CaretAnchor, which conflated drawer shifts
 * with unrelated caret motion. Compensates the editor Main hands it
 * (Page.Update.get_editor) — in multi-cell views that is the primary cell
 * only. */

open Js_of_ocaml;
open Haz3lcore;

/* Baseline keyed by editor identity (Editors.Model.editor_key): comparing one
 * editor's map against another's (slide/exercise/mode switch) would read its
 * already-open drawers as freshly opened and scroll #main for nothing. */
type baseline = {
  editor_key: string,
  refractor_rows: Id.Map.t(int),
  grid: Grid.t,
};

let prev: ref(option(baseline)) = ref(None);

let scroll_main_by = (dy: float): unit =>
  Js.Opt.iter(
    Dom_html.document##getElementById(Js.string("main")),
    main => {
      let st: float = Js.Unsafe.get(main, Js.string("scrollTop"));
      Js.Unsafe.set(main, Js.string("scrollTop"), st +. dy);
    },
  );

/* refractor_rows holds nonzero entries only, so a drawer opening/closing
 * appears as a key appearing/disappearing: merge over the key union with
 * absent = 0 rows. */
let above_locus_delta_rows =
    (
      ~prev: Id.Map.t(int),
      ~curr: Id.Map.t(int),
      ~measured: Measured.t,
      ~caret_row: int,
    )
    : int =>
  Id.Map.merge(
    prev,
    curr,
    ~f=(~key as _, heights) => {
      let (old_h, new_h) =
        switch (heights) {
        | `Left(old_h) => (old_h, 0)
        | `Right(new_h) => (0, new_h)
        | `Both(old_h, new_h) => (old_h, new_h)
        };
      old_h == new_h ? None : Some(new_h - old_h);
    },
  )
  |> Id.Map.fold(_, ~init=0, ~f=(~key as id, ~data as delta, acc) =>
       switch (Measured.find_by_id(id, measured)) {
       | Some({origin, _}) when origin.row < caret_row => acc + delta
       | _ => acc
       }
     );

let update =
    (
      ~editor_key: string,
      ~grid: Grid.t,
      ~refractor_rows: Id.Map.t(int),
      ~measured: Measured.t,
      z: Zipper.t,
    )
    : unit => {
  let now = {
    editor_key,
    refractor_rows,
    grid,
  };
  switch (prev^) {
  /* Identity gate assumes CachedSyntax is the sole producer: it reuses
   * the same physical map while refractor shapes are unchanged. Cloning
   * or rebuilding the map elsewhere would silently defeat the gate. */
  | Some(was)
      when
        String.equal(was.editor_key, editor_key)
        && phys_equal(was.refractor_rows, refractor_rows) =>
    ()
  | Some(was) when String.equal(was.editor_key, editor_key) =>
    let caret_row = Zipper.Caret.point(measured, z).row;
    let delta_rows =
      above_locus_delta_rows(
        ~prev=was.refractor_rows,
        ~curr=refractor_rows,
        ~measured,
        ~caret_row,
      );
    /* skip while EdgeScroll is driving the viewport, to avoid fighting it */
    if (delta_rows != 0 && !EdgeScroll.is_active()) {
      /* the caret's row was `delta_rows` higher before the drawers changed */
      let delta_px =
        Grid.y_top(grid, caret_row)
        -. Grid.y_top(was.grid, caret_row - delta_rows);
      scroll_main_by(delta_px);
    };
    prev := Some(now);
  /* first frame, or a different editor: rebaseline, no compensation */
  | _ => prev := Some(now)
  };
};

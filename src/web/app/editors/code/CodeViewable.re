open Util.WebUtil;
open Haz3lcore;

/* Read-only code viewer, no interaction and no statics. All four
   functions do the same thing but take differently-typed inputs. */

let view =
    (
      ~extras=?,
      ~globals: Globals.t,
      ~measured,
      ~term_data,
      ~buffer_ids,
      ~shape_map,
      ~refractor_rows,
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      segment,
    )
    : Node.t => {
  let code =
    Code.view(
      ~extras?,
      ~measured,
      ~settings=globals.settings,
      ~shape_map,
      ~refractor_rows,
      ~font_metrics=globals.font_metrics,
      ~term_data,
      ~refine_sort,
      ~buffer_ids,
      segment,
    );
  div_c("code", [span_c("code-text", code)]);
};

let view_segment = (~extras=?, ~globals: Globals.t, segment: Segment.t) => {
  let shape_map = ProjectorCore.Shape.Map.empty; // assume no projectors
  let refractor_rows = Id.Map.empty; //assume no refractors
  let term_data = TermData.empty; //assume no indication/selection decoratinos
  view(
    ~extras?,
    ~globals,
    ~measured=Measured.of_segment(segment, shape_map, refractor_rows),
    ~term_data,
    ~buffer_ids=[],
    ~shape_map,
    ~refractor_rows,
    segment,
  );
};

/* A segment laid out to a width, broken over lines and indented, so it
   reads down and not across. A layout that fails (the prettifier's Failure
   or Invalid_argument) leaves the segment as it was, on one line, rather
   than losing the view; other exceptions, such as running out of stack or
   memory, are not hidden. */
let lay_out = (~width: int, segment: Segment.t): Segment.t =>
  try(PrettySegment.prettify(~width, segment)) {
  | Failure(_)
  | Invalid_argument(_) => segment
  };

/* How many columns of code fit across the window: its width less a
   panel's padding and scrollbar (64px), and a few columns for the words a
   type follows (":", "lifted to"). Both inspectors lay types out to it. */
let window_columns = (globals: Globals.t): int => {
  let px = float_of_int(Js_of_ocaml.Dom_html.window##.innerWidth) -. 64.;
  /* a zero column width (before the font is measured) would divide to
     infinity */
  let col_width = Float.max(1., globals.font_metrics.col_width);
  int_of_float(px /. col_width) - 4;
};

let view_typ = (~globals: Globals.t, ~settings, typ: Language.Typ.t) =>
  typ |> TypToSegment.typ_to_segment(~settings) |> view_segment(~globals);

let view_any = (~globals: Globals.t, ~settings, any: Language.Any.t) =>
  any |> ExpToSegment.any_to_segment(~settings) |> view_segment(~globals);

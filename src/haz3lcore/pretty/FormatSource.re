/* Let layout strip whitespace between pieces. Trimming physical lines
   before parsing would also trim the inside of multiline tokens. */
let format = (~implicit_hole, ~width, text) => {
  /* Parse to a zipper (not just a segment) so we recover manual refractors
     produced by `^^probe(...)` / `^^statics(...)` triggers in the input.
     The refractors are then passed to Printer.of_segment so they round-trip
     back to their trigger syntax. Convex Grout renders as `implicit_hole`;
     concave Grout gets its own marker (an operator hole has no operand
     spelling), so a decode|format|encode pipe stays fast-parseable. */
  switch (PersistentZipper.parse_text(~source="cli", ~root=Exp, text)) {
  | None => None
  | Some(zipper) =>
    let segment = Zipper.unselect_and_zip(~erase_buffer=true, zipper);
    let pretty_seg =
      PrettySegment.prettify(~width, ~reindent_comments=false, segment);
    let output =
      Printer.of_segment(
        ~holes=implicit_hole,
        ~concave_holes=Token.concave_hole_marker,
        ~refractors=zipper.refractors.manuals,
        pretty_seg,
      );
    Some(output);
  };
};

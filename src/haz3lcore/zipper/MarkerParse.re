/* BOTH halves of the marker convention: Grout (the editor's implicit
   holes) has no textual form, so [to_text] renders it with a marker
   token, and [of_text] turns marked text back into real Grout.

   The default marker for convex grout is `¿` (U+00BF): a single
   non-identifier, non-operator character wired as an
   `ImplicitHoleMarker` atomic form (see `Form.re` / `Token.re`) so it
   tokenises in isolation — it doesn't glue with adjacent keywords
   (`in¿` reads as `in`, `¿`) or operators (`¿,` reads as `¿`, `,`) —
   and stays distinct from the parser's `?` empty-hole token, so
   explicit user-typed `?` tiles round-trip distinct from implicit
   Grout. Concave grout is an OPERATOR hole and gets its own marker,
   `Token.concave_hole_marker` (`⧖`), so printed text is unambiguous
   and fast-parseable (`1 ¿ 2` lexes as three operands and rejects;
   `1 ⧖ 2` parses).

   Reparsing marked text yields literal marker TILES, which the
   original program never had. [of_text] parses, then swaps each marker
   tile for a Grout piece in place: `¿` for convex, `⧖` for concave.
   (It used to Destruct the tiles and let the edit-time regrout put
   Grout back, but that only recovers a hole where regrout
   independently wants one: `[¿]` came back as `[]`, #2518.) This is
   the RECOVERING-PARSER half: the fast path reads the same markers
   structurally during its weave (see FastParse), but the recovering
   parser has no notion of the markers, and incomplete programs — the
   grout-heavy ones — are exactly what falls back to it. Sits below
   PersistentZipper so persistence loading can fall back to it. */
open Base;

let default_implicit_hole = Token.implicit_hole_marker;

/* The PRINT half: parseable Hazel source with Grout rendered as the
   markers. Projectors are unfolded to trigger syntax (`^^fold(body)`)
   by `Triggers.projector_to_invoke`, which `Printer.of_segment` uses
   by default; the parsers reconstruct the wrapper from that syntax. */
let print =
    (
      ~implicit_hole=default_implicit_hole,
      ~refractors=[],
      ~projector_to_segment=?,
      ~refractor_seg_to_seg=?,
      segment,
    )
    : string =>
  Printer.of_segment(
    ~holes=implicit_hole,
    ~concave_holes=Token.concave_hole_marker,
    ~refractors,
    ~projector_to_segment?,
    ~refractor_seg_to_seg?,
    segment,
  );

let seg_to_text = (~implicit_hole=?, ~refractors=?, segment) =>
  print(~implicit_hole?, ~refractors?, segment);

let to_text =
    (
      ~implicit_hole=default_implicit_hole,
      ~projector_to_segment=?,
      ~refractor_seg_to_seg=?,
      z: Zipper.t,
    )
    : string =>
  print(
    ~implicit_hole,
    ~projector_to_segment?,
    ~refractor_seg_to_seg?,
    ~refractors=z.refractors.manuals,
    Zipper.unselect_and_zip(~erase_buffer=true, z),
  );

/* Swap every marker tile for a Grout with the same id: the convex
   marker for a convex hole, the concave marker for an operator hole.
   A label check, not a form match: the convex marker is
   caller-configurable (CLI --implicit-hole), and a non-default marker
   classifies as whatever form its token spells. The typing parser has already
   wrapped projectors, so enter their stored syntax as well as tile children. */
let rec replace_piece =
        (~keep=_ => false, ~implicit_hole: string, p: piece): option(piece) =>
  switch (p) {
  | Tile(t) when !keep(t.id) && Tile.has_label(t, [implicit_hole]) =>
    Some(Grout(Grout.mk(~id=t.id, Convex)))
  | Tile(t)
      when !keep(t.id) && Tile.has_label(t, [Token.concave_hole_marker]) =>
    Some(Grout(Grout.mk(~id=t.id, Concave)))
  | Projector(pr) =>
    let syntax =
      Base.map_piece(
        ~f_piece=
          (descend, p) =>
            Option.value_or_thunk(
              replace_piece(~keep, ~implicit_hole, p), ~default=() =>
              descend(p)
            ),
        pr.syntax,
      );
    phys_equal(syntax, pr.syntax)
      ? None
      : Some(
          Projector({
            ...pr,
            syntax,
          }),
        );
  | Tile(_)
  | Grout(_)
  | Secondary(_) => None
  };

let marker_tile_ids = (~implicit_hole: string, z: Zipper.t): list(Util.Id.t) => {
  let ids = ref([]);
  let rec collect = (p: piece): unit =>
    switch (p) {
    | Tile(t)
        when
          Tile.has_label(t, [implicit_hole])
          || Tile.has_label(t, [Token.concave_hole_marker]) =>
      ids := [t.id, ...ids^]
    | Projector(pr) =>
      ignore(
        Base.map_piece(
          ~f_piece=
            (descend, p) => {
              collect(p);
              descend(p);
            },
          pr.syntax,
        ),
      )
    | Tile(_)
    | Grout(_)
    | Secondary(_) => ()
    };
  ignore(
    ZipperBase.MapPiece.go(
      p => {
        collect(p);
        [p];
      },
      z,
    ),
  );
  ids^;
};

/* Swap marker tiles for Grout across the zipper without moving the caret.
   Pre-existing literal marker tiles in [before] keep their form. */
let strip_markers =
    (~before: Zipper.t, ~implicit_hole=default_implicit_hole, z: Zipper.t)
    : Zipper.t => {
  let existing = marker_tile_ids(~implicit_hole, before);
  let keep = id => List.mem(existing, id, ~equal=Util.Id.equal);
  ZipperBase.MapPiece.go(
    p =>
      [Option.value(replace_piece(~keep, ~implicit_hole, p), ~default=p)],
    z,
  );
};

let of_text =
    (~implicit_hole=default_implicit_hole, ~root, text: string)
    : option(Zipper.t) =>
  Parser.to_zipper(~loading=true, ~root, text)
  |> Option.map(~f=z =>
       Zipper.zip(z)
       |> ZipperBase.MapPiece.of_segment(p =>
            [Option.value(replace_piece(~implicit_hole, p), ~default=p)]
          )
       |> Zipper.unzip
       |> ZipperBase.update_refractors(_, _ => z.refractors)
     );

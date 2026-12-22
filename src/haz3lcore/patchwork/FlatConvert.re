open Util;
include ZipperBase;

/* Re-export types from FlatTypes to maintain API compatibility */
include FlatTypes;

/* Validate tile structure: for a complete tile, len(children) = len(shards) - 1.
   Logs warnings for debugging sync issues with multi-delimiter forms. */
let validate_tile =
    (
      ~context: string,
      ~id: Id.t,
      ~label: Label.t,
      ~shards: list(int),
      ~children: list('a),
    )
    : unit => {
  let num_shards = List.length(shards);
  let num_children = List.length(children);
  let expected_children = max(0, num_shards - 1);
  if (num_children != expected_children && num_shards > 0) {
    Js_of_ocaml.Console.console##warn(
      Js_of_ocaml.Js.string(
        "[FLAT DEBUG] "
        ++ context
        ++ " tile mismatch: id="
        ++ Id.to_string(id)
        ++ " label="
        ++ String.concat(~sep=",", label)
        ++ " shards="
        ++ string_of_int(num_shards)
        ++ " (indices: "
        ++ String.concat(~sep=",", List.map(~f=string_of_int, shards))
        ++ ")"
        ++ " children="
        ++ string_of_int(num_children)
        ++ " (expected "
        ++ string_of_int(expected_children)
        ++ ")",
      ),
    );
  };
};

/* Since #2389 a tile's identity is (form, sort); the flat wire format
   still carries (label, mold), so recover the form by exact mold match
   among the label's base candidates — the same information the old
   record held. Fallback molds (pending-remold tiles stored at Any)
   match no candidate and get re-classified.
   TODO: the wire tile (FlatTypes.Flat.tile, embed/src/types/flatdoc.d.ts,
   FlatDoc.mli via `pnpm type:flatdoc`, PatchworkComm.JsConvert) should
   carry (form, sort) instead of (label, mold); until it does, a
   pending-remold tile stored at Any can come back as a different family
   (e.g. Ap -> Parens) after a sync_replace round trip. */
let form_of_label_mold = (label: Label.t, mold: Mold.t): (Form.t, Sort.t) =>
  switch (
    List.find(Form.base_candidates(label), ~f=((_, m): (Form.t, Mold.t)) =>
      Mold.equal(m, mold)
    )
  ) {
  | Some((f, _)) => (f, mold.out)
  | None => Form.classify_label(mold.out, label)
  };

let seg_to_doc = (seg: Segment.t): Doc.t => {
  let piece_count = ref(0);
  let root_form = Form.Compound(Parens);
  let rec go_seg = (seg: Segment.t): Doc.t => {
    seg |> List.map(~f=go_piece) |> Doc.union_all;
  }
  and go_piece = (piece: Piece.t): Doc.t => {
    piece_count := piece_count^ + 1;
    switch (piece) {
    | Projector({ id, kind, syntax, model }) =>
      /* Flatten the wrapped syntax piece and add it to the doc,
         then add the projector entry referencing that piece by ID */
      go_piece(syntax)
      |> Doc.set(
           _,
           ~key=id,
           ~data=
             Flat.Projector({
               id,
               kind: ProjectorCore.Kind.name(kind),
               syntax: Piece.id(syntax),
               model,
             }),
         )
    | Secondary(secondary) =>
      Doc.singleton(secondary.id, Flat.Secondary(secondary))
    | Grout(grout) => Doc.singleton(grout.id, Flat.Grout(grout))
    | Tile({ id, shards, children, _ } as t) =>
      let label = Tile.label(t);
      validate_tile(~context="seg_to_doc", ~id, ~label, ~shards, ~children);
      children
      |> List.map(~f=go_seg)
      |> Doc.union_all
      |> Doc.set(
           _,
           ~key=id,
           ~data=
             Flat.Tile({
               id,
               label,
               mold: Tile.mold(t),
               shards,
               children: children |> List.map(~f=List.map(~f=Piece.id)),
             }),
         );
    };
  };
  let result =
    Doc.set(
      go_seg(seg),
      ~key=Id.invalid,
      ~data=
        Flat.Tile({
          id: Id.invalid,
          label: Form.label_of(root_form),
          mold: Form.mold_of(root_form, Exp),
          shards: [0, 1],
          children: [List.map(seg, ~f=Piece.id)],
        }),
    );
  // Log piece traversal count
  PerfLog.log(
    "seg_to_doc traversed " ++ string_of_int(piece_count^) ++ " pieces",
  );
  result;
};

let doc_to_seg = (doc: Doc.t): Segment.t => {
  let piece_count = ref(0);
  let root_seg_ids =
    switch (Doc.find(doc, Id.invalid)) {
    | Some(Tile({ children: [children], _ })) => children
    | _ => failwith("Root not found")
    };
  let rec go_seg = (seg_ids: list(Id.t)): Segment.t => {
    List.map(seg_ids, ~f=go_piece);
  }
  and go_piece = (piece_id: Id.t): Base.piece => {
    piece_count := piece_count^ + 1;
    switch (Doc.find(doc, piece_id)) {
    | Some(Tile({ id, label, mold, shards, children })) =>
      validate_tile(~context="doc_to_seg", ~id, ~label, ~shards, ~children);
      let (form, sort) = form_of_label_mold(label, mold);
      Tile({
        id,
        form,
        sort,
        shards,
        children: List.map(children, ~f=go_seg),
      });
    | Some(Grout(grout)) => Grout(grout)
    | Some(Secondary(secondary)) => Secondary(secondary)
    | Some(Projector({ id, kind, syntax, model })) =>
      Projector({
        id,
        kind: ProjectorCore.Kind.of_name(kind),
        syntax: go_piece(syntax),
        model,
      })
    | None => failwith("Piece not found: " ++ Id.show(piece_id))
    };
  };
  let result = go_seg(root_seg_ids);
  // Log piece reconstruction count
  PerfLog.log(
    "doc_to_seg reconstructed " ++ string_of_int(piece_count^) ++ " pieces",
  );
  result;
};

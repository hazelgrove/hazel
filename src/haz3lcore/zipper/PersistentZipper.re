open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  zipper: string,
  backup_text: string,
};

/* Lossless: holes print as markers, `¿` for an operand hole and `⧖` for
   an operator hole (MarkerParse turns them back into Grout on read), so
   crash-recovery text and share links keep hole positions. */
let to_string = z => MarkerParse.to_text(z);

/* Stored text = printed content + one final newline; readers strip
   exactly that one (strip_final_newline in from_backup_text). Matches
   the POSIX final newline in committed .hz files, and keeps buffers
   that genuinely end in blank lines lossless across a round-trip. */
let persist = (zipper: Zipper.t) => {
  {
    zipper: Zipper.sexp_of_t(zipper) |> Sexplib.Sexp.to_string,
    backup_text: to_string(zipper) ++ "\n",
  };
};

/* For a cell only an instructor edits: nothing if its text is still that of
   `original`, the exercise's own. The cell is then left to the exercise, so
   that later changes to the exercise are seen. */
let persist_changed = (~original: Zipper.t, zipper: Zipper.t): option(t) =>
  String.equal(to_string(zipper), to_string(original))
    ? None : Some(persist(zipper));

/* A text-backed slide: the program text (a committed .hz file) is the
   only source. The empty zipper string marks the text path as
   intentional, so unpersist takes it without the stale-serialization
   warning. */
let of_text = (text: string): t => {
  zipper: "",
  backup_text: text,
};

/* Slide-source ingestion: indentation is the text's own spaces (the
   editor no longer computes it at layout), so a committed .hz file keeps
   its indentation; only line endings are normalized */
let of_slide_text = (text: string): t =>
  of_text(StringUtil.unix_linebreaks(text));

/* The note a slow parse logs. It goes to stderr, on one line: the CLI
   prints programs to stdout, where a note quoting a multi-line program's
   head would read as part of the output. Non-ASCII text stays as it is,
   so the hole markers that often lead here remain readable. */
let slow_parse_note = (~source: string, ~why: string, text: string): string =>
  "SLOW PARSE ("
  ++ HazelString.escaped(source)
  ++ ", "
  ++ string_of_int(String.length(text))
  ++ " bytes): "
  ++ HazelString.escaped(why)
  ++ " | head: "
  ++ HazelString.escaped(StringUtil.abbreviate(60, text));

/* Drop a group only when its root still spans the same pieces.
   In particular a missing operator must not turn into a call. */
let bare_target = (scope, i, inner) => {
  let (left, from) = List.split_n(scope, i);
  let before = List.filter(left, ~f=p => !Piece.is_grout(p));
  switch (Segment.shape_affix(Left, before, Nib.Shape.concave())) {
  | Convex => None
  | Concave(_) =>
    let tree = Segment.skel(inner);
    let id = Segment.root_id(tree, inner);
    let sort = Segment.sort_of(tree, inner);
    let bare =
      Segment.remold(left @ inner @ List.tl_exn(from), sort)
      |> Segment.regrout(Nib.Shape.(concave(), concave()));
    let ends = (seg, tree) => {
      let (a, b) = Skel.range(tree);
      let at = i => Piece.id(List.nth_exn(seg, i));
      (at(a), at(b));
    };
    open OptUtil.Syntax;
    let* (k, _) = List.findi(bare, ~f=(_, p) => Id.equal(Piece.id(p), id));
    let* root = Skel.at(k, Segment.skel(~sort, bare));
    Poly.equal(ends(inner, tree), ends(bare, root)) ? Some(id) : None;
  };
};

/* Both parsers keep invocation groups. Visit each original scope once,
   so an inner probe only sees neighbors inside the enclosing group. */
let ungroup_probes = (z: Zipper.t) =>
  if (List.is_empty(z.refractors.manuals)) {
    z;
  } else {
    let moves = ref([]);
    let rec go = scope =>
      List.concat_mapi(scope, ~f=(i, p: Piece.t) =>
        switch (p) {
        | Tile({ form: Compound(Parens), children: [inner], id, _ } as t)
            when Refractors.is_grouped(id, z.refractors) =>
          /* A loose delimiter must not escape its group. */
          switch (
            Segment.deep_tile_complete(inner)
              ? bare_target(scope, i, inner) : None
          ) {
          | Some(target) =>
            moves := [(id, target), ...moves^];
            go(inner);
          | None => [Piece.Tile(Tile.map_children(go, t))]
          }
        | Tile(t) => [Piece.Tile(Tile.map_children(go, t))]
        | _ => [p]
        }
      );
    let z = Zipper.update_siblings(((l, r)) => (go(l), go(r)), z);
    List.fold(moves^, ~init=z, ~f=(z, (id, target)) =>
      ProjectorPerform.migrate_refractor(id, target, z)
    );
  };

/* Fast-first text→zipper, shared by persistence load and the CLI:
   FastParse (linear, complete terms) with pin collection, then the
   marker-aware recovering parser. Persisted programs are complete, so the
   linear zip usually takes it — the simulated-typing parser is quadratic
   in program size and can hang startup on big stale-sexp slides. Returns
   None only when both parsers fail; the failure policy lives at the call
   sites (the CLI reports an error, persistence loads an empty buffer).
   Only the writer's final newline is stripped (see persist); all other
   edge whitespace is content — leading/trailing blank lines round-trip. */
let read = (~source, ~root, text) => {
  switch (
    FastParse.parsed_of_text(
      ~materialize=Triggers.invoked_projector,
      ~collect_refractors=true,
      ~root,
      text,
    )
  ) {
  | Ok({ segment, refractors }) =>
    /* Caret starts at the top: unzip's default direction (Right) leaves
       the caret after the whole program, and the editor scrolls the caret
       into view on display — a freshly loaded slide would open at the
       bottom.

       Regrout as edits do: the append-a-hole retry strips the trailing
       hole, and printing a hole-less fragment drops its refractors
       (Segment.skel fails). First save adds the final marker. */
    Some(
      Zipper.unzip(~direction=Left, segment)
      |> Triggers.apply_refractors(refractors)
      |> Zipper.remold_regrout(Left, ~root),
    )
  | Error(why) =>
    /* MarkerParse subsumes the plain typing parse and also turns
       `¿`/`⧖` markers back into Grout (fast-path bails land here). Console-visible: every slow parse names itself. */
    prerr_endline(slow_parse_note(~source, ~why, text));
    switch (MarkerParse.of_text(~root, text)) {
    | None => None
    | Some(z) =>
      /* reposition the caret to the start WITHOUT dropping refractors:
         unselect_and_zip yields a bare segment, and unzip would mint a
         fresh (empty) refractor state — losing pins built from trigger
         text during the parse */
      let refractors = z.refractors;
      Some(
        Zipper.unzip(~direction=Left, Zipper.unselect_and_zip(z))
        |> ZipperBase.update_refractors(_, _ => refractors),
      );
    };
  };
};

let parse_text = (~source, ~root, text) =>
  read(~source, ~root, StringUtil.strip_final_newline(text))
  |> Option.map(~f=ungroup_probes);

/* Persistence never hard-fails: boot has no error channel, and one
   unreadable blob must not brick the app — load an empty buffer
   instead. Should be near-unreachable (MarkerParse is recovering by
   construction), so it announces itself when it does fire. */
let from_backup_text = (backup_text: string, ~root): Zipper.t =>
  switch (parse_text(~source="persistence load", ~root, backup_text)) {
  | Some(z) => z
  | None =>
    prerr_endline("PARSE FAILED (persistence load): loading empty buffer");
    Zipper.init();
  };

let unpersist = (persisted: t, ~root) =>
  if (String.equal(persisted.zipper, "")) {
    from_backup_text(persisted.backup_text, ~root);
  } else {
    try(Sexplib.Sexp.of_string(persisted.zipper) |> Zipper.t_of_sexp) {
    /* Exceptions are an open type, and whichever one decoding raises, the
       backup text is what there is left to load. */
    | _ =>
      prerr_endline(
        "Warning: using backup text! Serialization may be for an older version of Hazel.",
      );
      from_backup_text(persisted.backup_text, ~root);
    };
  };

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

/* The segment before and the zipper after load-time molding. */
let fast_load = (~root, text) =>
  FastParse.parsed_of_text(
    ~materialize=Triggers.invoked_projector,
    ~loading=true,
    ~collect_refractors=true,
    ~root,
    text,
  )
  |> Result.bind(~f=({ segment, refractors }: FastParse.parsed) => {
       /* Caret starts at the top: unzip's default direction (Right) leaves
          the caret after the whole program, and the editor scrolls the caret
          into view on display — a freshly loaded slide would open at the
          bottom.

          Regrout as edits do: the append-a-hole retry strips the trailing
          hole, and printing a hole-less fragment drops its refractors
          (Segment.skel fails). First save adds the final marker. */
       let loaded =
         Zipper.unzip(~direction=Left, segment)
         |> Triggers.apply_refractors(refractors)
         |> Zipper.remold_regrout(Left, ~root);
       /* Remolding looks past a hole, and regrouting takes one away that it
          sees no need for: `¿(x)` becomes `(x)`, and `x ⧖ ¿` just `x`. Then
          MarkerParse reads the text, as it puts the holes back at the end. */
       let kept =
         Zipper.zip(loaded)
         |> Segment.holes
         |> List.map(~f=(g: Grout.t) => g.id)
         |> Id.Set.of_list;
       List.for_all(Segment.holes(segment), ~f=g => Id.Set.mem(kept, g.id))
         ? Ok((segment, loaded))
         : Error("loading would take away a written hole");
     });

/* Fast-first text→zipper, shared by persistence load and the CLI:
   FastParse (linear, complete terms) with pin collection, then the
   marker-aware recovering parser. Persisted programs are complete, so the
   linear zip usually takes it — the simulated-typing parser is quadratic
   in program size and can hang startup on big stale-sexp slides. Returns
   None only when both parsers fail; the failure policy lives at the call
   sites (the CLI reports an error, persistence loads an empty buffer).
   Only the writer's final newline is stripped (see persist); all other
   edge whitespace is content — leading/trailing blank lines round-trip. */
let parse_text = (~source: string, ~root, text: string): option(Zipper.t) => {
  let text = StringUtil.strip_final_newline(text);
  switch (fast_load(~root, text)) {
  | Ok((_, z)) => Some(z)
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

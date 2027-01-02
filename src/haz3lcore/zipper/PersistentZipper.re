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

/* A multi probe has no printed trigger. Compare its anchors and the
   probes hidden by the user by piece position, ignoring automatic anchors
   that follow the caret. Do no extra walk in the common case. */
let multi_positions = (z: Zipper.t) => {
  let r = z.refractors;
  let anchors =
    Id.Map.filteri(r.multis.ids, ~f=(~key, ~data as _) =>
      !List.mem(r.autoprobe_target, key, ~equal=Id.equal)
    );
  if (Id.Map.is_empty(anchors)) {
    [];
  } else {
    Zipper.unselect_and_zip(~erase_buffer=true, z)
    |> Segment.IDs.all
    |> List.filter_mapi(~f=(i, id) => {
         let anchor = Id.Map.mem(anchors, id);
         let hidden = Id.Map.mem(r.multis.suppressed, id);
         anchor || hidden ? Some((i, anchor, hidden)) : None;
       });
  };
};

/* The printed triggers omit display state. Collect the models of manual
   probes and syntax projectors in print order, including those inside other
   projectors. The ids of the probed terms are left out: a text-backed
   original mints fresh ones on every load. */
let text_and_models = (z: Zipper.t) => {
  let models = ref([]);
  let record = model => models := [model, ...models^];
  let projector_to_segment = (p: Base.projector) => {
    record(p.model);
    Triggers.projector_to_invoke(p);
  };
  let refractor_seg_to_seg =
    Triggers.refractor_seg_to_seg_recording(~on_entry=entry =>
      record(entry.model)
    );
  let text =
    MarkerParse.to_text(~projector_to_segment, ~refractor_seg_to_seg, z);
  (text, (models^, multi_positions(z)));
};

let changed = (~text, ~models, z) => {
  let (current, current_models) = text_and_models(z);
  !String.equal(current, text)
  || !Poly.equal(current_models, Lazy.force(models));
};

/* Leave untouched instructor cells to the exercise so later changes to
   the exercise are seen. Ignore caret, selection and transient probes. */
let persist_changed = (~original: Zipper.t, zipper: Zipper.t): option(t) => {
  let (text, models) = text_and_models(original);
  changed(~text, ~models=lazy(models), zipper)
    ? Some(persist(zipper)) : None;
};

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

type loaded = {
  segment: Segment.t,
  zipper: Zipper.t,
  dropped_refractors: Int.Set.t,
  grouping_parens: Id.Set.t,
};

/* The segment before and the zipper after load-time molding. */
let fast_load = (~root, text) =>
  FastParse.parsed_of_text(
    ~materialize=Triggers.invoked_projector,
    ~loading=true,
    ~collect_refractors=true,
    ~root,
    text,
  )
  |> Result.bind(
       ~f=(
            { segment, refractors, dropped_refractors, grouping_parens, _ }: FastParse.parsed,
          ) => {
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
       /* MarkerParse puts the holes back when all the rest is molded. */
       Segment.keeps_holes(~before=segment, Zipper.zip(loaded))
         ? Ok({
             segment,
             zipper: loaded,
             dropped_refractors,
             grouping_parens,
           })
         : Error("loading would take away a written hole");
     });

/* The file includes the text inside folds and the invocation delimiters
   around projectors and probes. Measure that text for CLI excerpts and
   position checks: keep refractor triggers absent from the segment and
   weave them back directly from `source`, falling back to Printer.invocations
   only if `source` cannot be woven. */
let source_positions =
    (~grouping_parens=Id.Set.empty, source: string, zipper: Zipper.t)
    : Measured.t => {
  let refractors = zipper.refractors.manuals;
  let raw = Zipper.unselect_and_zip(~erase_buffer=true, zipper);
  let bare = Printer.invocations(raw);
  let (segment, invisible_grout) =
    if (List.is_empty(refractors)) {
      (bare, Id.Set.empty);
    } else {
      switch (FastParse.with_source_gaps(~grouping_parens, source, bare)) {
      | Some((woven, invisible_grout)) => (woven, invisible_grout)
      | None => (Printer.invocations(~refractors, raw), Id.Set.empty)
      };
    };
  Measured.of_segment(
    ~invisible_grout,
    segment,
    ProjectorCore.Shape.Map.empty,
    Id.Map.empty,
  );
};

/* Fast-first text→zipper, shared by persistence load and the CLI:
   FastParse (linear, complete terms) with pin collection, then the
   marker-aware recovering parser, which reads in settled pieces: much slower,
   and quadratic in a long expression without blanks. Returns
   None only when both parsers fail; the failure policy lives at the call
   sites (the CLI reports an error, persistence loads an empty buffer).
   Only the writer's final newline is stripped (see persist); all other
   edge whitespace is content — leading/trailing blank lines round-trip. */
let parse_text_with_grouping =
    (~source: string, ~root, text: string): option((Zipper.t, Id.Set.t)) => {
  let text = StringUtil.strip_final_newline(text);
  switch (fast_load(~root, text)) {
  | Ok({ zipper, grouping_parens, _ }) => Some((zipper, grouping_parens))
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
      Some((
        Zipper.unzip(~direction=Left, Zipper.unselect_and_zip(z))
        |> ZipperBase.update_refractors(_, _ => refractors),
        Id.Set.empty,
      ));
    };
  };
};

let parse_text = (~source: string, ~root, text: string): option(Zipper.t) =>
  parse_text_with_grouping(~source, ~root, text) |> Option.map(~f=fst);

let parse_with_positions =
    (~source: string, ~root, text: string): option((Zipper.t, Measured.t)) =>
  parse_text_with_grouping(~source, ~root, text)
  |> Option.map(~f=((zipper, grouping_parens)) =>
       (zipper, source_positions(~grouping_parens, text, zipper))
     );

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

/* For a built-in slide, read the original models only once, and only if
   the text matches. Keep no parsed editor or generated ids. */
let changed_from_source = (~root, source) => {
  let text = StringUtil.strip_final_newline(source.backup_text);
  let models = lazy(unpersist(source, ~root) |> text_and_models |> snd);
  changed(~text, ~models);
};

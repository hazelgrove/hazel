open Util;
open Language;
open Poly;

/* Text-only probe display for LLM/agent consumption.
 * Outputs program text with probed expressions wrapped in Unicode
 * brackets and sample values appended at line ends. */

/* Divider between expression and values */
let value_divider = " ≡ ";

/* Separator between multiple values in many mode */
let value_separator = " ⫽ ";

/* Empty status indicators (matching GUI) */
let no_samples_indicator = "∅";
let hidden_by_pin_indicator = "⍟";
let not_aligned_indicator = "⊖";

/* Spacing before value section */
let value_spacing = "    ";

/* Compute which line each refractor (probe) is on using Measured.
 * Returns a map from line number to list of probe IDs on that line. */
let get_probes_by_line =
    (refractors: Zipper.Refractor.RefractorList.t, measured: Measured.t)
    : IntMap.t(list(Id.t)) =>
  List.fold_right(
    ~f=
      ((tile_id, entry: Zipper.Refractor.entry), acc) =>
        if (entry.kind != Probe) {
          acc;
        } else {
          switch (Measured.find_opt_by_id(tile_id, measured)) {
          | Some(m) =>
            /* Use last.row to place probe value at END of expression,
             * not origin.row which is the START. This matters for
             * multi-line expressions like test...end blocks. */
            let row = m.last.row;
            let existing =
              IntMap.find_opt(row, acc) |> Option.value(~default=[]);
            IntMap.add(row, existing @ [tile_id], acc);
          | None => acc
          };
        },
    ~init=IntMap.empty,
    refractors,
  );

/* Longest grapheme prefix of `s` fitting within `cols` display columns. */
let prefix_within_columns = (cols: int, s: string): string => {
  let idx = Unicode.Width.column_to_grapheme_index(s, cols);
  /* That rounds up through the cluster straddling `cols`; back off so the
   * prefix never exceeds the budget. */
  let idx =
    Unicode.Width.columns_through_prefix(s, idx) > cols ? idx - 1 : idx;
  fst(Unicode.split_nth(s, max(0, idx)));
};

/* A segment's text in parts: its numbers, and what is between them */
type part =
  | Text(string)
  | Number(string);

/* A tile is its shards and children in turn, as `Base.tile_to_string` prints
   it, and a projector is its invocation, as `Printer` prints it: a function's
   value prints folded, so its numbers are in one. Digits in a string or a name
   are part of another token, so they are no number. */
let rec parts = (seg: Segment.t): list(part) =>
  List.concat_map(seg, ~f=(piece: Base.piece) =>
    switch (piece) {
    | Tile(t) =>
      switch (Tile.label(t)) {
      | [token] when Token.is_int(token) || Token.is_float(token) => [
          Number(token),
        ]
      | label =>
        Aba.mk(t.shards, t.children)
        |> Aba.join(i => [Text(List.nth_exn(label, i))], parts)
        |> List.concat
      }
    | Projector(p) => parts(Triggers.projector_to_invoke(p))
    | Grout(_)
    | Secondary(_) => [Text(Printer.of_segment(~holes="?", [piece]))]
    }
  );

/* What is left of a number where the end of the line cuts it after `width`
   columns: its first digits if they show its size, else the number written
   short, or nothing if there is no room for that. */
let cut_number = (~width: int, number: string): string => {
  let head = String.prefix(number, width);
  if (Abbreviate.shows_size(head)) {
    head;
  } else {
    let short = Abbreviate.shorten_number(~width, number);
    String.exists(short, ~f=Char.is_digit) ? short : "";
  };
};

/* Format a single sample value as text. `max_length` bounds how much of a line
   the value takes up, so it is measured in display columns. A value too long
   for it is cut at its end, but a number that is cut still shows its size. */
let format_value =
    (~ctx=ExpToSegment.in_scope_everywhere, ~max_length: int=50, value: Exp.t)
    : string => {
  let seg =
    ExpToSegment.exp_to_segment(
      ~ctx,
      ~settings={
        ...ExpToSegment.Settings.of_core(~inline=true, CoreSettings.off),
        show_unknown_as_hole: false,
        use_literal_lexemes: false,
        hole_tiles: false,
        /* Text probes (the CLI, agent tools) print as the CLI does: with
           the "Implicit quantifiers" setting off, so without the `typfun`s
           implicit quantification inserts. */
        show_implicit_quantifiers: false,
      },
      value |> DHExp.strip_ascriptions,
    );
  /* The text, and where its numbers are. A number that does not fit a line of
     its own is written short. */
  let (str, spans) =
    List.fold(parts(seg), ~init=("", []), ~f=((str, spans), part) =>
      switch (part) {
      | Text(text) => (str ++ text, spans)
      | Number(number) =>
        let shown = Abbreviate.shorten_number(~width=max_length, number);
        let span = (
          String.length(str),
          String.length(str) + String.length(shown),
          number,
        );
        (str ++ shown, [span, ...spans]);
      }
    );
  /* Remove any remaining newlines; no position moves */
  let str = StringUtil.replace(StringUtil.regexp("\n"), str, " ");
  if (Unicode.Width.columns_of_string(str) <= max_length) {
    str;
  } else {
    /* The cut lands on a grapheme boundary rather than mid-codepoint */
    let head = prefix_within_columns(max_length - 3, str);
    let at = String.length(head);
    let head =
      switch (
        List.find(spans, ~f=((start, stop, _)) => start < at && at < stop)
      ) {
      | None => head
      | Some((start, _, number)) =>
        let width =
          Unicode.Width.columns_of_string(String.drop_prefix(head, start));
        String.prefix(head, start) ++ cut_number(~width, number);
      };
    head ++ "...";
  };
};

/* Determine empty status for a probe.
 * Returns None if samples exist, Some(status) if empty. */
let get_empty_status =
    (~window: Sample.Window.mode, samples: list(Sample.t))
    : option(Sample.Selection.empty_status) =>
  switch (samples) {
  | [] => Some(NoSamplesExist)
  | _ when window == Single =>
    /* TODO: implement cursor alignment check */
    None
  | _ => None
  };

/* Format probe values for a line */
let format_probe_values =
    (
      ~window: Sample.Window.mode,
      ~info_map,
      ~probe_map: Sample.Map.t,
      probe_ids: list(Id.t),
    )
    : string => {
  let format_one = (probe_id: Id.t): option(string) => {
    let samples =
      Dynamics.Map.lookup(
        FunctionSugar.sample_id(probe_id, info_map),
        probe_map,
      )
      |> Option.value(~default=[]);

    switch (get_empty_status(~window, samples)) {
    | Some(NoSamplesExist) => Some(no_samples_indicator)
    | Some(HiddenByPin) => Some(hidden_by_pin_indicator)
    | Some(NotAligned) => Some(not_aligned_indicator)
    | Some(Evaluating) => Some("...")
    | None =>
      let max_samples =
        switch (window) {
        | Single => 1
        | Many => 5
        };
      let selected = List.take(samples, max_samples);
      let ctx = ExpToSegment.context_at(probe_id, info_map);
      let formatted =
        List.map(
          ~f=(s: Sample.t) => format_value(~ctx, ~max_length=40, s.value),
          selected,
        );
      switch (formatted) {
      | [] => None
      | [single] => Some(single)
      | multiple => Some(String.concat(~sep=value_separator, multiple))
      };
    };
  };

  let formatted_probes = List.filter_map(~f=format_one, probe_ids);
  switch (formatted_probes) {
  | [] => ""
  | values =>
    value_spacing
    ++ value_divider
    ++ String.concat(~sep=value_separator, values)
  };
};

/* Main entry point: generate text representation of program with probes */
let of_segment =
    (
      ~projector_to_segment: Base.projector => Segment.t=Triggers.projector_to_invoke,
      ~window: Sample.Window.mode=Single,
      ~info_map=Statics.Map.empty,
      ~probe_map: Sample.Map.t,
      ~refractors: Zipper.Refractor.RefractorList.t,
      segment: Segment.t,
    )
    : string => {
  /* Convert segment to string using Printer with text-specific refractor
   * rendering that uses Unicode brackets instead of ^^probe(...) */
  let base_text =
    Printer.of_segment(
      ~holes=" ",
      ~concave_holes=Token.concave_hole_marker,
      ~projector_to_segment,
      ~refractors,
      ~refractor_seg_to_seg=Triggers.refractor_seg_to_seg_text,
      segment,
    );

  /* If no refractors, just return the base text */
  if (List.is_empty(refractors)) {
    base_text;
  } else {
    /* Measure the same lines we printed. A projector can expose its
       contents here, or hide them behind a single fold marker. */
    let measured =
      Printer.measured_no_projectors(~projector_to_segment, segment);

    /* Build map of probes by line */
    let probes_by_line = get_probes_by_line(refractors, measured);

    /* If no probes found, just return base text */
    if (IntMap.is_empty(probes_by_line)) {
      base_text;
    } else {
      /* Split into lines and append probe values */
      let lines = String.split(base_text, ~on='\n');
      let augmented_lines =
        List.mapi(
          ~f=
            (line_num: int, line: string): string => {
              switch (IntMap.find_opt(line_num, probes_by_line)) {
              | None => line
              | Some(probe_ids) =>
                let values =
                  format_probe_values(
                    ~window,
                    ~info_map,
                    ~probe_map,
                    probe_ids,
                  );
                line ++ values;
              }
            },
          lines,
        );
      String.concat(~sep="\n", augmented_lines);
    };
  };
};

/* Convenience function for use from zipper */
let of_zipper =
    (
      ~projector_to_segment: Base.projector => Segment.t=Triggers.projector_to_invoke,
      ~window: Sample.Window.mode=Single,
      ~info_map=Statics.Map.empty,
      ~probe_map: Sample.Map.t,
      zipper: Zipper.t,
    )
    : string => {
  let segment = Zipper.unselect_and_zip(~erase_buffer=true, zipper);
  let refractors = zipper.refractors.manuals;
  of_segment(
    ~projector_to_segment,
    ~window,
    ~info_map,
    ~probe_map,
    ~refractors,
    segment,
  );
};

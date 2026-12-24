// Diagnostic.re: shared Rust-style diagnostic formatting for the CLI.
//
// Centralizes the source-location lookup, gutter/caret rendering, and
// severity-prefix machinery used by every command that surfaces statics
// output to the terminal. Callers supply the original program text, the
// path string used in headers, a Measured.t for id->position lookups, and
// either an `Info.t` (for the error/warning variants) or a raw message.

let lines_of_string = (s: string): array(string) => {
  /* Handle both \n and \r\n line endings */
  let s = Core.String.substr_replace_all(s, ~pattern="\r\n", ~with_="\n");
  Array.of_list(String.split(s, ~on='\n'));
};

/* `Measured` positions are display COLUMNS (a wide cluster counts two, same
   as a terminal cell), so padding by `col` spaces lines the carets up. Raw
   source lines, on the other hand, are bytes — see `slice_columns`. */
let make_caret_line = (col: int, len: int): string => {
  let spaces = String.make(max(0, col), ' ');
  let carets = String.make(max(1, len), '^');
  spaces ++ carets;
};

/* Substring of `line` between two column offsets. Columns are not byte
   offsets once the line contains non-ASCII, so convert through grapheme
   indices; this both keeps the excerpt aligned with the span and stops it
   from being cut mid-cluster. */
let slice_columns = (line: string, start_col: int, end_col: int): string => {
  let index_of_col = col =>
    Util.Unicode.Width.column_to_grapheme_index(line, max(0, col));
  let start_idx = index_of_col(start_col);
  let end_idx = max(start_idx, index_of_col(end_col));
  let (_, rest) = Util.Unicode.split_nth(line, start_idx);
  fst(Util.Unicode.split_nth(rest, end_idx - start_idx));
};

/* Everything in `line` from `start_col` onwards. */
let suffix_from_column = (line: string, start_col: int): string =>
  snd(
    Util.Unicode.split_nth(
      line,
      Util.Unicode.Width.column_to_grapheme_index(line, max(0, start_col)),
    ),
  );

let warning_string = (item: Language.Warning.list_item): string =>
  switch (item) {
  | Pat(UnusedVar(name)) => "unused variable: " ++ name
  | TPat(NonContractive(name)) => "type " ++ name ++ " is defined as itself"
  | Typ(NonContractive(name)) =>
    "recursive type rec " ++ name ++ " is defined as itself"
  };

let location = (~path: string, { row, col }: Util.Point.t): string =>
  path ++ ":" ++ string_of_int(row + 1) ++ ":" ++ string_of_int(col + 1);

/* Format a single diagnostic (error or warning) in Rust-style with source
   context. `severity` is the header prefix ("error" / "warning"). `fallback`
   is appended after the header when no source position can be resolved
   (used by errors to print the offending term). */
let format_diagnostic =
    (
      ~severity: string,
      ~message: string,
      ~fallback: option(string)=?,
      ~source: string,
      ~path: string,
      span: option(Haz3lcore.Measured.measurement),
    )
    : string => {
  let header = severity ++ ": " ++ message;
  switch (span) {
  | Some({ origin, last }) =>
    let lines = lines_of_string(source);
    let row = origin.row;
    let col = origin.col;
    let len =
      if (origin.row == last.row) {
        last.col - origin.col;
      } else {
        1;
      };
    let line_num = row + 1;
    let line_num_str = string_of_int(line_num);
    let padding = String.make(String.length(line_num_str), ' ');
    let source_line =
      if (row >= 0 && row < Array.length(lines)) {
        lines[row];
      } else {
        "<source unavailable>";
      };
    let arrow = padding ++ " --> " ++ location(~path, origin);
    let separator = padding ++ " |";
    let code_line = line_num_str ++ " | " ++ source_line;
    let caret_line = padding ++ " | " ++ make_caret_line(col, len);
    String.concat(
      ~sep="\n",
      [header, arrow, separator, code_line, caret_line],
    );
  | None =>
    switch (fallback) {
    | Some(extra) => header ++ "\n  " ++ extra
    | None => header
    }
  };
};

/* A term with no syntax of its own in `measured`, as parentheses that a
   projector's invocation stands for, is reported at the nearest enclosing term
   that has some. */
let located_id =
    (
      ~info_map: Language.Statics.Map.t,
      measured: Haz3lcore.Measured.t,
      info: Language.Info.t,
    ) => {
  let id = Language.Info.id_of(info);
  Haz3lcore.ErrorSites.located(~info_map, ~measured, id)
  |> Option.value(~default=id);
};

type error = {
  message: string,
  origin: option(Util.Point.t),
  report: string,
};

let error =
    (
      ~source: string,
      ~path: string,
      ~message: string,
      ~fallback: option(string)=?,
      span: option(Haz3lcore.Measured.measurement),
    )
    : error => {
  message,
  origin:
    Option.map(~f=(s: Haz3lcore.Measured.measurement) => s.origin, span),
  report:
    format_diagnostic(
      ~severity="error",
      ~message,
      ~fallback?,
      ~source,
      ~path,
      span,
    ),
};

let in_source_order = (errors: list(error)): list(error) =>
  List.stable_sort(
    ~compare=(a, b) => Poly.compare(a.origin, b.origin),
    errors,
  );

/* Delimiters the text leaves out. The parser completes the program for
   statics, so statics does not mark these. */
let syntax_errors =
    (
      ~source: string,
      ~path: string,
      measured: Haz3lcore.Measured.t,
      segment: Haz3lcore.Segment.t,
    )
    : list(error) => {
  let incomplete_tiles =
    Haz3lcore.Segment.incomplete_tiles_deep(segment)
    |> List.map(~f=(t: Haz3lcore.Tile.t) =>
         error(
           ~source,
           ~path,
           ~message=Haz3lcore.ProblemCollection.incomplete_description(t),
           Haz3lcore.Measured.find_by_id(t.id, measured),
         )
       );
  let unclosed_at_end =
    Haz3lcore.Token.unclosed_at_end(source)
    |> Option.map(~f=((before, delimiter)) => {
         let lines = lines_of_string(before);
         let row = Array.length(lines) - 1;
         let col = Util.Unicode.Width.columns_of_string(lines[row]);
         let origin: Util.Point.t = {
           row,
           col,
         };
         error(
           ~source,
           ~path,
           ~message="Incomplete: missing " ++ String.make(1, delimiter),
           Some({
             origin,
             last: {
               row,
               col: col + 1,
             },
           }),
         );
       });
  incomplete_tiles @ Option.to_list(unclosed_at_end);
};

/* A term is in the map under each of its ids, a large tuple under many, and
   is formatted once, for the one that stands for it (Map.error_ids). Two terms
   can print the same text, and both are kept. */
let static_errors =
    (
      ~source: string,
      ~path: string,
      ~info_map: Language.Statics.Map.t,
      measured: Haz3lcore.Measured.t,
    )
    : list(error) =>
  Language.(
    Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
      if (Info.is_error(info) && Id.equal(id, Info.id_of(info))) {
        let diagnostic =
          error(
            ~source,
            ~path,
            ~message=
              Haz3lcore.ErrorPrint.string_of_marks(
                info,
                Info.marks_of(info),
              ),
            ~fallback=
              "in term: " ++ Haz3lcore.ErrorPrint.term_string_of(info),
            Haz3lcore.Measured.find_by_id(
              located_id(~info_map, measured, info),
              measured,
            ),
          );
        [diagnostic, ...acc];
      } else {
        acc;
      }
    )
    |> List.sort(~compare=Poly.compare)
  );

let errors =
    (
      ~source: string,
      ~path: string,
      ~info_map: Language.Statics.Map.t,
      measured: Haz3lcore.Measured.t,
      segment: Haz3lcore.Segment.t,
    )
    : list(error) =>
  in_source_order(
    syntax_errors(~source, ~path, measured, segment)
    @ static_errors(~source, ~path, ~info_map, measured),
  );

let format_warning_with_location =
    (
      ~source: string,
      ~path: string,
      ~info_map: Language.Statics.Map.t,
      measured: Haz3lcore.Measured.t,
      info: Language.Info.t,
    )
    : option(string) =>
  Language.(
    switch (Info.warnings_of(info)) {
    | [] => None
    | warnings =>
      let message =
        warnings |> List.map(~f=warning_string) |> String.concat(~sep="; ");
      Some(
        format_diagnostic(
          ~severity="warning",
          ~message,
          ~source,
          ~path,
          Haz3lcore.Measured.find_by_id(
            located_id(~info_map, measured, info),
            measured,
          ),
        ),
      );
    }
  );

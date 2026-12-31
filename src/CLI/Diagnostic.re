// Diagnostic.re: shared Rust-style diagnostic formatting for the CLI.
//
// Centralizes the source-location lookup, gutter/caret rendering, and
// severity-prefix machinery used by every command that surfaces statics
// output to the terminal. Callers supply the original program text, the
// path string used in headers, a SourceSpans.t for id->position lookups, and
// either an `Info.t` (for the error/warning variants) or a raw message.

let lines_of_string = (s: string): array(string) =>
  Array.of_list(String.split(Util.StringUtil.unix_linebreaks(s), ~on='\n'));

/* Source positions are display COLUMNS (a wide cluster counts two, same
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
      ~lines: array(string),
      ~path: string,
      span: option(Haz3lcore.Measured.measurement),
    )
    : string => {
  let header = severity ++ ": " ++ message;
  switch (span) {
  | Some({ origin, last }) =>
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

/* A term with no syntax of its own in `spans`, as parentheses that a
   projector's invocation stands for, is reported at the nearest enclosing term
   that has some. */
let span = (~info_map, spans, id) => {
  let find = id => Haz3lcore.SourceSpans.find(id, spans);
  Haz3lcore.ErrorSites.located_by(
    ~info_map,
    ~is_measured=id => Option.is_some(find(id)),
    id,
  )
  |> Option.bind(~f=find);
};

type error = {
  message: string,
  origin: option(Util.Point.t),
  report: string,
};

let error =
    (
      ~lines: array(string),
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
      ~lines,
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
let syntax_errors = (~lines, ~path, ~unclosed, spans, segment) => {
  let incomplete_tiles =
    Haz3lcore.Segment.incomplete_tiles_deep(segment)
    |> List.map(~f=(t: Haz3lcore.Tile.t) =>
         error(
           ~lines,
           ~path,
           ~message=Haz3lcore.ProblemCollection.incomplete_description(t),
           Haz3lcore.SourceSpans.find(t.id, spans),
         )
       );
  let unclosed_at_end =
    Option.map(
      unclosed,
      ~f=((before, delimiter)) => {
        let { row, col }: Util.Point.t =
          Haz3lcore.SourceSpans.advance(
            Util.Point.zero,
            Util.StringUtil.unix_linebreaks(before),
          );
        error(
          ~lines,
          ~path,
          ~message="Incomplete: missing " ++ String.make(1, delimiter),
          Some({
            origin: {
              row,
              col,
            },
            last: {
              row,
              col: col + 1,
            },
          }),
        );
      },
    );
  incomplete_tiles @ Option.to_list(unclosed_at_end);
};

/* Statics selects one id per term, including derivations whose errors are
   recorded separately from the usual marks. Keep equal messages at distinct
   sites, with deterministic order for ties. */
let errors = (~lines, ~path, ~unclosed, ~info_map, spans, segment) => {
  open Language;
  let static_errors =
    Statics.Map.error_ids(info_map)
    |> List.map(~f=id => {
         let info = Id.Map.find_exn(info_map, id);
         error(
           ~lines,
           ~path,
           ~message=
             Haz3lcore.ErrorPrint.string_of_marks(info, Info.marks_of(info)),
           ~fallback="in term: " ++ Haz3lcore.ErrorPrint.term_string_of(info),
           span(~info_map, spans, id),
         );
       })
    |> List.sort(~compare=Poly.compare);
  in_source_order(
    syntax_errors(~lines, ~path, ~unclosed, spans, segment) @ static_errors,
  );
};

let warnings = (~lines, ~path, ~info_map, spans) => {
  Language.(
    Statics.Map.warning_ids(info_map)
    |> List.map(~f=id => {
         let message =
           Id.Map.find_exn(info_map, id)
           |> Info.warnings_of
           |> List.map(~f=warning_string)
           |> String.concat(~sep="; ");
         format_diagnostic(
           ~severity="warning",
           ~message,
           ~lines,
           ~path,
           span(~info_map, spans, id),
         );
       })
    |> List.sort(~compare=String.compare)
  );
};

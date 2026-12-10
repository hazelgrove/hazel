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

/* Format a single diagnostic (error or warning) in Rust-style with source
   context. `severity` is the header prefix ("error" / "warning"). `fallback`
   is appended after the header when no source position can be resolved
   (used by errors to print the offending term). */
/* Every id of the diagnosed term, so the caret spans the whole term (an
   infix form such as `m.x` or `a + b` includes its operands) rather than
   only the tile carrying the term's own id. */
let ids_of_info = (info: Language.Info.t): list(Util.Id.t) =>
  switch (Language.Info.any_of(info)) {
  | None => [Language.Info.id_of(info)]
  | Some(any) =>
    let ids = ref([]);
    let _ =
      Language.Grammar.map_any_annotation(
        (ann: Language.IdTagged.IdTag.t) => {
          ids := ann.ids @ ids^;
          ann;
        },
        any,
      );
    List.is_empty(ids^) ? [Language.Info.id_of(info)] : ids^;
  };

/* The smallest span covering the measured positions of [ids]. */
let span_of_ids =
    (measured: Haz3lcore.Measured.t, ids: list(Util.Id.t))
    : option((Haz3lcore.Measured.Point.t, Haz3lcore.Measured.Point.t)) => {
  let before = (a: Haz3lcore.Measured.Point.t, b: Haz3lcore.Measured.Point.t) =>
    a.row < b.row || a.row == b.row && a.col <= b.col;
  /* Only ids with a measurement: find_by_id warns on a miss, and a term
     inside a folded projector has none. */
  let measured_id = id =>
    Util.Id.Map.mem(measured.tiles, id)
    || Util.Id.Map.mem(measured.grout, id)
    || Util.Id.Map.mem(measured.secondary, id)
    || Util.Id.Map.mem(measured.projectors, id);
  ids
  |> List.filter(~f=measured_id)
  |> List.filter_map(~f=id => Haz3lcore.Measured.find_by_id(id, measured))
  |> List.fold_left(
       ~f=
         (acc, m: Haz3lcore.Measured.measurement) =>
           switch (acc) {
           | None => Some((m.origin, m.last))
           | Some((origin, last)) =>
             Some((
               before(m.origin, origin) ? m.origin : origin,
               before(last, m.last) ? m.last : last,
             ))
           },
       ~init=None,
     );
};

let format_diagnostic_with_location =
    (
      ~severity: string,
      ~message: string,
      ~fallback: option(string)=?,
      ~source: string,
      ~path: string,
      measured: Haz3lcore.Measured.t,
      ids: list(Util.Id.t),
    )
    : string => {
  let header = severity ++ ": " ++ message;
  switch (span_of_ids(measured, ids)) {
  | Some((origin, last)) =>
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
    let location =
      padding
      ++ " --> "
      ++ path
      ++ ":"
      ++ line_num_str
      ++ ":"
      ++ string_of_int(col + 1);
    let separator = padding ++ " |";
    let code_line = line_num_str ++ " | " ++ source_line;
    let caret_line = padding ++ " | " ++ make_caret_line(col, len);
    String.concat(
      ~sep="\n",
      [header, location, separator, code_line, caret_line],
    );
  | None =>
    switch (fallback) {
    | Some(extra) => header ++ "\n  " ++ extra
    | None => header
    }
  };
};

/* Syntax a projector folds away has no position of its own: report it where
   the editor shows it, at the nearest enclosing term that has one. */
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

/* The whole span of the term when the editor shows it, else the nearest
   enclosing term that has a position. */
let located_ids =
    (
      ~info_map: Language.Statics.Map.t,
      measured: Haz3lcore.Measured.t,
      info: Language.Info.t,
    ) => {
  let ids = ids_of_info(info);
  switch (span_of_ids(measured, ids)) {
  | Some(_) => ids
  | None => [located_id(~info_map, measured, info)]
  };
};

let format_error_with_location =
    (
      ~source: string,
      ~path: string,
      ~info_map: Language.Statics.Map.t,
      measured: Haz3lcore.Measured.t,
      info: Language.Info.t,
    )
    : option(string) =>
  Language.(
    switch (Info.marks_of(info)) {
    | [] => None
    | marks =>
      let message = Haz3lcore.ErrorPrint.string_of_marks(info, marks);
      let fallback = "in term: " ++ Haz3lcore.ErrorPrint.term_string_of(info);
      Some(
        format_diagnostic_with_location(
          ~severity="error",
          ~message,
          ~fallback,
          ~source,
          ~path,
          measured,
          located_ids(~info_map, measured, info),
        ),
      );
    }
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
        format_diagnostic_with_location(
          ~severity="warning",
          ~message,
          ~source,
          ~path,
          measured,
          located_ids(~info_map, measured, info),
        ),
      );
    }
  );

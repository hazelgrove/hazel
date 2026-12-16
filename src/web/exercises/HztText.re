/*
 * HztText: the section syntax shared by Hazel's .hzt sources -- tutorial
 * lessons (TutorialText, hazel-programs/tutorial) and exercises
 * (ExerciseText, hazel-programs/exercises).
 *
 * A file is a sequence of sections. A marker line opens one: a line starting
 * at column 0 with `@name`, or `@name <argument>` (separated by spaces or
 * tabs) for a marker that takes an argument (an exercise's `@bug <hint>`).
 * Every line after it, up to the next marker line, is the section's body.
 * Lines before the first marker belong to the reader's default section.
 *
 * Every column-0 `@name` line is a marker: an unknown name (or an argument
 * for a marker that takes none) or a second section for a non-repeatable
 * marker is an error. A column-0 line starting with `@@` is an escape: it
 * is always body text with one leading `@` dropped (`@@test` reads as
 * `@test`, `@@@y` as `@@y`), and writers double the leading `@` on every
 * column-0 body line that starts with `@` (`escape_body`). A hand-written
 * program line starting with Hazel's list append may also write `@ xs`
 * (space after `@`), which is not marker-shaped.
 */

type section('m) = {
  marker: 'm,
  /* the trimmed text after `@name ` on the marker line; "" if none */
  arg: string,
  /* the body, one entry per line, in file order */
  lines: list(string),
};

let is_hspace = (c: char): bool =>
  Char.equal(c, ' ') || Char.equal(c, '\t');

let is_blank = (line: string): bool => String.is_empty(String.strip(line));

/* A column-0 line starting with `@@` is an escaped body line (never a
   marker): drop one leading `@`. */
let unescape_line = (line: string): option(string) =>
  String.is_prefix(line, ~prefix="@@")
    ? Some(String.sub(line, ~pos=1, ~len=String.length(line) - 1)) : None;

/* Inverse of `unescape_line` for writers: double the leading `@` on every
   column-0 body line that starts with `@`. */
let escape_body = (body: string): string =>
  body
  |> String.split(~on='\n')
  |> List.map(~f=line =>
       String.is_prefix(line, ~prefix="@") ? "@" ++ line : line
     )
  |> String.concat(~sep="\n");

/* `@name` / `@name arg` at column 0 split into (name, arg), or None if the
   line is not shaped like a marker line. */
let split_marker_line = (line: string): option((string, string)) => {
  let t = String.rstrip(line);
  let n = String.length(t);
  if (n < 2 || !Char.equal(t.[0], '@')) {
    None;
  } else {
    switch (String.lfindi(t, ~f=(_, c) => is_hspace(c))) {
    | None => Some((String.sub(t, ~pos=1, ~len=n - 1), ""))
    | Some(1) => None
    | Some(i) =>
      Some((
        String.sub(t, ~pos=1, ~len=i - 1),
        String.strip(String.sub(t, ~pos=i, ~len=n - i)),
      ))
    };
  };
};

/* The file's sections in order. `marker_of(name, arg)` says whether
   `@name` (with the rest of its line, `arg`) opens a section, and which.
   Any marker-shaped line (`@name` at column 0) that `marker_of` rejects, or
   that repeats a marker for which `repeatable` is false, returns `Error`.
   A file with text before its first marker starts with a `default`
   section; one without starts with its first marker. */
let sections =
    (
      ~marker_of: (string, string) => option('m),
      ~equal: ('m, 'm) => bool,
      ~repeatable: 'm => bool,
      ~default: 'm,
      content: string,
    )
    : result(list(section('m)), string) => {
  let close = (cur, acc) => [
    {
      ...cur,
      lines: List.rev(cur.lines),
    },
    ...acc,
  ];
  let result =
    content
    |> Util.StringUtil.replace(Util.StringUtil.regexp("\r\n?"), _, "\n")
    |> String.split(~on='\n')
    |> List.fold_result(
         ~f=
           ((acc, cur, seen), line) =>
             switch (unescape_line(line)) {
             | Some(body_line) =>
               Ok((
                 acc,
                 {
                   ...cur,
                   lines: [body_line, ...cur.lines],
                 },
                 seen,
               ))
             | None =>
               switch (split_marker_line(line)) {
               | None =>
                 Ok((
                   acc,
                   {
                     ...cur,
                     lines: [line, ...cur.lines],
                   },
                   seen,
                 ))
               | Some((name, arg)) =>
                 switch (marker_of(name, arg)) {
                 | None =>
                   if (!String.is_empty(arg)
                       && Option.is_some(marker_of(name, ""))) {
                     Error("@" ++ name ++ " does not take an argument");
                   } else {
                     Error("unknown marker @" ++ name);
                   }
                 | Some(marker) =>
                   let seen =
                     List.is_empty(acc)
                     && !List.for_all(cur.lines, ~f=is_blank)
                       ? [cur.marker, ...seen] : seen;
                   if (!repeatable(marker) && List.mem(seen, marker, ~equal)) {
                     Error("@" ++ name ++ " appears twice");
                   } else {
                     Ok((
                       close(cur, acc),
                       {
                         marker,
                         arg,
                         lines: [],
                       },
                       [marker, ...seen],
                     ));
                   };
                 }
               }
             },
         ~init=(
           [],
           {
             marker: default,
             arg: "",
             lines: [],
           },
           [],
         ),
       );
  Result.map(result, ~f=((acc, cur, _seen)) =>
    switch (List.rev(close(cur, acc))) {
    /* an empty preamble is not a section */
    | [{lines, _}, ...rest] when List.for_all(lines, ~f=is_blank) => rest
    | all => all
    }
  );
};

/* Prose (a title, a markdown prompt): the lines, trimmed as a whole. */
let prose = (lines: list(string)): string =>
  String.strip(String.concat(~sep="\n", lines));

/* Program text: the lines without the blank lines that separate sections
   (leading and trailing ones), and otherwise as written -- indentation is
   the text's own spaces. */
let code = (lines: list(string)): string => {
  let rec drop_blank =
    fun
    | [l, ...ls] when is_blank(l) => drop_blank(ls)
    | ls => ls;
  lines
  |> drop_blank
  |> List.rev
  |> drop_blank
  |> List.rev
  |> String.concat(~sep="\n");
};

/* Space/tab/newline-separated tokens (a `@flags` or `@points` body). */
let tokens = (lines: list(string)): list(string) =>
  lines
  |> List.concat_map(~f=String.split_on_chars(~on=[' ', '\t']))
  |> List.map(~f=String.strip)
  |> List.filter(~f=t => !String.is_empty(t));

/* `key=value` -> Some((key, value)); a token without `=` -> None. */
let key_value = (token: string): option((string, string)) =>
  switch (String.index(token, '=')) {
  | None => None
  | Some(i) =>
    Some((
      String.sub(token, ~pos=0, ~len=i),
      String.sub(token, ~pos=i + 1, ~len=String.length(token) - i - 1),
    ))
  };

/* Fast-first text->zipper (FastParse, then the recovering parser); a
   total parse failure loads an empty buffer rather than failing boot, and
   says so on stderr (diagnostics stay off a CLI's stdout). */
let zipper_of = (~source: string, text: string): Haz3lcore.Zipper.t =>
  switch (Haz3lcore.PersistentZipper.parse_text(~source, ~root=Exp, text)) {
  | Some(z) => z
  | None =>
    prerr_endline("PARSE FAILED (" ++ source ++ ")");
    Haz3lcore.Zipper.init();
  };

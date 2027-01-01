/* The section syntax shared by exercise and tutorial .hzt files. */
type section('m) = {
  marker: 'm,
  line: int, /* one-based marker line, or zero for markerless content */
  arg: string,
  lines: list(string),
};

let error = (rel, line, msg) =>
  failwith(Printf.sprintf("%s:%d: %s", rel, line, msg));

let section = (~arg="", name, body) => {
  let escape = line =>
    String.is_prefix(line, ~prefix="@") ? "@" ++ line : line;
  let escaped =
    String.split(body, ~on='\n')
    |> List.map(~f=escape)
    |> String.concat(~sep="\n");
  "@"
  ++ name
  ++ (String.is_empty(arg) ? "" : " " ++ arg)
  ++ "\n"
  ++ escaped
  ++ "\n";
};

let body = lines => String.concat(~sep="\n", lines);

let marker_line = line => {
  let t = String.drop_prefix(line, 1) |> String.rstrip;
  switch (
    String.lfindi(t, ~f=(_, c) => Char.equal(c, ' ') || Char.equal(c, '\t'))
  ) {
  | None => (t, "")
  | Some(i) => (
      String.prefix(t, i),
      String.strip(String.drop_prefix(t, i)),
    )
  };
};

/* Each body line has a terminator. Exactly one empty line immediately
   before another marker is a separator, if present. Further empty lines,
   and all empty lines at EOF, belong to the body. */
let sections =
    (
      ~indented_markers=false,
      ~rel,
      ~marker_of,
      ~default,
      ~repeatable,
      ~equal,
      content,
    ) => {
  let close = (~last, cur, acc) => {
    let lines =
      switch (cur.lines) {
      | ["", ...rest] when !last => rest
      | ls => ls
      };
    if (cur.line == 0
        && List.for_all(lines, ~f=l => String.is_empty(String.strip(l)))) {
      acc;
    } else {
      [
        {
          ...cur,
          lines: List.rev(lines),
        },
        ...acc,
      ];
    };
  };
  let content = Util.StringUtil.unix_linebreaks(content);
  let (acc, cur) =
    Util.StringUtil.strip_final_newline(content)
    |> String.split(~on='\n')
    |> List.foldi(
         ~init=(
           [],
           {
             marker: default,
             line: 0,
             arg: "",
             lines: [],
           },
         ),
         ~f=(i, (acc, cur), raw) => {
           let line = i + 1;
           let add = s => (
             acc,
             {
               ...cur,
               lines: [s, ...cur.lines],
             },
           );
           /* Old lessons allowed indentation before a complete marker.
              Other indented lines, including Hazel's @ operator, are content. */
           let raw =
             if (indented_markers) {
               let trimmed = String.strip(raw);
               if (String.is_prefix(trimmed, ~prefix="@")
                   && Option.is_some(
                        marker_of(String.drop_prefix(trimmed, 1), ""),
                      )) {
                 trimmed;
               } else {
                 raw;
               };
             } else {
               raw;
             };
           if (String.is_prefix(raw, ~prefix="@@")) {
             add(String.drop_prefix(raw, 1));
           } else if (String.is_prefix(raw, ~prefix="@")) {
             let (name, arg) = marker_line(raw);
             let marker =
               switch (marker_of(name, arg)) {
               | Some(m) => m
               | None =>
                 error(
                   rel,
                   line,
                   "unexpected "
                   ++ raw
                   ++ ", expected a section marker or @@ for literal @",
                 )
               };
             let acc = close(~last=false, cur, acc);
             if (!repeatable(marker)
                 && List.exists(acc, ~f=s => equal(s.marker, marker))) {
               error(
                 rel,
                 line,
                 "duplicate @" ++ name ++ ", expected only one section",
               );
             };
             (
               acc,
               {
                 marker,
                 line,
                 arg,
                 lines: [],
               },
             );
           } else {
             add(raw);
           };
         },
       );
  List.rev(close(~last=true, cur, acc));
};

/* Keep the location of each option even when the settings span lines. */
let settings = (~rel, ~keys, ~switches=[], s) =>
  s.lines
  |> List.concat_mapi(~f=(i, line) =>
       String.split_on_chars(line, ~on=[' ', '\t'])
       |> List.filter_map(~f=tok =>
            String.is_empty(tok) ? None : Some((s.line + i + 1, tok))
          )
     )
  |> List.fold(
       ~init=[],
       ~f=(acc, (line, tok)) => {
         let (key, value) =
           switch (String.lsplit2(tok, ~on='=')) {
           | Some((k, v))
               when
                 List.mem(keys, k, ~equal=String.equal)
                 && !String.is_empty(v) => (
               k,
               v,
             )
           | None when List.mem(switches, tok, ~equal=String.equal) => (
               tok,
               "",
             )
           | Some(_)
           | None =>
             error(
               rel,
               line,
               "unexpected "
               ++ tok
               ++ ", expected "
               ++ String.concat(
                    ~sep=", ",
                    switches @ List.map(keys, ~f=k => k ++ "=<value>"),
                  ),
             )
           };
         if (List.Assoc.mem(acc, key, ~equal=String.equal)) {
           error(
             rel,
             line,
             "duplicate " ++ key ++ ", expected only one value",
           );
         };
         [(key, (line, value)), ...acc];
       },
     );

let number = (~rel, key, (line, value)) =>
  switch (Int.of_string_opt(value)) {
  | Some(n) when n >= 0 && String.for_all(value, ~f=Char.is_digit) => n
  | Some(_)
  | None =>
    error(
      rel,
      line,
      key ++ "=" ++ value ++ ", expected a nonnegative integer",
    )
  };

let id = (~rel, (line, value)) =>
  switch (Haz3lcore.Id.of_string(value)) {
  | Some(id) when String.Caseless.equal(value, Haz3lcore.Id.to_string(id)) => id
  | Some(_)
  | None => error(rel, line, "expected id=<uuid>, got id=" ++ value)
  };

/* parse_text consumes the writer's final newline. Supply that terminator
   separately so even a program ending in a blank line survives. */
let zipper_of = (~source, text) =>
  switch (
    Haz3lcore.PersistentZipper.parse_text(~source, ~root=Exp, text ++ "\n")
  ) {
  | Some(z) => z
  | None => failwith(source ++ ": expected a Hazel program")
  };

/* Compare stored programs independently of freshly allocated piece IDs. */
open Haz3lcore;
let rec equal_segment = (a: Base.segment, b: Base.segment) =>
  List.equal(equal_piece, a, b)
and equal_piece = (a: Base.piece, b: Base.piece) =>
  switch (a, b) {
  | (Tile(t1), Tile(t2)) =>
    Poly.equal(t1.form, t2.form)
    && List.equal(equal_segment, t1.children, t2.children)
    && Mold.equal(Tile.mold(t1), Tile.mold(t2))
    && List.equal(Int.equal, t1.shards, t2.shards)
  | (Grout(g1), Grout(g2)) =>
    Grout.equal_shape(g1.shape, g2.shape) && Int.equal(g1.spaces, g2.spaces)
  | (Secondary(s1), Secondary(s2)) =>
    Language.Secondary.equal_secondary_content(s1.content, s2.content)
  | (Projector(p1), Projector(p2)) =>
    ProjectorCore.Kind.equal(p1.kind, p2.kind)
    && String.equal(p1.model, p2.model)
    && equal_piece(p1.syntax, p2.syntax)
  /* Each constructor matches itself above. Any remaining pair has
     different constructors, and a new left constructor must be handled. */
  | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) => false
  };

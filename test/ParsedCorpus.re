/* Memoized typing parse in file mode, shared by the tests that parse the slide
 * corpus. MenhirCorpus and DocSlides.ReparseBackuptext ask different questions
 * of the same programs, but both need the typing parser's segment and it is the
 * dominant cost in each; without this they parse everything twice.
 *
 * Callers pass whatever text they have and normalization happens here, because
 * a raw .hz file and the slide's backup_text differ by indentation and a
 * trailing newline even when they are the same program. Normalizing the way the
 * load path does is what makes the two agree on a key.
 *
 * Keyed on (root, normalized text), so this is a memo on a pure function: a
 * caller cannot observe a segment parsed from anything but its own input. */

let normalize = (s: string): string =>
  s |> Util.StringUtil.trim_leading |> Util.StringUtil.strip_final_newline;

let cache:
  Hashtbl.t((Haz3lcore.Sort.t, string), option(Haz3lcore.Segment.t)) =
  Hashtbl.Poly.create(~size=64, ());

let to_segment =
    (~root: Haz3lcore.Sort.t, text: string): option(Haz3lcore.Segment.t) => {
  let text = normalize(text);
  let key = (root, text);
  switch (Hashtbl.find(cache, key)) {
  | Some(seg) => seg
  | None =>
    /* A file already contains its grouping parens. Typing a new probe
       around x + y would insert a pair that Menhir never saw. */
    let seg =
      Haz3lcore.Parser.to_zipper(~loading=true, text, ~root)
      |> Option.map(~f=Haz3lcore.Zipper.unselect_and_zip(~erase_buffer=true));
    Hashtbl.set(cache, ~key, ~data=seg);
    seg;
  };
};

let rec find_hz = (dir: string): list(string) =>
  switch (Stdlib.Sys.readdir(dir)) {
  | entries =>
    entries
    |> Array.to_list
    |> List.concat_map(~f=entry => {
         let path = Filename.concat(dir, entry);
         switch (Stdlib.Sys.is_directory(path)) {
         | true => find_hz(path)
         | false => Filename.check_suffix(entry, ".hz") ? [path] : []
         | exception _ => []
         };
       })
  | exception _ => []
  };

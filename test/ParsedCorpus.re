/* The corpus of programs that several tests read. */

/* As the load path does: a raw .hz file and the slide's backup_text differ by
   indentation and a trailing newline even when they are the same program. */
let normalize = (s: string): string =>
  s |> Util.StringUtil.trim_leading |> Util.StringUtil.strip_final_newline;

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

/* Unlike find_hz, these suites require sorted traversal and propagate I/O errors. */
let rec hz_files = dir =>
  Stdlib.Sys.readdir(dir)
  |> Array.to_list
  |> List.sort(~compare=String.compare)
  |> List.concat_map(~f=f => {
       let path = Filename.concat(dir, f);
       Stdlib.Sys.is_directory(path)
         ? hz_files(path) : Filename.check_suffix(f, ".hz") ? [path] : [];
     });

let concat_map_elaborated = (~f) => {
  Haz3lcore.(
    Language.(
      switch (
        List.find(
          ~f=Stdlib.Sys.file_exists,
          ["hazel-programs", "../../../hazel-programs"],
        )
      ) {
      | None => []
      | Some(root) =>
        hz_files(root)
        |> List.concat_map(~f=file => {
             let text = In_channel.read_all(file);
             switch (
               PersistentZipper.parse_text(~source="t", ~root=Exp, text)
             ) {
             | None => []
             | Some(z) =>
               let MakeTerm.{ term, _ } =
                 MakeTerm.from_zip_for_sem(z, ~root=Exp);
               let (info_map, exp) =
                 Statics.mk(
                   CoreSettings.on,
                   Builtins.ctx_init(Some(Int)),
                   term,
                 );
               f(Filename.basename(file), info_map, exp);
             };
           })
      }
    )
  );
};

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

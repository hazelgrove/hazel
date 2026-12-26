/* Dune runs in its build tree. Prefer an existing file, then a directory
   where an update can write a golden for the first time. */
let path = name => {
  let dirs =
    List.map(["", "../", "../../", "../../../", "../../../../"], ~f=prefix =>
      prefix ++ "test/goldens"
    );
  let file = dir => Filename.concat(dir, name);
  switch (List.find(List.map(dirs, ~f=file), ~f=Stdlib.Sys.file_exists)) {
  | Some(path) => path
  | None =>
    switch (List.find(dirs, ~f=Stdlib.Sys.file_exists)) {
    | Some(dir) => file(dir)
    | None => failwith("cannot locate test/goldens/" ++ name)
    }
  };
};

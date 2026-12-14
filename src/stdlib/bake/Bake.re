/* Bakes the Hazel-source standard library (plans/stdlib.md §2) at build
   time; LibraryBake does the work. usage: bake <blob> <text> <folder>,
   the world tree's source folder, whose top-level files are the library
   in its order (WorldFolder); or bake <blob> <text> <file.hz>...
   writes base64 Marshal of Library.baked (and, at <blob>.digest, the
   Marshal's digest, which the app's build checks a served blob against),
   and the concatenated source the app shows as the library document */
open Haz3lcore;

let read = path =>
  Stdlib.In_channel.with_open_bin(path, Stdlib.In_channel.input_all);

let write = (path, s) =>
  Stdlib.Out_channel.with_open_bin(path, oc =>
    Stdlib.Out_channel.output_string(oc, s)
  );

let write_base64 = (path, v) => {
  let raw = Marshal.to_string(v, []);
  write(
    path,
    Js_of_ocaml.Js.to_string(
      Js_of_ocaml.Js.Unsafe.global##btoa(Js_of_ocaml.Js.bytestring(raw)),
    ),
  );
  write(path ++ ".digest", Stdlib.Digest.to_hex(Stdlib.Digest.string(raw)));
};

let () =
  switch (Array.to_list(Stdlib.Sys.argv)) {
  | [_, out, text_out, ...args] when !List.is_empty(args) =>
    let files =
      switch (args) {
      | [dir] when Stdlib.Sys.is_directory(dir) => WorldFolder.library(dir)
      | files => files
      };
    let text =
      files
      |> List.map(~f=read)
      |> List.map(~f=String.strip)
      |> String.concat(~sep=";\n");
    switch (LibraryBake.of_text(~strict=true, text)) {
    | Error(msg) =>
      prerr_endline("bake: " ++ msg);
      exit(1);
    | Ok((baked, _, segment)) =>
      let kb = v =>
        Printf.sprintf(
          "%dKB",
          String.length(Marshal.to_string(v, [])) / 1024,
        );
      prerr_endline(
        Printf.sprintf(
          "bake: entries %dKB, definitions %dKB; segment %s",
          String.length(baked.entries) / 1024,
          Array.fold(baked.defs, ~init=0, ~f=(n, d: Language.Library.def) =>
            n + String.length(d.elab)
          )
          / 1024,
          kb(segment),
        ),
      );
      write_base64(out, baked);
      write(text_out, text);
    };
  | _ =>
    prerr_endline("usage: bake <blob> <text> <folder> | <file.hz>...");
    exit(2);
  };

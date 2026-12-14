open Haz3lcore;
open Language;

/* MEASUREMENT ONLY (branch measure/3265-gnome-world): Hazel's statics on big
   programs (Gnome World and Gnome Dig as slides, and the mega corpus), from
   scratch, with each way of finding a pattern's new bindings
   (Ctx.added_bindings_mode), alternated in one job so that every arm runs
   on the same runner. Runs only with STATICS_CORPUS=1. */

let now = (): float => Js_of_ocaml.Js.Unsafe.js_expr("performance.now()");

let programs = [
  ("gnome-world", "hazel-programs/docs/livelits/gnome-world.hz"),
  ("gnome-dig", "hazel-programs/docs/livelits/gnome-dig.hz"),
  ("mega-1k", "hazel-programs/mega/mega-1k.hz"),
  ("mega-2k", "hazel-programs/mega/mega-2k.hz"),
  ("mega-4k", "hazel-programs/mega/mega-4k.hz"),
];

let term_of = (src: string): Exp.t => {
  let seg = CorpusUtil.seg_of(src);
  let z = Zipper.insert_segment(Zipper.init(), seg, ~root=Exp);
  MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
};

let modes = [(1, "dev-lengths"), (2, "walk-3265"), (0, "size-2469")];

let time_program = ((name, path)) => {
  let src =
    switch (CorpusUtil.read_file(path)) {
    | Some(src) => Some(src)
    | None => CorpusUtil.read_file("../" ++ path)
    };
  switch (src) {
  | None => print_endline("STATICS-CORPUS-ERROR " ++ name ++ " unread")
  | Some(src) =>
    switch (term_of(src)) {
    | exception exn =>
      print_endline(
        "STATICS-CORPUS-ERROR " ++ name ++ " " ++ Printexc.to_string(exn),
      )
    | e =>
      let ctx0 = Builtins.ctx_init(Some(Int));
      let sizes = ref([]);
      /* six rounds, each arm once per round; the first is a warm-up */
      for (round in 0 to 5) {
        List.iter(
          ((mode, label)) => {
            Ctx.added_bindings_mode := mode;
            let t0 = now();
            let (_, _, m) =
              Statics.uexp_to_info_map(
                ~ctx=ctx0,
                ~ancestors=[],
                e,
                Id.Map.empty,
              );
            let ms = now() -. t0;
            let nodes = Id.Map.cardinal(m);
            sizes := [nodes, ...sizes^];
            if (round > 0) {
              print_endline(
                Printf.sprintf(
                  "STATICS-CORPUS program=%s chars=%d mode=%s round=%d nodes=%d ms=%.2f",
                  name,
                  String.length(src),
                  label,
                  round,
                  nodes,
                  ms,
                ),
              );
            };
          },
          modes,
        );
      };
      Ctx.added_bindings_mode := 0;
      if (List.length(List.sort_uniq(compare, sizes^)) > 1) {
        print_endline(
          "STATICS-CORPUS-ERROR " ++ name ++ " the arms' info maps differ",
        );
      };
    }
  };
};

let tests = (
  "StaticsCorpusTiming",
  [
    Alcotest.test_case("statics on big programs, by added_bindings", `Quick, () =>
      if (Sys.getenv_opt("STATICS_CORPUS") == Some("1")) {
        List.iter(time_program, programs);
      }
    ),
  ],
);

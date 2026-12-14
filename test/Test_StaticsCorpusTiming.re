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

/* STATICS_CORPUS=phases: a load, phase by phase, as the editor's tests do it:
   parse the text into a zipper (PersistentZipper.parse_text), build the term
   (MakeTerm), the statics with elaboration (Statics.mk), and evaluation
   (Evaluator.evaluate); three rounds per program, each from its own parse */
let phases = ((name, path)) => {
  let src =
    switch (CorpusUtil.read_file(path)) {
    | Some(src) => Some(src)
    | None => CorpusUtil.read_file("../" ++ path)
    };
  switch (src) {
  | None => print_endline("STATICS-PHASE-ERROR " ++ name ++ " unread")
  | Some(src) =>
    for (round in 1 to 3) {
      switch (
        {
          let t0 = now();
          let z =
            switch (PersistentZipper.parse_text(~source=name, ~root=Exp, src)) {
            | Some(z) => z
            | None => failwith("did not parse")
            };
          let t1 = now();
          let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
          let t2 = now();
          let (_, elab) =
            Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
          let t3 = now();
          let eval_ms =
            switch (Evaluator.evaluate(~env=Builtins.env_init, elab)) {
            | _ => now() -. t3
            | exception exn =>
              print_endline(
                "STATICS-PHASE-ERROR "
                ++ name
                ++ " evaluate: "
                ++ Printexc.to_string(exn),
              );
              (-1.);
            };
          (t1 -. t0, t2 -. t1, t3 -. t2, eval_ms);
        }
      ) {
      | (parse_ms, maketerm_ms, statics_ms, eval_ms) =>
        print_endline(
          Printf.sprintf(
            "STATICS-PHASE program=%s chars=%d round=%d parse_ms=%.1f maketerm_ms=%.1f statics_ms=%.1f eval_ms=%.1f",
            name,
            String.length(src),
            round,
            parse_ms,
            maketerm_ms,
            statics_ms,
            eval_ms,
          ),
        )
      | exception exn =>
        print_endline(
          "STATICS-PHASE-ERROR " ++ name ++ " " ++ Printexc.to_string(exn),
        )
      };
    }
  };
};

/* STATICS_CORPUS=maketerm-ab: MakeTerm with the completion's old appends and
   the new, alternated in one job, five rounds after a warm-up, each round on
   its own parse (MakeTerm memoizes on the zipper) */
let maketerm_ab = ((name, path)) => {
  let src =
    switch (CorpusUtil.read_file(path)) {
    | Some(src) => Some(src)
    | None => CorpusUtil.read_file("../" ++ path)
    };
  switch (src) {
  | None => print_endline("STATICS-MAKETERM-ERROR " ++ name ++ " unread")
  | Some(src) =>
    for (round in 0 to 5) {
      List.iter(
        ((old, label)) => {
          CanonicalCompletion.old_appends := old;
          switch (PersistentZipper.parse_text(~source=name, ~root=Exp, src)) {
          | None =>
            print_endline("STATICS-MAKETERM-ERROR " ++ name ++ " parse")
          | Some(z) =>
            let t0 = now();
            let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
            let ms = now() -. t0;
            if (round > 0) {
              print_endline(
                Printf.sprintf(
                  "STATICS-MAKETERM program=%s mode=%s round=%d ms=%.1f size=%d",
                  name,
                  label,
                  round,
                  ms,
                  String.length(Marshal.to_string(term, [])),
                ),
              );
            };
          };
        },
        [(true, "old-appends"), (false, "reversed")],
      );
    };
    CanonicalCompletion.old_appends := false;
  };
};

/* STATICS_CORPUS=jit: evaluation three ways on each program's elaboration,
   in one job: the interpreter (Evaluator.evaluate); hazel-jit's whole
   program, compiled to JavaScript (HazelJit.try_compile) and run, its first
   run and its steady run; and hazel-jit's mixed mode (HazelJitMixed.rewrite
   compiles the functions it can, the interpreter runs the rest) */
let jit = ((name, path)) => {
  let src =
    switch (CorpusUtil.read_file(path)) {
    | Some(src) => Some(src)
    | None => CorpusUtil.read_file("../" ++ path)
    };
  switch (src) {
  | None => print_endline("STATICS-JIT-ERROR " ++ name ++ " unread")
  | Some(src) =>
    switch (PersistentZipper.parse_text(~source=name, ~root=Exp, src)) {
    | None => print_endline("STATICS-JIT-ERROR " ++ name ++ " parse")
    | Some(z) =>
      let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
      let (_, elab) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
      for (round in 1 to 3) {
        let t0 = now();
        let interp_ok =
          switch (Evaluator.evaluate(~env=Builtins.env_init, elab)) {
          | _ => true
          | exception _ => false
          };
        let interp_ms = now() -. t0;
        let t0 = now();
        let compiled = HazelJit.try_compile(~env=Builtins.env_init, elab);
        let compile_ms = now() -. t0;
        let (whole, js_first, js_steady, js_note) =
          switch (compiled) {
          | Error(reason) => ("not-compiled", (-1.), (-1.), reason)
          | Ok(js_src) =>
            switch (Test_HazelJit_Agree.time_js(js_src)) {
            | (_, first, steady, n) => (
                "compiled",
                first,
                steady,
                Printf.sprintf("%d steady runs", n),
              )
            | exception exn => (
                "threw",
                (-1.),
                (-1.),
                Printexc.to_string(exn),
              )
            }
          };
        let t0 = now();
        let (mixed_ms, mixed_run_ms, mixed_fns, mixed_note) =
          switch (HazelJitMixed.rewrite(elab)) {
          | exception exn => (
              (-1.),
              (-1.),
              0,
              "rewrite: " ++ Printexc.to_string(exn),
            )
          | rewritten =>
            let rw_ms = now() -. t0;
            let fns = List.length(HazelJitMixed.compiled_names^);
            let t1 = now();
            switch (Evaluator.evaluate(~env=Builtins.env_init, rewritten)) {
            | _ => (rw_ms, now() -. t1, fns, "ran")
            | exception exn => (
                rw_ms,
                now() -. t1,
                fns,
                "run: " ++ Printexc.to_string(exn),
              )
            };
          };
        let clean = s => String.concat("_", String.split_on_char(' ', s));
        print_endline(
          Printf.sprintf(
            "STATICS-JIT program=%s round=%d interp_ms=%.1f interp_ok=%b whole=%s compile_ms=%.1f js_first_ms=%.2f js_steady_ms=%.3f mixed_rewrite_ms=%.1f mixed_run_ms=%.1f mixed_functions=%d note=%s mixed_note=%s",
            name,
            round,
            interp_ms,
            interp_ok,
            whole,
            compile_ms,
            js_first,
            js_steady,
            mixed_ms,
            mixed_run_ms,
            mixed_fns,
            clean(String.sub(js_note, 0, min(80, String.length(js_note)))),
            clean(
              String.sub(mixed_note, 0, min(80, String.length(mixed_note))),
            ),
          ),
        );
      };
    }
  };
};

/* STATICS_CORPUS=eval-show: each slide's evaluated result, printed (up to
   2,000 characters), to see what its last line evaluates to */
let eval_show = ((name, path)) => {
  let src =
    switch (CorpusUtil.read_file(path)) {
    | Some(src) => Some(src)
    | None => CorpusUtil.read_file("../" ++ path)
    };
  switch (src) {
  | None => print_endline("STATICS-RESULT-ERROR " ++ name ++ " unread")
  | Some(src) =>
    switch (PersistentZipper.parse_text(~source=name, ~root=Exp, src)) {
    | None => print_endline("STATICS-RESULT-ERROR " ++ name ++ " parse")
    | Some(z) =>
      let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
      let (_, elab) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
      switch (Evaluator.evaluate(~env=Builtins.env_init, elab)) {
      | (result, _) =>
        let shown =
          String.concat(" ", String.split_on_char('\n', Exp.show(result)));
        print_endline(
          "STATICS-RESULT program="
          ++ name
          ++ " "
          ++ String.sub(shown, 0, min(2000, String.length(shown))),
        );
      | exception exn =>
        print_endline(
          "STATICS-RESULT-ERROR " ++ name ++ " " ++ Printexc.to_string(exn),
        )
      };
    }
  };
};

let tests = (
  "StaticsCorpusTiming",
  [
    Alcotest.test_case("statics on big programs, by added_bindings", `Quick, () =>
      switch (Sys.getenv_opt("STATICS_CORPUS")) {
      | Some("1") => List.iter(time_program, programs)
      | Some("phases") => List.iter(phases, programs)
      | Some("maketerm-ab") => List.iter(maketerm_ab, programs)
      | Some("jit") => List.iter(jit, programs)
      | Some("dig-fix") =>
        phases(List.nth(programs, 1));
        eval_show(List.nth(programs, 1));
      | Some("eval-show") =>
        List.iter(
          eval_show,
          [List.nth(programs, 0), List.nth(programs, 1)],
        )
      | Some("phases-gw") =>
        phases(("gnome-world", "hazel-programs/docs/livelits/gnome-world.hz"))
      | _ => ()
      }
    ),
  ],
);

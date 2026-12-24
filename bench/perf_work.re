/* Evaluator work counts for the performance report: the steps the
   evaluator's trampoline takes on a cold run of each program named on the
   command line. What it measures, and how the report compares and flags
   counts: docs/performance.md.

   Programs are set up as the CLI and Test_PerfBudgets set them up
   (StandaloneProgram.prepare); parsing follows Test_Evaluator_IncrCorpus.

   Usage: node perf_work.bc.js [--step-limit N] [--out FILE] FILE_OR_DIR...
   Directories are searched recursively for .hz files. */

open Haz3lcore;
open Language;

let rec find_hz = (path: string): list(string) =>
  switch (Sys.is_directory(path)) {
  | true =>
    Sys.readdir(path)
    |> Array.to_list
    |> List.sort(compare)
    |> List.concat_map(entry => find_hz(Filename.concat(path, entry)))
  | false => Filename.check_suffix(path, ".hz") ? [path] : []
  /* e.g. a dangling symlink inside the corpus; a missing root is caught
     in main */
  | exception (Sys_error(_)) => []
  };

let read_file = (path: string): string => {
  let ic = open_in_bin(path);
  let s = really_input_string(ic, in_channel_length(ic));
  close_in(ic);
  s;
};

type outcome =
  | Steps(int)
  /* Did not finish within the step limit: likely a program that is meant
     to diverge or wait on input. Compared as a status, not a count. */
  | OverLimit
  | Unparsed
  | Failed(string);

/* Programs that have not finished after this many steps are recorded as
   over the limit, not counted. */
let default_step_limit = 20_000_000;

/* errors: set to the program's count of static errors, syntax this build
   does not know among them, if it gets as far as statics. */
let work_or_raise =
    (~step_limit: int, ~errors: ref(option(int)), path: string): outcome =>
  switch (
    read_file(path)
    |> Util.StringUtil.trim_leading
    /* as a slide or the CLI loads it: the fast parser, falling back to
       typing the text in */
    |> PersistentZipper.parse_text(~source="perf_work", ~root=Exp)
  ) {
  | None => Unparsed
  | Some(z) =>
    let (info_map, elab) =
      StandaloneProgram.statics_and_elab(
        MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
      );
    errors := Some(List.length(Statics.Map.error_ids(info_map)));
    let eval_info = StandaloneProgram.eval_info(info_map);
    /* Under a limit, so a program that diverges cannot hang the report. */
    switch (
      Evaluator.evaluate_counting_work_limited(
        ~step_limit,
        ~eval_info,
        ~env=Builtins.env_init,
        elab,
      )
    ) {
    | None => OverLimit
    | Some((_, steps)) => Steps(steps)
    };
  };

let work = (~step_limit: int, path: string): (outcome, option(int)) => {
  let errors = ref(None);
  let outcome =
    try(work_or_raise(~step_limit, ~errors, path)) {
    | e => Failed(Printexc.to_string(e))
    };
  (outcome, errors^);
};

let json_of_outcome =
    (path: string, (outcome: outcome, errors: option(int))): Yojson.Safe.t => {
  let (status, steps) =
    switch (outcome) {
    | Steps(n) => ("ok", `Int(n))
    | OverLimit => ("over-limit", `Null)
    | Unparsed => ("unparsed", `Null)
    | Failed(msg) => ("error: " ++ msg, `Null)
    };
  `Assoc(
    [
      ("program", `String(path)),
      ("status", `String(status)),
      ("steps", steps),
    ]
    @ (
      switch (errors) {
      | Some(n) => [("static_errors", `Int(n))]
      | None => []
      }
    ),
  );
};

/* stdout is not ours alone (the slow parser logs to it), so the JSON goes
   to a file when one is given */
let write_json = (out: option(string), json: Yojson.Safe.t): unit =>
  switch (out) {
  | None => print_endline(Yojson.Safe.pretty_to_string(json))
  | Some(path) =>
    let oc = open_out_bin(path);
    output_string(oc, Yojson.Safe.pretty_to_string(json));
    close_out(oc);
  };

/* The programs the editor's calls are counted on: each one's name, what it
   is (for the report) and its text. Every one ends in a `0`, which is what
   the edit changes. The let chains come first, so that no program added
   later changes what the memo tables hold when they run. */
let editor_programs = () =>
  EditorWork.[
    ("let100", "a chain of 100 `let`s", let_chain(100)),
    ("let500", "a chain of 500 `let`s", let_chain(500)),
    (
      "labeled-records",
      "a list of 25 records with labels, and a function of labeled arguments",
      labeled_records(25),
    ),
    (
      "module",
      "a module of 50 members, then 10 uses `M.x` of them",
      module_uses(~members=50, ~uses=10),
    ),
    (
      "sum-type",
      "a sum type of 25 constructors, and a `case` with a rule for each",
      sum_type(25) ++ " + 0",
    ),
    (
      "nested-functions",
      "7 functions, each holding others 6 levels deep, all annotated",
      annotated_nest(~functions=7, ~depth=6),
    ),
  ];

/* js_of_ocaml stubs Gc.counters. V8 precise coverage counts calls even
   for hot functions. Local Inspector commands complete synchronously.
   Sum only this bundle's function ranges, excluding Node and its GC.

   A program this build cannot read (it does not parse, or has static
   errors, as syntax the build does not know gives) is not counted: the
   calls would be those of another program. It is listed with why. */
let editor_calls = () => {
  open Js_of_ocaml;
  let count =
    Js.Unsafe.pure_js_expr(
      {|(function(run) {
    const session = new (require("node:inspector").Session)();
    session.connect();
    function post(method, params) {
      let response;
      session.post("Profiler." + method, params || {}, function(error, data) {
        response = {error, data};
      });
      if (!response || response.error) throw new Error("Inspector failed: " + method);
      return response.data;
    }
    try {
      post("enable");
      post("startPreciseCoverage", {callCount:true, detailed:false});
      run();
      const scripts = post("takePreciseCoverage").result;
      post("stopPreciseCoverage");
      const bundle = scripts.find(s => s.url === require("node:url").pathToFileURL(__filename).href);
      return bundle.functions.reduce((sum, f) => sum + f.ranges[0].count, 0);
    } finally {
      session.disconnect();
    }
  })|},
    );
  let calls = ref([]);
  let unreadable = ref([]);
  let programs = editor_programs();
  List.iter(
    ((program, _, text)) => {
      let z =
        try(Ok(EditorWork.zipper_of(text))) {
        | e => Error(Printexc.to_string(e))
        };
      List.iter(
        ((label, actions)) => {
          let name = program ++ "/" ++ label;
          /* so that a crash or hang names the pass */
          Printf.eprintf("editor calls: %s\n%!", name);
          let counted =
            try(
              switch (z) {
              | Error(why) => Error(why)
              | Ok(z) =>
                open EditorWork;
                let copy = fresh_copy(z);
                /* as prime, but looking at what statics found */
                let st = statics(copy);
                ignore(syntax(copy, st));
                switch (List.length(Statics.Map.error_ids(st.info_map))) {
                | 0 =>
                  let changed = perform(copy, actions);
                  let n: int =
                    Js.Unsafe.fun_call(
                      count,
                      [|
                        Js.Unsafe.inject(
                          Js.wrap_callback(() => prime(changed)),
                        ),
                      |],
                    );
                  n > 0 ? Ok(n) : failwith("missing editor work counts");
                | errors =>
                  Error(Printf.sprintf("%d static error(s)", errors))
                };
              }
            ) {
            | e => Error(Printexc.to_string(e))
            };
          switch (counted) {
          | Ok(n) => calls := [(name, `Int(n)), ...calls^]
          | Error(why) =>
            Printf.eprintf("editor calls: %s: %s\n%!", name, why);
            unreadable := [(name, `String(why)), ...unreadable^];
          };
        },
        EditorWork.[("move", move), ("edit", edit)],
      );
    },
    programs,
  );
  [
    ("editor_calls", `Assoc(List.rev(calls^))),
    ("editor_unreadable", `Assoc(List.rev(unreadable^))),
    (
      "editor_programs",
      `Assoc(
        List.map(((name, what, _)) => (name, `String(what)), programs),
      ),
    ),
  ];
};

let () = {
  /* A mode of its own, run as a separate process: a profiling crash or hang
     cannot take the evaluator's counts with it, and the corpus cannot affect
     editor ids or memo state. */
  switch (List.tl(Array.to_list(Sys.argv))) {
  | ["--editor-calls", "--out", path] =>
    write_json(Some(path), `Assoc(editor_calls()));
    exit(0);
  /* Wildcard on purpose: command lines are open-ended, and every one but the
     above is a corpus run, which parse_args below reads and validates. */
  | _ => ()
  };
  let rec parse_args = ((step_limit, out, paths)) =>
    fun
    | [] => (step_limit, out, List.rev(paths))
    | ["--step-limit", n, ...rest] =>
      parse_args((int_of_string(n), out, paths), rest)
    | ["--out", path, ...rest] =>
      parse_args((step_limit, Some(path), paths), rest)
    | [path, ...rest] =>
      parse_args((step_limit, out, [path, ...paths]), rest);
  let (step_limit, out, roots) =
    parse_args(
      (default_step_limit, None, []),
      List.tl(Array.to_list(Sys.argv)),
    );
  /* A root that is not there is a mistake in the caller, not an empty
     corpus: fail rather than report on fewer programs. */
  List.iter(
    root =>
      if (!Sys.file_exists(root)) {
        Printf.eprintf("perf_work: %s does not exist\n%!", root);
        exit(2);
      },
    roots,
  );
  let programs = List.concat_map(find_hz, roots);
  let results =
    List.map(
      path => {
        /* the path first, so that if this program hangs or crashes the
           harness, the last line on stderr names it */
        Printf.eprintf("%s: %!", path);
        let (outcome, errors) = work(~step_limit, path);
        Printf.eprintf(
          "%s\n%!",
          switch (outcome) {
          | Steps(n) => string_of_int(n) ++ " steps"
          | OverLimit => "over the step limit"
          | Unparsed => "did not parse"
          | Failed(msg) => msg
          },
        );
        json_of_outcome(path, (outcome, errors));
      },
      programs,
    );
  write_json(
    out,
    `Assoc([
      ("step_limit", `Int(step_limit)),
      ("programs", `List(results)),
      /* tells perf_report.py this harness has --editor-calls */
      ("editor_calls_supported", `Bool(true)),
    ]),
  );
};

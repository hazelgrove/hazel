open Haz3lcore;
open Language;
let settings = CoreSettings.on;

/* --- Programs --- */

/* Surroundings for a chain of bindings, shared by the scaling check and
   the reader laws. The form stays open as the chain grows. */
let open_forms = [
  ("function", "let f = fun x ->\n"),
  ("bracket", "let f = fun x -> ("),
  ("case rule", "case x\n| 1 =>\n"),
  ("module member", "module M = {\nlet y =\n"),
  ("signature", "1 : {\n"),
  ("definition", "let y =\n"),
  ("if", "let y = if x then\n"),
];

/* let x0 = 0 in let x1 = x0 + 1 in ... in x{n-1} + 0. The trailing 0 is
   what the edit scenario changes. */
let let_chain = (n: int): string => {
  let buf = Stdlib.Buffer.create(n * 24);
  for (i in 0 to n - 1) {
    Stdlib.Buffer.add_string(
      buf,
      i == 0
        ? "let x0 = 0 in\n"
        : Printf.sprintf("let x%d = x%d + 1 in\n", i, i - 1),
    );
  };
  Stdlib.Buffer.add_string(buf, Printf.sprintf("x%d + 0", n - 1));
  Stdlib.Buffer.contents(buf);
};

/* 0, 1, ..., n-1 between LEFT and RIGHT: a list or a tuple literal. */
let items = (left: string, right: string, n: int): string =>
  left ++ String.concat(", ", List.init(n, string_of_int)) ++ right;

/* fun x : Int -> let f1 = fun x : Int -> ... in f1(x):
   n let-bound functions inside a first, each holding the next. NAME names
   the i-th function. */
let nested_functions = (~name: int => string, n: int): string => {
  let rec go = i =>
    i > n
      ? "x"
      : Printf.sprintf(
          "let %s = fun x : Int -> %s in %s(x)",
          name(i),
          go(i + 1),
          name(i),
        );
  Printf.sprintf(
    "let %s = fun x : Int -> %s in %s(1)",
    name(0),
    go(1),
    name(0),
  );
};

/* A zipper with the caret after the whole program, as if just typed. */
let zipper_of = (text: string): Zipper.t =>
  switch (FastParse.of_text(~root=Exp, text)) {
  | Some(seg) =>
    Zipper.unzip(~direction=Right, seg)
    |> Zipper.remold_regrout(Left, ~root=Exp)
  | None => failwith("editorWork: cannot parse a generated program")
  };

/* The same program with every id fresh. Every memo table along the
   pipeline is keyed on syntax that includes ids, so this is a program
   none of them has seen, without clearing anything. */
let fresh_copy =
    (~make=Util.Id.mk, ~renaming=ref(Util.Id.Map.empty), z: Zipper.t)
    : Zipper.t =>
  ZipperBase.map_segments(
    ~ancestor_id=Segment.IDs.fresh(~make, ~renaming),
    seg => fst(Segment.IDs.replace(~make, ~renaming, seg)),
    z,
  );

/* --- The pipeline --- */

let statics =
    (~settings=settings, ~is_dynamic_term=true, z: Zipper.t): CachedStatics.t =>
  CachedStatics.init(
    ~settings,
    ~is_dynamic_term,
    ~stitch=Fun.id,
    ~root=Exp,
    z,
  );

let syntax = (z: Zipper.t, st: CachedStatics.t): CachedSyntax.t =>
  CachedSyntax.mk(
    ~show_implicit_quantifiers=false,
    ~info_map=st.info_map,
    ~dyn_map=Id.Map.empty,
    ~elaborated=Some(st.elaborated),
    z,
  );

/* Preload scaling/count_work.js before the bundle. Use a JS number here
   so a long evaluation cannot wrap at the OCaml integer limit. */
let take_work = (): float =>
  Js_of_ocaml.Js.Unsafe.(fun_call(js_expr("takeWork"), [||]));

let perform = (z: Zipper.t, actions: list(Action.t)): Zipper.t =>
  List.fold_left(
    (z, a) =>
      switch (
        Perform.go(
          ~settings,
          ~statics=CachedStatics.empty,
          ~syntax=CachedSyntax.init(z),
          ~root=Exp,
          a,
          {
            zipper: z,
            col_target: None,
          },
        )
      ) {
      | Ok(z) => z
      | Error(_) => failwith("editorWork: an editor action failed")
      },
    z,
    actions,
  );

/* How many function calls RUN makes in this bundle, leaving out Node and its
   GC. js_of_ocaml stubs Gc.counters, but V8 precise coverage counts calls even
   for hot functions. Local Inspector commands complete synchronously. */
let function_calls = (run: unit => unit): int => {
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
      const file = require("node:fs").realpathSync(__filename);
      const url = require("node:url").pathToFileURL(file).href;
      const bundle = scripts.find(s => s.url === url);
      return bundle.functions.reduce((sum, f) => sum + f.ranges[0].count, 0);
    } finally {
      session.disconnect();
    }
  })|},
    );
  let calls: int =
    Js.Unsafe.fun_call(count, [|Js.Unsafe.inject(Js.wrap_callback(run))|]);
  if (calls <= 0) {
    failwith("editorWork: missing function call counts");
  };
  calls;
};

/* One numeric target per row, shared by action counts and Chromium.
   Chain and module retain the original size in lines. For a single
   definition count its data rows, rules or local bindings. */
let drawing_program = (~brackets, shape, n) => {
  let literal = i => string_of_int(10000 + i);
  let binding = (i, value) =>
    "  let x" ++ string_of_int(i) ++ " = " ++ value;
  let rows = (size, start, sep, row, finish) => {
    let body =
      List.init(
        size,
        i => {
          let value = brackets ? "(" ++ literal(i) ++ ")" : literal(i);
          row(i, value);
        },
      );
    start ++ "\n" ++ String.concat(sep, body) ++ "\n" ++ finish;
  };
  let text =
    switch (shape) {
    | "module" => rows(n - 2, "module M = {", ";\n", binding, "} in 0")
    | "chain" =>
      rows(
        n - 2,
        "let f = fun z ->",
        "\n",
        (i, v) => binding(i, v) ++ " in",
        "  z in 0",
      )
    | "table" =>
      rows(
        n,
        "let f = fun z -> let t = [",
        ",\n",
        (i, v) => Printf.sprintf("  (%d, %s)", i, v),
        "] in t in 0",
      )
    | "case" =>
      rows(
        n,
        "let f = fun z -> case z",
        "\n",
        (i, v) => Printf.sprintf("| %d => %s", i, v),
        "| _ => 0 end in 0",
      )
    | "locals" =>
      rows(
        n,
        "let f = fun z ->",
        "\n",
        (i, v) => {
          let prev = i == 0 ? "z" : "x" ++ string_of_int(i - 1);
          binding(i, v) ++ " + " ++ prev ++ " in";
        },
        Printf.sprintf("  x%d in 0", n - 1),
      )
    | _ => failwith("expected module, chain, table, case or locals")
    };
  (literal(n / 2), text);
};

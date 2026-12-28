open Haz3lcore;
open Language;
let settings = CoreSettings.on;

/* --- Programs --- */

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

/* One definition, each line with a distinct number for the caret. Share the
   programs between block counts, the edit generators and the work budgets. */
type definition =
  | Members
  | Elements
  | Rows
  | Rules
  | Bindings
  | MemberBindings
  | BindingsToRules
  | LocalRows
  | LocalElements
  | LocalRules
  | MemberLocalRows
  | InlineLocalRows;
let definitions = [
  Members,
  Elements,
  Rows,
  Rules,
  Bindings,
  MemberBindings,
  BindingsToRules,
  LocalRows,
  LocalElements,
  LocalRules,
  MemberLocalRows,
  InlineLocalRows,
];
let name =
  fun
  | Members => "module"
  | Elements => "list"
  | Rows => "table"
  | Rules => "case"
  | Bindings => "chain"
  | MemberBindings => "member-chain"
  | BindingsToRules => "chain-case"
  | LocalRows => "local-table"
  | LocalElements => "local-list"
  | LocalRules => "local-case"
  | MemberLocalRows => "member-local-table"
  | InlineLocalRows => "inline-local-table";
let literal = i => string_of_int(10000 + i);
let local_body = n =>
  String.concat(
    "\n  ",
    List.init(n, i => Printf.sprintf("let x%d = %s in", i, literal(i))),
  )
  ++ "\n  x";
let member_function = n => "let f = fun x ->\n  " ++ local_body(n);
let definition = (shape, n) => {
  let lines = (sep, f) =>
    String.concat(sep, List.init(n, i => f(i, literal(i))));
  switch (shape) {
  | Members =>
    "module M = {\n"
    ++ lines(";\n", Printf.sprintf("  let x%d = %s"))
    ++ "\n} in 0"
  | Elements =>
    "let xs = [\n" ++ lines(",\n", (_, s) => "  " ++ s) ++ "\n] in 0"
  | Rows =>
    "let xs = [\n"
    ++ lines(",\n", Printf.sprintf("  (x=%d, y=%s)"))
    ++ "\n] in 0"
  | Rules =>
    "let f = fun x -> case x\n"
    ++ lines("\n", Printf.sprintf("| %d => %s"))
    ++ "\n| _ => 0\nend in 0"
  | LocalRows
  | InlineLocalRows
  | MemberLocalRows =>
    let table =
      "let prices = [\n"
      ++ lines(",\n", Printf.sprintf("    (cost=%d, count=%s)"))
      ++ "\n  ] in\n  x";
    shape == LocalRows
      ? "let f = fun x ->\n  " ++ table ++ "\nin 0"
      : shape == InlineLocalRows
          ? "module M = { let f = fun x -> " ++ table ++ " } in 0"
          : "module M = {\nlet f = fun x -> let g = fun y -> "
            ++ table
            ++ " in g;\nlet z = 1\n} in 0";
  | LocalElements =>
    "let f = fun x -> let xs = [\n"
    ++ lines(",\n", (_, s) => "  " ++ s)
    ++ "\n] in x in 0"
  | LocalRules =>
    "let f = fun x ->\n  let y = case x\n"
    ++ lines("\n", Printf.sprintf("  | %d => %s"))
    ++ "\n  | _ => 0\n  end in\n  [\n    y\n  ] in 0"
  | Bindings => member_function(n) ++ " in 0"
  | MemberBindings =>
    "module M = {\n" ++ member_function(n) ++ ";\nlet g = 1\n} in 0"
  | BindingsToRules =>
    "let f = fun x ->\n"
    ++ lines("\n", Printf.sprintf("  let x%d = %s in"))
    ++ "\n  case x\n  | 1 => 2\n  | _ => 0\n  end in 0"
  };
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
let fresh_copy = (z: Zipper.t): Zipper.t =>
  ZipperBase.MapPiece.go(p => fst(Segment.IDs.replace([p])), z);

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
    ~root=Exp,
    ~show_implicit_quantifiers=false,
    ~info_map=st.info_map,
    ~dyn_map=Id.Map.empty,
    ~elaborated=Some(st.elaborated),
    z,
  );

let prime = (z: Zipper.t): unit => ignore(syntax(z, statics(z)));

let perform = (z: Zipper.t, actions: list(Action.t)): Zipper.t =>
  List.fold_left(
    (z, a) =>
      switch (
        Perform.go(
          ~settings,
          ~statics=CachedStatics.empty,
          ~syntax=CachedSyntax.init(~root=Exp, z),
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

let move: list(Action.t) = [Move(Local(Left, ByChar))];
/* the trailing `+ 0` becomes `+ 1` */
let edit: list(Action.t) = [Destruct(Local(Left, ByChar)), Insert("1")];

/* --- Counting --- */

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

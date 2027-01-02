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
let items = (~sep=", ", left: string, right: string, n: int): string =>
  left ++ String.concat(sep, List.init(n, string_of_int)) ++ right;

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

/* The last binder is used after a balanced expression. Walking that
   expression for each variable at each poly layer costs k^2 * leaves. */
let poly_placement = (~leaves, k) => {
  let rec tree = n =>
    n <= 1
      ? "1"
      : {
        let sub = tree(n / 2);
        "(" ++ sub ++ " + " ++ sub ++ ")";
      };
  let polys =
    List.init(k, i => Printf.sprintf("poly a%d", i + 1))
    |> String.concat(" -> ");
  Printf.sprintf(
    "let f : %s -> Int -> Int = (%s + (let _ : [a%d] = [] in 1)); fun x -> x in f",
    polys,
    tree(leaves),
    k,
  );
};

/* Both callers measure a parsed program. Check the binders, the sole type
   variable use and the size of the expression before it there, before any
   implicit quantification. */
let check_poly_placement = (~leaves, k, exp) => {
  let binders = ref([]);
  let uses = ref([]);
  let numbers = ref(0);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | Atom(Int(_)) => incr(numbers)
          /* Only the leaves are numbers. */
          | _ => ()
          };
          continue(e);
        },
      ~f_typ=
        (continue, ty) => {
          switch (Typ.written_term(ty)) {
          | Poly(tp, _) =>
            binders := [Typ.pretty_print_tvar(tp), ...binders^]
          | Var(x) => uses := [TyVar.written(x), ...uses^]
          /* Other types can contain binders or uses in their children. */
          | _ => ()
          };
          continue(ty);
        },
      exp,
    );
  let name = i => "a" ++ string_of_int(i);
  if (List.rev(binders^) != List.init(k, i => name(i + 1))
      || uses^ != [name(k)]
      /* One more stands below the use. */
      || numbers^ != leaves
      + 1) {
    failwith(
      Printf.sprintf(
        "expected %d poly binders, %d leaves and a use of a%d",
        k,
        leaves,
        k,
      ),
    );
  };
};

/* A module chunk, the realistic agent insert: type members, annotated values
   and functions with a multi-line case. */
let graph_module = {|module Graph = {
  type Model = ([(Int, Int)], Int);
  type Action = + Down(Int, Int) + Clear;
  let init : Model = ([(40, 40), (150, 40)], -1);
  let len : [(Int, Int)] -> Int = fun xs -> case xs | [] => 0 | _ :: tl => 1 + len(tl) end;
  let update = fun (m, a) : (Model, Action) ->
    let (nodes, sel) = m in
    case a
    | Clear => ([], -1)
    | Down(x, y) => (nodes @ [(x, y)], len(nodes))
    end;
  let view = fun m : Model -> Text("graph");
  let expand = fun m : Model -> m
} in ?|};

/* The scaling check uses these distinct literals to locate the edit. */
let edit_literal = (i: int): string => string_of_int(1000 + i);

/* A sum type of n constructors, and a match with a rule for each. */
let sum_type = (n: int): string =>
  "type T ="
  ++ String.concat("", List.init(n, i => Printf.sprintf(" + C%d(Int)", i)))
  ++ " in\nlet f = fun t : T ->\ncase t\n"
  ++ String.concat(
       "",
       List.init(n, i =>
         Printf.sprintf("| C%d(x) => x + %s\n", i, edit_literal(i))
       ),
     )
  ++ Printf.sprintf("end in\nf(C%d(1))", n - 1);

/* A list of n records with labels, and a function of labeled arguments
   applied to each of their fields, in one order and another. */
let labeled_records = (n: int): string =>
  "type Item = (name=String, price=Int, count=Int) in\n"
  ++ "let cost : (price=Int, count=Int, tax=Int) -> Int =\n"
  ++ "fun price=p, count=c, tax=t -> p * c + t in\n"
  ++ "let items : [Item] = [\n"
  ++ String.concat(
       ",\n",
       List.init(n, i =>
         Printf.sprintf(
           "(name=\"item%d\", price=%d, count=%d)",
           i,
           100 + i,
           1 + i mod 7,
         )
       ),
     )
  ++ "\n] in\n"
  ++ "let first : Item = (name=\"first\", price=5, count=2) in\n"
  ++ "let a = cost(price=first.price, count=first.count, tax=1) in\n"
  ++ "let b = cost(tax=2, count=first.count, price=first.price) in\n"
  ++ "let costs = map(items, fun i -> cost(price=i.price, count=i.count, tax=a)) in\n"
  ++ "b + 0";

/* A module of `members` members, every other one a function of the value
   before it, then uses of `uses` of them, spread through it (`uses` even,
   and at most `members`). */
let module_uses = (~members: int, ~uses: int): string => {
  let member = i =>
    i mod 2 == 0
      ? Printf.sprintf("let v%d = %d", i, 1000 + i)
      : Printf.sprintf("let f%d = fun x : Int -> x + v%d", i, i - 1);
  /* the i-th use: a value, then the function after it applied to it */
  let use = i => {
    let m = i / 2 * (members / uses) * 2;
    i mod 2 == 0
      ? Printf.sprintf("let u%d = M.v%d in\n", i, m)
      : Printf.sprintf("let u%d = M.f%d(u%d) in\n", i, m + 1, i - 1);
  };
  "module M = {\n"
  ++ String.concat(";\n", List.init(members, member))
  ++ "\n} in\n"
  ++ String.concat("", List.init(uses, use))
  ++ Printf.sprintf("u%d + 0", uses - 1);
};

/* `functions` top-level functions, each holding others `depth` levels deep,
   every one annotated. Each calls the top-level one before it. */
let annotated_nest = (~functions: int, ~depth: int): string => {
  let rec level = (f, d) =>
    d == depth
      ? f == 0 ? "x" : Printf.sprintf("g%d(x)", f - 1)
      : Printf.sprintf(
          "\nlet h%d : Int -> Int = fun x -> %s in\nh%d(x) + %d",
          d,
          level(f, d + 1),
          d,
          d,
        );
  String.concat(
    "",
    List.init(functions, f =>
      Printf.sprintf(
        "let g%d : Int -> Int = fun x -> %s in\n",
        f,
        level(f, 1),
      )
    ),
  )
  ++ Printf.sprintf("g%d(1) + 0", functions - 1);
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
    : Zipper.t => {
  /* The whole program includes open ancestors and visits owners before
     their released delimiters. Only its visited ids carry probes across
     versions that share the renaming. */
  let replace = seg => Segment.IDs.replace(~make, ~renaming, seg);
  let (copy, visited) =
    switch (z.relatives.ancestors, z.selection.content, z.relatives.siblings) {
    | ([], [], ([], right)) =>
      let (right, visited) = replace(right);
      (Zipper.update_siblings(_ => ([], right), z), visited);
    | ([], [], (left, [])) =>
      let (left, visited) = replace(left);
      (Zipper.update_siblings(_ => (left, []), z), visited);
    /* Every other zipper has an ancestor, a selection or a split between
       siblings. Replay in place to preserve the caret and selection. */
    | _ =>
      let (_, visited) = replace(Zipper.zip(z));
      let copy =
        ZipperBase.map_segments(
          ~ancestor_id=Segment.IDs.fresh(~make, ~renaming),
          seg => fst(replace(seg)),
          z,
        );
      (copy, visited);
    };
  {
    ...copy,
    refractors: Refractors.for_copy(visited, z.refractors),
  };
};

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

let perform_one = (~syntax, z: Zipper.t, a: Action.t) =>
  switch (
    Perform.go(
      ~settings,
      ~statics=CachedStatics.empty,
      ~syntax,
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
  };

let perform = (z: Zipper.t, actions: list(Action.t)): Zipper.t =>
  List.fold_left(
    (z, a) => perform_one(~syntax=CachedSyntax.init(z), z, a),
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

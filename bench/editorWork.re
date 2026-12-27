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

/* A zipper with the caret after the whole program, as if just typed. */
let zipper_of = (text: string): Zipper.t =>
  switch (FastParse.of_text(~root=Exp, text)) {
  | Some(seg) =>
    Zipper.unzip(~direction=Right, seg)
    |> Zipper.remold_regrout(Left, ~root=Exp)
  | None => failwith("editorWork: cannot parse a generated program")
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

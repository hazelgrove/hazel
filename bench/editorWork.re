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

/* A zipper with the caret after the whole program, as if just typed. */
let zipper_of = (text: string): Zipper.t =>
  switch (FastParse.of_text(~root=Exp, text)) {
  | Some(seg) =>
    Zipper.unzip(~direction=Right, seg)
    |> Zipper.remold_regrout(Left, ~root=Exp)
  | None => failwith("editorWork: cannot parse a generated program")
  };

let rich =
  "module Numbers = {let answer = 42} in\n"
  ++ "let identity = typfun A -> fun x : A -> x in\n"
  ++ "type Choice = +Empty +Full(Int) in\n"
  ++ "let get = fun c : Choice -> case c | Empty => 0 | Full(n) => identity@<Int>(n) end in\n"
  ++ String.concat(
       "",
       List.init(12, i =>
         Printf.sprintf("let value%d = get(Full(Numbers.answer)) in\n", i)
       ),
     );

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
    ~show_implicit_quantifiers=false,
    ~info_map=st.info_map,
    ~dyn_map=Id.Map.empty,
    ~elaborated=Some(st.elaborated),
    z,
  );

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

let move: list(Action.t) = [Move(Local(Left, ByChar))];
/* the trailing `+ 0` becomes `+ 1` */
let edit: list(Action.t) = [Destruct(Local(Left, ByChar)), Insert("1")];

/* Preload scaling/count_work.js before the bundle. Use a JS number here
   so a long evaluation cannot wrap at the OCaml integer limit. */
let take_work = (): float =>
  Js_of_ocaml.Js.Unsafe.(fun_call(js_expr("takeWork"), [||]));

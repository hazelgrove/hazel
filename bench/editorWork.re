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

/* The programs below are shaped like what people write. sum_type is also a
   family of the scaling check, so the text it gives there must not change. */

/* A sum type of n constructors, and a match with a rule for each. */
let sum_type = (n: int): string =>
  "type T ="
  ++ String.concat("", List.init(n, i => Printf.sprintf(" + C%d(Int)", i)))
  ++ " in\nlet f = fun t : T ->\ncase t\n"
  ++ String.concat(
       "",
       List.init(n, i => Printf.sprintf("| C%d(x) => x + %d\n", i, 1000 + i)),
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
let fresh_copy = (z: Zipper.t): Zipper.t =>
  ZipperBase.MapPiece.go(p => [Segment.IDs.replace_piece(p)], z);

/* --- The pipeline --- */

let statics = (z: Zipper.t): CachedStatics.t =>
  CachedStatics.init(
    ~settings,
    ~is_dynamic_term=true,
    ~stitch=Fun.id,
    ~root=Exp,
    z,
  );

let syntax = (z: Zipper.t, st: CachedStatics.t): CachedSyntax.t =>
  CachedSyntax.mk(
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

open Haz3lcore;
open Language;

/* Random programs of definitions, types, type functions and modules in
   modules, and random edits of them, as terms whose unedited parts keep their
   ids and objects, as an editor's do. Few names, so that they shadow, capture
   and go missing. */

type item = {
  ids: IdTagged.IdTag.t, /* the item's own */
  text: string, /* its binder and definition, for a module its binder */
  form,
}
and form =
  | Value(Pat.t, Exp.t)
  | Alias(TPat.t, Typ.t)
  /* a module by another name, or one that is computed */
  | Named(MPat.t, Exp.t)
  | Module(MPat.t, IdTagged.IdTag.t, list(item));

type program = {
  items: list(item),
  tail: (string, Exp.t),
};

let parse = (src: string): Exp.t =>
  MakeTerm.Incr.term_of(CorpusUtil.seg_of(src));

let item = (text: string): item => {
  let e = parse(text ++ " in 0");
  {
    ids: e.annotation,
    text,
    form:
      switch (e.term) {
      | Let(p, d, _) => Value(p, d)
      | TyAlias(tp, ty, _) => Alias(tp, ty)
      | ModuleExp(mp, d, _) => Named(mp, d)
      | _ => failwith("EditSession: no item: " ++ text)
      },
  };
};
let module_ = (binder: string, items: list(item)): item => {
  let e = parse("module " ++ binder ++ " = { let z = 1 } in 0");
  switch (e.term) {
  | ModuleExp(mp, d, _) => {
      ids: e.annotation,
      text: "module " ++ binder,
      form: Module(mp, d.annotation, items),
    }
  | _ => failwith("EditSession: no module: " ++ binder)
  };
};

let rec definition = (ids, items): Exp.t => {
  term: Module(List.map(~f=member, items)),
  annotation: ids,
}
and member = ({ ids, form, _ }: item): Mod.t => {
  annotation: ids,
  term:
    switch (form) {
    | Value(p, d) => ModLet(p, d)
    | Alias(tp, ty) => ModType(tp, ty)
    | Named(mp, d) => ModuleMod(mp, d)
    | Module(mp, ids, items) => ModuleMod(mp, definition(ids, items))
    },
};

let term = ({ items, tail: (_, tail) }: program): Exp.t =>
  List.fold_right(
    ~f=
      ({ ids, form, _ }: item, body): Exp.t =>
        {
          annotation: ids,
          term:
            switch (form) {
            | Value(p, d) => Let(p, d, body)
            | Alias(tp, ty) => TyAlias(tp, ty, body)
            | Named(mp, d) => ModuleExp(mp, d, body)
            | Module(mp, ids, items) =>
              ModuleExp(mp, definition(ids, items), body)
            },
        },
    ~init=tail,
    items,
  );

let rec show_item = ({ text, form, _ }: item): string =>
  switch (form) {
  | Value(_)
  | Alias(_)
  | Named(_) => text
  | Module(_, _, items) =>
    text
    ++ " = { "
    ++ String.concat(~sep="; ", List.map(~f=show_item, items))
    ++ " }"
  };
let show = ({ items, tail: (tail, _) }: program): string =>
  String.concat(List.map(~f=i => show_item(i) ++ " in ", items)) ++ tail;

type rand = Random.State.t;
let pick = (r: rand, xs: list('a)): 'a =>
  List.nth_exn(xs, Random.State.int(r, List.length(xs)));

/* a type that applies families, or names one */
let applied = (r: rand): string =>
  pick(
    r,
    [
      "F(Int)",
      "F(T)",
      "F(M.T)",
      "L(Int)",
      "L(T)",
      "L(F(A))",
      "Box(T, Int)",
      "Box(Int, F(T))",
      "M.F(Int)",
      "M.F(T)",
      "N.F(M.T)",
      "M.N.F(Int)",
      "M.L(Int)",
      "M.L(M.T)",
      "N.L(T)",
      "M.N.L(M.N.T)",
      "M.Box(M.T, Int)",
      "M.Box(Int, String)",
      "N.Box(M.T, A)",
      "M.N.Box(M.T, M.N.T)",
      "L(Int) -> Int",
      "(a=F(T), b=L(T))",
      "Option(F(T))",
      "poly a -> F(a) -> a",
      "F",
      "M.F",
      "{ type F(a) = a; let x : F(Int) }",
      "{ type T; let x : T }",
      "{ type T; let x : T } -> Int",
      "S",
      "M.S",
      "S -> A",
    ],
  );
/* what a family with the parameters a, and maybe b, stands for */
let family_body = (r: rand): string =>
  pick(
    r,
    [
      /* parameters that matter, and ones that don't */
      "Int",
      "a",
      "a",
      "T",
      "M.T",
      "(a, Int)",
      "(a=a, b=Int)",
      "a -> T",
      "F(a)",
      "F(T)",
      "M.F(a)",
      "N.F(a)",
      "M.N.F(a)",
      "L(a)",
      "M.L(F(a))",
      "[L(a)]",
      "+ Z + C(F(a), L(a))",
      "+ Z + C(a, L(a))",
      "+ Z + C(M.F(a), L(a))",
      "+ Z + C(T, L((a, a)))",
      "+ E + K(a, Box(a, Int))",
      "+ E + K(F(a), Box(T, a))",
      "+ Z + K(a)",
    ],
  );
let plain = (r: rand): string =>
  pick(
    r,
    [
      "Int",
      "String",
      "Bool",
      "A",
      "B",
      "T",
      "A",
      "T",
      "M.T",
      "N.T",
      "M.N.T",
      "M.A",
      "[T]",
      "A -> Int",
      "(a=A, b=?)",
      "(a=Int, b=T)",
      "(c=M.T, b=Int)",
      "?",
      "+K(A) + L",
      "+K(Int)",
      "rec A -> (+K(A) + L)",
      "{ let x : A }",
      "{ type T; let x : T }",
      "{ type T = A; let x : T }",
      "proof_of x == 1 end",
      "@@",
      "@@@",
      "proof_of x @@ 1 end",
      "proof_of x @@@ 1 end",
    ],
  );
let type_ = (r: rand): string =>
  Random.State.bool(r) ? applied(r) : plain(r);
let expr = (r: rand): string =>
  pick(
    r,
    [
      "Z",
      "C(1, Z)",
      "C(x, y)",
      "(C(1, Z) : L(Int))",
      "(C(x, Z) : M.L(M.T))",
      "E",
      "K(1, E)",
      "K(x, E)",
      "(K(M.x, E) : M.Box(M.T, Int))",
      "(x : " ++ applied(r) ++ ")",
      "(M.x : " ++ applied(r) ++ ")",
      "fun (z : " ++ applied(r) ++ ") -> z",
      "case x | C(h, _) => h | Z => y end",
      "case y | K(h, _) => h | E => M.x end",
      "typfun a -> fun (z : F(a)) -> z",
      "x@<T>(y)",
      "(type F(a) = a in (x : L(Int)))",
      "[x, y]",
      "1",
      "\"s\"",
      "true",
      "x",
      "y",
      "M.x",
      "N.x",
      "M.N.x",
      "N.y",
      "x + 1",
      "y ++ \"t\"",
      "(1, 2)",
      "(x, \"hi\")",
      "x.a",
      "K(1)",
      "K(x)",
      "L",
      "M",
      "N",
      "fun z -> z + 1",
      "fun z -> y",
      "fun (z : A) -> z",
      "fun (z : M.T) -> x",
      "fun z -> x(z)",
      "case x | K(z) => z | L => y end",
      "(x : T)",
      "(y : M.T)",
      "(let x : B = 1 in x)",
      "(type A = String in (x : A))",
      "if x then 1 else y",
      /* what hidden types tell apart */
      "(M.x : N.T)",
      "(M.x : M.T)",
      "(M.N.x : M.N.T)",
      "(M.N.x : N.T)",
      "[M.x, N.x]",
      "[M.x, M.x]",
      "M.x + 1",
      "M.f(M.x)",
      "M.f(N.x)",
      "N.f(M.x)",
      "(M : { type T; let x : T })",
      "(M : S)",
      "(M : { let x : A })",
      "if true then M else N",
      "[M, N]",
      "(M, N)",
      "fun (m : { type T; let x : T }) -> m.x",
      "fun (m : S) -> (m.x : m.T)",
      "fun (m : S) -> { module N = m; type T = m.T; let x = m.x }",
      "fun (m : { type T; let x : T; let f : T -> Int }) -> m.f(m.x)",
      "y(M)",
      "x(M)",
      "x(M.N)",
      "x(M).x",
      "(x(M).x : M.T)",
      "proof_object x == 1 end",
      "?",
    ],
  );
let value = (r: rand): string => pick(r, ["x", "x", "x", "y", "y", "f"]);
let definition_of = (r: rand): string =>
  "let "
  ++ value(r)
  ++ (Random.State.bool(r) ? " : " ++ type_(r) : "")
  ++ " = "
  ++ expr(r);
let family = (r: rand): string =>
  "type "
  ++ pick(r, ["F(a)", "F(a)", "L(a)", "L(a)", "Box(a, b)"])
  ++ " = "
  ++ family_body(r);
let alias = (r: rand): string =>
  Random.State.bool(r)
    ? family(r) : "type " ++ pick(r, ["A", "B", "T"]) ++ " = " ++ type_(r);
let named_signature = (r: rand): string =>
  "type S = "
  ++ pick(
       r,
       [
         "{ type T; let x : T }",
         "{ type T = A; let x : T }",
         "{ type T; let x : T; let f : T -> Int }",
         "{ type T(a); let x : T(Int) }",
         "{ module N : { type T; let x : T }; let x : N.T }",
         "{ let x : Int }",
       ],
     );
let module_named = (r: rand): string =>
  "module "
  ++ pick(r, ["M", "N"])
  ++ pick(r, ["", "", "", " : S", " : { type T; let x : T }"])
  ++ " = "
  ++ pick(
       r,
       [
         "M",
         "N",
         "M",
         "N",
         "M.N",
         "N.N",
         "(M : S)",
         "(M : { type T; let x : T })",
         "if true then M else N",
         "x(M)",
         "(let z = 1 in N)",
       ],
     );
let binder = (r: rand): string =>
  pick(r, ["M", "N"])
  ++ (
    Random.State.int(r, 3) > 0
      ? ""
      : " : "
        ++ pick(
             r,
             [
               "{ type T = A }",
               "{ let x : A }",
               "{ type T = B; let x : T }",
               "{ let x : M.T; let y : Int }",
               "{ module N : { type T = A } }",
               "{ type F(a) = a }",
               "{ type F(a) = Int; let x : F(T) }",
               "{ type T = A; type L(a) = + Z + C(F(a), L(a)); let x : L(T) }",
               "{ type Box(a, b) = + E + K(a, Box(a, b)); let x : Box(Int, A) }",
               "{ type T = Int; module N : { type F(a) = (a, T); let x : F(T) } }",
               "{ type T }",
               "{ type T; let x : T }",
               "{ type T; let x : T; let y : T -> Int }",
               "{ type T = Int; let x : T }",
               "{ type T; type A = (T, Int); let x : A }",
               "{ type F(a); let x : F(Int) }",
               "{ type T; type F(a); let x : F(T); let y : F(T) -> T }",
               "{ type T; type L(a) = + Z + C(T, L(a)); let x : L(Int) }",
               "{ module N : { type T; let x : T } }",
               "{ module N : { type T; let x : T }; let x : N.T }",
               "{ type T; module N : { let x : T }; let y : T }",
               "{ type T; let x : T; let f : T -> Int }",
               "S",
               "S",
             ],
           )
  );
let rec new_item = (~depth=0, r: rand): item =>
  switch (Random.State.int(r, 10)) {
  | 0
  | 1
  | 2 when depth < 2 =>
    module_(
      binder(r),
      List.init(1 + Random.State.int(r, 3), ~f=_ =>
        new_item(~depth=depth + 1, r)
      ),
    )
  | 3
  | 4
  | 5 => item(alias(r))
  /* a module by another's name */
  | 6 =>
    item(
      switch (Random.State.int(r, 5)) {
      | 0 => "let " ++ pick(r, ["M", "N"]) ++ " = " ++ pick(r, ["M", "N"])
      | 1 => named_signature(r)
      | _ => module_named(r)
      },
    )
  | _ => item(definition_of(r))
  };

let tail = (r: rand): (string, Exp.t) => {
  let text = expr(r);
  (text, parse(text));
};
let program = (r: rand): program => {
  items: List.init(3 + Random.State.int(r, 4), ~f=_ => new_item(r)),
  tail: tail(r),
};

/* a signature with one of its types hidden, or shown again */
let hide_or_show = (text: string): option(string) => {
  let swap = ((pattern, with_)) =>
    String.is_substring(text, ~substring=pattern)
      ? Some(String.substr_replace_first(text, ~pattern, ~with_)) : None;
  List.find_map(
    [
      ("{ type T = Int;", "{ type T;"),
      ("{ type T = A;", "{ type T;"),
      ("{ type T;", "{ type T = Int;"),
      ("{ type F(a) = Int;", "{ type F(a);"),
      ("{ type F(a);", "{ type F(a) = Int;"),
    ],
    ~f=swap,
  );
};

/* [i] with one part written anew, the others and all ids as they were */
let rewrite = (r: rand, i: item): item => {
  let like = (text): item => {
    let j = item(text);
    let head = text => List.hd_exn(String.split(text, ~on='='));
    {
      ...j,
      ids: i.ids,
      form:
        switch (i.form, j.form) {
        | (Value(p, _), Value(_, d))
            when String.equal(head(i.text), head(j.text)) =>
          Value(p, d)
        /* a renamed or retyped binder is where it was */
        | (Value(p, _), Value(q, d)) =>
          Value(
            {
              ...q,
              annotation: p.annotation,
            },
            d,
          )
        | (_, form) => form
        },
    };
  };
  let hidden = Random.State.bool(r) ? hide_or_show(i.text) : None;
  switch (i.form) {
  | Value(_) => like(definition_of(r))
  | Named(mp, _) =>
    let j = like(module_named(r));
    let head = text => List.hd_exn(String.split(text, ~on='='));
    switch (j.form) {
    | Named(_, d) when String.equal(head(i.text), head(j.text)) => {
        ...j,
        form: Named(mp, d),
      }
    | Named(_)
    | Value(_)
    | Alias(_)
    | Module(_) => j
    };
  | Alias(tp, _) =>
    let head = List.hd_exn(String.split(i.text, ~on='='));
    let body = String.mem(head, '(') ? family_body(r) : type_(r);
    let text = Option.value(hidden, ~default=head ++ "= " ++ body);
    switch (item(text)) {
    | { form: Alias(_, ty), text, _ } => {
        ...i,
        text,
        form: Alias(tp, ty),
      }
    | j => j
    };
  | Module(_, ids, items) =>
    let binder =
      switch (hidden) {
      | Some(text) => String.chop_prefix_exn(text, ~prefix="module ")
      | None => binder(r)
      };
    let j = module_(binder, []);
    switch (j.form) {
    | Module(mp, _, _) => {
        ...i,
        text: j.text,
        form: Module(mp, ids, items),
      }
    | Value(_)
    | Alias(_)
    | Named(_) => i
    };
  };
};

/* [i] deleted and written again: the same text, and all in it new */
let again = (i: item): item => {
  ...
    switch (i.form) {
    | Module(_, ids, items) =>
      let j = module_(String.chop_prefix_exn(i.text, ~prefix="module "), []);
      switch (j.form) {
      | Module(mp, _, _) => {
          ...i,
          form: Module(mp, ids, items),
        }
      | Value(_)
      | Alias(_)
      | Named(_) => i
      };
    | Value(_)
    | Alias(_)
    | Named(_) => item(i.text)
    },
  ids: i.ids,
};

/* one edit among [items], or inside one of its modules */
let rec edit_items = (~depth=0, r: rand, items: list(item)): list(item) => {
  let n = List.length(items);
  let at = Random.State.int(r, max(1, n));
  let nested =
    List.filter_mapi(items, ~f=(k, i) =>
      switch (i.form) {
      | Module(mp, ids, items) => Some((k, mp, ids, items))
      | Value(_)
      | Alias(_)
      | Named(_) => None
      }
    );
  switch (Random.State.int(r, 16)) {
  | 12 when !List.is_empty(nested) =>
    /* a member moves out of its module */
    let (k, mp, ids, inner) = pick(r, nested);
    switch (inner) {
    | [out, ...inner] =>
      List.concat_mapi(items, ~f=(j, i) =>
        j == k
          ? [
            out,
            {
              ...i,
              form: Module(mp, ids, inner),
            },
          ]
          : [i]
      )
    | [] => items
    };
  | 13 when n > 1 && !List.is_empty(nested) =>
    /* an item moves into a module */
    let (k, mp, ids, inner) = pick(r, nested);
    let in_ = List.nth_exn(items, at);
    at == k
      ? items
      : List.concat_mapi(items, ~f=(j, i) =>
          if (j == at) {
            [];
          } else if (j == k) {
            [
              {
                ...i,
                form: Module(mp, ids, [in_, ...inner]),
              },
            ];
          } else {
            [i];
          }
        );
  | 0
  | 1
  | 2
  | 3 when !List.is_empty(nested) =>
    let (k, mp, ids, inner) = pick(r, nested);
    List.mapi(items, ~f=(j, i) =>
      j == k
        ? {
          ...i,
          form: Module(mp, ids, edit_items(~depth=depth + 1, r, inner)),
        }
        : i
    );
  | 4 when n > 1 => List.filteri(items, ~f=(j, _) => j != at)
  | 5
  | 6 when n < 9 =>
    let (above, below) = List.split_n(items, at);
    above @ [new_item(~depth, r), ...below];
  | 7 when n > 1 =>
    /* a move */
    let i = List.nth_exn(items, at);
    let rest = List.filteri(items, ~f=(j, _) => j != at);
    let (above, below) = List.split_n(rest, Random.State.int(r, n));
    above @ [i, ...below];
  | 14
  | 15 => List.mapi(items, ~f=(j, i) => j == at ? again(i) : i)
  | _ => List.mapi(items, ~f=(j, i) => j == at ? rewrite(r, i) : i)
  };
};
let edit = (r: rand, p: program): program =>
  Random.State.int(r, 12) == 0
    ? {
      ...p,
      tail: tail(r),
    }
    : {
      ...p,
      items: edit_items(r, p.items),
    };

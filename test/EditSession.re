open Haz3lcore;
open Language;

/* Random programs of definitions, types and modules in modules, and random
   edits of them, as terms whose unedited parts keep their ids and objects,
   as an editor's do. Few names, so that they shadow, capture and go
   missing. */

type item = {
  ids: IdTagged.IdTag.t, /* the item's own */
  text: string, /* its binder and definition, for a module its binder */
  form,
}
and form =
  | Value(Pat.t, Exp.t)
  | Alias(TPat.t, Typ.t)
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
  | Alias(_) => text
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

let type_ = (r: rand): string =>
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
      "proof_of x == 1 end",
    ],
  );
let expr = (r: rand): string =>
  pick(
    r,
    [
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
      "proof_object x == 1 end",
      "?",
    ],
  );
let value = (r: rand): string => pick(r, ["x", "x", "y"]);
let definition_of = (r: rand): string =>
  "let "
  ++ value(r)
  ++ (Random.State.bool(r) ? " : " ++ type_(r) : "")
  ++ " = "
  ++ expr(r);
let alias = (r: rand): string =>
  "type " ++ pick(r, ["A", "B", "T"]) ++ " = " ++ type_(r);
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
    item("let " ++ pick(r, ["M", "N"]) ++ " = " ++ pick(r, ["M", "N"]))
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
  switch (i.form) {
  | Value(_) => like(definition_of(r))
  | Alias(tp, _) =>
    let head = List.hd_exn(String.split(i.text, ~on='='));
    switch (item(head ++ "= " ++ type_(r))) {
    | { form: Alias(_, ty), text, _ } => {
        ...i,
        text,
        form: Alias(tp, ty),
      }
    | j => j
    };
  | Module(_, ids, items) =>
    let j = module_(binder(r), []);
    switch (j.form) {
    | Module(mp, _, _) => {
        ...i,
        text: j.text,
        form: Module(mp, ids, items),
      }
    | Value(_)
    | Alias(_) => i
    };
  };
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
      | Alias(_) => None
      }
    );
  switch (Random.State.int(r, 12)) {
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

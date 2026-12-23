open Alcotest;
open Language;

/* Which recursive types statics takes for the same (Typ.meet), against plain
   unrolling.

   The reference below knows nothing of how statics compares types. It has type
   definitions of its own, and unrolls two types side by side until something
   differs, nearest first. If the pairs it comes to run out, the two are the
   same. If not, it gives up after a number of them, or at a size. */

type typ =
  | Int
  | Bool
  | Hole
  | Param(int)
  | List(typ)
  | Arrow(typ, typ)
  | Tuple(list(typ))
  | Sum(list((string, option(typ))))
  /* The definition of that number, at arguments. */
  | Use(int, list(typ));

type def = {
  arity: int,
  body: typ,
};

/* A definition uses itself and earlier ones. Its body is a type former, so no
   type is a loop. */
type case = {
  defs: list(def),
  left: typ,
  right: typ,
};

/* As a program: the two types are those of a pair. */

let param = i => ["a", "b"] |> List.nth_exn(_, i);
let rec print = (ty: typ): string => {
  let commas = tys => String.concat(~sep=", ", List.map(tys, ~f=print));
  switch (ty) {
  | Int => "Int"
  | Bool => "Bool"
  | Hole => "?"
  | Param(i) => param(i)
  | List(ty) => "[" ++ print(ty) ++ "]"
  | Arrow(t1, t2) => "(" ++ print(t1) ++ " -> " ++ print(t2) ++ ")"
  | Tuple(tys) => "(" ++ commas(tys) ++ ")"
  | Sum(entries) => "(" ++ print_sum(entries) ++ ")"
  | Use(i, []) => "T" ++ Int.to_string(i)
  | Use(i, args) => Printf.sprintf("T%d(%s)", i, commas(args))
  };
}
and print_sum = entries =>
  List.map(entries, ~f=((name, payload)) =>
    "+ "
    ++ name
    ++ Option.value_map(payload, ~default="", ~f=ty =>
         "(" ++ print(ty) ++ ")"
       )
  )
  |> String.concat(~sep=" ");

let source = ({ defs, left, right }) =>
  List.mapi(defs, ~f=(i, { arity, body }) =>
    Printf.sprintf(
      "type T%d%s = %s in ",
      i,
      arity == 0
        ? ""
        : "(" ++ String.concat(~sep=", ", List.init(arity, ~f=param)) ++ ")",
      switch (body) {
      | Sum(entries) => print_sum(entries)
      | _ => print(body)
      },
    )
  )
  |> String.concat
  |> (
    defs =>
      Printf.sprintf(
        "%slet x : (%s, %s) = ? in 0",
        defs,
        print(left),
        print(right),
      )
  );

/* The reference. */

let rec subst = (args: list(typ), ty: typ): typ => {
  let go = subst(args);
  switch (ty) {
  | Param(i) => List.nth_exn(args, i)
  | Int
  | Bool
  | Hole => ty
  | List(ty) => List(go(ty))
  | Arrow(t1, t2) => Arrow(go(t1), go(t2))
  | Tuple(tys) => Tuple(List.map(tys, ~f=go))
  | Sum(entries) =>
    Sum(List.map(entries, ~f=((c, ty)) => (c, Option.map(ty, ~f=go))))
  | Use(i, tys) => Use(i, List.map(tys, ~f=go))
  };
};
let rec unroll = (defs, ty: typ): typ =>
  switch (ty) {
  | Use(i, args) => unroll(defs, subst(args, List.nth_exn(defs, i).body))
  | _ => ty
  };

type verdict =
  | Differ
  | Same
  | Not_found;

let rec size = ty =>
  switch (ty) {
  | Int
  | Bool
  | Hole
  | Param(_) => 1
  | List(ty) => 1 + size(ty)
  | Arrow(t1, t2) => 1 + size(t1) + size(t2)
  | Tuple(tys)
  | Use(_, tys) => 1 + List.sum((module Int), tys, ~f=size)
  | Sum(entries) =>
    1
    + List.sum((module Int), entries, ~f=((_, ty)) =>
        Option.value_map(ty, ~default=0, ~f=size)
      )
  };

let reference = (~limit=2000, { defs, left, right }): verdict => {
  let seen = Hashtbl.create((module String));
  let pairs = Queue.create();
  let given_up = ref(false);
  let add = ((l, r) as pair) =>
    if (size(l) + size(r) > 300) {
      given_up := true;
    } else {
      switch (Hashtbl.add(seen, ~key=print(l) ++ "~" ++ print(r), ~data=())) {
      | `Ok => Queue.enqueue(pairs, pair)
      | `Duplicate => ()
      };
    };
  let sorted =
    List.sort(~compare=((c1, _), (c2, _)) => String.compare(c1, c2));
  let rec go = () =>
    switch (Queue.dequeue(pairs)) {
    | None => given_up^ ? Not_found : Same
    | Some(_) when Hashtbl.length(seen) > limit => Not_found
    | Some((l, r)) =>
      let fits =
        switch (unroll(defs, l), unroll(defs, r)) {
        | (Hole, _)
        | (_, Hole)
        | (Int, Int)
        | (Bool, Bool) => true
        | (List(l), List(r)) =>
          add((l, r));
          true;
        | (Arrow(l1, l2), Arrow(r1, r2)) =>
          add((l1, r1));
          add((l2, r2));
          true;
        | (Tuple(ls), Tuple(rs)) when List.length(ls) == List.length(rs) =>
          List.iter2_exn(ls, rs, ~f=(l, r) => add((l, r)));
          true;
        | (Sum(ls), Sum(rs)) when List.length(ls) == List.length(rs) =>
          List.for_all2_exn(sorted(ls), sorted(rs), ~f=((c1, l), (c2, r)) =>
            String.equal(c1, c2)
            && (
              switch (l, r) {
              | (None, None) => true
              | (Some(l), Some(r)) =>
                add((l, r));
                true;
              | (Some(_), None)
              | (None, Some(_)) => false
              }
            )
          )
        /* Any other two forms are of two types. */
        | _ => false
        };
      fits ? go() : Differ;
    };
  add((left, right));
  go();
};

/* Whether [m] is the meet of [l] and [r]: each where the other is unknown, and
   both everywhere else, as far down as [limit] triples of small types go. */
let is_meet = (~limit=300, ctx: Ctx.t, l: Typ.t, r: Typ.t, m: Typ.t): bool => {
  let expose = ty =>
    Typ.unfold_recursive(ctx, ty) |> Option.value(~default=ty) |> Typ.term_of;
  let small = (ty: Typ.t) => {
    let count = ref(0);
    let f_typ = (continue, ty) => {
      count := count^ + 1;
      count^ > 100 ? ty : continue(ty);
    };
    ignore(Typ.map_term(~f_typ, ty): Typ.t);
    count^ <= 100;
  };
  let seen = Hashtbl.Poly.create();
  let triples = Queue.create();
  let add = (l, r, m) =>
    if (List.for_all([l, r, m], ~f=small)) {
      let key = List.map([l, r, m], ~f=TypHash.hash);
      switch (Hashtbl.add(seen, ~key, ~data=())) {
      | `Ok => Queue.enqueue(triples, (l, r, m))
      | `Duplicate => ()
      };
    };
  let all = (ls, rs, ms) =>
    List.length(ls) == List.length(ms)
    && List.length(rs) == List.length(ms)
    && {
      List.iter2_exn(List.zip_exn(ls, rs), ms, ~f=((l, r), m) =>
        add(l, r, m)
      );
      true;
    };
  let payloads = sm =>
    List.map(
      sm,
      ~f=
        fun
        | ConstructorMap.Variant(c, _, ty) => (c, ty)
        | BadEntry(ty) => ("", Some(ty)),
    )
    |> List.sort(~compare=((c1, _), (c2, _)) => String.compare(c1, c2))
    |> List.filter_map(~f=snd);
  let rec go = () =>
    switch (Queue.dequeue(triples)) {
    | None => true
    | Some(_) when Hashtbl.length(seen) > limit => true
    | Some((l, r, m)) =>
      (
        switch (expose(l), expose(r), expose(m)) {
        | (Unknown(_), Unknown(_), Unknown(_)) => true
        | (Unknown(_), Unknown(_), _) => false
        | (Unknown(_), _, _) =>
          add(r, r, m);
          true;
        | (_, Unknown(_), _) =>
          add(l, l, m);
          true;
        | (Atom(l), Atom(r), Atom(m)) =>
          Atom.equal_cls(l, m) && Atom.equal_cls(r, m)
        | (List(l), List(r), List(m)) => all([l], [r], [m])
        | (Arrow(l1, l2), Arrow(r1, r2), Arrow(m1, m2)) =>
          all([l1, l2], [r1, r2], [m1, m2])
        | (Prod(ls), Prod(rs), Prod(ms)) => all(ls, rs, ms)
        | (Sum(ls), Sum(rs), Sum(ms)) =>
          all(payloads(ls), payloads(rs), payloads(ms))
        /* The generated types have no other form, and any other three are not
           of one type. */
        | _ => false
        }
      )
      && go()
    };
  add(l, r, m);
  go();
};

/* The cases. */

let pick = (xs, rs) => QCheck.Gen.oneof_list(xs, rs);
let below = (n, rs) => QCheck.Gen.int_bound(n - 1, rs);

/* A type over [params] parameters and the definitions of [arities]. */
let rec typ = (~params, ~arities, fuel, rs): typ => {
  let sub = () => typ(~params, ~arities, fuel - 1, rs);
  let leaf = () =>
    pick([Int, Bool] @ List.init(params * 2, ~f=i => Param(i / 2)), rs);
  switch (fuel <= 0 ? 0 : below(8, rs)) {
  | 0
  | 1 => leaf()
  | 2 => List(sub())
  | 3 => Tuple([sub(), sub()])
  | 4 => Arrow(sub(), sub())
  | _ =>
    switch (arities) {
    | [] => leaf()
    | _ =>
      let i = below(List.length(arities), rs);
      Use(i, List.init(List.nth_exn(arities, i), ~f=_ => sub()));
    }
  };
};
let body = (~params, ~arities, rs): typ => {
  let sub = () => typ(~params, ~arities, 2, rs);
  switch (below(5, rs)) {
  | 0 => Tuple([sub(), sub()])
  | 1 => List(sub())
  | _ => Sum([("N", None), ("C", Some(sub())), ("D", Some(sub()))])
  };
};

let definitions = (rs): list(def) =>
  List.fold(
    List.init(1 + below(3, rs), ~f=Fn.id),
    ~init=[],
    ~f=(defs, _) => {
      let arity = below(3, rs);
      let arities = List.map(defs, ~f=d => d.arity) @ [arity];
      defs
      @ [
        {
          arity,
          body: body(~params=arity, ~arities, rs),
        },
      ];
    },
  );
let arities = List.map(~f=d => d.arity);
let closed = (defs, rs) => typ(~params=0, ~arities=arities(defs), 1, rs);
let use = (defs, i, rs) =>
  Use(
    i,
    List.init(List.nth_exn(arities(defs), i), ~f=_ => closed(defs, rs)),
  );

/* One type function at two lists of arguments. */
let one_family = (rs): case => {
  let defs = definitions(rs);
  let i = List.length(defs) - 1;
  {
    defs,
    left: use(defs, i, rs),
    right: use(defs, i, rs),
  };
};

/* A type in place of a part of [ty], at some places: the same one written in
   another way, `?`, or another. Uses of definitions are renumbered by [name].
   [fuel]: how many steps of recursion are written out inside each other. */
let rec respell = (~fuel=2, ~defs, ~params, ~name, ~changes, ty, rs): typ => {
  let go = ty => respell(~fuel, ~defs, ~params, ~name, ~changes, ty, rs);
  let inside = ty =>
    switch (ty) {
    | Int
    | Bool
    | Hole
    | Param(_) => ty
    | List(ty) => List(go(ty))
    | Arrow(t1, t2) => Arrow(go(t1), go(t2))
    | Tuple(tys) => Tuple(List.map(tys, ~f=go))
    | Sum(entries) =>
      let entries =
        List.map(entries, ~f=((c, ty)) => (c, Option.map(ty, ~f=go)));
      Sum(below(2, rs) == 0 ? entries : List.rev(entries));
    | Use(i, args) => Use(name(i), List.map(args, ~f=go))
    };
  switch (ty, below(14, rs)) {
  /* One step written out. */
  | (Use(i, args), 0 | 1 | 2 | 3) when fuel > 0 =>
    respell(
      ~fuel=fuel - 1,
      ~defs,
      ~params,
      ~name,
      ~changes,
      subst(args, List.nth_exn(defs, i).body),
      rs,
    )
  | (_, 4) when changes => Hole
  | (_, 5) when changes => typ(~params, ~arities=[], 1, rs)
  | _ => inside(ty)
  };
};

/* A type, and the same with other definitions: each of the first written in
   another way, and perhaps changed. The two may share definitions. */
let two_definitions = (~changes, rs): case => {
  let defs = definitions(rs);
  let n = List.length(defs);
  let shared = below(n + 1, rs) / 2;
  let name = i => i < shared ? i : i + n;
  let changes = changes && below(2, rs) == 0;
  let copy =
    List.mapi(defs, ~f=(i, d) =>
      i < shared
        ? {
          arity: 0,
          body: Tuple([]),
        }
        : {
          ...d,
          body: respell(~defs, ~params=d.arity, ~name, ~changes, d.body, rs),
        }
    );
  let left = use(defs, n - 1, rs);
  {
    defs: defs @ copy,
    left,
    right:
      switch (left) {
      | Use(i, args) => Use(name(i), args)
      | _ => left
      },
  };
};

/* [ty] with `?` for some of its parts. */
let rec with_holes = (ty: typ, rs): typ => {
  let go = ty => with_holes(ty, rs);
  switch (ty) {
  | _ when below(5, rs) == 0 => Hole
  | Int
  | Bool
  | Hole
  | Param(_) => ty
  | List(ty) => List(go(ty))
  | Arrow(t1, t2) => Arrow(go(t1), go(t2))
  | Tuple(tys) => Tuple(List.map(tys, ~f=go))
  | Sum(entries) =>
    Sum(List.map(entries, ~f=((c, ty)) => (c, Option.map(ty, ~f=go))))
  | Use(i, args) => Use(i, List.map(args, ~f=go))
  };
};

/* Two type functions that are one but for `?`, which either can have where the
   other uses a parameter or hands it on, at arguments that are alike but for
   `?` and sometimes not alike. What each of the two says of a place is then not
   what the other says, at one depth and not at another. */
let two_with_holes = (rs): case => {
  let defs = definitions(rs);
  let n = List.length(defs);
  let shared = n - 1;
  let last = List.nth_exn(defs, shared);
  let one = name => {
    ...last,
    body: {
      let holes = ty => with_holes(ty, rs);
      let rec renamed = ty =>
        switch (ty) {
        | Use(i, args) =>
          Use(i == shared ? name : i, List.map(args, ~f=renamed))
        | Int
        | Bool
        | Hole
        | Param(_) => ty
        | List(ty) => List(renamed(ty))
        | Arrow(t1, t2) => Arrow(renamed(t1), renamed(t2))
        | Tuple(tys) => Tuple(List.map(tys, ~f=renamed))
        | Sum(entries) =>
          Sum(
            List.map(entries, ~f=((c, ty)) =>
              (c, Option.map(ty, ~f=renamed))
            ),
          )
        };
      /* The definition itself stays a type former. */
      switch (renamed(last.body)) {
      | Sum(entries) =>
        Sum(
          List.map(entries, ~f=((c, ty)) => (c, Option.map(ty, ~f=holes))),
        )
      | Tuple(tys) => Tuple(List.map(tys, ~f=holes))
      | List(ty) => List(holes(ty))
      | ty => ty
      };
    },
  };
  let args =
    List.init(last.arity, ~f=_ => closed(List.take(defs, shared), rs));
  let at = args =>
    List.map(args, ~f=ty =>
      switch (below(4, rs)) {
      | 0 => Hole
      | 1 => with_holes(ty, rs)
      | _ => ty
      }
    );
  {
    defs: List.take(defs, shared) @ [one(shared), one(shared + 1)],
    left: Use(shared, at(args)),
    right: Use(shared + 1, at(args)),
  };
};

let show_case = c =>
  Printf.sprintf(
    "%s\nreference: %s",
    source(c),
    switch (reference(c)) {
    | Differ => "differ"
    | Same => "same"
    | Not_found => "no difference found"
    },
  );

let pair_of = (src: string): (Ctx.t, Typ.t, Typ.t) => {
  let (ctx, ty) = Test_Statics_TypeLoops.annotation(src);
  switch (Typ.weak_head_normalize(ctx, ty).term) {
  | Prod([left, right]) => (ctx, left, right)
  /* The program annotates a pair. */
  | _ => QCheck.Test.fail_report("the annotation is a pair")
  };
};

/* [always]: the types are of one family, where statics needs no limit, so that
   it finds what the reference does even where that gave up. */
let agrees = (~speed_level=`Quick, ~count=100, ~always=false, name, gen) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level,
    QCheck.Test.make(
      ~name,
      ~count,
      QCheck.make(gen, ~print=show_case),
      case => {
        let (ctx, left, right) = pair_of(source(case));
        let there = Typ.meet(ctx, left, right);
        let back = Typ.meet(ctx, right, left);
        if (!Bool.equal(Option.is_some(there), Option.is_some(back))) {
          QCheck.Test.fail_report("the answer depends on the order");
        };
        switch (reference(case), there, back) {
        | (Differ, Some(_), _) =>
          QCheck.Test.fail_report("different types are taken for the same")
        | (Same, None, _) =>
          QCheck.Test.fail_report("the same type is taken for two")
        | (Not_found, None, _) when always =>
          QCheck.Test.fail_report("one family is taken for two types")
        | (_, Some(there), Some(back)) =>
          is_meet(ctx, left, right, there)
          && is_meet(ctx, left, right, back)
          || QCheck.Test.fail_reportf(
               "the meet is not that of the two: %s, and in the other order %s",
               Typ.pretty_print(there),
               Typ.pretty_print(back),
             )
        | (_, None, _)
        | (_, _, None) => true
        };
      },
    ),
  );

let compared = (name, defs, left, right, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let (ctx, left, right) =
        pair_of(
          Printf.sprintf("%s let x : (%s, %s) = ? in 0", defs, left, right),
        );
      check(bool, name, expected, Typ.is_consistent(ctx, left, right));
      check(bool, "swapped", expected, Typ.is_consistent(ctx, right, left));
    },
  );

/* Large types: a program with the two, and the time to check it is that of a
   small one, or it would not end. */
let fields = (name, ty) =>
  List.init(8, ~f=i => Printf.sprintf("%s%d=%s", name, i, ty(i)))
  |> String.concat(~sep=", ");
let record = (name, last) =>
  Printf.sprintf(
    "type %s0 = (%s)",
    name,
    fields("a", i => i == 7 ? last : "Int"),
  )
  ++ String.concat(
       List.init(6, ~f=k =>
         Printf.sprintf(
           "; type %s%d = (%s)",
           name,
           k + 1,
           fields("f", _ => name ++ Int.to_string(k)),
         )
       ),
     );
let functions = (name, last) =>
  Printf.sprintf("type %s0 = %s", name, last)
  ++ String.concat(
       List.init(30, ~f=k =>
         Printf.sprintf(
           "; type %s%d = %s%d -> %s%d",
           name,
           k + 1,
           name,
           k,
           name,
           k,
         )
       ),
     );
let large_types =
  String.concat(
    ~sep="; ",
    [
      functions("F", "Int"),
      functions("G", "?"),
      functions("H", "Bool"),
      record("T", "Int"),
      record("V", "Int"),
      record("U", "?"),
      record("W", "Bool"),
      "type R(a) = + Leaf + Node(a, T6, R(a))",
      "type S(a) = + Leaf + Node(a, V6, (+ Leaf + Node(a, U6, S(a))))",
      "type P(a) = (a, a, a, a, a, a, a, a)",
    ],
  );
let deep = (name, leaf) =>
  String.concat(List.init(7, ~f=_ => name ++ "("))
  ++ leaf
  ++ String.make(7, ')');
/* The definitions are in a module M: each name but Int has to say so. */
let in_module = ty =>
  String.to_list(ty)
  |> List.map(~f=c =>
       Char.is_uppercase(c) && !Char.equal(c, 'I')
         ? "M." ++ Char.to_string(c) : Char.to_string(c)
     )
  |> String.concat;
let large = (name, left, right, expected) =>
  test_case(
    name,
    `Quick,
    () => {
      let defs =
        String.is_substring(left, ~substring="M.")
          ? "module M = { " ++ large_types ++ " } in "
          : String.substr_replace_all(
              large_types ++ "; ",
              ~pattern="; ",
              ~with_=" in ",
            );
      let errors =
        /* Not by the editor's parser, which takes most of a minute for this. */
        Test_Statics_ParameterizedTypes.parse_menhir_exp(
          Printf.sprintf(
            "%s let x : %s = ? in let y : %s = x in 1",
            defs,
            left,
            right,
          ),
        )
        |> Test_Statics_Prelude.statics
        |> Test_Statics_Prelude.errors;
      check(bool, name, expected, List.is_empty(errors));
    },
  );

/* `Q` with an Int in it, or with a Bool, and a type function `H` that holds it.
   `H`'s argument does not matter. Meeting the two `H` by their definitions
   first, statics meets `Q` while it assumes that `U` does, and rejects `U` after
   that. The answer about `Q` reaches the assumption about `U` only through that
   about `W`, and is asked for again when the `H` are unrolled. The types are
   made here, as those of a program have other names in the two places. */
let resting_on_a_failed_pair = (~filler: Typ.t, leaf: Typ.t): (Typ.t, Typ.t) => {
  let name = TyVar.of_written;
  let binder = (x): TPat.t => Var(name(x)) |> TPat.temp;
  let var = (x): Typ.t => Var(name(x)) |> Typ.temp;
  let recursive = (x, body): Typ.t => Rec(binder(x), body) |> Typ.temp;
  let abs = (body): Typ.t => TypAbs(binder("a"), body) |> Typ.temp;
  let apply = (fn, arg): Typ.t => TypParamAp(fn, arg) |> Typ.temp;
  let int: Typ.t = Atom(Int) |> Typ.temp;
  let sum = (entries): Typ.t =>
    Sum(
      List.map(entries, ~f=((c, ty)) =>
        ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, ty)
      ),
    )
    |> Typ.temp;
  let put = (ty, x, body) => Typ.subst(ty, binder(x), body);
  let q =
    recursive(
      "Q",
      sum([("Qa", Some(var("Z"))), ("Qb", Some(var("W")))]),
    );
  let w =
    recursive("W", sum([("Wa", Some(q)), ("Wb", Some(var("U")))]));
  let g =
    recursive(
      "G",
      abs(
        sum([
          ("G0", None),
          ("Ga", Some(apply(var("G"), w))),
          ("Gb", Some(apply(var("G"), leaf))),
        ]),
      ),
    );
  let z = recursive("Z", sum([("Za", Some(apply(g, int)))]));
  let u = recursive("U", sum([("Ua", Some(z)), ("Ub", Some(leaf))]));
  let z = put(u, "U", z);
  let w = put(u, "U", put(z, "Z", w));
  let q = put(w, "W", put(z, "Z", q));
  /* So many entries that the pairs after them are kept. */
  let many: Typ.t = Prod(List.init(200, ~f=_ => filler)) |> Typ.temp;
  let h =
    recursive(
      "H",
      abs(
        sum([
          ("H0", Some(many)),
          ("Ha", Some(apply(var("H"), u))),
          ("Hb", Some(q)),
        ]),
      ),
    );
  (q, apply(h, int));
};

let tests = (
  "Statics.TypeEquality",
  [
    /* 2254/F171. */
    compared(
      "an argument that is never used",
      "type Ph(a) = + A + B(Ph(a)) in",
      "Ph(Int)",
      "Ph(Bool)",
      true,
    ),
    compared(
      "an argument that only grows",
      "type T(a) = + E + C(T((a, a))) in",
      "T(Int)",
      "T(Bool)",
      true,
    ),
    compared(
      "an argument used after some calls",
      "type T(a, b) = + E(a) + C(T(b, Int)) in",
      "T(Int, Int)",
      "T(Int, Bool)",
      false,
    ),
    compared(
      "an argument handed to a type function that does not use it",
      "type Ph(a) = + A + B(Ph(a)) in type T(a) = + E + C(Ph(a), T(a)) in",
      "T(Int)",
      "T(Bool)",
      true,
    ),
    compared(
      "an argument handed to one that uses it",
      "type L(a) = + N + C(a, L(a)) in type T(a) = + E + C(L(a), T(a)) in",
      "T(Int)",
      "T(Bool)",
      false,
    ),
    compared(
      "an argument whose entry another takes the place of",
      "type T(a) = + N(((x=a) ... (x=Int)).x) + C((x=a, x=Int, y=Int)) + D((x=a) ... (x=Bool)) + E(T(a)) in",
      "T(Int)",
      "T(Bool)",
      true,
    ),
    compared(
      "an argument beside such an entry",
      "type T(a) = + N(((x=a, y=a) ... (x=Int)).y) + E(T(a)) in",
      "T(Int)",
      "T(Bool)",
      false,
    ),
    compared(
      "arguments of functions that call each other",
      "type T(a, b) = + E + C((rec S -> + F(b) + G(T(a, b), S))) in",
      "T(Int, Int)",
      "T(Bool, Int)",
      true,
    ),
    compared(
      "the other argument of functions that call each other",
      "type T(a, b) = + E + C((rec S -> + F(b) + G(T(a, b), S))) in",
      "T(Int, Int)",
      "T(Int, Bool)",
      false,
    ),
    compared(
      "one argument given later",
      "type F = abs a -> abs b -> + N(a) + C(F(a)(b)) in",
      "F(Int)(Int)",
      "F(Int)(Bool)",
      true,
    ),
    agrees(~always=true, "one type function, two arguments", one_family),
    /* 2254/F225. */
    compared(
      "a step written out, without parameters",
      "type A = + N + C(A) in type B = + N + C(+ N + C(B)) in",
      "A",
      "B",
      true,
    ),
    compared(
      "a step written out, with a parameter",
      "type A(a) = + N + C(a, A(a)) in type B(a) = + N + C(a, (+ N + C(a, B(a)))) in",
      "A(Int)",
      "B(Int)",
      true,
    ),
    compared(
      "a step written out, wrongly",
      "type A = + N + C(Int, A) in type B = + N + C(Int, (+ N + C(Bool, B))) in",
      "A",
      "B",
      false,
    ),
    compared(
      "two steps against three",
      "type A = + N + C(+ N + C(A)) in type B = + N + C(+ N + C(+ N + C(B))) in",
      "A",
      "B",
      true,
    ),
    compared(
      "an argument that grows and does not matter",
      "type A(a) = + N + C(A((a, a))) in type B(a) = + N + C(+ N + C(B([a]))) in",
      "A(Int)",
      "B(Bool)",
      true,
    ),
    compared(
      "arguments that change places",
      "type A(a, b) = + N + C(a, A(b, a)) in type B(a, b) = + N + C(a, (+ N + C(b, B(a, b)))) in",
      "A(Int, Bool)",
      "B(Int, Bool)",
      true,
    ),
    compared(
      "definitions that grow alike, one with a hole",
      "type A(a) = + N + C(a, A([a])) in type B(a) = + N + C(?, B([a])) in",
      "A(Int)",
      "B(Int)",
      true,
    ),
    test_case(
      "the meet keeps an argument that matters to one of the two only",
      `Quick,
      () => {
        let (ctx, left, right) =
          pair_of(
            "type A(a) = + N + C(a, A(a)) in type B(a) = + N + C(?, B(a)) in let x : (A(Int), B(Bool)) = ? in 0",
          );
        let is_left = met =>
          Option.exists(met, ~f=is_meet(ctx, left, right));
        check(bool, "A(Int)", true, is_left(Typ.meet(ctx, left, right)));
        check(bool, "swapped", true, is_left(Typ.meet(ctx, right, left)));
      },
    ),
    /* The arguments double at each step. This is to end, whatever the answer. */
    test_case(
      "arguments that double, and one definition far from the other",
      `Quick,
      () => {
        let (ctx, left, right) =
          pair_of(
            "type A(a, b) = + N + C((A(b, b) -> b)) + D(A(A(Int, a), A(b, b))) in type B(a, b) = + N + C((B(b, b) -> b)) + D((+ N + C((B(B(b, b), B(b, b)) -> B(b, b))) + D(B(B(Int, B(Int, a)), B(B(b, b), B(b, b)))))) in let x : (A(A(Int, Bool), Int), B(A(Int, Bool), Int)) = ? in 0",
          );
        check(
          bool,
          "the same in both orders",
          Typ.is_consistent(ctx, left, right),
          Typ.is_consistent(ctx, right, left),
        );
      },
    ),
    /* Both have `?` one step down, so nothing is known there: not the argument
       that one of them is given here, and that the other hands on. */
    test_case("the meet says no more than the two", `Quick, () =>
      List.iter(
        [
          (
            "type A(a) = + N + C(a, A(?)) in type B(a) = + N + C(?, B(a)) in",
            "A(Int)",
            "B(Bool)",
          ),
          (
            "type A(a, b) = + N + C(a, A(?, b)) in type B(a, b) = + N + C(?, B(b, ?)) in",
            "A(Int, Int)",
            "B(Bool, Int)",
          ),
          (
            "type A(a) = + N + C(a, a) + D(?) in type B(a) = + N + C(a, ?) + D(B(a)) in",
            "A(?)",
            "B(Int)",
          ),
        ],
        ~f=((defs, left, right)) => {
          let (ctx, left, right) =
            pair_of(
              Printf.sprintf(
                "%s let x : (%s, %s) = ? in 0",
                defs,
                left,
                right,
              ),
            );
          let met = (l, r) =>
            Option.exists(
              Typ.meet(ctx, l, r),
              ~f=is_meet(ctx, left, right),
            );
          check(bool, defs, true, met(left, right));
          check(bool, "swapped", true, met(right, left));
        },
      )
    ),
    /* One large argument is one object, and does not grow by changing places.
       Without names, as in a running program or a module, too. */
    test_case(
      "large arguments that change places",
      `Quick,
      () => {
        let (ctx, left, right) =
          pair_of(
            String.substr_replace_all(
              record("T", "Int") ++ "; ",
              ~pattern="; ",
              ~with_=" in ",
            )
            ++ "type A(a, b) = + N + C(a, A(b, a)) in type B(a, b) = + N + C(a, (+ N + C(b, B(a, b)))) in let x : (A(T6, Bool), B(T6, Bool)) = ? in 0",
          );
        let normal = Typ.normalize(ctx);
        check(bool, "by name", true, Typ.is_consistent(ctx, left, right));
        check(
          bool,
          "written out",
          true,
          Typ.is_consistent(ctx, normal(left), normal(right)),
        );
      },
    ),
    /* Undecided, so it counts as different: issue 3384. */
    compared(
      "a step written out, the argument growing",
      "type P(a) = + Leaf(a) + Node(P((a, a))) in type Q(a) = + Leaf(a) + Node(+ Leaf((a, a)) + Node(Q(((a, a), (a, a))))) in",
      "P(Int)",
      "Q(Int)",
      false,
    ),
    test_case(
      "an answer that rests on a pair found to differ later",
      `Quick,
      () => {
        let (q1, h1) =
          resting_on_a_failed_pair(
            ~filler=Atom(Int) |> Typ.temp,
            Atom(Int) |> Typ.temp,
          );
        let (q2, h2) =
          resting_on_a_failed_pair(
            ~filler=Unknown(Internal) |> Typ.temp,
            Atom(Bool) |> Typ.temp,
          );
        let meet = Typ.is_consistent(Ctx.empty);
        check(bool, "Q", false, meet(q1, q2));
        check(bool, "H, which holds Q", false, meet(h1, h2));
        check(bool, "swapped", false, meet(h2, h1));
      },
    ),
    agrees("one type written twice", two_definitions(~changes=false)),
    agrees(
      "one type written twice, and changed",
      two_definitions(~changes=true),
    ),
    agrees("two definitions with holes", two_with_holes),
    agrees(
      ~speed_level=`Slow,
      ~count=2000,
      "two definitions with holes, more",
      two_with_holes,
    ),
    agrees(
      ~speed_level=`Slow,
      ~count=1000,
      ~always=true,
      "one type function, two arguments, more",
      one_family,
    ),
    agrees(
      ~speed_level=`Slow,
      ~count=1000,
      "one type written twice, more",
      two_definitions(~changes=false),
    ),
    agrees(
      ~speed_level=`Slow,
      ~count=1000,
      "one type written twice, and changed, more",
      two_definitions(~changes=true),
    ),
    /* Records of eight fields, each of the type one level down, seven levels
       deep: written in 56 fields, they stand for 2,097,152. */
    ...List.concat_map(
         [
           ("the same record", "T6", "T6", true),
           ("a record written twice", "T6", "V6", true),
           ("functions of functions", "F30", "G30", true),
           ("functions of functions, not of one type", "F30", "H30", false),
           ("a hole at the bottom", "T6", "U6", true),
           ("another type at the bottom", "T6", "W6", false),
           ("a recursive type with a record in it", "R(T6)", "S(U6)", true),
           (
             "the same, and another type at the bottom",
             "R(T6)",
             "S(W6)",
             false,
           ),
           (
             "tuples in tuples, by a type function",
             deep("P", "Int"),
             deep("P", "?"),
             true,
           ),
         ],
         ~f=((name, left, right, expected)) =>
         [
           large(name, left, right, expected),
           large(
             name ++ ", in a module",
             in_module(left),
             in_module(right),
             expected,
           ),
         ]
       ),
  ],
);

open Alcotest;
open Language;
open Test_Statics_Prelude;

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
   both everywhere else, as far down as [limit] triples go. */
let is_meet = (~limit=300, ctx: Ctx.t, l: Typ.t, r: Typ.t, m: Typ.t): bool => {
  let expose = ty =>
    Typ.unfold_recursive(ctx, ty) |> Option.value(~default=ty) |> Typ.term_of;
  let print3 = (l, r, m) => Typ.(show(l) ++ show(r) ++ show(m));
  let seen = Hashtbl.create((module String));
  let triples = Queue.create();
  let add = (l, r, m) =>
    switch (Hashtbl.add(seen, ~key=print3(l, r, m), ~data=())) {
    | `Ok => Queue.enqueue(triples, (l, r, m))
    | `Duplicate => ()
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
let agrees = (~count, ~always=false, name, gen) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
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
        | _ => true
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
    agrees(
      ~count=600,
      ~always=true,
      "one type function, two arguments",
      one_family,
    ),
  ],
);

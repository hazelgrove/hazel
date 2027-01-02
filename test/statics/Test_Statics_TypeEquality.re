open Alcotest;
open Language;

/* Which recursive types statics takes for the same (Typ.meet), against plain
   unrolling.

   The reference below knows nothing of how statics compares types. It has type
   definitions of its own, and unrolls two types side by side until something
   differs, nearest first. If the pairs it comes to run out, the two are the
   same. If not, it gives up after a number of them, or at a size. */

type way =
  | Applied
  | Applied_to_two
  | Entry;

/* What is written of an entry's label. */
type label =
  | Unwritten
  /* `_=…` and `?=…` */
  | Explicit_none
  | Label_hole
  | Name(string);

type typ =
  | Int
  | Bool
  | Hole
  /* `(?)`, for an entry that takes no label: also what an entry that is a
     parameter is at `?`. */
  | Held
  | Param(int)
  | List(typ)
  | Arrow(typ, typ)
  | Tuple(list((label, typ)))
  | Sum(list((string, option(typ))))
  /* The definition of that number, at arguments. */
  | Use(int, list(typ))
  /* The type, written as something that reduces to it. */
  | Written(way, typ)
  /* The entry x of a type. That of a parameter is not known before the
     parameter is. */
  | Get(typ)
  /* `?`, written as an entry that mentions the type: `Box(…)..x`, for
     `type Box(t) = (x = Drop(t, Box(t)))` and `type Drop(u, v) = ?`. */
  | Dropped(typ)
  /* A sum with a hole for other entries, `+ N + ?`. */
  | Open(list((string, option(typ))))
  /* `poly ? -> …`, which does not say how many types it takes, or `poly p -> …`
     and `poly p, q -> …`, and these variables. */
  | Poly(binders, typ)
  | Bound(int)
and binders =
  | Any
  | Named(int);

let record = (t1, t2) => Tuple([(Name("x"), t1), (Name("y"), t2)]);

/* The types a type is made of, and the type with [f] of each. */
let parts = (ty: typ): list(typ) =>
  switch (ty) {
  | Int
  | Bool
  | Hole
  | Held
  | Bound(_)
  | Param(_) => []
  | List(ty)
  | Poly(_, ty)
  | Written(_, ty)
  | Get(ty)
  | Dropped(ty) => [ty]
  | Arrow(t1, t2) => [t1, t2]
  | Tuple(entries) => List.map(entries, ~f=snd)
  | Use(_, tys) => tys
  | Sum(entries)
  | Open(entries) => List.filter_map(entries, ~f=snd)
  };
let map_parts = (f: typ => typ, ty: typ): typ =>
  switch (ty) {
  | Int
  | Bool
  | Hole
  | Held
  | Bound(_)
  | Param(_) => ty
  | List(ty) => List(f(ty))
  | Poly(binders, ty) => Poly(binders, f(ty))
  | Written(way, ty) => Written(way, f(ty))
  | Get(ty) => Get(f(ty))
  | Dropped(ty) => Dropped(f(ty))
  | Arrow(t1, t2) => Arrow(f(t1), f(t2))
  | Tuple(entries) =>
    Tuple(List.map(entries, ~f=((label, ty)) => (label, f(ty))))
  | Use(i, tys) => Use(i, List.map(tys, ~f))
  | Sum(entries) =>
    Sum(List.map(entries, ~f=((c, ty)) => (c, Option.map(ty, ~f))))
  | Open(entries) =>
    Open(List.map(entries, ~f=((c, ty)) => (c, Option.map(ty, ~f))))
  };
/* The same where [f] says what a type is, however it is written. Only an entry
   that is `?` as written may take a label. */
let reduce_parts = (f: typ => typ, ty: typ): typ =>
  switch (ty) {
  | Tuple(entries) =>
    Tuple(
      List.map(entries, ~f=((label, ty)) =>
        switch (label, ty, f(ty)) {
        | (Unwritten, Hole, reduced) => (label, reduced)
        | (Unwritten, _, Hole) => (label, Held)
        | (_, _, reduced) => (label, reduced)
        }
      ),
    )
  /* Only entries say something of labels. */
  | _ => map_parts(f, ty)
  };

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
let print_label =
  fun
  | Unwritten => ""
  | Explicit_none => "_="
  | Label_hole => "?="
  | Name(name) => name ++ "=";
let rec print = (ty: typ): string => {
  let commas = tys => String.concat(~sep=", ", List.map(tys, ~f=print));
  switch (ty) {
  | Int => "Int"
  | Bool => "Bool"
  | Hole => "?"
  | Held => "(?)"
  | Param(i) => param(i)
  | List(ty) => "[" ++ print(ty) ++ "]"
  | Arrow(t1, t2) => "(" ++ print(t1) ++ " -> " ++ print(t2) ++ ")"
  | Tuple(entries) =>
    "("
    ++ (
      List.map(entries, ~f=((label, ty)) =>
        print_label(label) ++ print(ty)
      )
      |> String.concat(~sep=", ")
    )
    ++ ")"
  | Sum(entries) => "(" ++ print_sum(entries) ++ ")"
  | Open(entries) => "(" ++ print_sum(entries) ++ " + ?)"
  | Poly(binders, ty) =>
    let binders =
      switch (binders) {
      | Any => "?"
      | Named(1) => "p"
      | Named(_) => "p, q"
      };
    "(poly " ++ binders ++ " -> " ++ print(ty) ++ ")";
  | Bound(i) => i == 0 ? "p" : "q"
  | Use(i, []) => "T" ++ Int.to_string(i)
  | Use(i, args) => Printf.sprintf("T%d(%s)", i, commas(args))
  | Written(Applied, ty) => "Id(" ++ print(ty) ++ ")"
  | Written(Applied_to_two, ty) => "Const(" ++ print(ty) ++ ", Int)"
  | Written(Entry, ty) => "(x=" ++ print(ty) ++ ", y=Bool)..x"
  | Get(ty) => print(ty) ++ "..x"
  | Dropped(ty) => "Box(" ++ print(ty) ++ ")..x"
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

let rec is_written = ty =>
  switch (ty) {
  | Written(_)
  | Dropped(_) => true
  /* Any other is, if a part of it is. */
  | _ => List.exists(parts(ty), ~f=is_written)
  };

/* The definitions in front of a program with these types in it. */
let print_defs_for = (defs, tys: list(typ)): string => {
  let written =
    List.exists(defs, ~f=d => is_written(d.body))
    || List.exists(tys, ~f=is_written);
  let def = (i, { arity, body }) =>
    Printf.sprintf(
      "type T%d%s = %s in ",
      i,
      arity == 0
        ? ""
        : "(" ++ String.concat(~sep=", ", List.init(arity, ~f=param)) ++ ")",
      switch (body) {
      | Sum(entries) => print_sum(entries)
      | Open(entries) => print_sum(entries) ++ " + ?"
      | _ => print(body)
      },
    );
  (
    written
      ? "type Id(x) = x in type Const(x, y) = x in type Drop(u, v) = ? in type Box(t) = (x=Drop(t, Box(t))) in "
      : ""
  )
  ++ String.concat(List.mapi(defs, ~f=def));
};

let source = ({ defs, left, right }) =>
  Printf.sprintf(
    "%slet x : (%s, %s) = ? in 0",
    print_defs_for(defs, [left, right]),
    print(left),
    print(right),
  );

/* The reference. */

let rec subst = (args: list(typ), ty: typ): typ =>
  switch (ty) {
  | Param(i) => List.nth_exn(args, i)
  | _ => reduce_parts(subst(args), ty)
  };
/* [ty] as it is, however it is written. */
let rec plain = (ty: typ): typ =>
  switch (ty) {
  | Written(_, ty) => plain(ty)
  | Dropped(_) => Hole
  | _ => reduce_parts(plain, ty)
  };
let rec unroll = (defs, ty: typ): typ =>
  switch (ty) {
  | Written(_, ty) => unroll(defs, ty)
  | Held
  | Dropped(_) => Hole
  | Get(ty) =>
    switch (unroll(defs, ty)) {
    | Tuple(entries) =>
      List.find_map(entries, ~f=((label, ty)) =>
        Poly.equal(label, Name("x")) ? Some(unroll(defs, ty)) : None
      )
      |> Option.value(~default=Hole)
    /* Only a tuple has entries. */
    | _ => Hole
    }
  | Use(i, args) => unroll(defs, subst(args, List.nth_exn(defs, i).body))
  | _ => ty
  };

/* Whether two tuples can have the same labels, each of their entries one name or
   none, and no name twice. */
let labels_fit = (ls: list((label, typ)), rs: list((label, typ))): bool => {
  let said = ((label, ty)) =>
    switch (label, ty) {
    | (Name(name), _) => `Name(name)
    | (Label_hole, _)
    | (Unwritten, Hole) => `Any
    | (Explicit_none | Unwritten, _) => `None
    };
  let names =
    List.map2_exn(ls, rs, ~f=(l, r) =>
      switch (said(l), said(r)) {
      | (`Name(a), `Name(b)) => String.equal(a, b) ? Ok(Some(a)) : Error()
      | (`Name(a), `Any)
      | (`Any, `Name(a)) => Ok(Some(a))
      | (`Name(_), `None)
      | (`None, `Name(_)) => Error()
      | (`Any | `None, `Any | `None) => Ok(None)
      }
    )
    |> Result.all;
  switch (names) {
  | Ok(names) =>
    !List.contains_dup(List.filter_opt(names), ~compare=String.compare)
  | Error () => false
  };
};

type verdict =
  | Differ
  | Same
  | Not_found;

let rec size = ty => 1 + List.sum((module Int), parts(ty), ~f=size);

let reference = (~limit=2000, { defs, left, right }): verdict => {
  let defs =
    List.map(defs, ~f=d =>
      {
        ...d,
        body: plain(d.body),
      }
    );
  let (left, right) = (plain(left), plain(right));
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
  /* An entry that one side lacks has to be one that its hole can stand for. */
  let sums = (~open_l, ~open_r, ls, rs) => {
    let find = (entries, c) =>
      List.Assoc.find(entries, c, ~equal=String.equal);
    let has_all = (entries, others) =>
      List.for_all(others, ~f=((c, _)) =>
        Option.is_some(find(entries, c))
      );
    (open_l || has_all(ls, rs))
    && (open_r || has_all(rs, ls))
    && List.for_all(ls, ~f=((c, l)) =>
         switch (l, find(rs, c)) {
         | (_, None)
         | (None, Some(None)) => true
         | (Some(l), Some(Some(r))) =>
           add((l, r));
           true;
         | (Some(_), Some(None))
         | (None, Some(Some(_))) => false
         }
       );
  };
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
          List.iter2_exn(ls, rs, ~f=((_, l), (_, r)) => add((l, r)));
          labels_fit(ls, rs);
        | (Sum(ls), Sum(rs)) => sums(~open_l=false, ~open_r=false, ls, rs)
        | (Open(ls), Sum(rs)) => sums(~open_l=true, ~open_r=false, ls, rs)
        | (Sum(ls), Open(rs)) => sums(~open_l=false, ~open_r=true, ls, rs)
        | (Open(ls), Open(rs)) => sums(~open_l=true, ~open_r=true, ls, rs)
        | (Poly(Named(m), l), Poly(Named(n), r)) =>
          add((l, r));
          m == n;
        | (Poly(_, l), Poly(_, r)) =>
          add((l, r));
          true;
        | (Bound(i), Bound(j)) => i == j
        /* Any other two forms are of two types. */
        | _ => false
        };
      fits ? go() : Differ;
    };
  add((left, right));
  go();
};

/* Whether [m] is the meet of [l] and [r]: each where the other is unknown, and
   both everywhere else, as far down as [limit] triples of small types go.
   Without [held], an entry `(?)`, `_ = ?` or `? = ?` is as `?`, which may take
   a label. */
let placeholder = i => TyVar.of_written("bound" ++ Int.to_string(i));
let is_meet =
    (~limit=300, ~held=true, ctx: Ctx.t, l: Typ.t, r: Typ.t, m: Typ.t): bool => {
  let ctx = ref(ctx);
  let expose = ty => Typ.term_of(Typ.head(ctx^, ty));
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
  /* What is known of a label: that there may be any, that it is not known yet,
     that there is none, or its name. */
  let label = (entry: TupleEntry.t(Typ.t)) => {
    let unless_as_unknown = known =>
      switch (expose(TupleEntry.value(entry))) {
      | Unknown(_) when !held => `Any
      | _ => known
      };
    switch (TupleEntry.type_claim(entry)) {
    | Open => `Any
    | Closed => unless_as_unknown(`None)
    | Written(_, l) =>
      switch (l.term) {
      | Label(name) => `Name(name)
      | ExplicitNonlabel => unless_as_unknown(`None)
      | EmptyHole
      | Invalid(_)
      | MultiHole(_) => unless_as_unknown(`Unknown)
      }
    };
  };
  /* Entries meet in place, and an entry of the meet has the label that is known
     of either. */
  let tuples = (ls, rs, ms) =>
    all(
      List.map(ls, ~f=TupleEntry.value),
      List.map(rs, ~f=TupleEntry.value),
      List.map(ms, ~f=TupleEntry.value),
    )
    && List.for_all2_exn(List.zip_exn(ls, rs), ms, ~f=((l, r), m) =>
         Poly.equal(
           label(m),
           switch (label(l), label(r)) {
           | (`Any, known)
           | (known, `Any)
           | (`Unknown, known)
           | (known, `Unknown | `None | `Name(_)) => known
           },
         )
       );
  /* The entries of the meet are those of both, but for a side that has a hole
     for them, and it has a hole if both do. */
  let sums = (ls, rs, ms) => {
    let is_open = ConstructorMap.has_bad_entry;
    /* Each with how often its name comes before: an error, but one that a sum
       type can have, and it is the same type as itself. */
    let named = sm =>
      List.filter_map(
        sm,
        ~f=
          fun
          | ConstructorMap.Variant(c, _, ty) => Some((c, ty))
          | BadEntry(_) => None,
      )
      |> List.folding_map(~init=[], ~f=(before, (c, ty)) =>
           (
             [c, ...before],
             ((c, List.count(before, ~f=String.equal(c))), ty),
           )
         );
    let find = (sm, c) =>
      List.Assoc.find(named(sm), c, ~equal=((c, i), (c', i')) =>
        String.equal(c, c') && i == i'
      );
    let has_all = (sm, others) =>
      List.for_all(named(others), ~f=((c, _)) =>
        Option.is_some(find(sm, c))
      );
    Bool.equal(is_open(ms), is_open(ls) && is_open(rs))
    && has_all(ms, ls)
    && has_all(ms, rs)
    && List.for_all(named(ms), ~f=((c, m)) =>
         switch (find(ls, c), find(rs, c), m) {
         | (Some(Some(l)), Some(Some(r)), Some(m)) =>
           add(l, r, m);
           true;
         | (Some(Some(ty)), None, Some(m)) =>
           add(ty, ty, m);
           is_open(rs);
         | (None, Some(Some(ty)), Some(m)) =>
           add(ty, ty, m);
           is_open(ls);
         | (Some(None), Some(None), None) => true
         | (Some(None), None, None) => is_open(rs)
         | (None, Some(None), None) => is_open(ls)
         | _ => false
         }
       );
  };
  /* The body, with its variables by their place from [base]. */
  let by_place = (~base, tp, body) => {
    let binders = TPat.binders_of(tp);
    Typ.subst_many(
      List.mapi(binders, ~f=(i, _): Typ.t =>
        Var(placeholder(base + i)) |> Typ.temp
      ),
      binders,
      body,
    );
  };
  let polys = ((tpl, l), (tpr, r), (tpm, m)) => {
    let any = TPat.binds_any_number;
    let count = tp => List.length(TPat.binders_of(tp));
    let n = max(max(count(tpl), count(tpr)), count(tpm));
    /* The first that are free in none of the three. New ones at every step would
       make each step of a recursion another triple. */
    let taken = List.concat_map([l, r, m], ~f=ty => Typ.free_vars(ty));
    let is_free = i => !List.mem(taken, placeholder(i), ~equal=TyVar.equal);
    let rec first = base =>
      List.for_all(List.range(base, base + n), ~f=is_free)
        ? base : first(base + 1);
    let base = first(0);
    for (i in base to base + n - 1) {
      if (Option.is_none(Ctx.lookup_tvar(ctx^, placeholder(i)))) {
        ctx := Typ.bind_apart(ctx^, Var(placeholder(i)) |> TPat.temp);
      };
    };
    add(
      by_place(~base, tpl, l),
      by_place(~base, tpr, r),
      by_place(~base, tpm, m),
    );
    Bool.equal(any(tpm), any(tpl) && any(tpr))
    && (any(tpl) || count(tpm) == count(tpl))
    && (any(tpr) || count(tpm) == count(tpr));
  };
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
        | (Var(l), Var(r), Var(m)) => TyVar.equal(l, m) && TyVar.equal(r, m)
        | (List(l), List(r), List(m)) => all([l], [r], [m])
        | (Arrow(l1, l2), Arrow(r1, r2), Arrow(m1, m2)) =>
          all([l1, l2], [r1, r2], [m1, m2])
        | (Prod(ls), Prod(rs), Prod(ms)) => tuples(ls, rs, ms)
        | (Sum(ls), Sum(rs), Sum(ms)) => sums(ls, rs, ms)
        | (Poly(tpl, l), Poly(tpr, r), Poly(tpm, m)) =>
          polys((tpl, l), (tpr, r), (tpm, m))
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

/* A tuple of these types, some of its entries with a label, or `?`. A single
   entry always says something of its label: it would be no tuple. */
let labels = ["x", "y", "z"];
let labeled = (tys: list(typ), rs): typ => {
  let first = below(List.length(labels), rs);
  Tuple(
    List.mapi(tys, ~f=(i, ty) =>
      switch (below(10, rs)) {
      | 0
      | 1
      | 2 => (
          Name(List.nth_exn(labels, (first + i) mod List.length(labels))),
          ty,
        )
      | 3 => (Explicit_none, ty)
      | 4 => (Label_hole, ty)
      | 5 when List.length(tys) > 1 => (Unwritten, Hole)
      | _ when List.length(tys) > 1 => (Unwritten, ty)
      | _ => (Name("x"), ty)
      }
    ),
  );
};

/* A type over [params] parameters and the definitions of [arities]. */
let rec typ = (~params, ~arities, fuel, rs): typ => {
  let sub = () => typ(~params, ~arities, fuel - 1, rs);
  let leaf = () =>
    pick([Int, Bool] @ List.init(params * 2, ~f=i => Param(i / 2)), rs);
  /* Its variables are not handed to a definition: they could get under another
     `poly` there. */
  let poly = () => {
    let n = 1 + below(2, rs);
    let one = () =>
      switch (below(4, rs)) {
      | 0 => leaf()
      | 1 => List(Bound(below(n, rs)))
      | _ => Bound(below(n, rs))
      };
    Poly(
      Named(n),
      switch (below(3, rs)) {
      | 0 => one()
      | 1 => Arrow(one(), one())
      | _ => labeled([one(), one()], rs)
      },
    );
  };
  switch (fuel <= 0 ? 0 : below(9, rs)) {
  | 0
  | 1 => leaf()
  | 8 => poly()
  | 2 => List(sub())
  | 3 => labeled(below(4, rs) == 0 ? [sub()] : [sub(), sub()], rs)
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
  | 0 => labeled(below(4, rs) == 0 ? [sub()] : [sub(), sub()], rs)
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

/* A bare `?` in a tuple leaves the label open. Wrapping it, even in
   Id, would assert the absence of a label and change the type (#3687). */
let respell_parts = (f, ty) =>
  switch (ty) {
  | Tuple(entries) =>
    Tuple(
      List.map(
        entries,
        ~f=
          fun
          | (Unwritten, Hole) as entry => entry
          | (label, ty) => (label, f(ty)),
      ),
    )
  /* Only a tuple has a label at stake. */
  | _ => map_parts(f, ty)
  };

/* A type in place of a part of [ty], at some places: the same one written in
   another way, `?`, or another. Uses of definitions are renumbered by [name].
   [fuel]: how many steps of recursion are written out inside each other. */
let rec respell = (~fuel=2, ~defs, ~params, ~name, ~changes, ty, rs): typ => {
  let go = ty => respell(~fuel, ~defs, ~params, ~name, ~changes, ty, rs);
  let inside = ty =>
    switch (ty) {
    | Sum(_) when below(2, rs) == 0 =>
      switch (map_parts(go, ty)) {
      | Sum(entries) => Sum(List.rev(entries))
      | ty => ty
      }
    | Use(i, args) => Use(name(i), List.map(args, ~f=go))
    | _ => respell_parts(go, ty)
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
  | (Tuple(entries), 7 | 8) when changes =>
    labeled(List.map(entries, ~f=((_, ty)) => go(ty)), rs)
  | (_, 6) =>
    Written(
      pick([Applied, Applied_to_two, Entry]: list(way), rs),
      inside(ty),
    )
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

/* [ty] with the definitions it uses renumbered. */
let rec renumbered = (~name: int => int, ty: typ): typ =>
  switch (ty) {
  | Use(i, args) => Use(name(i), List.map(args, ~f=renumbered(~name)))
  | _ => map_parts(renumbered(~name), ty)
  };

/* [ty] with `?` for some of its parts. */
/* A sum that does not say all its entries, a `poly` that does not say its types,
   and a tuple that does not say its labels. */
let less_said = (ty: typ, rs): typ => {
  let rec nameless = ty =>
    switch (ty) {
    | Bound(_) => Hole
    | Poly(_) => ty
    | _ => map_parts(nameless, ty)
    };
  switch (ty) {
  | Sum(entries) when below(3, rs) == 0 =>
    Open(List.filter(entries, ~f=_ => below(3, rs) > 0))
  | Poly(_, body) when below(2, rs) == 0 => Poly(Any, nameless(body))
  | Tuple(entries) =>
    Tuple(
      List.map(entries, ~f=((label, ty)) =>
        switch (below(8, rs)) {
        | 0 => (Label_hole, ty)
        | 1 when List.length(entries) > 1 => (Unwritten, Hole)
        | _ => (label, ty)
        }
      ),
    )
  | _ => ty
  };
};
let rec with_holes = (ty: typ, rs): typ =>
  below(5, rs) == 0
    ? Hole : less_said(map_parts(with_holes(_, rs), ty), rs);

/* [ty] with some of its parts written as what reduces to them, `?` too, but not
   where that would say that an entry has no label. */
let rec written_through = (ty: typ, rs): typ => {
  let ty = respell_parts(written_through(_, rs), ty);
  below(4, rs) == 0
    ? Written(pick([Applied, Applied_to_two, Entry]: list(way), rs), ty)
    : ty;
};
/* The same in the body of a definition, which stays a type former. */
let within_body = (f: typ => typ, body: typ): typ =>
  switch (body) {
  | Sum(entries) =>
    Sum(List.map(entries, ~f=((c, ty)) => (c, Option.map(ty, ~f))))
  | Open(entries) =>
    Open(List.map(entries, ~f=((c, ty)) => (c, Option.map(ty, ~f))))
  | Tuple(_)
  | List(_) => respell_parts(f, body)
  | Int
  | Bool
  | Hole
  | Held
  | Param(_)
  | Arrow(_)
  | Use(_)
  | Written(_)
  | Get(_)
  | Poly(_)
  | Bound(_)
  | Dropped(_) => body
  };
let case_written_through = ({ defs, left, right }, rs): case => {
  let go = ty => written_through(ty, rs);
  {
    defs:
      List.map(defs, ~f=d =>
        {
          ...d,
          body: within_body(go, d.body),
        }
      ),
    left: go(left),
    right: go(right),
  };
};

/* [ty], in the definition [self], with `?` for some of the parts that neither a
   parameter nor the definition itself is in. */
let rec with_closed_holes = (~self: int, ty: typ, rs): typ => {
  let rec is_open = ty =>
    switch (ty) {
    | Param(_) => true
    | Use(i, _) when i == self => true
    | _ => List.exists(parts(ty), ~f=is_open)
    };
  !is_open(ty) && below(3, rs) == 0
    ? Hole : map_parts(with_closed_holes(~self, _, rs), ty);
};

/* Definitions, and the same once more, each with `?` of its own for parts that
   have nothing of the definition in them. So the two types are consistent, however
   the arguments grow. But they are of two definitions, as only those that are written
   alike count as one: where a parameter grows, statics can stop (Compare.run). */
let two_with_closed_holes = (rs): case => {
  let defs = definitions(rs);
  let n = List.length(defs);
  let copy = (~name) =>
    List.mapi(defs, ~f=(self, d) => {
      {
        ...d,
        body:
          renumbered(
            ~name,
            within_body(with_closed_holes(~self, _, rs), d.body),
          ),
      }
    });
  let args =
    List.init(List.last_exn(defs).arity, ~f=_ =>
      typ(~params=0, ~arities=[], 1, rs)
    );
  let at = () => List.map(args, ~f=with_closed_holes(~self=-1, _, rs));
  let case = {
    defs: copy(~name=Fn.id) @ copy(~name=i => i + n),
    left: Use(n - 1, at()),
    right: Use(2 * n - 1, at()),
  };
  below(2, rs) == 0 ? case : case_written_through(case, rs);
};

/* A type and the same with parts written through others: one type, which
   statics finds without a limit. */
let one_written_through = (rs): case => {
  let defs = definitions(rs);
  let n = List.length(defs);
  let left = use(defs, n - 1, rs);
  let case =
    case_written_through(
      {
        defs,
        left,
        right: left,
      },
      rs,
    );
  let renamed = renumbered(~name=i => i + n);
  {
    defs:
      defs
      @ List.map(case.defs, ~f=d =>
          {
            ...d,
            body: renamed(d.body),
          }
        ),
    left,
    right: renamed(case.right),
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
      let renamed = renumbered(~name=i => i == shared ? name : i);
      /* The definition itself stays a type former. */
      less_said(within_body(holes, renamed(last.body)), rs);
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

/* Two type functions that give tuples of the same types, or a list or a function
   of them, each of which says more or less of the labels: at `?`, an entry that
   is a parameter takes none. */
let two_with_labels = (rs): case => {
  let entries =
    List.map(["x", "y", "z"], ~f=name =>
      (
        below(2, rs) == 0 ? Name(name) : Unwritten,
        pick(
          [Param(0), Param(0), Param(1), List(Param(0)), Int]:
                                                                    list(typ),
          rs,
        ),
      )
    );
  let entries = List.take(entries, 2 + below(2, rs));
  let one = name => {
    let said =
      List.map(entries, ~f=((label, ty)) =>
        switch (below(10, rs)) {
        | 0 => (Label_hole, ty)
        | 1
        | 2 => (Unwritten, Hole)
        | 3 when Poly.equal(label, Unwritten) => (Explicit_none, ty)
        | 3 => (Unwritten, ty)
        | 4 => (label, Hole)
        | _ => (label, ty)
        }
      );
    let tuple = Tuple(said);
    {
      arity: 2,
      body:
        switch (below(3, rs)) {
        | 0 => tuple
        | _ =>
          Sum([
            ("N", None),
            ("C", Some(tuple)),
            ("D", Some(Use(name, [Param(1), Param(0)]))),
          ])
        },
    };
  };
  let args = List.init(2, ~f=_ => typ(~params=0, ~arities=[], 1, rs));
  let at = () => List.map(args, ~f=ty => below(3, rs) == 0 ? Hole : ty);
  let case = {
    defs: [one(0), one(1)],
    left: Use(0, at()),
    right: Use(1, at()),
  };
  below(3, rs) == 0 ? case_written_through(case, rs) : case;
};

/* Two type functions that are one but for `?`, with entries of tuples that hold a
   parameter. Such a `?` can be written as one that mentions a parameter. An entry
   of a parameter itself is an error, and `?` (Kinding). */
let two_with_entries = (rs): case => {
  let rec entries = ty =>
    switch (ty) {
    | Param(_) when below(2, rs) == 0 => Get(record(ty, Int))
    | Hole when below(2, rs) == 0 => Dropped(Param(0))
    | _ => map_parts(entries, ty)
    };
  let { defs, left, right } = two_with_holes(rs);
  let defs =
    List.map(defs, ~f=d =>
      d.arity == 0
        ? d
        : {
          ...d,
          body: within_body(entries, d.body),
        }
    );
  let record = ty =>
    switch (ty) {
    | Use(i, args) =>
      Use(
        i,
        List.map(args, ~f=ty =>
          below(5, rs) == 0 ? ty : record(ty, pick([Int, Bool, Hole], rs))
        ),
      )
    /* The two are uses of definitions. */
    | _ => ty
    };
  let case = {
    defs,
    left: record(left),
    right: record(right),
  };
  below(2, rs) == 0 ? case : case_written_through(case, rs);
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
  switch (Typ.head(ctx, ty).term) {
  | Prod([Unlabeled(left), Unlabeled(right)]) => (ctx, left, right)
  /* The program annotates a pair. */
  | _ => QCheck.Test.fail_report("the annotation is a pair")
  };
};

/* The quick and slow comparisons look to different depths. */
let comparison = (~speed_level, ~count, name, cases, holds) =>
  switch (speed_level) {
  | `Quick => [
      QCheck_alcotest.to_alcotest(
        ~speed_level=`Quick,
        QCheck.Test.make(~name, ~count, cases, holds),
      ),
    ]
  | `Slow => QuickAndSlow.law(~count, name, cases, holds)
  };

/* Whether a definition calls itself with something around a parameter, as `F(a)`
   calls `F([a])`. A definition has no other calls that could grow: it names itself
   and those before it. */
let can_grow = ({ defs, _ }: case): bool => {
  let rec is_param =
    fun
    | Param(_) => true
    | Written(_, ty) => is_param(ty)
    | _ => false;
  let rec has_param = ty =>
    is_param(ty) || List.exists(parts(ty), ~f=has_param);
  List.existsi(
    defs,
    ~f=(self, { body, _ }) => {
      let rec calls = ty =>
        (
          switch (ty) {
          | Use(i, args) when i == self =>
            List.exists(args, ~f=arg => !is_param(arg) && has_param(arg))
          | _ => false
          }
        )
        || List.exists(parts(ty), ~f=calls);
      calls(body);
    },
  );
};

/* What two types are known to be from how they were made. */
type made =
  | Any_two
  | Consistent
  | One_type;

/* The rule on the limit holds for all: the comparison stops only where a parameter
   grows. And statics never finds that two types are not what they were [made] to be.
   [always]: they are of one definition, or of two that are written alike, so statics
   needs no limit, and finds what the reference does even where that gave up. */
let agrees =
    (~speed_level=`Quick, ~count=8, ~made=Any_two, ~always=false, name, gen) => {
  /* A wrong meet mostly shows near its top. The slow run looks further. */
  let limit = Poly.equal(speed_level, `Slow) ? 300 : 60;
  comparison(
    ~speed_level,
    ~count,
    name,
    QCheck.make(gen, ~print=show_case),
    {
      let is_meet = is_meet(~limit);
      case => {
        let (ctx, left, right) = pair_of(source(case));
        let there = Typ.meet(ctx, left, right);
        let back = Typ.meet(ctx, right, left);
        if (!Bool.equal(Option.is_some(there), Option.is_some(back))) {
          QCheck.Test.fail_report("the answer depends on the order");
        };
        /* The judgments that hold of them. */
        let judgments: list(Compare.judgment) =
          switch (made) {
          | Any_two => []
          | Consistent => [Consistent]
          | One_type => [Consistent, Equal]
          };
        let is_right = (judgment: Compare.judgment, a, b) =>
          switch (Compare.types(judgment, ctx, a, b)) {
          | Stopped when always || !can_grow(case) =>
            QCheck.Test.fail_report("stopped where statics needs no limit")
          | No when List.mem(judgments, judgment, ~equal=Poly.equal) =>
            QCheck.Test.fail_report("types that agree are taken to differ")
          | Yes(_)
          | No
          | Stopped => ()
          };
        List.iter(
          Compare.[Consistent, Equal],
          ~f=judgment => {
            is_right(judgment, left, right);
            is_right(judgment, right, left);
          },
        );
        let same = reference(case);
        /* The first says as much as the second if it is their meet. Statics can
           miss that where the two are so at these arguments only. */
        let precise = (l, r) => {
          let written = Typ.is_more_precise(ctx, l, r);
          if (Poly.equal(same, Same)
              && (written || Poly.equal(made, One_type))
              && !Bool.equal(written, is_meet(ctx, l, r, l))) {
            QCheck.Test.fail_reportf(
              "%s is%s taken to be more precise than %s",
              Typ.pretty_print(l),
              written ? "" : " not",
              Typ.pretty_print(r),
            );
          };
        };
        precise(left, right);
        precise(right, left);
        switch (same, there, back) {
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
      };
    },
  );
};

/* Two types that are equal as written are equal up to aliases, and two that are
   so have a meet. Of the two types of a case, and one of them written once more
   by other names, each is compared with each, and with what they reduce to. */
let ordered = (~speed_level=`Quick, ~count=20, name) => {
  let gen = rs => {
    let gen =
      pick(
        [
          one_family,
          two_definitions(~changes=true),
          two_with_holes,
          two_with_closed_holes,
          two_with_labels,
          two_with_entries,
        ],
        rs,
      );
    let case = gen(rs);
    let again =
      case_written_through(
        {
          ...case,
          right: case.left,
        },
        rs,
      );
    (case, again);
  };
  comparison(
    ~speed_level,
    ~count,
    name,
    QCheck.make(gen, ~print=((case, again)) =>
      show_case(case) ++ "\nand\n" ++ show_case(again)
    ),
    ((case, again)) => {
      let compare = case => {
        let (ctx, left, right) = pair_of(source(case));
        let types =
          List.concat_map([left, right], ~f=ty =>
            [ty, Typ.head(ctx, ty), Typ.normalize(ctx, ty)]
          );
        List.iter(
          List.cartesian_product(types, types),
          ~f=((l, r)) => {
            let up_to_aliases = Typ.equal_up_to_aliases(ctx, l, r);
            let differ = what =>
              QCheck.Test.fail_reportf(
                "%s and %s are equal %s",
                Typ.pretty_print(l),
                Typ.pretty_print(r),
                what,
              );
            if (Typ.fast_equal(l, r) && !up_to_aliases) {
              differ("as written, and not up to aliases");
            };
            if (up_to_aliases && !Typ.is_consistent(ctx, l, r)) {
              differ("up to aliases, and have no meet");
            };
          },
        );
      };
      compare(case);
      compare(again);
      true;
    },
  );
};

/* One part of [ty], somewhere in it, replaced by `?`. */
let rec with_one_hole = (ty: typ, rs): typ => {
  let n = List.length(parts(ty));
  if (n == 0 || below(4, rs) == 0) {
    Hole;
  } else {
    let i = below(n, rs);
    let j = ref(-1);
    map_parts(
      ty => {
        incr(j);
        i == j^ ? with_one_hole(ty, rs) : ty;
      },
      ty,
    );
  };
};
/* Two types, and the same with one part of a definition, or of one of the two,
   replaced. */
let two_and_one_hole = (rs): (case, case) => {
  let gen =
    pick(
      [
        two_definitions(~changes=false),
        two_with_holes,
        two_with_closed_holes,
        one_family,
      ],
      rs,
    );
  let { defs, left, right } as case = gen(rs);
  let i = below(List.length(defs) + 2, rs);
  (
    case,
    {
      defs:
        List.mapi(defs, ~f=(j, d) =>
          i == j
            ? {
              ...d,
              body: within_body(with_one_hole(_, rs), d.body),
            }
            : d
        ),
      left: i == List.length(defs) ? with_one_hole(left, rs) : left,
      right: i > List.length(defs) ? with_one_hole(right, rs) : right,
    },
  );
};
/* To know less of a type never makes it another: with `?` for a part, two types
   that met still do. Not where the limit is met, with arguments that grow:
   there the reference gives up as well. */
let still_meets = (~speed_level=`Quick, ~count=12, name) =>
  comparison(
    ~speed_level,
    ~count,
    name,
    QCheck.make(two_and_one_hole, ~print=((case, less)) =>
      show_case(case) ++ "\nwith less known:\n" ++ show_case(less)
    ),
    ((case, less)) => {
      let meets = case => {
        let (ctx, left, right) = pair_of(source(case));
        Typ.is_consistent(ctx, left, right);
      };
      !meets(case)
      || meets(less)
      || (
        switch (reference(less)) {
        | Not_found => true
        | Same
        | Differ => false
        }
      );
    },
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

/* The comparison is stopped: a parameter of the two grows, and they are written
   differently. */
let stopped = (name, defs, left, right) =>
  test_case(
    name,
    `Quick,
    () => {
      let (ctx, left, right) =
        pair_of(
          Printf.sprintf("%s let x : (%s, %s) = ? in 0", defs, left, right),
        );
      let is_stopped = (a, b) =>
        switch (Typ.compare(ctx, a, b)) {
        | Stopped => true
        | Yes(_)
        | No => false
        };
      check(bool, name, true, is_stopped(left, right));
      check(bool, "swapped", true, is_stopped(right, left));
    },
  );

/* The argument reaches a constructor just when its field survives the
   projection or extension. T passes it on at increasing depth. */
let used_in_entry =
  test_case(
    "an argument used only in a field",
    `Quick,
    () => {
      let check_field = (defs, position, equal) => {
        let src =
          Printf.sprintf(
            "%s type T(a) = + Z(%s) + N(T([a])) in let x : (T(Int), T(Bool)) = ? in 0",
            defs,
            position,
          );
        let (ctx, l, r) = pair_of(src);
        check(bool, src, equal, Typ.equal_up_to_aliases(ctx, l, r));
        check(bool, src, equal, Typ.is_consistent(ctx, l, r));
      };
      List.iter(
        [
          "type P(b) = (x=Int, y=b) in",
          "type P(b) = (x=Int, y=b, z=[P(Int)]) in",
        ],
        ~f=defs => {
          check_field(defs, "P(a)..x", true);
          check_field(defs, "P(a)..y", false);
          check_field(defs, "P(a) ... (y=Bool)", true);
          check_field(defs, "P(a) ... (x=Bool)", false);
        },
      );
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
  let many: Typ.t =
    Prod(List.init(200, ~f=_ => Grammar.Unlabeled(filler))) |> Typ.temp;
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

/* What was found where a name is an alias is not asked where it is a variable,
   nor the other way round. Under the binder of an alias's own definition both
   are the same type, so an answer taken from the other place could not be wrong
   of the types. But it depended on what was compared before. */
let names_in_two_scopes =
  test_case(
    "an answer about a name that is an alias here and a variable there",
    `Quick,
    () => {
      let t = Typ.temp;
      let name = TyVar.of_written("T");
      let tp: TPat.t = Var(name) |> TPat.fresh;
      let by_name = () => t(Var(name));
      let recursive = body => t(Rec(tp, body));
      let written = recursive(t(List(by_name())));
      let ctx = Ctx.extend_alias(Ctx.empty, name, TPat.rep_id(tp), written);
      let equal = Typ.equal_up_to_aliases(ctx);
      /* Unrolled once inside itself. */
      let unrolled = recursive(t(List(written)));
      /* So many pairs that those after them are kept. */
      let filler = List.init(60, ~f=i => t(Label(Int.to_string(i))));
      let tuple = tys =>
        t(Prod(List.map(tys, ~f=ty => Grammar.Unlabeled(ty))));
      let pairs = [(by_name(), written), (written, unrolled)];
      let apart = List.for_all(pairs, ~f=((a, b)) => equal(a, b));
      let together = pairs => {
        let (ls, rs) = List.unzip(pairs);
        equal(
          tuple(filler @ ls),
          tuple(List.map(filler, ~f=Typ.all_ids_temp) @ rs),
        );
      };
      check(bool, "a name and an unrolling", true, apart);
      check(bool, "in this order", apart, together(pairs));
      check(bool, "and in the other", apart, together(List.rev(pairs)));
      /* The two are one type, which the meet knows. */
      check(
        bool,
        "one type",
        true,
        Typ.is_consistent(ctx, written, unrolled),
      );
    },
  );

/* ==================== To use a `?` ==================== */

/* What two types agree on, and whether they do only because of a `?` or another hole
   (Compare.used_a_hole). */
let agreement = (ctx, a, b) =>
  switch (Typ.compare(ctx, a, b)) {
  | Yes(hole) => Lazy.force(hole) ? "yes, by a hole" : "yes"
  | No => "no"
  | Stopped => "stopped"
  };

let uses_a_hole = {
  let row = (name, ~defs="", left, right, expected) =>
    test_case(
      name,
      `Quick,
      () => {
        let source =
          Printf.sprintf("%slet x : (%s, %s) = ? in 0", defs, left, right);
        let is_one = String.equal(left, right);
        let (ctx, left, right) = pair_of(source);
        check(string, source, expected, agreement(ctx, left, right));
        check(string, "swapped", expected, agreement(ctx, right, left));
        /* One type and itself are not gone into. */
        if (is_one) {
          check(string, "itself", expected, agreement(ctx, left, left));
        };
      },
    );
  let constant = "type C(a) = Int in ";
  let tree = "type Tree(a) = + L + N(a, Tree(a)) in ";
  let tree_with_a_hole = "type Tree(a) = + L + N(?, a, Tree(a)) in ";
  let modules = "type S = { type T; let n : Int; ? } in fun (m : S) -> ";
  let calls = "type S = { type T } in module F : S -> S = fun m -> ({ type T = Int } : S) in let mk = typfun a -> fun (m : S) -> ({ type T = Int } : S) in fun (m : S) -> ";
  [
    row("no hole", "(Int, [Bool])", "(Int, [Bool])", "yes"),
    row(
      "a hole and a type",
      "(?, [Bool])",
      "(Int, [Bool])",
      "yes, by a hole",
    ),
    row(
      "two holes, in one type written twice",
      "(?, [Bool])",
      "(?, [Bool])",
      "yes, by a hole",
    ),
    row("a hole beside a difference", "(?, [Bool])", "(Int, [Int])", "no"),
    row(
      "a hole that is not needed",
      ~defs=constant,
      "C(?)",
      "C(Bool)",
      "yes",
    ),
    row(
      "a definition used twice, without a hole",
      ~defs=tree,
      "Tree(Int)",
      "Tree(Int)",
      "yes",
    ),
    row(
      "a hole in an argument",
      ~defs=tree,
      "Tree(?)",
      "Tree(Int)",
      "yes, by a hole",
    ),
    row(
      "a hole in the definition that both use",
      ~defs=tree_with_a_hole,
      "Tree(Int)",
      "Tree(Int)",
      "yes, by a hole",
    ),
    row(
      "a hole in one signature",
      "{ let x : Int; ? }",
      "{ let x : Int }",
      "yes, by a hole",
    ),
    row(
      "a signature without a hole",
      "{ type T; let x : T; let f : T -> Int }",
      "{ type T; let x : T; let f : T -> Int }",
      "yes",
    ),
    row(
      "a hole below a signature, beside a type of it",
      "{ type T = Int; let x : T; let y : [?] }",
      "{ type T = Int; let x : T; let y : [?] }",
      "yes, by a hole",
    ),
    row(
      "a hole in each signature",
      "{ let x : Int; ? }",
      "{ let x : Int; ? }",
      "yes, by a hole",
    ),
    row(
      "a type of one module, whose signature has a hole",
      ~defs=modules,
      "m.T",
      "m.T",
      "yes",
    ),
    row(
      "a type of a call, without a hole",
      ~defs=calls,
      "F(mk@<Int>(m)).T",
      "F(mk@<Int>(m)).T",
      "yes",
    ),
    row(
      "a hole in what a path is made with",
      ~defs=calls,
      "mk@<?>(m).T",
      "mk@<?>(m).T",
      "yes, by a hole",
    ),
    row(
      "a hole in the argument of a path",
      ~defs=calls,
      "F(mk@<[?]>(m)).T",
      "F(mk@<[?]>(m)).T",
      "yes, by a hole",
    ),
    row(
      "a hole in an argument of an argument",
      ~defs=calls,
      "F(F(mk@<?>(m))).T",
      "F(F(mk@<?>(m))).T",
      "yes, by a hole",
    ),
    row(
      "a hole in an argument of a hidden type function",
      ~defs="fun (m : { type T(a) }) -> ",
      "m.T(?)",
      "m.T(?)",
      "yes, by a hole",
    ),
  ];
};

/* Direct checks of Compare.is_instance across curried families, local binders,
   unknown-arity abstractions, and each head form. */
let is_instance_tests = {
  let aliases_of = (~defs, ~family, ~candidate) => {
    let source =
      Printf.sprintf(
        "%stype Fam = %s in type Cand = %s in let x : Int = ? in 0",
        defs,
        family,
        candidate,
      );
    let (ctx, _) = Test_Statics_TypeLoops.annotation(source);
    let lookup = name =>
      switch (
        Option.bind(
          Ctx.lookup_tvar_as_written(ctx, name),
          ~f=Ctx.lookup_tvar(ctx),
        )
      ) {
      | Some(Singleton(ty)) => ty
      | Some(Abstract | Called(_))
      | None => fail("missing alias " ++ name ++ " in " ++ source)
      };
    (ctx, lookup("Fam"), lookup("Cand"), source);
  };
  let check_pair = (name, ~defs="", ~family, ~candidate, expected) =>
    test_case(
      "is_instance: " ++ name,
      `Quick,
      () => {
        let (ctx, family, candidate, source) =
          aliases_of(~defs, ~family, ~candidate);
        check(
          bool,
          source,
          expected,
          Compare.is_instance(ctx, ~family, candidate),
        );
      },
    );
  let check_head = (name, ~defs="", body_a, body_inst) =>
    test_case(
      "is_instance head: " ++ name,
      `Quick,
      () => {
        let (ctx, fam, cand_abs, _) =
          aliases_of(
            ~defs,
            ~family="abs a -> " ++ body_a,
            ~candidate="abs a -> " ++ body_a,
          );
        check(
          bool,
          "same ref",
          true,
          Compare.is_instance(ctx, ~family=fam, fam),
        );
        check(
          bool,
          "abs vs abs",
          true,
          Compare.is_instance(ctx, ~family=fam, cand_abs),
        );
        let (ctx, fam, cand_inst, _) =
          aliases_of(
            ~defs,
            ~family="abs a -> " ++ body_a,
            ~candidate=body_inst,
          );
        check(
          bool,
          "inst vs abs",
          true,
          Compare.is_instance(ctx, ~family=fam, cand_inst),
        );
      },
    );
  let with_param = "typfun X -> ";
  let with_mod = "fun (m : { type T; type F(x) }) -> ";
  [
    check_pair(
      "curried and uncurried families match in order",
      ~family="abs a -> abs b -> (a, b)",
      ~candidate="abs a, b -> (a, b)",
      true,
    ),
    check_pair(
      "swapped curried parameters do not match",
      ~family="abs a -> abs b -> (a, b)",
      ~candidate="abs a, b -> (b, a)",
      false,
    ),
    check_pair(
      "differing curried arities do not match",
      ~family="abs a -> abs b -> (a, b)",
      ~candidate="abs a -> (a, a)",
      false,
    ),
    check_pair(
      "repeated parameter must instantiate consistently",
      ~family="abs a -> (a, a)",
      ~candidate="(Int, Bool)",
      false,
    ),
    check_pair(
      "local poly variable cannot escape into family parameter",
      ~family="abs a -> poly b -> (a, b)",
      ~candidate="poly b -> (b, b)",
      false,
    ),
    check_pair(
      "outer abstract type variable instantiates family parameter",
      ~defs=with_param,
      ~family="abs a -> (a, X)",
      ~candidate="(X, X)",
      true,
    ),
    check_pair(
      "unknown slot beside family parameter",
      ~family="abs a -> (a, ?)",
      ~candidate="(Int, ?)",
      true,
    ),
    check_pair(
      "module hidden type beside family parameter",
      ~defs=with_mod,
      ~family="abs a -> (a, m.T)",
      ~candidate="(m.T, m.T)",
      true,
    ),
    check_pair(
      "nested abs payload in specialized instance",
      ~family="abs a -> (a, abs b -> b)",
      ~candidate="(Int, abs b -> b)",
      true,
    ),
    check_pair(
      "unknown-arity abstraction matches itself",
      ~family="abs ? -> + C",
      ~candidate="abs ? -> + C",
      true,
    ),
    check_pair(
      "unknown-arity candidate does not match fixed-arity family",
      ~family="abs a -> + C",
      ~candidate="abs ? -> + C",
      false,
    ),
    check_pair(
      "fixed-arity candidate does not match unknown-arity family",
      ~family="abs ? -> + C",
      ~candidate="abs a -> + C",
      false,
    ),
    check_pair(
      "specialized candidate matches unknown-arity family",
      ~family="abs ? -> + C",
      ~candidate="+ C",
      true,
    ),
    check_pair(
      "non-parameterized equal types",
      ~family="Int",
      ~candidate="Int",
      true,
    ),
    check_pair(
      "recursive abs cycle terminates on equal",
      ~family="rec F -> abs a -> F",
      ~candidate="rec F -> abs a -> F",
      true,
    ),
    check_pair(
      "recursive abs cycle terminates on non-abs candidate",
      ~family="rec F -> abs a -> F",
      ~candidate="Int",
      false,
    ),
    check_head("unknown", "?", "?"),
    check_head("atom", "Int", "Int"),
    check_head("variable", ~defs=with_param, "X", "X"),
    check_head("list", "[a]", "[Int]"),
    check_head("arrow", "(a -> Int)", "(Int -> Int)"),
    check_head("prod", "(a, Int)", "(Int, Int)"),
    check_head("sum", "(+ C(a))", "(+ C(Int))"),
    check_head("poly", "(poly b -> (a, b))", "(poly b -> (Int, b))"),
    check_head("sig", "{ let x : a }", "{ let x : Int }"),
    check_head("hidden", ~defs=with_mod, "m.T", "m.T"),
    check_head("applied", ~defs=with_mod, "m.F(a)", "m.F(Int)"),
    test_case(
      "is_instance head: label and drv quote",
      `Quick,
      () => {
        let a = TyVar.of_written("a");
        let tp = TPat.fresh(Var(a));
        let wrap = body => Typ.temp(TypAbs(tp, body));
        let lbl = Typ.temp(Label("l"));
        let drv = Typ.temp(DrvQuoteTy(Exp));
        let pair_with_a = leaf =>
          Typ.temp(
            Prod([
              Grammar.Unlabeled(Typ.temp(Var(a))),
              Grammar.Unlabeled(leaf),
            ]),
          );
        let pair_with_int = leaf =>
          Typ.temp(
            Prod([
              Grammar.Unlabeled(Typ.temp(Atom(Int))),
              Grammar.Unlabeled(leaf),
            ]),
          );
        List.iter(
          [lbl, drv],
          ~f=leaf => {
            check(
              bool,
              "abs vs abs",
              true,
              Compare.is_instance(
                Ctx.empty,
                ~family=wrap(leaf),
                wrap(leaf),
              ),
            );
            check(
              bool,
              "inst vs abs",
              true,
              Compare.is_instance(Ctx.empty, ~family=wrap(leaf), leaf),
            );
            check(
              bool,
              "in payload",
              true,
              Compare.is_instance(
                Ctx.empty,
                ~family=wrap(pair_with_a(leaf)),
                pair_with_int(leaf),
              ),
            );
          },
        );
      },
    ),
  ];
};

/* A type, with its holes. */
type holed =
  | A_hole
  | Text(string)
  /* What is written around these parts. A `C` does not need its own. */
  | Made(string, list(holed), string);

/* A compatible pair in one scope, whether it needs a hole, and a pair
   with the holes filled independently that can also disagree. */
let pairs_with_holes = {
  let defs = "type C(a) = Int in type Two(a) = (a, [a]) in type Tree(a) = + L + N(a, Tree(a)) in ";
  let rec print =
    fun
    | A_hole => "?"
    | Text(text) => text
    | Made(before, parts, after) =>
      before ++ String.concat(~sep=", ", List.map(parts, ~f=print)) ++ after;
  let rec gen = (depth, rs) => {
    let part = gen(depth - 1);
    let pick = xs => List.nth_exn(xs, below(List.length(xs), rs));
    depth == 0
      ? pick([Text("Int"), Text("Bool"), Text("Int"), A_hole])
      : (
        switch (below(6, rs)) {
        | 0 => part(rs)
        | 1 => Made("[", [part(rs)], "]")
        | 2 => Made("{ let x : ", [part(rs)], " }")
        | 3 => Made("(Int, ", [part(rs), part(rs)], ")")
        | n when n == 4 => Made("C(", [part(rs)], ")")
        | _ => Made(pick(["Two(", "Tree("]), [part(rs)], ")")
        }
      );
  };
  let rec with_holes = (ty, rs) =>
    switch (ty) {
    | _ when below(8, rs) == 0 => A_hole
    | Made(before, parts, after) =>
      Made(before, List.map(parts, ~f=ty => with_holes(ty, rs)), after)
    | A_hole
    | Text(_) => ty
    };
  let rec needs_one =
    fun
    | A_hole => true
    | Text(_)
    | Made("C(", _, _) => false
    | Made(_, parts, _) => List.exists(parts, ~f=needs_one);
  let rec filled = (ty, rs) =>
    switch (ty) {
    | A_hole => List.nth_exn(["Int", "Bool", "[Int]"], below(3, rs))
    | Text(text) => text
    | Made(before, parts, after) =>
      before
      ++ String.concat(~sep=", ", List.map(parts, ~f=ty => filled(ty, rs)))
      ++ after
    };
  let case = rs => {
    let ty = gen(3, rs);
    let (left, right) = (with_holes(ty, rs), with_holes(ty, rs));
    let source = (left, right) =>
      Printf.sprintf("%slet x : (%s, %s) = ? in 0", defs, left, right);
    (
      source(print(left), print(right)),
      needs_one(left) || needs_one(right),
      source(filled(left, rs), filled(right, rs)),
    );
  };
  QCheck.make(~print=((source, _, _)) => source, case);
};

/* A meet says at least as much as each input in the context of the pair. */
let meet_refines_both = (ctx, left, right, met) =>
  Typ.is_more_precise(ctx, met, left) && Typ.is_more_precise(ctx, met, right);

let check_precision = (~compatible, source) => {
  let (ctx, left, right) = pair_of(source);
  switch (Typ.meet(ctx, left, right)) {
  | None when compatible =>
    QCheck.Test.fail_report("no meet for compatible types")
  | None =>
    String.equal(agreement(ctx, left, right), "no")
    || QCheck.Test.fail_reportf("no meet despite agreement in %s", source)
  | Some(met) =>
    meet_refines_both(ctx, left, right, met)
    || QCheck.Test.fail_reportf(
         "meet_refines_both failed for %s in %s",
         Typ.pretty_print(met),
         source,
       )
  };
};

let meet_precision =
  QuickAndSlow.law(
    ~quick=2,
    ~count=250,
    "the meet refines both inputs in their common scope",
    pairs_with_holes,
    ((source, _, filled)) =>
    check_precision(~compatible=true, source)
    && check_precision(~compatible=false, filled)
  );

/* Returning the less precise input would pass a one-sided comparison. */
let asymmetric_precision =
  test_case(
    "agreement with just one input is insufficient",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let hole = IdTagged.FreshGrammar.Typ.empty_hole();
      let int_ty = IdTagged.FreshGrammar.Typ.int();
      check(
        bool,
        "left only",
        false,
        meet_refines_both(ctx, hole, int_ty, hole),
      );
      check(
        bool,
        "right only",
        false,
        meet_refines_both(ctx, int_ty, hole, hole),
      );
      check(
        bool,
        "both",
        true,
        meet_refines_both(ctx, hole, int_ty, int_ty),
      );
    },
  );

let free_variables =
  test_case(
    "the meet of two unbound names refines both during recovery",
    `Quick,
    () => {
      let ctx = Builtins.ctx_init(Some(Int));
      let left = IdTagged.FreshGrammar.Typ.var("");
      let right = IdTagged.FreshGrammar.Typ.var("a");
      let met = Option.value_exn(Typ.meet(ctx, left, right));
      check(
        bool,
        "meet_refines_both",
        true,
        meet_refines_both(ctx, left, right, met),
      );
    },
  );

/* RULE. Two types that agree use a hole exactly if one of them has one that it
   needs. And if they do not, they still agree when each hole is filled, by any
   type and by another one on each side. */
let law_uses_a_hole = {
  let without = QuickAndSlow.aim(~minimum=20, "without a use");
  let with_one = QuickAndSlow.aim(~minimum=20, "by a hole");
  let compare = source => {
    let (ctx, left, right) = pair_of(source);
    agreement(ctx, left, right);
  };
  QuickAndSlow.law(
    ~quick=20,
    ~count=2000,
    ~aims=[without, with_one],
    "two types agree by a hole exactly if one of them needs it",
    pairs_with_holes,
    ((source, needs_one, filled)) => {
      QuickAndSlow.reach(needs_one ? with_one : without);
      let expected = needs_one ? "yes, by a hole" : "yes";
      if (!String.equal(compare(source), expected)) {
        QCheck.Test.fail_reportf(
          "%s, and not %s",
          compare(source),
          expected,
        );
      } else if (!needs_one && !String.equal(compare(filled), "yes")) {
        QCheck.Test.fail_reportf("not so with the holes filled: %s", filled);
      } else {
        true;
      };
    },
  );
};

let tests = {
  let examples = [
    free_variables,
    asymmetric_precision,
    names_in_two_scopes,
    used_in_entry,
    /* 2254/F171. */
    compared(
      "an argument that is never used",
      "type Ph(a) = + A + B(Ph(a)) in",
      "Ph(Int)",
      "Ph(Bool)",
      true,
    ),
    compared(
      "an argument that is never used, under a `poly`",
      "type F(a) = [poly p -> [poly q -> F(p)]] in",
      "F(Int)",
      "[poly p -> F(Int)]",
      true,
    ),
    compared(
      "an argument that is the variable of a `poly`, a step written out",
      "type F(b) = [poly p -> (b, F(p))] in type G(b) = [poly p -> (b, [poly q -> (p, G(q))])] in",
      "F(Int)",
      "G(Int)",
      true,
    ),
    compared(
      "an argument that is the variable of another `poly`",
      "type F(b) = [poly p -> (b, F(p))] in type G(b) = [poly p -> (b, [poly q -> (q, G(q))])] in",
      "F(Int)",
      "G(Int)",
      false,
    ),
    compared("a recursion that is a hole", "", "rec R -> ?", "Int", true),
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
      "type T(a) = + N(((x=a) ... (x=Int))..x) + D((x=a) ... (x=Bool)) + E(T(a)) in",
      "T(Int)",
      "T(Bool)",
      true,
    ),
    compared(
      "an argument in one of two entries with the same label",
      "type T(a) = + C((x=a, x=Int, y=Int)) + E(T(a)) in",
      "T(Int)",
      "T(Bool)",
      false,
    ),
    compared(
      "an argument beside such an entry",
      "type T(a) = + N(((x=a, y=a) ... (x=Int))..y) + E(T(a)) in",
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
    stopped(
      "a nested recursive call carries both parameters",
      "type A(a,b) = (A(?,A(b,a)), (?,b)) in type B(a,b) = (B(?,B(b,a)), (Int,b)) in",
      "A(?, Int)",
      "B(?, ?)",
    ),
    /* It stops where every step is consistent: they are two definitions. */
    stopped(
      "definitions that grow alike, a hole beside the parameter",
      "type A(a) = + N + C(A((Bool -> a))) + D(a) in type B(a) = + N + C(B((? -> a))) + D(a) in",
      "A(Bool)",
      "B(Bool)",
    ),
    stopped(
      "a growing argument used twice in the next call",
      "type A(a, b) = (a, Int, A(b, b -> a)) in type B(a, b) = (a, ?, B(b, b -> a)) in",
      "A(?, ?)",
      "B(?, Int)",
    ),
    stopped(
      "definitions that grow alike, one with a hole",
      "type A(a) = + N + C(a, A([a])) in type B(a) = + N + C(?, B([a])) in",
      "A(Int)",
      "B(Int)",
    ),
    test_case(
      "branches at aliases that name themselves in an argument nothing uses",
      `Quick,
      () =>
      check(
        int,
        "errors",
        0,
        "type F(a) = Int in type A = F(A) in type B = F(B) in if true then (1 : A) else (1 : B)"
        |> Test_Statics_Prelude.parse_exp
        |> Test_Statics_Prelude.statics
        |> Test_Statics_Prelude.errors
        |> List.length,
      )
    ),
    test_case(
      "the meet sees a growing family through a projection",
      `Quick,
      () => {
        let (ctx, left, right) =
          pair_of(
            "type T(a) = ((x=T([a]))..x, a) in let x : ((x=T((Int, ?)))..x, T((?, Bool))) = ? in 0",
          );
        let combines = (a, b) =>
          Option.exists(Typ.meet(ctx, a, b), ~f=is_meet(ctx, a, b));
        check(bool, "both arguments", true, combines(left, right));
        check(bool, "swapped", true, combines(right, left));
      },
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
    test_case(
      "a different spelling preserves which tuple entries can take labels",
      `Quick,
      () => {
        let open_entry = (Unwritten, Hole);
        let ty =
          Tuple([
            open_entry,
            (Unwritten, List(Tuple([open_entry, (Unwritten, Held)]))),
          ]);
        let def = {
          arity: 0,
          body: ty,
        };
        let rs = Stdlib.Random.State.make([|42|]);
        let same = other =>
          check(string, "reduced", print(ty), print(plain(other)));
        for (_ in 1 to 100) {
          same(
            respell(~defs=[], ~params=0, ~name=Fn.id, ~changes=false, ty, rs),
          );
          let { defs, left, _ } =
            case_written_through(
              {
                defs: [def],
                left: ty,
                right: ty,
              },
              rs,
            );
          same(left);
          same(List.hd_exn(defs).body);
        };
      },
    ),
    test_case(
      "is_meet distinguishes nested poly binders",
      `Quick,
      () => {
        let (ctx, original, swapped) =
          pair_of(
            "let x : (poly p -> [poly q -> (p, q)], poly p -> [poly q -> (q, p)]) = ? in 0",
          );
        check(
          bool,
          "same",
          true,
          is_meet(ctx, original, original, original),
        );
        check(
          bool,
          "swapped",
          false,
          is_meet(ctx, original, original, swapped),
        );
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
    test_case("a type is as precise as itself, by any names", `Quick, () =>
      List.iter(
        [
          (
            "type T(a) = + D(?) + C((+ D(a) + C((+ D(a) + C(T(a)) + N)) + N)) + N in",
            "T(Bool)",
            "(+ D(?) + C((+ D(?) + C(T(?)) + N)) + N)",
          ),
          (
            "type T(a) = + N + C(Bool) + D(T(T(?))) in type U(a) = + N + C(Bool) + D(U(U(Bool))) in",
            "T(?)",
            "U(?)",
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
          let normal = Typ.normalize(ctx);
          check(
            bool,
            "by name",
            true,
            Typ.is_more_precise(ctx, left, right),
          );
          check(
            bool,
            "written out",
            true,
            Typ.is_more_precise(ctx, normal(left), normal(right)),
          );
        },
      )
    ),
    /* `b` is only handed on. The two arguments for it are one type too, but one
       whose recursion grows, which is not decided. */
    compared(
      "an argument that is handed on and never used",
      "type T0(a) = + N + C(T0(T0(a))) + D(((Bool -> a) -> a)) in type T1(a, b) = (T1(T1(Int, Bool), T0(Bool)), ((a, Int) -> [a])) in type T2(a) = + D(((Bool -> a) -> a)) + C(T2((+ D(((Bool -> a) -> a)) + C((+ N + C(T2(T2(T2(a)))) + D(((Bool -> T2(a)) -> T2(a))))) + N))) + N in type T3(a, b) = (T3(T3(Int, Bool), (+ D(((Bool -> Bool) -> Bool)) + C(T2(T2(Bool))) + N)), ((a, Int) -> [a])) in",
      "T1((Int -> Int), (Int -> Bool))",
      "T3((Int -> Int), (Int -> Bool))",
      true,
    ),
    /* Neither has all that the meet has, though each has as many entries. */
    test_case("a meet that is neither of the two, in both orders", `Quick, () =>
      List.iter(
        [
          ("(+ A(Int) + ?)", "(+ A(Int) + B(Bool))"),
          ("(+ A(Int) + ?)", "(+ B(Bool) + ?)"),
          ("(+ A + B)", "(+ A + ?)"),
          ("(poly ? -> Int)", "(poly a, b -> Int)"),
          ("(poly ? -> Int)", "(poly a -> Int)"),
          ("(poly ?, ? -> Int)", "(poly a, b -> Int)"),
          ("[(poly ? -> ?)]", "[(poly a, b -> (a, b))]"),
        ],
        ~f=((left, right)) => {
          let (ctx, l, r) =
            pair_of(
              Printf.sprintf("let x : (%s, %s) = ? in 0", left, right),
            );
          let met = (a, b) =>
            Option.exists(Typ.meet(ctx, a, b), ~f=is_meet(ctx, l, r));
          check(bool, left ++ " and " ++ right, true, met(l, r));
          check(bool, "swapped", true, met(r, l));
          check(
            bool,
            left ++ " says less",
            is_meet(ctx, l, r, l),
            Typ.is_more_precise(ctx, l, r),
          );
        },
      )
    ),
    /* A `?` that is written as something else is one in either order. */
    compared(
      "an application that is unknown",
      "type Id(x) = x in type Const(x, y) = x in type T0(a, b) = (T0(Const(?, Int), T0(b, Bool)), b) in type T1(a, b) = (T1(Id(?), Id(?)), b) in",
      "T0(?, ?)",
      "T1(?, ?)",
      true,
    ),
    stopped(
      "a name that is unknown",
      "type H = ? in type F(a) = + N + C(H, a, F([a])) in type G(a) = + N + C(?, a, G([a])) in",
      "F(?)",
      "G(Int)",
    ),
    /* What the two definitions differ in has nothing of the parameter in it. */
    stopped(
      "a growing family in two types with holes",
      "type P1 = + A(?, Int) + B(P1) + C((rec F -> abs a -> + L(a) + N(P1, F([a])))(Int)) in type P2 = + A(Int, ?) + B(P2) + C((rec G -> abs a -> + L(a) + N(P2, G([a])))(Int)) in",
      "P1",
      "P2",
    ),
    compared(
      "a parameter handed on through a type function",
      "type Id(x) = x in type T(a) = + N + C(a, T(Id(a))) in type S = + N + C(Int, S) in",
      "T(Int)",
      "S",
      true,
    ),
    compared(
      "a parameter handed on through tuples",
      "type T(a) = + N + C(a, T((x=(x=a, y=Bool)..x, y=Bool)..x)) in type S = + N + C(Int, S) in",
      "T(Int)",
      "S",
      true,
    ),
    /* `R(a)..x` is `?`, but not known to be before `a` is. */
    compared(
      "an entry that mentions a parameter, and a hole",
      "type Drop(u, v) = ? in type R(a) = (x = Drop(a, R(a))) in type Id(t) = t in type F(a) = (Id(R(a)..x), F((a, a))) in type G(a) = (Id(?), G((a, a))) in",
      "F(Int)",
      "G(Int)",
      true,
    ),
    /* `r..x` is not known where it is written, which is an error, and is `?`. */
    compared(
      "an entry of a parameter, taken by a type function",
      "type P(r) = r..x in type F(r) = + N + C(P(r)) + D(F(r)) in type G(r) = + N + C(Int) + D(G(r)) in",
      "F((x=Bool, y=Int))",
      "G((x=Bool, y=Int))",
      true,
    ),
    compared(
      "an entry of a variable of a `poly`",
      "type Id(a) = a in",
      "poly p -> [Id(p)..x]",
      "poly q -> [Int]",
      true,
    ),
    compared(
      "an entry of a recursive type, inside it",
      "type T = (x=Int, y=[T..x]) in",
      "T",
      "(x=Int, y=[Bool])",
      false,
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
    stopped(
      "a step written out, the argument growing",
      "type P(a) = + Leaf(a) + Node(P((a, a))) in type Q(a) = + Leaf(a) + Node(+ Leaf((a, a)) + Node(Q(((a, a), (a, a))))) in",
      "P(Int)",
      "Q(Int)",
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
  ];
  let example = (name, defs, left, right, expected) => [
    compared(name, defs, left, right, expected),
  ];
  let comparisons = [
    agrees(
      ~always=true,
      ~count=15,
      "one type function, two arguments",
      one_family,
    ),
    agrees(
      ~made=One_type,
      "one type written twice",
      two_definitions(~changes=false),
    ),
    agrees(
      "one type written twice, and changed",
      two_definitions(~changes=true),
    ),
    agrees("two definitions with holes", two_with_holes),
    agrees(
      ~count=15,
      "two tuples that say more or less of labels",
      two_with_labels,
    ),
    agrees(
      ~speed_level=`Slow,
      ~count=5000,
      "two tuples that say more or less of labels, more",
      two_with_labels,
    ),
    example(
      "two recursive functions, a type and a tuple of one label with it",
      "type S(t) = (h=(t, [S(t)])) in type T(t) = (h=(t, [T(t)])) in",
      "S(Int)",
      "T((x=Int))",
      false,
    ),
    example(
      "the same, where they do not use their argument",
      "type S(t) = [S(t)] in type T(t) = [T(t)] in",
      "S(Int)",
      "T((x=Int))",
      true,
    ),
    example(
      "the same, where one of them has the label",
      "type S(t) = + N + C((x=t), S(t)) in type T(t) = + N + C(t, T(t)) in",
      "S(Int)",
      "T((x=Int))",
      true,
    ),
    example(
      "an entry that is `?` may have a label",
      "",
      "(?, Int)",
      "(x=Bool, Int)",
      true,
    ),
    example(
      "an entry that is a parameter at `?` takes none",
      "type T(a) = (a, Int) in",
      "T(?)",
      "(x=Bool, Int)",
      false,
    ),
    example(
      "nor within a recursive function",
      "type T(a) = + N + C((a, T(a))) in type S = + N + C((x=Bool, S)) in",
      "T(?)",
      "S",
      false,
    ),
    example(
      "one with a label may have the same",
      "type T(a) = (?, a) in type S(a) = (x=a, ?) in",
      "T(Int)",
      "S(Bool)",
      true,
    ),
    example(
      "no tuple has a label twice",
      "type T(a) = (?, x=a) in type S(a) = (x=a, ?) in",
      "T(Int)",
      "S(Int)",
      false,
    ),
    example(
      "a recursive function of one entry, a step written out",
      "type B(a) = (v=[B(a)]) in type C(a) = (v=[(v=[C(a)])]) in",
      "B(Int)",
      "C(Bool)",
      true,
    ),
    example(
      "and of another label",
      "type B(a) = (v=[B(a)]) in type C(a) = (v=[(w=[C(a)])]) in",
      "B(Int)",
      "C(Int)",
      false,
    ),
    agrees(~count=6, "two definitions with entries", two_with_entries),
    agrees(
      ~speed_level=`Slow,
      ~count=2000,
      "two definitions with entries, more",
      two_with_entries,
    ),
    still_meets("a part that is not known"),
    still_meets(
      ~speed_level=`Slow,
      ~count=2000,
      "a part that is not known, more",
    ),
    agrees(
      ~always=true,
      ~made=One_type,
      "a type written through others",
      one_written_through,
    ),
    agrees(
      ~count=2,
      ~made=Consistent,
      "two definitions with holes in closed parts",
      two_with_closed_holes,
    ),
    agrees("two definitions with holes, written through others", rs =>
      case_written_through(two_with_holes(rs), rs)
    ),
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
      ~made=One_type,
      "a type written through others, more",
      one_written_through,
    ),
    agrees(
      ~speed_level=`Slow,
      ~count=1000,
      ~made=Consistent,
      "two definitions with holes in closed parts, more",
      two_with_closed_holes,
    ),
    agrees(
      ~speed_level=`Slow,
      ~count=1000,
      "two definitions with holes, written through others, more",
      rs =>
      case_written_through(two_with_holes(rs), rs)
    ),
    ordered(
      ~count=5,
      "equal as written, equal up to aliases, and with a meet",
    ),
    ordered(
      ~speed_level=`Slow,
      ~count=1000,
      "equal as written, equal up to aliases, and with a meet, more",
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
      ~made=One_type,
      "one type written twice, more",
      two_definitions(~changes=false),
    ),
    agrees(
      ~speed_level=`Slow,
      ~count=1000,
      "one type written twice, and changed, more",
      two_definitions(~changes=true),
    ),
  ];
  (
    "Statics.TypeEquality",
    examples
    @ uses_a_hole
    @ is_instance_tests
    @ meet_precision
    @ law_uses_a_hole
    @ List.concat(comparisons),
  );
};

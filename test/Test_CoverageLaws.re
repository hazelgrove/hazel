open Language;
open Poly;

/* Spelling a type differently preserves coverage. On the listed values
   exhaustive and inexhaustive matches alike take the first matching arm,
   missing-case witnesses fail to match when evaluated, and exactly the
   redundant arms go untaken. Whole programs cover Bool, Int, Float, String,
   finite sums, chains, pairs (positional and labeled, including reordered
   and parenthesized patterns), and lists (both Cons and ListLit). Direct
   checks also use holes, empty matches, unit, singleton tuples, Void, and
   patterns of other types. A witness or a reachable arm that requires a value
   of Void is counted separately. */

module C = Coverage.Constraint;

[@deriving show({ with_path: false })]
type ty =
  | Unknown
  | Bool
  | Int
  | SInt
  | Nat
  | Float
  | String
  | Sum(list((string, option(ty))))
  | Chain(ty)
  | List(ty)
  | Tuple(list((label, ty)))
and label =
  | Named(string)
  | NoLabel
  | NotKnown;

let void = Sum([]);

/* A finite chain ends with a payload. */
let chain = (last, next) => [("C0", Some(last)), ("C1", Some(next))];
let unroll = t => Sum(chain(t, Chain(t)));

let variants_to_typ = variants =>
  IdTagged.FreshGrammar.Typ.sum(
    List.map(variants, ~f=((ctr, arg)) =>
      ConstructorMap.Variant(ctr, ConstructorMap.empty_variant_ann, arg)
    ),
  );

let rec to_typ = (ty: ty): Typ.t => {
  IdTagged.FreshGrammar.Typ.(
    switch (ty) {
    | Unknown => unknown(Internal)
    | Bool => bool()
    | Int => int()
    | SInt => sint()
    | Nat => nat()
    | Float => float()
    | String => string()
    | Chain(t) =>
      rec_(
        IdTagged.FreshGrammar.TPat.var("R"),
        variants_to_typ(chain(to_typ(t), var("R"))),
      )
    | Sum(variants) =>
      variants_to_typ(
        List.map(variants, ~f=((c, arg)) =>
          (c, Option.map(arg, ~f=to_typ))
        ),
      )
    | List(ty) => list(to_typ(ty))
    | Tuple(entries) =>
      prod_entries(
        List.map(entries, ~f=((label, ty)) =>
          switch (label) {
          | Named(name) => labeled(name, to_typ(ty))
          | NoLabel => Grammar.Unlabeled(to_typ(ty))
          | NotKnown =>
            labeled'(IdTagged.FreshGrammar.Label.empty_hole(), to_typ(ty))
          }
        ),
      )
    }
  );
};

/* The column check may leave a nested Void unexamined. Give just those
   places a fresh possible value to tell that fault from other failures. */
let rec admit_void = (ty: ty): ty =>
  switch (ty) {
  | Sum([]) => Unknown
  | Sum(ts) =>
    Sum(List.map(ts, ~f=((c, t)) => (c, Option.map(t, ~f=admit_void))))
  | Chain(t) => Chain(admit_void(t))
  | List(t) => List(admit_void(t))
  | Tuple(ts) => Tuple(List.map(ts, ~f=((l, t)) => (l, admit_void(t))))
  | Unknown
  | Bool
  | Int
  | SInt
  | Nat
  | Float
  | String => ty
  };

/* Whether [ty] has at least one value. A Void inside a list or beside an
   inhabited sum variant does not make the outer type empty. */
let rec is_inhabited = (ty: ty): bool =>
  switch (ty) {
  | Unknown
  | Bool
  | Int
  | SInt
  | Nat
  | Float
  | String
  | List(_) => true
  | Sum(variants) =>
    List.exists(variants, ~f=((_, arg)) =>
      Option.value_map(arg, ~default=true, ~f=is_inhabited)
    )
  | Chain(t) => is_inhabited(t)
  | Tuple(entries) =>
    List.for_all(entries, ~f=((_, ty)) => is_inhabited(ty))
  };

let big = n => C.BigInt(Bigint.of_int(n));

let product = (choices: list(list('a))): list(list('a)) =>
  List.fold_right(choices, ~init=[[]], ~f=(heads, tails) =>
    List.concat_map(heads, ~f=head =>
      List.map(tails, ~f=tail => [head, ...tail])
    )
  );

/* One layer more than patterns can inspect, including a longer tail. */
let rec values = (ty: ty): list(C.t) =>
  switch (ty) {
  /* For redundancy a wildcard on ? still reaches a fresh literal,
     even after a complete match at one particular type. */
  | Unknown => [C.String("fresh")]
  | Bool => [C.true_, C.false_]
  | Int => List.map([(-1), 0, 1, 2, 3], ~f=big)
  | SInt => List.map([(-1), 0, 1, 2, 3], ~f=n => C.SInt(n))
  | Nat => List.map([0, 1, 2, 3], ~f=big)
  | Float => List.map([(-1.5), (-0.), 0., 1., 2., 3.], ~f=x => C.Float(x))
  | String => List.map(["", "*", "**"], ~f=s => C.String(s))
  | Sum(variants) =>
    List.concat_map(variants, ~f=((ctr, arg)) =>
      switch (arg) {
      | None => [C.Ap(ctr, None)]
      | Some(ty) => List.map(values(ty), ~f=v => C.Ap(ctr, Some(v)))
      }
    )
  | Chain(t) =>
    let rec at_depth = n =>
      n == 0
        ? List.map(values(t), ~f=v => C.Ap("C0", Some(v)))
        : List.map(at_depth(n - 1), ~f=v => C.Ap("C1", Some(v)));
    List.concat_map([0, 1, 2, 3], ~f=at_depth);
  | List(ty) =>
    let elts = values(ty);
    List.concat_map([0, 1, 2, 3], ~f=n =>
      product(List.init(n, ~f=_ => elts))
      |> List.map(~f=List.fold_right(~f=C.cons, ~init=C.nil))
    );
  | Tuple(entries) =>
    product(List.map(entries, ~f=((_, ty)) => values(ty)))
    |> List.map(~f=vs => C.Tuple(vs))
  };

/* Whether [p] may match [v], or with [~holes=false], whether it surely does.
   A hole may match any value and may miss it, so an arm that matches only
   through one does not rule out a later arm. A mismatch elsewhere still wins. */
let rec matches = (~holes, p: C.t, v: C.t): bool =>
  switch (p, v) {
  /* A wildcard places no restriction on the value, even for a sure match. */
  | (Truth, _) => true
  | (Hole(_), _) => holes
  | (BigInt(m), BigInt(n)) => Bigint.equal(m, n)
  | (SInt(m), SInt(n)) => m == n
  | (Float(x), Float(y)) => Util.FloatUtil.same(x, y)
  | (String(s), String(t)) => s == t
  | (Ap(c, None), Ap(d, None)) => c == d
  | (Ap(c, Some(p)), Ap(d, Some(v))) => c == d && matches(~holes, p, v)
  | (Tuple(ps), Tuple(vs)) =>
    List.length(ps) == List.length(vs)
    && List.for_all2_exn(ps, vs, ~f=matches(~holes))
  /* Whatever a value is, a pattern of another form does not match it. */
  | (BigInt(_) | SInt(_) | Float(_) | String(_) | Ap(_) | Tuple(_), _) =>
    false
  };

/* An example, as the constraint its pattern stands for */
let rec of_example = (p: Pat.t): C.t =>
  switch (p.term) {
  | Wild => Truth
  | Atom(Int(n) | Nat(n)) => BigInt(n)
  | Atom(SInt(n)) => SInt(n)
  | Atom(Float(x)) => Float(x)
  | Atom(String(s)) => String(s)
  | Atom(Bool(b)) => b ? C.true_ : C.false_
  | Constructor(c, _) => Ap(c, None)
  | Ap({ term: Constructor(c, _), _ }, arg) =>
    Ap(c, Some(of_example(arg)))
  | Tuple(ps) =>
    /* by their labels, where all have one */
    let ps =
      List.for_all(ps, ~f=p =>
        Option.is_some(TupleEntry.known_label_name(p))
      )
        ? List.sort(ps, ~compare=(p, q) =>
            Option.compare(
              String.compare,
              TupleEntry.known_label_name(p),
              TupleEntry.known_label_name(q),
            )
          )
        : ps;
    Tuple(List.map(ps, ~f=p => of_example(TupleEntry.value(p))));
  | Cons(hd, tl) => C.cons(of_example(hd), of_example(tl))
  | ListLit(ps) =>
    List.fold_right(ps, ~init=C.nil, ~f=(p, tl) =>
      C.cons(of_example(p), tl)
    )
  | Qualified(_)
  | TypeParams(_)
  | Ap(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Var(_)
  | LabelLit(_)
  | Parens(_)
  | Projector(_)
  | Asc(_) => failwith("not a form examples have: " ++ Pat.show(p))
  };

/* Each tuple in a well-shaped example has exactly the known labels. */
let rec has_shape_of = (ty: ty, p: Pat.t): bool =>
  switch (ty, p.term) {
  /* A chain admits exactly the patterns of its one-step unrolling. */
  | (Chain(t), _) => has_shape_of(unroll(t), p)
  | (Tuple(entries), Tuple(ps)) =>
    List.length(entries) == List.length(ps)
    && List.for_all2_exn(
         entries,
         ps,
         ~f=((label, ty), p) => {
           let label_agrees =
             switch (label, p) {
             | (Named(name), Labeled(_)) =>
               TupleEntry.known_label_name(p) == Some(name)
             | (NoLabel | NotKnown, Unlabeled(_)) => true
             | (Named(_), Unlabeled(_))
             | (NoLabel | NotKnown, Labeled(_)) => false
             };
           label_agrees && has_shape_of(ty, TupleEntry.value(p));
         },
       )
  | (List(t), ListLit(ps)) => List.for_all(ps, ~f=has_shape_of(t))
  | (List(ty), Cons(hd, tl)) =>
    has_shape_of(ty, hd) && has_shape_of(List(ty), tl)
  | (Sum(variants), Ap({ term: Constructor(ctr, _), _ }, arg)) =>
    switch (List.Assoc.find(variants, ctr, ~equal=String.equal)) {
    | Some(Some(ty)) => has_shape_of(ty, arg)
    | Some(None)
    | None => false
    }
  /* A wildcard specifies no shape or labels. Inhabitation is separate. */
  | (_, Wild)
  | (Bool, Atom(Bool(_)))
  | (Int, Atom(Int(_)))
  | (SInt, Atom(SInt(_)))
  | (Nat, Atom(Nat(_)))
  | (Float, Atom(Float(_)))
  | (String, Atom(String(_))) => true
  | (Sum(variants), Constructor(c, _)) =>
    List.Assoc.find(variants, c, ~equal=String.equal) == Some(None)
  /* A foreign example has no instance of this type. */
  | _ => false
  };

let small_types: list(ty) = [
  Bool,
  Int,
  SInt,
  Nat,
  Float,
  String,
  void,
  Tuple([]),
  Tuple([(Named("a"), Bool)]),
  Sum([("A", None), ("B", None), ("C", None)]),
  Sum([("A", Some(Bool)), ("B", None)]),
  Sum([("A", None), ("B", Some(void))]),
  Tuple([(Named("c"), Bool), (NotKnown, Bool)]),
  List(Bool),
  List(void),
];

let chains = [Chain(Bool), Chain(Int)];
let recursive_types = chains @ [List(Chain(Bool))];

let gen_type: QCheck.Gen.t(ty) =
  QCheck.Gen.(
    oneof_weighted([
      (1, oneof_list(small_types)),
      (2, oneof_list(recursive_types)),
      (
        4,
        map(
          entries =>
            Tuple(
              List.mapi(entries, ~f=(i, (label, ty)) =>
                (
                  switch (label) {
                  /* no tuple has a label twice */
                  | Named(name) => Named(name ++ string_of_int(i))
                  | NoLabel
                  | NotKnown => label
                  },
                  ty,
                )
              ),
            ),
          list_size(
            int_range(2, 3),
            pair(
              oneof_list([Named("l"), NoLabel, NotKnown]),
              oneof_list([Chain(Bool), ...small_types]),
            ),
          ),
        ),
      ),
    ])
  );

/* Both an empty pattern and a written `?` give Hole(None). A hole
   around a marked pattern retains that pattern in statics. */
let gen_hole =
  QCheck.Gen.oneof_list([C.Hole(None), C.Hole(Some(C.true_))]);

let rec gen_pat = (~patterns=`Any, ty: ty): QCheck.Gen.t(C.t) => {
  open QCheck.Gen;
  let own = gen_own_pat(~patterns, ty);
  let wild = return(C.Truth);
  switch (patterns) {
  | `Clean => oneof_weighted([(2, wild), (6, own)])
  | `WithHoles => oneof_weighted([(2, wild), (3, gen_hole), (6, own)])
  | `Any =>
    let stray = oneof_list(small_types) >>= (ty => gen_own_pat(ty));
    oneof_weighted([(1, wild), (1, gen_hole), (1, stray), (7, own)]);
  };
}
/* A pattern with a constructor of [ty], if it has any */
and gen_own_pat = (~patterns=`Any, ty: ty): QCheck.Gen.t(C.t) => {
  open QCheck.Gen;
  let gen_pat = ty => gen_pat(~patterns, ty);
  let gen_hole = patterns == `Clean ? return(C.Truth) : gen_hole;
  let tuple = tys =>
    map(ps => C.Tuple(ps), flatten_list(List.map(tys, ~f=gen_pat)));
  switch (ty) {
  | Unknown =>
    /* Mix shapes even within one match. Limit the depth inspected by
       each arm, as in values. */
    let bit: (label, ty) = (NoLabel, Bool);
    let tag: ty = Sum([("A", None), ("B", Some(Bool))]);
    oneof_list([
      Int,
      SInt,
      Float,
      String,
      Bool,
      Bool,
      tag,
      List(Bool),
      List(tag),
      Tuple([]),
      Tuple([bit, bit]),
      Tuple([bit, bit, bit]),
      Tuple([(NoLabel, tag), bit]),
      Sum([("Node", Some(List(Bool)))]),
    ])
    >>= (ty => gen_own_pat(~patterns, ty));
  | Bool => oneof_list([C.true_, C.false_])
  | Int => map(big, int_range(-1, 1))
  | SInt => map(n => C.SInt(n), int_range(-1, 1))
  | Nat => map(big, int_range(0, 1))
  | Float => map(x => C.Float(x), oneof_list([(-1.5), (-0.), 0., 1.]))
  | String => map(s => C.String(s), oneof_list(["", "*"]))
  | Chain(t) =>
    let last = map(p => C.Ap("C0", Some(p)), gen_pat(t));
    let next = tail => map(p => C.Ap("C1", Some(p)), tail);
    let tail = oneof([last, return(C.Truth), gen_hole]);
    oneof([
      last,
      next(tail),
      next(next(tail)),
      next(next(next(return(C.Truth)))),
    ]);
  | Sum([]) => return(C.Truth)
  | Sum(variants) =>
    oneof_list(variants)
    >>= (
      ((ctr, arg)) =>
        switch (arg) {
        | None => return(C.Ap(ctr, None))
        | Some(ty) => map(p => C.Ap(ctr, Some(p)), gen_pat(ty))
        }
    )
  | List(ty) =>
    /* at most two elements long, as `values` has lists of three */
    let tail = oneof([return(C.nil), return(C.Truth), gen_hole]);
    let cons = tail => map2(C.cons, gen_pat(ty), tail);
    oneof([return(C.nil), cons(tail), cons(cons(tail))]);
  | Tuple(entries) => tuple(List.map(entries, ~f=snd))
  };
};

/* A tuple of wildcards covers a later wildcard or hole. A list arm
   beside it puts that later arm in a foreign branch with arguments
   whenever the list pattern is a cons. */
let gen_arm = ty =>
  switch (ty) {
  | Tuple(fields) =>
    QCheck.Gen.oneof_weighted([
      (8, gen_pat(ty)),
      (1, QCheck.Gen.return(C.Tuple(List.map(fields, ~f=_ => C.Truth)))),
      (1, gen_own_pat(List(Bool))),
    ])
  /* Only tuple matches need the extra weight. */
  | Unknown
  | Bool
  | Int
  | SInt
  | Nat
  | Float
  | String
  | Sum(_)
  | Chain(_)
  | List(_) => gen_pat(ty)
  };

let matches_from = gen =>
  QCheck.make(
    ~print=
      ((ty, arms)) =>
        show_ty(ty)
        ++ "\n"
        ++ String.concat(~sep="\n", List.map(arms, ~f=C.show)),
    ~shrink=
      ((ty, arms)) =>
        QCheck.Iter.map(arms => (ty, arms), QCheck.Shrink.list(arms)),
    gen,
  );

let gen_match = (~min_arms=1, ~max_arms=6, gen_type, gen_pat) =>
  QCheck.Gen.(
    gen_type
    >>= (
      ty =>
        map(
          arms => (ty, arms),
          list_size(int_range(min_arms, max_arms), gen_pat(ty)),
        )
    )
  );

let arb_match = (gen_type, gen_pat) =>
  matches_from(gen_match(gen_type, gen_pat));

let check = ((ty, arms)) => Coverage.check(arms, to_typ(ty));

let covered = (~holes, arms: list(C.t), v: C.t): bool =>
  List.exists(arms, ~f=matches(~holes, _, v));

let pair_type = (a, b) => Tuple([(NoLabel, a), (NoLabel, b)]);
let unknown_types: list(ty) = [
  Unknown,
  Unknown,
  Unknown,
  pair_type(Unknown, Bool),
  pair_type(Bool, Unknown),
  pair_type(Unknown, Unknown),
  List(Unknown),
  Chain(Unknown),
  Sum([("Box", Some(Unknown)), ("Empty", None)]),
];

/* A `?` that the patterns say nothing of, or contradict each other at, is
   what the matrix gets. */
let unknown_matches =
  matches_from(
    gen_match(~min_arms=0, QCheck.Gen.oneof_list(unknown_types), ty =>
      QCheck.Gen.oneof_weighted([
        (1, gen_hole),
        (1, QCheck.Gen.return(C.Truth)),
        (16, gen_own_pat(~patterns=`Clean, ty)),
      ])
    ),
  );

/* Baselines count recursive calls on dev (862454e091), at two sizes
   for each family. */
let matrix_work =
  Alcotest.test_case(
    "Unknowns take one matrix traversal",
    `Quick,
    () => {
      let budget = (name, dev, ty, arms) => {
        let calls = ref(0);
        let on_call = () => incr(calls);
        ignore(Coverage.check(~on_call, arms, ty));
        Printf.printf("%s %d calls (dev %d)\n%!", name, calls^, dev);
        if (2 * calls^ < dev || calls^ > 2 * dev) {
          Alcotest.failf("%s took %d calls (dev %d)", name, calls^, dev);
        };
      };
      let wild = C.Truth;
      let unit = C.Tuple([]);
      let pair = C.Tuple([wild, wild]);
      let tuple = ts => to_typ(Tuple(List.map(ts, ~f=t => (NoLabel, t))));
      let repeat = (n, x) => List.init(n, ~f=_ => x);
      /* The first true permits a choice in every later Boolean branch.
         A final row used to make the checker try every combination. */
      let booleans = (n, dev, untyped) => {
        let fields = repeat(n + 1, Bool) @ [Unknown, Unknown];
        let middle =
          List.init(n, ~f=i =>
            C.Tuple(
              repeat(1 + i, wild)
              @ [C.true_]
              @ repeat(n - i, wild)
              @ [unit],
            )
          );
        let arms = [
          C.Tuple([C.true_, ...repeat(n, wild)] @ [unit, wild]),
          C.Tuple([wild, ...repeat(n, C.false_)] @ [wild, pair]),
          ...middle,
        ];
        budget("Booleans", dev, tuple(fields), arms);
        budget("Unannotated", untyped, to_typ(Unknown), arms);
      };
      booleans(2, 34, 45);
      booleans(4, 118, 203);
      let floats = (n, dev) => {
        let rows =
          List.init(n - 2, ~f=i =>
            C.Tuple([Float(Float.of_int(i + 1)), wild, unit, wild])
          );
        budget(
          "Floats",
          dev,
          tuple([Float, Bool, Unknown, Unknown]),
          [
            C.Tuple([wild, C.true_, wild, unit]),
            C.Tuple([wild, C.false_, wild, pair]),
            ...rows,
          ],
        );
      };
      floats(8, 75);
      floats(16, 163);
      /* Unrelated choices in the B payloads, even with a trailing
         column or a recursive variant. */
      let sums = (n, plain, extra, recursive) => {
        let names = List.init(n, ~f=i => "B" ++ Int.to_string(i));
        let variants = [
          ("A", Some(to_typ(pair_type(Bool, Unknown)))),
          ...List.map(names, ~f=c => (c, Some(to_typ(Unknown)))),
        ];
        let ap = (c, p) => C.Ap(c, Some(p));
        let arms = [
          ap("A", C.Tuple([C.true_, unit])),
          ap("A", C.Tuple([C.false_, pair])),
          ...List.concat_map(names, ~f=c => [ap(c, unit), ap(c, pair)]),
        ];
        let sum_ty = variants_to_typ(variants);
        budget("Sum", plain, sum_ty, arms);
        IdTagged.FreshGrammar.Typ.(
          budget(
            "Sum and Bool",
            extra,
            prod([sum_ty, bool()]),
            List.map(arms, ~f=p => C.Tuple([p, wild])),
          );
          budget(
            "Recursive sum",
            recursive,
            rec_(
              IdTagged.FreshGrammar.TPat.var("S"),
              variants_to_typ([("Z", Some(var("S"))), ...variants]),
            ),
            [ap("Z", wild), ...arms],
          );
        );
      };
      sums(8, 31, 50, 32);
      sums(16, 55, 90, 56);
      /* Each selector inspects a different field. The last selector
         fixes them all, sometimes in conflict with one more row. */
      let columns = (n, dev, conflicting) => {
        let names = List.init(n, ~f=i => "B" ++ Int.to_string(i));
        let ty = names =>
          tuple([
            Sum(List.map(names, ~f=c => (c, None))),
            ...repeat(n, Unknown),
          ]);
        let row = (c, ps) => C.Tuple([Ap(c, None), ...ps]);
        let choices =
          List.concat(
            List.mapi(names, ~f=(i, c) =>
              List.map([unit, pair], ~f=p =>
                row(c, repeat(i, wild) @ [p] @ repeat(n - i - 1, wild))
              )
            ),
          );
        let arms = [row("A", repeat(n, unit)), ...choices];
        budget("Columns", dev, ty(["A", ...names]), arms);
        budget(
          "Conflict",
          conflicting,
          ty(["A", "Z", ...names]),
          [row("Z", repeat(n - 1, wild) @ [pair]), ...arms],
        );
        budget(
          "Mixed",
          6 * n - 2,
          tuple(repeat(n, Unknown)),
          List.map([C.true_, C.false_, unit, pair], ~f=p =>
            C.Tuple(repeat(n, p))
          ),
        );
      };
      columns(4, 36, 42);
      columns(8, 118, 128);
      let deep = n => {
        let wrap = p => C.Ap("W", Some(Tuple([wild, p])));
        budget(
          "Nested",
          3 * n + 3,
          to_typ(Unknown),
          List.map([unit, pair], ~f=Fn.apply_n_times(~n, wrap)),
        );
        let rec chain = i =>
          i == 1
            ? C.[Ap("C0", Some(unit)), Ap("C1", Some(wild))]
            : C.[
                Ap("C0", Some(unit)),
                Ap("C0", Some(pair)),
                ...List.map(chain(i - 1), ~f=p => C.Ap("C1", Some(p))),
              ];
        budget("Chain", 4 * n - 1, to_typ(Chain(Unknown)), chain(n));
      };
      deep(4);
      deep(8);
      /* List specialization already branches on every prefix on dev. */
      let rec lists = n =>
        n == 0
          ? [wild]
          : [
            C.nil,
            C.cons(unit, wild),
            C.cons(pair, wild),
            ...List.map(lists(n - 1), ~f=C.cons(wild)),
          ];
      budget("Lists", 281, to_typ(List(Unknown)), lists(4));
      budget("Lists", 2549, to_typ(List(Unknown)), lists(6));
    },
  );

/* Keep foreign constructors at inhabited types; an uninhabited type (e.g.
   Void, (Bool, Void), or the payload of B(Void)) has no values at all.
   Arguments of foreign constructors have unknown types, where one fresh
   string stands for everything no generated literal names. */
let rec instances = (ty: option(ty), p: C.t): list(C.t) =>
  if (Option.exists(ty, ~f=t => !is_inhabited(t))) {
    [];
  } else {
    let exposed =
      Option.map(
        ty,
        ~f=
          fun
          | Chain(t) => unroll(t)
          | (
              Unknown | Bool | Int | SInt | Nat | Float | String | Sum(_) |
              List(_) |
              Tuple(_)
            ) as t => t,
      );
    switch (p) {
    | Truth
    | Hole(_) =>
      Option.value_map(ty, ~default=[C.String("fresh")], ~f=values)
    | Tuple(ps) =>
      let types =
        switch (ty) {
        | Some(Tuple(ts)) when List.length(ts) == List.length(ps) =>
          List.map(ts, ~f=((_, t)) => Some(t))
        /* A foreign tuple has no known field types. */
        | _ => List.map(ps, ~f=_ => None)
        };
      List.map2_exn(types, ps, ~f=instances)
      |> product
      |> List.map(~f=vs => C.Tuple(vs));
    | Ap(c, Some(arg)) =>
      let arg_ty =
        switch (exposed) {
        | Some(Sum(ts)) =>
          List.Assoc.find(ts, c, ~equal=String.equal) |> Option.join
        | Some(List(t)) when c == "cons" =>
          Some(Tuple([(NoLabel, t), (NoLabel, List(t))]))
        /* No other type gives this constructor an argument type. */
        | _ => None
        };
      List.map(instances(arg_ty, arg), ~f=v => C.Ap(c, Some(v)));
    | BigInt(_)
    | SInt(_)
    | Float(_)
    | String(_)
    | Ap(_, None) => [p]
    };
  };

let surely_covered = (arms, idx, vs) =>
  List.for_all(vs, ~f=covered(~holes=false, List.take(arms, idx)));

let aim = what => QuickAndSlow.aim(~minimum=1, what);
let complete = aim("exhaustive");
let examples = aim("witnesses checked");
let shapes = aim("shapes checked");
let redundant = aim("with redundant arms");
let covered_arm = aim("covered arms");
let repeated = aim("repeated arms");
let empty_example = QuickAndSlow.aim(~maximum=200, "witness requires Void");
let empty_arm =
  QuickAndSlow.aim(~maximum=1200, "arms reachable only with Void");

/* A standalone Void column is always checked. A constructor like B(Void)
   may be left unexplored. Excuse only failures explained by such a value. */
let needs_void = (aim, ty, holds) =>
  ty != void
  && holds(admit_void(ty))
  && {
    QuickAndSlow.reach(aim);
    true;
  };

/* Vary the constructor tables themselves, including sums inside sums.
   Each type is inhabited and small enough to list every value. */
let rec finite_type = depth => {
  open QCheck.Gen;
  let bool = return(Bool);
  if (depth == 0) {
    bool;
  } else {
    let sub = finite_type(depth - 1);
    let pair = map2(pair_type, sub, sub);
    let sum =
      map(
        args =>
          Sum(
            List.mapi(args, ~f=(i, arg) => ("C" ++ Int.to_string(i), arg)),
          ),
        list_size(int_range(1, 4), option(sub)),
      );
    oneof_weighted([(1, bool), (2, pair), (4, sum)]);
  };
};

/* A match is exhaustive exactly when every value has a possible arm. */
let exhaustive_iff_all_can_match =
    (vs, arms, exhaustiveness: Coverage.CheckMatrix.exhaustiveness) => {
  let exhaustive =
    switch (exhaustiveness) {
    | Exhaustive => true
    | Inexhaustive(_) => false
    };
  exhaustive == List.for_all(vs, ~f=covered(~holes=true, arms));
};

/* An arm is redundant exactly when each value it could match already
   has a sure match earlier. */
let redundant_iff_surely_covered = (vs, arms, redundant_rows) => {
  let redundant =
    List.filter_mapi(arms, ~f=(idx, arm) =>
      surely_covered(
        arms,
        idx,
        List.filter(vs, ~f=matches(~holes=true, arm)),
      )
        ? Some(idx) : None
    );
  redundant == List.sort(redundant_rows, ~compare=Int.compare);
};

let agrees_with_listing_values = ((ty, arms) as m) => {
  let vs = values(ty);
  let { exhaustiveness, redundant_rows }: Coverage.CheckMatrix.t = check(m);
  (
    exhaustive_iff_all_can_match(vs, arms, exhaustiveness)
    || QCheck.Test.fail_report("exhaustive_iff_all_can_match")
  )
  && (
    redundant_iff_surely_covered(vs, arms, redundant_rows)
    || QCheck.Test.fail_report("redundant_iff_surely_covered")
  );
};

/* Every value of a complete match has a possible arm. */
let every_value_has_a_possible_arm = ((ty, arms)) =>
  switch (check((ty, arms)).exhaustiveness) {
  | Exhaustive =>
    QuickAndSlow.reach(complete);
    List.for_all(values(ty), ~f=covered(~holes=true, arms));
  | Inexhaustive(_) => true
  };

let missed_instance = (ty, arms, example) =>
  instances(Some(ty), of_example(example))
  |> List.find(~f=x => !covered(~holes=true, arms, x));

/* A reported example has the type's shape, and [misses] holds of the values
   that it describes. */
let example_is = (~concrete, misses, (ty, arms)) =>
  switch (Coverage.check(~concrete, arms, to_typ(ty)).exhaustiveness) {
  | Exhaustive => true
  | Inexhaustive(Pat(example)) =>
    let misses = ty => misses(ty, arms, example);
    has_shape_of(ty, example)
    && (
      if (misses(ty)) {
        QuickAndSlow.reach(examples);
        true;
      } else {
        needs_void(empty_example, ty, misses);
      }
    );
  /* Only a pattern can witness a missing case. */
  | Inexhaustive(_) => false
  };

/* At least one value described by a missing example can miss all arms. */
let example_can_miss_all_arms =
  example_is(~concrete=false, (ty, arms, example) =>
    Option.is_some(missed_instance(ty, arms, example))
  );

/* An example may write `_` where only some of the values are missed: `(_, "*")`
   for `| (true, _) | (_, "")`. Statics asks for [concrete] examples beside arms
   that contradict each other. Each value of such an example misses all arms. */
let every_value_of_a_concrete_example_misses_all_arms =
  example_is(
    ~concrete=true,
    (ty, arms, example) => {
      let vs = instances(Some(ty), of_example(example));
      !List.is_empty(vs) && !List.exists(vs, ~f=covered(~holes=true, arms));
    },
  );

/* A missing-case example has the labels known of its type. */
let example_has_the_right_shape_and_labels = ((ty, arms)) =>
  switch (check((ty, arms)).exhaustiveness) {
  | Exhaustive => true
  | Inexhaustive(Pat(example)) =>
    QuickAndSlow.reach(shapes);
    has_shape_of(ty, example);
  /* A non-pattern cannot witness the required field labels. */
  | Inexhaustive(_) => false
  };

/* Every instance of a redundant arm has a sure earlier match. */
let redundant_arms_are_surely_covered = ((ty, arms)) => {
  let rows = check((ty, arms)).redundant_rows;
  if (!List.is_empty(rows)) {
    QuickAndSlow.reach(redundant);
  };
  List.for_all(
    rows,
    ~f=idx => {
      let arm = List.nth_exn(arms, idx);
      surely_covered(arms, idx, instances(Some(ty), arm));
    },
  );
};

/* A later arm that can never be reached is marked redundant. */
let surely_covered_arms_are_redundant = ((ty, arms)) => {
  let rows = check((ty, arms)).redundant_rows;
  let reachable = (idx, arm, ty) =>
    !surely_covered(arms, idx, instances(Some(ty), arm));
  List.for_alli(arms, ~f=(idx, arm) =>
    if (reachable(idx, arm, ty)) {
      true;
    } else {
      QuickAndSlow.reach(covered_arm);
      List.mem(rows, idx, ~equal=Int.equal)
      || needs_void(empty_arm, ty, reachable(idx, arm));
    }
  );
};

/* Mutual matching excludes holes and distinguishes the two float zeros. */
let same = (a, b) =>
  matches(~holes=false, a, b) && matches(~holes=false, b, a);

/* Repeating a hole-free arm is redundant. */
let repeated_hole_free_arms_are_redundant = ((ty, arms)) => {
  let rows = check((ty, arms)).redundant_rows;
  List.for_alli(arms, ~f=(idx, arm) =>
    if (List.mem(List.take(arms, idx), arm, ~equal=same)) {
      QuickAndSlow.reach(repeated);
      List.mem(rows, idx, ~equal=Int.equal);
    } else {
      true;
    }
  );
};

let law = (~quick=60, aims, name, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~parts=10,
    ~count=3000,
    ~aims,
    name,
    matches_from(gen_match(~min_arms=0, gen_type, gen_arm)),
    holds,
  );

module K = Test_Statics_Kinds;
module G = K.Gen;

let extension = aim("extension");
let spellings =
  G.[
    (AliasName, aim("alias")),
    (Application, aim("application")),
    (Member, aim("module")),
    (Field, aim("entry")),
    (Extension, extension),
    (RecursiveEntry, aim("recursive entry")),
  ];
let recursive = aim("rec");
let unfolded = aim("unrolled");
let nested = aim("nested");

let renamed = aim("renamed binder");
let self = aim("self reference");
let mutual = aim("mutual references");

/* Every entry has the same two constructors, so a C1 can lead to the
   same entry or a sibling. Only C0 inspects the parameter. */
let chain_spelling = (~note, ~group, rs, elem): K.ty => {
  let ty =
    switch (QCheck.Gen.int_bound(3, rs)) {
    | 3 =>
      note(mutual);
      group(elem);
    | 0 =>
      note(renamed);
      K.Rec("S", Sum([elem, Var("S")]));
    | n =>
      let more = n == 2;
      note(more ? mutual : self);
      let step = label =>
        K.Sum([
          Var("u"),
          Entry(Ap(Var("S"), [Some(Var("u"))]), label),
        ]);
      let entries =
        more
          ? [("x", step("y")), ("y", step("x"))] : [("x", step("x"))];
      let family = K.Rec("S", Abs(["u"], Record(entries)));
      let record = K.Ap(family, [Some(elem)]);
      K.Entry(G.recursive_entry(record, rs), "x");
    };
  if (QCheck.Gen.bool(rs)) {
    note(unfolded);
    K.Sum([elem, ty]);
  } else {
    ty;
  };
};

/* Build both annotations together, decorating closed subterms before their
   parents so declarations can refer to earlier names. */
let rec render = (~note, ~wrap, ~group, rs, top, ty: ty): (K.ty, K.ty) => {
  let sub = render(~note, ~wrap, ~group, rs, false);

  let (plain, written): (K.ty, K.ty) =
    switch (ty) {
    | Bool => (Var("Bool"), Var("Bool"))
    | Int => (Int, Int)
    | Float => (Var("Float"), Var("Float"))
    | String => (Var("String"), Var("String"))
    | Sum([("A", None), ("B", Some(Bool))]) =>
      let s = K.Var("(+ A + B(Bool))");
      (s, s);
    | List(t) =>
      let (a, b) = sub(t);
      (List(a), List(b));
    | Tuple([(Named(l), a), (Named(r), b)]) =>
      let (a, x) = sub(a);
      let (b, y) = sub(b);
      note(extension);
      (
        Record([(l, a), (r, b)]),
        Extend(Record([(l, x)]), Record([(r, y)])),
      );
    | Tuple([(NoLabel, a), (NoLabel, b)]) =>
      let (a, x) = sub(a);
      let (b, y) = sub(b);
      (Tuple(a, b), Tuple(x, y));
    | Chain(t) =>
      note(recursive);
      let (a, b) = sub(t);
      (
        Rec("R", Sum([a, Var("R")])),
        chain_spelling(~note, ~group, rs, b),
      );
    /* Only types with both a plain and a written rendering can
       participate. Fail if the generator strays outside that fragment. */
    | _ => failwith(show_ty(ty))
    };
  (plain, wrap(top, written));
};

let annotations = (ty, rs) => {
  let items = ref([]);
  let forms = ref([]);
  let note = a => forms := [a, ...forms^];
  let wrap = (top, t) =>
    if (top || QCheck.Gen.bool(rs)) {
      let (form, a) = QCheck.Gen.oneof_list(spellings, rs);
      note(a);
      if (!top) {
        note(nested);
      };
      let (ds, t) = G.spell(form, List.length(items^), t, rs);
      items := items^ @ ds;
      t;
    } else {
      t;
    };
  let group = elem => {
    let m = "Chain" ++ Int.to_string(List.length(items^));
    let decl = (name, other): K.decl => {
      name,
      params: [],
      def: Sum([elem, Var(other)]),
      kind: Type,
    };
    items :=
      items^ @ [K.Module(m, [decl("Even", "Odd"), decl("Odd", "Even")])];
    K.ModuleEntry(m, "Even");
  };
  let (plain, written) = render(~note, ~wrap, ~group, rs, true, ty);
  (
    plain,
    written,
    items^,
    List.dedup_and_sort(forms^, ~compare=(a, b) =>
      String.compare(a.what, b.what)
    ),
  );
};

/* Patterns and values share this fragment of surface syntax. */
let rec source = (p: C.t) =>
  switch (p) {
  | Truth => "_"
  | Hole(_) => "?"
  | BigInt(n) => Bigint.to_string(n)
  | Float(x) => Atom.to_literal(Float(x))
  | String(s) => Atom.to_literal(String(s))
  | Ap("nil", None) => "[]"
  | Ap("cons", Some(Tuple([h, t]))) =>
    "(" ++ source(h) ++ " :: " ++ source(t) ++ ")"
  | Ap(c, None) => c
  | Ap(c, Some(p)) => c ++ "(" ++ source(p) ++ ")"
  | Tuple(ps) => "(" ++ K.Print.commas(List.map(ps, ~f=source)) ++ ")"
  | SInt(_) => failwith(C.show(p))
  };

/* Only a closed chain of cons cells has a literal spelling. */
let rec list_elements = (p: C.t): option(list(C.t)) =>
  switch (p) {
  | Ap("nil", None) => Some([])
  | Ap("cons", Some(Tuple([h, t]))) =>
    Option.map(list_elements(t), ~f=tl => [h, ...tl])
  /* A wildcard or hole leaves the tail length open. */
  | _ => None
  };

/* Render a pattern with surface variations (list literals, parenthesized
   constructor heads, labeled or reordered tuple entries) that keep the same
   semantics as [source]. */
let rec pattern_source = (rs, ty: ty, p: C.t): string => {
  let applied = (t, c, arg) => {
    let head = QCheck.Gen.bool(rs) ? "(" ++ c ++ ")" : c;
    head ++ "(" ++ pattern_source(rs, t, arg) ++ ")";
  };
  switch (ty, p) {
  | (List(elem_ty), Ap("cons", Some(Tuple([h, t])))) =>
    switch (list_elements(p)) {
    | Some(elts) when QCheck.Gen.bool(rs) =>
      "["
      ++ K.Print.commas(List.map(elts, ~f=pattern_source(rs, elem_ty)))
      ++ "]"
    /* Keep cons on an open tail or when that spelling was drawn. */
    | _ =>
      "("
      ++ pattern_source(rs, elem_ty, h)
      ++ " :: "
      ++ pattern_source(rs, List(elem_ty), t)
      ++ ")"
    }
  | (Tuple([(Named(l), a), (Named(r), b)]), Tuple([p1, p2])) =>
    let s1 = pattern_source(rs, a, p1);
    let s2 = pattern_source(rs, b, p2);
    switch (QCheck.Gen.int_bound(2, rs)) {
    | 0 => "(" ++ s1 ++ ", " ++ s2 ++ ")"
    | 1 => "(" ++ l ++ "=" ++ s1 ++ ", " ++ r ++ "=" ++ s2 ++ ")"
    /* The third spelling names the fields in reverse order. */
    | _ => "(" ++ r ++ "=" ++ s2 ++ ", " ++ l ++ "=" ++ s1 ++ ")"
    };
  | (Tuple([(NoLabel, a), (NoLabel, b)]), Tuple([p1, p2])) =>
    "("
    ++ pattern_source(rs, a, p1)
    ++ ", "
    ++ pattern_source(rs, b, p2)
    ++ ")"
  | (Chain(t), Ap(c, Some(arg))) =>
    applied(String.equal(c, "C0") ? t : Chain(t), c, arg)
  | (Sum(variants), Ap(c, Some(arg))) =>
    let t =
      List.Assoc.find_exn(variants, c, ~equal=String.equal)
      |> Option.value_exn;
    applied(t, c, arg);
  /* Other constraints have just the shared spelling. */
  | _ => source(p)
  };
};

type programs = {
  annotation: string,
  plain: string,
  written: string,
  ty,
  arms: list(C.t),
  forms: list(QuickAndSlow.aim),
};

let programs = (ty, arms, rs) => {
  let (a, b, items, forms) = annotations(ty, rs);
  let cases =
    Test_Statics_Prelude.numbered_arms(
      List.map(arms, ~f=pattern_source(rs, ty)),
    );
  let program = t =>
    "fun (x : " ++ K.Print.typ(t) ++ ") -> case x " ++ cases ++ " end";
  let prefix = String.concat(~sep=" ", List.map(items, ~f=K.Print.item));
  {
    annotation: K.Print.typ(a),
    plain: program(a),
    written: prefix ++ " " ++ program(b),
    ty,
    arms,
    forms,
  };
};

let finite_sum = Sum([("A", None), ("B", Some(Bool))]);

/* Three C1s suffice because patterns inspect a payload after at most
   two. Likewise lists reach length three for patterns of length two.
   Quick evaluation keeps leaves (including Float, String and a finite sum
   with both nullary and payload constructors) to bound the number of calls. */
let gen_programs = (~small, rs) => {
  open QCheck.Gen;
  let leaf = () =>
    oneof_list([Bool, Int, Float, String, finite_sum, ...chains], rs);
  let t = leaf();
  let pair = (x, y) => Tuple([(x, leaf()), (y, t)]);
  let ty =
    small
      ? t
      : oneof_list(
          [
            t,
            t,
            List(oneof_list([Bool, Int, Chain(Bool)], rs)),
            pair(NoLabel, NoLabel),
            pair(Named("a"), Named("b")),
          ],
          rs,
        );
  let arms = list_size(int_range(1, 5), gen_pat(~patterns=`Clean, ty), rs);
  /* Include both exhaustive (with redundancy) and inexhaustive matches even
     in short quick runs. */
  let arms = small && bool(rs) ? arms @ [C.Truth, List.hd_exn(arms)] : arms;
  programs(ty, arms, rs);
};

let arb_programs = small =>
  QCheck.make(
    ~print=p => p.plain ++ "\n" ++ p.written,
    gen_programs(~small),
  );

type verdict = {
  missing: option(Pat.t),
  redundant: list(int),
  elab: Exp.t,
};

let pat_info = (map, p) =>
  Option.value_exn(Statics.Map.lookup_pat(Pat.rep_id(p), map));

let is_redundant = (map, p, expected) => {
  let arm = pat_info(map, p);
  /* prepend_pat_mark wraps a redundant pattern in a hole. */
  let actual =
    switch (arm.marks, Info.pat_constraint(arm)) {
    | ([Redundant], Hole(Some(p))) => p
    /* Only the redundancy wrapper may be removed. Any other change
       must remain visible to the comparison with the generated arm. */
    | (_, p) => p
    };
  if (!same(expected, actual)) {
    failwith("changed pattern: " ++ C.show(actual));
  };
  List.mem(arm.marks, Mark.Redundant, ~equal=(==));
};

/* The one case of a generated program, which owns the coverage verdict, even
   under declarations and a function. */
let the_case = map => {
  let rules = (e: Exp.term) =>
    switch (e) {
    | Match(_, rules) => Some(rules)
    /* The generator writes no other. */
    | _ => None
    };
  let info =
    Test_Statics_Prelude.info_where(map, e => Option.is_some(rules(e)));
  (info, Option.value_exn(rules(info.user_term.term)));
};

let checked_program = (~allow_redundant=false, ~allow_demand=false, src) => {
  open Test_Statics_Prelude;
  let (map, elab) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
  collect_errors(map)
  |> Id.Map.iter(
       ~f=
         List.iter(
           ~f=
             fun
             | Mark.Redundant when allow_redundant => ()
             | ExpectationMismatch(_) when allow_demand => ()
             | InexhaustiveMatch([], Pat(_)) => ()
             /* The generator supplies well-typed arms. Any other
                diagnostic invalidates the comparison. */
             | mark => failwith(src ++ "\n" ++ show_issue(Marks([mark]))),
         ),
     );
  (map, elab);
};

let inspect = (src, arms) => {
  open Test_Statics_Prelude;
  let (map, elab) = checked_program(~allow_redundant=true, src);
  let (info, rules) = the_case(map);
  let missing =
    switch (info.marks) {
    | [] => None
    | [InexhaustiveMatch([], Pat(p))] => Some(p)
    /* Redundancy belongs on the arms and all branches return Int.
       Only a single missing-case mark can remain on the case. */
    | marks => failwith(show_issue(Marks(marks)))
    };
  let redundant =
    List.filter_mapi(List.zip_exn(rules, arms), ~f=(i, ((p, _), expected)) =>
      is_redundant(map, p, expected) ? Some(i) : None
    );
  {
    missing,
    redundant,
    elab,
  };
};

/* Test both inclusions, including instances outside the bounded sample. */
let same_examples = (ty, p, q) => {
  let implies = (p, q) =>
    List.for_all(
      instances(Some(ty), of_example(p)),
      ~f=matches(~holes=false, of_example(q)),
    );
  has_shape_of(ty, p)
  && has_shape_of(ty, q)
  && implies(p, q)
  && implies(q, p);
};

/* Changing the spelling preserves exhaustiveness, the missing pattern up to
   its meaning and labels, and exactly which arms are redundant. */
let coverage_depends_on_what_the_type_is = (ty, a, b) =>
  a.redundant == b.redundant
  && Option.equal(same_examples(ty), a.missing, b.missing);

/* Whole-program coverage agrees with the local matcher on exhaustiveness,
   missing-case witnesses, and redundant arms, including on incomplete
   matches. */
let verdict_matches_oracle = (ty, arms, v) => {
  let exhaustiveness_ok =
    switch (v.missing) {
    | None => List.for_all(values(ty), ~f=covered(~holes=true, arms))
    | Some(example) =>
      has_shape_of(ty, example)
      && Option.is_some(missed_instance(ty, arms, example))
    };
  let redundant_ok =
    List.for_alli(arms, ~f=(idx, arm) =>
      List.mem(v.redundant, idx, ~equal=Int.equal)
      == surely_covered(arms, idx, instances(Some(ty), arm))
    );
  exhaustiveness_ok && redundant_ok;
};

let program_law =
  QuickAndSlow.law(
    ~quick=9,
    ~count=300,
    ~aims=[
      recursive,
      unfolded,
      renamed,
      self,
      mutual,
      nested,
      ...List.map(spellings, ~f=snd),
    ],
    "coverage_depends_on_what_the_type_is",
    arb_programs(false),
    p => {
      List.iter(p.forms, ~f=QuickAndSlow.reach);
      let a = inspect(p.plain, p.arms);
      let b = inspect(p.written, p.arms);
      coverage_depends_on_what_the_type_is(p.ty, a, b)
      && verdict_matches_oracle(p.ty, p.arms, a);
    },
  );

/* Evaluate a match function on [v]: returns [Some(i)] when arm [i] runs,
   or [None] when evaluation stops at an unmatched [Match]. */
let eval_arm = (ty, plain, written, v): option(int) => {
  let input = AtOnce.exp("(" ++ source(v) ++ " : " ++ ty ++ ")");
  let (map, arg) = StandaloneProgram.statics_and_elab(input);
  if (!Id.Map.is_empty(Test_Statics_Prelude.collect_errors(map))) {
    failwith("bad argument " ++ source(v));
  };
  let run = elab => {
    let app = IdTagged.FreshGrammar.Exp.ap(Forward, elab, arg);
    let result = Test_Evaluator_Prelude.evaluate(app);
    switch (Exp.strip_wrappers(result).term) {
    | Atom(Int(n)) => Some(Bigint.to_int(n) |> Option.value_exn)
    | Match(value, rules)
        when
          !List.is_empty(rules)
          && List.for_all(rules, ~f=((p, _)) =>
               Final.pattern(p, value) == Next
             ) =>
      None
    /* Every arm returns its integer index; an unmatched value stops at Match. */
    | _ =>
      failwith(
        "unexpected result on " ++ source(v) ++ ": " ++ Exp.show(result),
      )
    };
  };
  let (a, b) = (run(plain), run(written));
  if (!Option.equal(Int.equal, a, b)) {
    QCheck.Test.fail_reportf(
      "on %s the plain case gave %s and the written case gave %s",
      source(v),
      Option.value_map(a, ~default="stuck", ~f=Int.to_string),
      Option.value_map(b, ~default="stuck", ~f=Int.to_string),
    );
  };
  a;
};

let taken = (ty, arms, plain, written, v): option(int) => {
  let actual = eval_arm(ty, plain, written, v);
  let expected =
    List.findi(arms, ~f=(_, arm) => matches(~holes=false, arm, v))
    |> Option.map(~f=fst);
  if (!Option.equal(Int.equal, actual, expected)) {
    QCheck.Test.fail_reportf(
      "on %s the case gave %s, expected %s",
      source(v),
      Option.value_map(actual, ~default="stuck", ~f=Int.to_string),
      Option.value_map(expected, ~default="stuck", ~f=Int.to_string),
    );
  };
  actual;
};

/* Every listed input of an exhaustive match takes an arm. */
let an_accepted_match_takes_an_arm = (arms, outcomes) =>
  !List.is_empty(outcomes)
  && List.for_all(
       outcomes,
       ~f=
         fun
         | Some(i) => i >= 0 && i < List.length(arms)
         | None => false,
     );

/* A missing-case witness has an evaluated value that takes no arm. */
let a_missing_case_takes_no_arm = (p, plain, v, example) => {
  switch (missed_instance(p.ty, p.arms, example)) {
  | None => false
  | Some(x) => Option.is_none(eval_arm(p.annotation, plain.elab, v.elab, x))
  };
};

/* The sample distinguishes all the generated patterns, so exactly the
   arms marked redundant are never taken. */
let redundant_arms_are_exactly_the_untaken_ones = (arms, indices, redundant) =>
  List.for_alli(arms, ~f=(i, _) =>
    List.mem(redundant, i, ~equal=Int.equal)
    != List.mem(indices, i, ~equal=Int.equal)
  );

let accepted = aim("accepted");
let inexhaustive_cases = aim("inexhaustive");
let marked = aim("with redundancy");

/* Compare both spellings on every value, and run the reported witness. */
let evaluated_coverage = p => {
  let plain = inspect(p.plain, p.arms);
  let v = inspect(p.written, p.arms);
  if (!List.is_empty(v.redundant)) {
    QuickAndSlow.reach(marked);
  };
  let outcomes =
    List.map(
      values(p.ty),
      ~f=taken(p.annotation, p.arms, plain.elab, v.elab),
    );
  let coverage_ok =
    switch (v.missing) {
    | None =>
      QuickAndSlow.reach(accepted);
      an_accepted_match_takes_an_arm(p.arms, outcomes);
    | Some(example) =>
      QuickAndSlow.reach(inexhaustive_cases);
      a_missing_case_takes_no_arm(p, plain, v, example)
      || QCheck.Test.fail_report("a_missing_case_takes_no_arm");
    };
  coverage_ok
  && (
    redundant_arms_are_exactly_the_untaken_ones(
      p.arms,
      List.filter_opt(outcomes),
      v.redundant,
    )
    || QCheck.Test.fail_report("redundant_arms_are_exactly_the_untaken_ones")
  )
  && coverage_depends_on_what_the_type_is(p.ty, plain, v)
  && verdict_matches_oracle(p.ty, p.arms, v);
};

let evaluator_law =
  QuickAndSlow.law(
    ~quick=5,
    ~count=60,
    ~slow_cases=arb_programs(false),
    ~aims=[accepted, inexhaustive_cases, marked],
    "an_accepted_match_takes_an_arm",
    arb_programs(true),
    evaluated_coverage,
  );

/* Without a pattern annotation, a let can impose the wrong labels
   or HTML constructor on x (known_faults below). Count affected lets
   and still require their coverage mark. All other errors fail. */
let inferred_conflict =
  QuickAndSlow.aim(~maximum=40, "inferred let with conflicting type");
let inexhaustive = (~allow_demand=false, src) => {
  let (map, _) = checked_program(~allow_demand, src);
  let errors = Test_Statics_Prelude.collect_errors(map);
  let has = f => Id.Map.exists(errors, ~f=List.exists(~f));
  if (allow_demand
      && has(
           fun
           | Mark.ExpectationMismatch(_) => true
           /* checked_program permits only a coverage mark besides the demand. */
           | _ => false,
         )) {
    QuickAndSlow.reach(inferred_conflict);
  };
  has(
    fun
    | Mark.InexhaustiveMatch([], Pat(_)) => true
    /* A type demand is not a coverage mark. */
    | _ => false,
  );
};

let hidden = aim("with an abstract type");
let refutable = aim("refutable");

/* No pattern may inspect the hidden field. Either side of it can
   distinguish the two Bool values, whatever implements M.T. */
let hidden_pattern = rs => {
  let prefix = "module M : { type T } = { type T = + A + B } in ";
  let bit = gen_pat(~patterns=`Clean, Bool, rs);
  let other = QCheck.Gen.bool(rs) ? "_" : "y";
  let (ty, pat) =
    QCheck.Gen.bool(rs)
      ? ("(M.T, Bool)", "(" ++ other ++ ", " ++ source(bit) ++ ")")
      : ("(Bool, M.T)", "(" ++ source(bit) ++ ", " ++ other ++ ")");
  (prefix, ty, pat, bit != C.Truth, false);
};

let single_pattern = rs => {
  let ty =
    QCheck.Gen.oneof_list(
      [
        Bool,
        Int,
        Float,
        String,
        finite_sum,
        List(Bool),
        pair_type(Bool, Int),
        Tuple([(Named("a"), Bool), (Named("b"), Int)]),
      ],
      rs,
    );
  let pat = gen_pat(~patterns=`Clean, ty, rs);
  let (plain, _) =
    render(~note=ignore, ~group=Fn.id, ~wrap=(_, t) => t, rs, true, ty);
  let misses =
    List.exists(values(ty), ~f=v => !matches(~holes=false, pat, v));
  let allow_demand =
    switch (ty, pat) {
    | (Tuple([(Named(_), _), _]), Tuple(_))
    | (Sum(_), Ap(_, _)) => true
    /* Only labeled fields or overloaded constructors can conflict here. */
    | _ => false
    };
  (
    "",
    K.Print.typ(plain),
    pattern_source(rs, ty, pat),
    misses,
    allow_demand,
  );
};

let arb_single_pat =
  QCheck.make(
    ~print=((prefix, ty, pat, _, _)) => prefix ++ pat ++ " : " ++ ty,
    QCheck.Gen.oneof_weighted([(4, single_pattern), (1, hidden_pattern)]),
  );

/* A single let, function or case pattern misses exactly when a value escapes it. */
let let_and_fun_match_single_arm_case =
    ((prefix, ty, pat, misses, allow_demand)) => {
  if (prefix != "") {
    QuickAndSlow.reach(hidden);
  };
  if (misses) {
    QuickAndSlow.reach(refutable);
  };
  let agrees = (~allow_demand=false, src) =>
    Bool.equal(inexhaustive(~allow_demand, prefix ++ src), misses)
    || QCheck.Test.fail_reportf(
         "expected missing=%b on %s%s",
         misses,
         prefix,
         src,
       );
  agrees(Printf.sprintf("fun (x : %s) -> case x | %s => 0 end", ty, pat))
  && agrees(
       Printf.sprintf("fun (x : %s) -> let (%s : %s) = x in 0", ty, pat, ty),
     )
  && agrees(Printf.sprintf("fun (%s : %s) -> 0", pat, ty))
  && agrees(
       ~allow_demand,
       Printf.sprintf("fun (x : %s) -> let %s = x in 0", ty, pat),
     );
};

/* An ill-fitting or incomplete first arm cannot by itself hide the next arm. */
let ill_fitting_arm_never_silences_a_later_arm = src => {
  let (map, _) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
  let (_, rules) = the_case(map);
  switch (rules) {
  | [(first, _), (last, _)] =>
    let first = pat_info(map, first);
    let last = pat_info(map, last);
    C.may_miss(Info.pat_constraint(first))
    && !List.mem(last.marks, Mark.Redundant, ~equal=(==));
  /* A missing arm invalidates the test. */
  | _ => false
  };
};

let arb_ill_fitting_case = {
  let gen = rs => {
    let b = Bool.to_string(QCheck.Gen.bool(rs));
    let n = Int.to_string(QCheck.Gen.int_range(1, 3, rs));
    let arms = (~prefix="", scrut, bad, later) =>
      prefix
      ++ "case "
      ++ scrut
      ++ " "
      ++ Test_Statics_Prelude.numbered_arms([bad, later])
      ++ " end";
    QCheck.Gen.oneof_list(
      [
        arms("(" ++ b ++ " : Bool)", n, b),
        arms("(" ++ b ++ ", false)", "(x, x)", "_"),
        /* Neither head resolves. The first cannot cover the second. */
        arms("(" ++ n ++ " : ?)", "NoSuch(x)", "NoSuch(y)"),
        arms("(?=" ++ b ++ ", b=false)", "(a=x, b=y)", "_"),
        arms("(a=" ++ b ++ ", b=false)", "(?=x, b=y)", "_"),
        arms(
          ~prefix="type T = + A + B(Bool) in ",
          "(A : T)",
          QCheck.Gen.bool(rs) ? "B(?)" : "B(" ++ n ++ ")",
          "B(" ++ b ++ ")",
        ),
      ],
      rs,
    );
  };
  QCheck.make(~print=Fn.id, gen);
};

let remainder = aim("wildcard after all known tags");
let omitted = aim("missing known value");

/* A sum hole adds a way to reach a wildcard, never a missing example.
   Its known tags and payloads still have to be covered. */
let open_sum_never_makes_wildcard_redundant = ((src, ty, known, wildcard)) => {
  let arms = wildcard ? known @ [C.Truth] : known;
  let verdict = inspect(src, arms);
  let missing =
    List.filter(values(ty), ~f=v => !covered(~holes=true, arms, v));
  if (!List.is_empty(missing)) {
    QuickAndSlow.reach(omitted);
  };
  if (wildcard && List.for_all(values(ty), ~f=covered(~holes=true, known))) {
    QuickAndSlow.reach(remainder);
  };
  (
    !wildcard
    || !List.mem(verdict.redundant, List.length(known), ~equal=Int.equal)
  )
  && (
    switch (verdict.missing) {
    | None => List.is_empty(missing)
    | Some(p) =>
      has_shape_of(ty, p)
      && List.exists(missing, ~f=matches(~holes=false, of_example(p)))
    }
  );
};

let arb_open_sum_case = {
  let gen = rs => {
    open QCheck.Gen;
    let (declaration, ty) =
      oneof_list(
        [
          ("+ ?", void),
          ("+ A + ?", Sum([("A", None)])),
          ("+ A + B(Bool) + ?", finite_sum),
        ],
        rs,
      );
    let known =
      ty == void
        ? []
        : list_size(int_range(1, 4), gen_own_pat(~patterns=`Clean, ty), rs);
    let wildcard = List.is_empty(known) || bool(rs);
    let last = wildcard ? [oneof_list(["_", "y"], rs)] : [];
    let rules =
      Test_Statics_Prelude.numbered_arms(
        List.map(known, ~f=pattern_source(rs, ty)) @ last,
      );
    let src =
      Printf.sprintf(
        "type T = %s in fun (x : T) -> case x %s end",
        declaration,
        rules,
      );
    (src, ty, known, wildcard);
  };
  QCheck.make(~print=((src, _, _, _)) => src, gen);
};

/* A mismatching argument must keep the failed cast on the bound value,
   with the original atom and the demanded type. */
let bound_variables_keep_their_cast_under_unknown = ((src, atom, target)) => {
  let (map, elab) = checked_program(src);
  let result = Test_Evaluator_Prelude.evaluate(elab);
  Id.Map.is_empty(Test_Statics_Prelude.collect_errors(map))
  && (
    switch (Exp.strip_wrappers(result).term) {
    | Asc({ term: Atom(value), _ }, ty) =>
      Atom.equal(value, atom)
      && Typ.written_term(Typ.head(Ctx.empty, ty)) == Atom(target)
    /* A stuck case, a different value and a bare atom all lose this evidence. */
    | _ => QCheck.Test.fail_report(Exp.show(result))
    }
  );
};

let arb_unknown_cast_case = {
  let gen = rs => {
    let n = QCheck.Gen.int_range(0, 9, rs);
    let b = QCheck.Gen.bool(rs);
    let i = Int.to_string(n);
    let t = Bool.to_string(b);
    let as_bool = src => (
      src,
      Atom.Int(Bigint.of_int(n)),
      Atom.Bool: Atom.cls,
    );
    let as_int = src => (src, Atom.Bool(b), Atom.Int: Atom.cls);
    QCheck.Gen.oneof_list(
      [
        as_bool(
          "type S = + B(Int) in let v : ? = (B("
          ++ i
          ++ ") : S) in type T = + B(Bool) in case v | B(x) => x | _ => false end",
        ),
        as_int(
          "let v : ? = ["
          ++ t
          ++ ", "
          ++ i
          ++ "] in case v | [x, "
          ++ i
          ++ "] => x | _ => 0 end",
        ),
        as_int(
          "let v : ? = ["
          ++ i
          ++ ", "
          ++ t
          ++ "] in case v | "
          ++ i
          ++ " :: (x :: _) => x | _ => 0 end",
        ),
        as_bool("let f : Bool -> Bool = fun x -> x in (f : ?)(" ++ i ++ ")"),
        as_bool(
          "let f : (Bool, Int) -> Bool = fun (x, y) -> x in (f : ?)(("
          ++ i
          ++ ", 2))",
        ),
      ],
      rs,
    );
  };
  QCheck.make(~print=((src, _, _)) => src, gen);
};

/* A wildcard in a second column leaves the same literals missing. */
let literal_examples = (ty, arms) => {
  let pair: ty = Tuple([(NoLabel, ty), (NoLabel, Bool)]);
  let rows = List.map(arms, ~f=a => C.Tuple([a, Truth]));
  switch (
    check((ty, arms)).exhaustiveness,
    check((pair, rows)).exhaustiveness,
  ) {
  | (
      Inexhaustive(Pat(p)),
      Inexhaustive(Pat({ term: Tuple([first, _]), _ })),
    ) => [
      p,
      TupleEntry.value(first),
    ]
  /* The generated literals leave a gap in both matches. The second
     example must expose the first field for the same freshness check. */
  | _ => failwith("expected a literal and a pair")
  };
};

/* Nonempty literal arms leave a fresh literal of their own type. */
let literal_arms_leave_a_fresh_literal = ((ty, arms)) =>
  /* Only the shrinker can remove the last literal. */
  List.is_empty(arms)
  || List.for_all(literal_examples(ty, arms), ~f=(p: Pat.t) =>
       switch (p.term) {
       | Atom(_) =>
         has_shape_of(ty, p) && !covered(~holes=true, arms, of_example(p))
       /* A wildcard can witness a gap without naming a fresh literal. */
       | _ => false
       }
     );

/* A case on a value of type `?` is the same case on one of the type that its
   patterns say. That type is found here from the patterns at one place at a time,
   all arms at once. Statics finds the type of each arm, and what they have in
   common. */
module Said = {
  type sum = {
    /* as it is written where nothing says more of it */
    name: string,
    constructors: list((string, option(holds))),
  }
  and holds =
    | Known
    /* `?`, or the parameter of the sum */
    | Open
    /* a pair of `?` and the sum itself */
    | Open_and_itself;

  type pat =
    /* `_` or `?`, which say nothing */
    | Silent(string)
    /* of the type first named: `1`, `true` or `(_ : Bool)` */
    | Leaf(string, string)
    | Nil
    | Cons(pat, pat)
    | Tuple(list((option(string), pat)))
    | Ctr(string, string, option(pat));

  /* `A` is of the last of the two sums that have one, and must be ascribed to
     be of the other. */
  let sums = [
    {
      name: "S",
      constructors: [("A", None), ("B", Some(Known))],
    },
    {
      name: "U",
      constructors: [("A", None), ("E", None), ("F", Some(Known))],
    },
    {
      name: "P(?)",
      constructors: [("N", None), ("J", Some(Open))],
    },
    {
      name: "Box",
      constructors: [("K", Some(Open)), ("M", None)],
    },
    {
      name: "G",
      constructors: [("Y", None), ("W", Some(Open_and_itself))],
    },
  ];
  let prefix = "type S = +A +B(Bool) in type U = +A +E +F(Int) in type P(a) = +N +J(a) in type Box = +K(?) +M in type G = +Y +W(?, G) in ";
  let sum_named = name =>
    List.find_exn(sums, ~f=sum => String.equal(sum.name, name));

  let commas = String.concat(~sep=", ", _);
  let entry = (eq, print, (label, x)) =>
    Option.value_map(label, ~default="", ~f=l => l ++ eq) ++ print(x);
  let rec print = (p: pat): string =>
    switch (p) {
    | Silent(text)
    | Leaf(_, text) => text
    | Nil => "[]"
    | Cons(hd, tl) => "(" ++ print(hd) ++ " :: " ++ print(tl) ++ ")"
    | Tuple(ps) => "(" ++ commas(List.map(ps, ~f=entry("=", print))) ++ ")"
    | Ctr("S", "A", _) => "(A : S)"
    | Ctr(_, c, None) => c
    | Ctr(_, c, Some(p)) => c ++ "(" ++ print(p) ++ ")"
    };

  type form =
    | Of_leaf(string)
    | Of_list
    | Of_tuple(list(option(string)))
    | Of_sum(string);
  let form = (p: pat): option(form) =>
    switch (p) {
    | Silent(_) => None
    | Leaf(typ, _) => Some(Of_leaf(typ))
    | Nil
    | Cons(_) => Some(Of_list)
    | Tuple(ps) =>
      Some(
        Of_tuple(List.sort(List.map(ps, ~f=fst), ~compare=Poly.compare)),
      )
    | Ctr(sum, _, _) => Some(Of_sum(sum))
    };

  let rec elements = (p: pat): list(pat) =>
    switch (p) {
    | Cons(hd, tl) => [hd, ...elements(tl)]
    | Silent(_)
    | Leaf(_)
    | Nil
    | Tuple(_)
    | Ctr(_) => []
    };
  let fields = (p: pat) =>
    switch (p) {
    | Tuple(ps) => Some(ps)
    | Silent(_)
    | Leaf(_)
    | Nil
    | Cons(_)
    | Ctr(_) => None
    };
  let argument_of = (c, p: pat) =>
    switch (p) {
    | Ctr(_, d, arg) when String.equal(c, d) => arg
    | Ctr(_)
    | Silent(_)
    | Leaf(_)
    | Nil
    | Cons(_)
    | Tuple(_) => None
    };

  type typ =
    | Unsaid
    | Only(string)
    | List_of(typ)
    | Tuple_of(list((option(string), typ)))
    /* written out where a payload that is not known is told */
    | Sum_of(string, option(list((string, option(typ)))));
  let rec print_typ = (t: typ): string =>
    switch (t) {
    | Unsaid => "?"
    | Only(name)
    | Sum_of(name, None) => name
    | List_of(t) => "[" ++ print_typ(t) ++ "]"
    | Tuple_of(ts) =>
      "(" ++ commas(List.map(ts, ~f=entry("=", print_typ))) ++ ")"
    | Sum_of(_, Some(variants)) =>
      let variant = ((c, holds)) =>
        "+"
        ++ c
        ++ Option.value_map(holds, ~default="", ~f=t =>
             "(" ++ print_typ(t) ++ ")"
           );
      "(" ++ String.concat(~sep=" ", List.map(variants, ~f=variant)) ++ ")";
    };

  /* What the patterns at one place say of it. Where they contradict each other,
     `?`, or with [~first_wins] what the first of them says. */
  let rec said =
          (~first_wins=false, ~contradiction=ignore, ps: list(pat)): typ => {
    let said = said(~first_wins, ~contradiction);
    switch (
      List.filter_map(ps, ~f=form)
      |> List.stable_dedup(~compare=Poly.compare)
    ) {
    | [] => Unsaid
    | [first, _, ..._] =>
      contradiction();
      first_wins
        ? said(List.filter(ps, ~f=p => form(p) == Some(first))) : Unsaid;
    | [Of_leaf(typ)] => Only(typ)
    | [Of_list] => List_of(said(List.concat_map(ps, ~f=elements)))
    | [Of_tuple(_)] =>
      let rows = List.filter_map(ps, ~f=fields);
      let field = (i, (label, _)) => {
        let at = row =>
          switch (label) {
          | None => snd(List.nth_exn(row, i))
          | Some(_) => List.Assoc.find_exn(row, label, ~equal=Poly.equal)
          };
        (label, said(List.map(rows, ~f=at)));
      };
      Tuple_of(List.mapi(List.hd_exn(rows), ~f=field));
    | [Of_sum(name)] =>
      let arguments = c => List.filter_map(ps, ~f=argument_of(c));
      let { constructors, _ } = sum_named(name);
      let told =
        List.exists(constructors, ~f=((c, holds)) =>
          switch (holds) {
          | None
          | Some(Known) => false
          | Some(Open | Open_and_itself) =>
            List.exists(arguments(c), ~f=p => Option.is_some(form(p)))
          }
        );
      let holds = (c, holds) =>
        switch (holds, said(arguments(c))) {
        | (Known, _) => failwith("no sum has both kinds of payload")
        | (Open, t) => t
        | (Open_and_itself, Tuple_of([first, (None, Unsaid)])) =>
          Tuple_of([first, (None, Sum_of(name, None))])
        | (Open_and_itself, Unsaid) =>
          Tuple_of([(None, Unsaid), (None, Sum_of(name, None))])
        | (Open_and_itself, t) => t
        };
      let variant = ((c, h)) => (c, Option.map(h, ~f=holds(c)));
      Sum_of(name, told ? Some(List.map(constructors, ~f=variant)) : None);
    };
  };

  /* Whether [p] can be a pattern of that type */
  let rec fits = (t: typ, p: pat): bool =>
    switch (p, t) {
    | (Silent(_), _)
    | (_, Unsaid)
    | (Nil, List_of(_)) => true
    | (Leaf(typ, _), Only(name)) => String.equal(typ, name)
    | (Cons(hd, tl), List_of(elem)) => fits(elem, hd) && fits(t, tl)
    | (Tuple(ps), Tuple_of(ts)) =>
      form(p) == form(Tuple(List.map(ts, ~f=((l, _)) => (l, Nil))))
      && List.for_alli(ts, ~f=(i, (label, t)) =>
           fits(
             t,
             Option.is_none(label)
               ? snd(List.nth_exn(ps, i))
               : List.Assoc.find_exn(ps, label, ~equal=Poly.equal),
           )
         )
    | (Ctr(sum, c, arg), Sum_of(name, variants)) =>
      String.equal(sum, name)
      && (
        switch (
          arg,
          Option.map(
            variants,
            ~f=List.Assoc.find_exn(_, c, ~equal=String.equal),
          ),
        ) {
        | (Some(p), Some(Some(t))) => fits(t, p)
        /* nothing is told of the payload */
        | (None, _)
        | (_, None | Some(None)) => true
        }
      )
    | (Leaf(_) | Nil | Cons(_) | Tuple(_) | Ctr(_), _) => false
    };

  /* Whether [p] matches some value that the example [e] stands for, or without
     [~some] all of them */
  let rec can_match = (~some=true, p: pat, e: Pat.t): bool => {
    let can_match = can_match(~some);
    switch (p, e.term) {
    | (_, Wild) when some => true
    | (Silent(_), _)
    | (Leaf("Bool", "(_ : Bool)"), Atom(Bool(_)))
    | (Nil, ListLit([])) => true
    | (Leaf(_, text), Atom(Int(n))) =>
      String.equal(text, Bigint.to_string(n))
    | (Leaf(_, text), Atom(Bool(b))) =>
      String.equal(text, Bool.to_string(b))
    | (Cons(hd, tl), Cons(hd', tl')) =>
      can_match(hd, hd') && can_match(tl, tl')
    | (Tuple(ps), Tuple(es)) =>
      List.length(ps) == List.length(es)
      && List.for_alli(ps, ~f=(i, (label, p)) =>
           (
             Option.is_none(label)
               ? List.nth(es, i)
               : List.find(es, ~f=e =>
                   TupleEntry.known_label_name(e) == label
                 )
           )
           |> Option.exists(~f=e => can_match(p, TupleEntry.value(e)))
         )
    | (Ctr(_, c, None), Constructor(d, _)) => String.equal(c, d)
    | (Ctr(_, c, Some(p)), Ap({ term: Constructor(d, _), _ }, e)) =>
      String.equal(c, d) && can_match(p, e)
    /* An example of any other form is of other values. */
    | (Leaf(_) | Nil | Cons(_) | Tuple(_) | Ctr(_), _) => false
    };
  };

  /* Whether the example is of the type, with `_` where nothing is said of it */
  let rec is_of = (t: typ, e: Pat.t): bool => {
    let has = (name, c) =>
      List.Assoc.mem(sum_named(name).constructors, c, ~equal=String.equal);
    switch (t, e.term) {
    | (_, Wild)
    | (Only("Int"), Atom(Int(_)))
    | (Only("Bool"), Atom(Bool(_)))
    | (List_of(_), ListLit([])) => true
    | (List_of(elem), Cons(hd, tl)) => is_of(elem, hd) && is_of(t, tl)
    | (Tuple_of(ts), Tuple(es)) =>
      List.length(ts) == List.length(es)
      && List.for_alli(ts, ~f=(i, (label, t)) =>
           (
             Option.is_none(label)
               ? List.nth(es, i)
               : List.find(es, ~f=e =>
                   TupleEntry.known_label_name(e) == label
                 )
           )
           |> Option.exists(~f=e => is_of(t, TupleEntry.value(e)))
         )
    | (Sum_of(name, _), Constructor(c, _)) => has(name, c)
    | (Sum_of(name, variants), Ap({ term: Constructor(c, _), _ }, e)) =>
      has(name, c)
      && Option.bind(
           variants,
           ~f=List.Assoc.find(_, c, ~equal=String.equal),
         )
      |> Option.join
      |> Option.for_all(~f=is_of(_, e))
    /* An example of any other form is of another type, or says too much. */
    | (Unsaid | Only(_) | List_of(_) | Tuple_of(_) | Sum_of(_), _) => false
    };
  };

  /* Mostly of one form at each place, so that the arms agree. [shape] is what
     they are drawn at. */
  type shape =
    | At_int
    | At_bool
    | At_list(shape)
    | At_tuple(list((option(string), shape)))
    | At_sum(sum, shape);
  let rec gen_shape = (depth, rs): shape => {
    open QCheck.Gen;
    let sub = () => gen_shape(depth - 1, rs);
    let leaf = rs =>
      oneof_weighted([(1, return(At_int)), (3, return(At_bool))], rs);
    if (depth == 0) {
      leaf(rs);
    } else {
      switch (int_bound(9, rs)) {
      | 0 => leaf(rs)
      | 1
      | 2 => At_list(sub())
      | 3
      | 4 => At_tuple([(None, sub()), (None, sub())])
      /* of another size, as a label can be what the other tuple lacks */
      | 5 =>
        At_tuple([
          (Some("l"), sub()),
          (Some("m"), sub()),
          (Some("r"), sub()),
        ])
      | _ => At_sum(oneof_list(sums, rs), sub())
      };
    };
  };
  /* At another shape one time in [stray], for contradictions, but not where the
     type is known. */
  let rec gen_at = (~stray, ~is_known=false, shape, rs): pat => {
    open QCheck.Gen;
    let at = (shape, rs) => gen_at(~stray, shape, rs);
    switch (int_bound(19, rs)) {
    | 0
    | 1
    | 2 => Silent("_")
    | 3 => Silent("?")
    | _ when !is_known && stray > 0 && int_bound(stray, rs) == 0 =>
      gen_at(~stray=0, gen_shape(1, rs), rs)
    | _ =>
      switch (shape) {
      | At_int => Leaf("Int", oneof_list(["0", "1"], rs))
      | At_bool =>
        Leaf("Bool", oneof_list(["true", "false", "(_ : Bool)"], rs))
      | At_list(elem) =>
        switch (int_bound(4, rs)) {
        | 0
        | 1 => Nil
        | 2 => Cons(at(elem, rs), Nil)
        | 3 => Cons(at(elem, rs), Silent("_"))
        | _ => Cons(at(elem, rs), Cons(at(elem, rs), Silent("_")))
        }
      | At_tuple(entries) =>
        let ps = List.map(entries, ~f=((l, shape)) => (l, at(shape, rs)));
        let labeled =
          List.exists(entries, ~f=((l, _)) => Option.is_some(l));
        Tuple(labeled && int_bound(2, rs) == 0 ? List.rev(ps) : ps);
      | At_sum({ name, constructors }, inner) =>
        let (c, holds) = oneof_list(constructors, rs);
        let argument =
          switch (holds) {
          | None => None
          | Some(Known) =>
            Some(
              gen_at(
                ~stray,
                ~is_known=true,
                String.equal(name, "S") ? At_bool : At_int,
                rs,
              ),
            )
          | Some(Open) => Some(at(inner, rs))
          | Some(Open_and_itself) =>
            let rest =
              switch (int_bound(3, rs)) {
              | 0
              | 1 => Silent("_")
              | 2 => Ctr("G", "Y", None)
              | _ => gen_at(~stray, ~is_known=true, shape, rs)
              };
            Some(Tuple([(None, at(inner, rs)), (None, rest)]));
          };
        Ctr(name, c, argument);
      }
    };
  };

  let gen = (~stray, rs) => {
    let shape = gen_shape(2, rs);
    QCheck.Gen.(list_size(int_range(1, 5), gen_at(~stray, shape), rs));
  };

  /* Arms that leave nothing out at either of two types, so that only values
     of neither are missed. The draws above seldom make such a case. */
  let gen_complete_at_two = rs => {
    open QCheck.Gen;
    let any = Silent("_");
    let whole = [
      [Leaf("Bool", "(_ : Bool)")],
      [Nil, Cons(any, any)],
      [Tuple([(None, any), (None, any)])],
      [Ctr("Box", "K", Some(any)), Ctr("Box", "M", None)],
    ];
    let types = List.take(shuffle_list(whole, rs), 2);
    shuffle_list(List.concat(types), rs);
  };

  /* The missing case, whatever other marks there are */
  let missing_case = src => {
    let (map, _) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
    List.find_map(fst(the_case(map)).marks, ~f=mark =>
      switch (mark) {
      | InexhaustiveMatch(_, example) => Some(example)
      /* The arms are of one type, so there is no other mark on it. */
      | mark => failwith(Mark.show(mark))
      }
    );
  };

  let case = (annotation, ps) =>
    prefix
    ++ "fun (x : "
    ++ annotation
    ++ ") -> case x "
    ++ Test_Statics_Prelude.numbered_arms(ps)
    ++ " end";
  let on_unknown = ps => case("?", List.map(ps, ~f=print));

  let contradicts = ps => {
    let found = ref(false);
    ignore(said(~contradiction=() => found := true, ps));
    found^;
  };
  /* An arm that contradicts itself, `[1, true]`, is marked for that. */
  let is_marked = List.exists(_, ~f=p => contradicts([p]));

  let contradictory = QuickAndSlow.aim(~minimum=100, "with a contradiction");
  let agreeing = QuickAndSlow.aim(~minimum=300, "all of one type");
  let incomplete = QuickAndSlow.aim(~minimum=300, "with a missing case");
  let complete = QuickAndSlow.aim(~minimum=100, "complete");

  let conflicting =
    QuickAndSlow.aim(~maximum=80, "contradiction within an arm");
  let no_conflict = QuickAndSlow.aim("arms agree");
  let no_example = QuickAndSlow.aim("no missing case");

  let law =
    QuickAndSlow.law(
      ~quick=6,
      ~parts=8,
      ~count=1200,
      ~aims=[contradictory, agreeing, incomplete, complete, conflicting],
      "a_case_on_unknown_misses_what_it_does_at_what_its_patterns_say",
      QCheck.make(
        ~print=
          ps =>
            on_unknown(ps)
            ++ "\n"
            ++ case(print_typ(said(ps)), List.map(ps, ~f=print)),
        ~shrink=QCheck.Shrink.list,
        gen(~stray=12),
      ),
      ps =>
      if (is_marked(ps)) {
        /* A single ill-typed arm cannot supply a type for comparison. */
        QuickAndSlow.reach(conflicting);
        true;
      } else {
        let typ = print_typ(said(ps));
        let missing = missing_case(on_unknown(ps));
        let missing_at_typ =
          missing_case(case(typ, List.map(ps, ~f=print)));
        QuickAndSlow.reach(contradicts(ps) ? contradictory : agreeing);
        QuickAndSlow.reach(Option.is_none(missing) ? complete : incomplete);
        let show = Option.value_map(~default="complete", ~f=Any.show);
        Option.equal(Any.fast_equal, missing, missing_at_typ)
        || QCheck.Test.fail_reportf(
             "at ?: %s\nat %s: %s",
             show(missing),
             typ,
             show(missing_at_typ),
           );
      }
    );

  let first = QuickAndSlow.aim(~minimum=100, "of what the first arm says");
  let later = QuickAndSlow.aim(~minimum=10, "of what a later arm says");
  let none = QuickAndSlow.aim(~minimum=5, "of no arm's type");

  let is_matched_by_none = (~some=true, ps, shown) =>
    switch (List.find(ps, ~f=can_match(~some, _, shown))) {
    | None => true
    | Some(arm) =>
      QCheck.Test.fail_reportf("%s matches %s", print(arm), Pat.show(shown))
    };

  /* Where arms contradict each other, the example of a missing case is of what the
     first of them says, or the second if that is complete, and so on. No arm
     matches it, whatever stands for a `_` in it. An arm that does not fit there is
     ascribed what they all say, so that it matches nothing there. If all are
     complete, `_` stands for what is of none of the types. */
  let example_law =
    QuickAndSlow.law(
      ~quick=8,
      ~parts=8,
      ~count=1200,
      ~aims=[first, later, none, conflicting, no_conflict, no_example],
      "an_example_beside_a_contradiction_is_matched_by_no_arm",
      QCheck.make(
        ~print=on_unknown,
        ~shrink=QCheck.Shrink.list,
        QCheck.Gen.oneof_weighted([
          (19, gen(~stray=4)),
          (1, gen_complete_at_two),
        ]),
      ),
      ps =>
      switch (missing_case(on_unknown(ps))) {
      /* Only contradictions between valid arms with a missing example
         give the choice of witness this law checks. */
      | _ when is_marked(ps) =>
        QuickAndSlow.reach(conflicting);
        true;
      | _ when !contradicts(ps) =>
        QuickAndSlow.reach(no_conflict);
        true;
      | None =>
        QuickAndSlow.reach(no_example);
        true;
      | Some(Pat(shown)) =>
        let is_missed_at = arm => {
          /* the labels in the order that this arm writes them in, in both */
          let typ = said(~first_wins=true, [arm, ...ps]);
          let all = said([arm, ...ps]);
          let ascribed = p =>
            "(" ++ print(p) ++ " : " ++ print_typ(all) ++ ")";
          let arms =
            List.map(ps, ~f=p => fits(typ, p) ? print(p) : ascribed(p));
          typ != all
          && Option.is_some(missing_case(case(print_typ(typ), arms)))
            ? Some(typ) : None;
        };
        let typ =
          switch (
            List.find_mapi(ps, ~f=(i, arm) =>
              Option.map(is_missed_at(arm), ~f=typ => (i, typ))
            )
          ) {
          | Some((i, typ)) =>
            QuickAndSlow.reach(i == 0 ? first : later);
            Some(typ);
          | None =>
            QuickAndSlow.reach(none);
            None;
          };
        is_matched_by_none(~some=Option.is_some(typ), ps, shown)
        && (
          is_of(Option.value(typ, ~default=said(ps)), shown)
          || QCheck.Test.fail_reportf(
               "%s is not of %s",
               Pat.show(shown),
               Option.value_map(typ, ~default="no arm's type", ~f=print_typ),
             )
        );
      /* Only a pattern is an example of a case. */
      | Some(_) => false
      }
    );
};

/* In unannotated lets, the inferred pattern type is used to check x
   before the pattern gets x's labels or constructors. Only a coverage
   error is expected on each of these refutable patterns. */
let unexpected_demand = src =>
  Test_Evaluator_Prelude.known_fault(
    src,
    () => {
      let (map, _) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
      let x =
        Test_Statics_Prelude.info_where(
          map,
          fun
          | Var("x") => true
          /* Only the definition reads x. */
          | _ => false,
        );
      switch (x.marks) {
      | [ExpectationMismatch(_)] => false
      | [] => true
      /* A different error needs its own explanation. */
      | marks =>
        Alcotest.fail(Test_Statics_Prelude.show_issue(Marks(marks)))
      };
    },
  );

/* A nonempty [Void] would need a first element. The matrix can stop
   without examining that column, both for a witness and for redundancy. */
let known_faults =
  Test_Evaluator_Prelude.[
    known_fault("[] should exhaust [Void]", () => {
      let src = "fun x : [Void] -> case x | [] => 0 end";
      let v = inspect(src, [C.nil]);
      switch (v.missing) {
      | None => true
      | Some(p) =>
        Alcotest.(check(bool))(
          src,
          true,
          of_example(p) == C.cons(Truth, Truth),
        );
        false;
      };
    }),
    known_fault("after [] at [Void] the wildcard should be redundant", () => {
      let src = "fun x : [Void] -> case x | [] => 0 | _ => 1 end";
      let v = inspect(src, [C.nil, Truth]);
      Alcotest.(check(bool))(src, true, Option.is_none(v.missing));
      switch (v.redundant) {
      | [] => false
      | [1] => true
      /* The empty list itself is reachable. */
      | _ => Alcotest.fail(src)
      };
    }),
    /* (Int, ?) rejects a label that the corresponding case accepts. */
    unexpected_demand("fun x : (a=Int, Int) -> let (0, _) = x in 0"),
    /* B resolves to Html.B even though x supplies B(Bool). */
    unexpected_demand("fun x : (+ A + B(Bool)) -> let B(true) = x in 0"),
    known_fault("#3893 the head of x :: [1] should have type Int", () => {
      let src = "fun (x :: [1]) -> x";
      let (map, _) = checked_program(src);
      let x =
        Test_Statics_Prelude.info_where(
          map,
          fun
          | Var("x") => true
          /* Only the body reads x. */
          | _ => false,
        );
      switch (Typ.written_term(Typ.head(x.ctx, x.syn_ty))) {
      | Unknown(_) => false
      | Atom(Int) => true
      /* There is only one element type supplied. */
      | _ => Alcotest.fail(src)
      };
    }),
  ];

let tests = (
  "Pattern Coverage Laws",
  List.concat([
    program_law,
    evaluator_law,
    Said.law,
    Said.example_law,
    QuickAndSlow.law(
      ~quick=60,
      ~count=1200,
      ~aims=[complete],
      "only_an_arm_for_every_value_covers_an_unknown",
      unknown_matches,
      every_value_has_a_possible_arm,
    ),
    QuickAndSlow.law(
      ~quick=60,
      ~count=1200,
      ~aims=[redundant, covered_arm],
      "redundancy_at_unknown_needs_a_sure_earlier_match",
      unknown_matches,
      m =>
      redundant_arms_are_surely_covered(m)
      && surely_covered_arms_are_redundant(m)
    ),
    QuickAndSlow.law(
      ~quick=60,
      ~count=1200,
      ~aims=[examples],
      "an_example_at_unknown_can_miss_all_arms",
      unknown_matches,
      example_can_miss_all_arms,
    ),
    QuickAndSlow.law(
      ~quick=60,
      ~count=1200,
      ~aims=[examples],
      "every_value_of_a_concrete_example_misses_all_arms at unknown",
      unknown_matches,
      every_value_of_a_concrete_example_misses_all_arms,
    ),
    [matrix_work],
    QuickAndSlow.law(
      ~quick=12,
      ~count=200,
      ~aims=[hidden, refutable, inferred_conflict],
      "let_and_fun_match_single_arm_case",
      arb_single_pat,
      let_and_fun_match_single_arm_case,
    ),
    QuickAndSlow.law(
      ~quick=30,
      ~count=100,
      "ill_fitting_arm_never_silences_a_later_arm",
      arb_ill_fitting_case,
      ill_fitting_arm_never_silences_a_later_arm,
    ),
    QuickAndSlow.law(
      ~quick=25,
      ~count=100,
      ~aims=[remainder, omitted],
      "open_sum_never_makes_wildcard_redundant",
      arb_open_sum_case,
      open_sum_never_makes_wildcard_redundant,
    ),
    QuickAndSlow.law(
      ~quick=10,
      ~count=50,
      "bound_variables_keep_their_cast_under_unknown",
      arb_unknown_cast_case,
      bound_variables_keep_their_cast_under_unknown,
    ),
    QuickAndSlow.law(
      ~quick=50,
      ~count=500,
      "literal_arms_leave_a_fresh_literal",
      arb_match(QCheck.Gen.oneof_list([Int, SInt, Nat, Float, String]), ty =>
        gen_own_pat(ty)
      ),
      literal_arms_leave_a_fresh_literal,
    ),
    QuickAndSlow.law(
      ~quick=60,
      ~count=1000,
      "agrees_with_listing_values",
      matches_from(
        gen_match(~max_arms=8, finite_type(2), ty =>
          gen_pat(~patterns=`WithHoles, ty)
        ),
      ),
      agrees_with_listing_values,
    ),
    law(
      [complete],
      "every_value_has_a_possible_arm",
      every_value_has_a_possible_arm,
    ),
    law(
      [examples, empty_example],
      "example_can_miss_all_arms",
      example_can_miss_all_arms,
    ),
    law(
      ~quick=10,
      [examples, empty_example],
      "every_value_of_a_concrete_example_misses_all_arms",
      every_value_of_a_concrete_example_misses_all_arms,
    ),
    law(
      [shapes],
      "example_has_the_right_shape_and_labels",
      example_has_the_right_shape_and_labels,
    ),
    law(
      [redundant],
      "redundant_arms_are_surely_covered",
      redundant_arms_are_surely_covered,
    ),
    law(
      [covered_arm, empty_arm],
      "surely_covered_arms_are_redundant",
      surely_covered_arms_are_redundant,
    ),
    law(
      [repeated],
      "repeated_hole_free_arms_are_redundant",
      repeated_hole_free_arms_are_redundant,
    ),
    known_faults,
  ]),
);

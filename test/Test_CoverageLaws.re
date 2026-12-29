open Language;
open Poly;

/* Spelling a type differently preserves coverage. On the listed values
   exhaustive and inexhaustive matches alike take the first matching arm,
   missing-case witnesses fail to match when evaluated, and exactly the
   redundant arms go untaken. Whole programs cover Bool, Int, Float, String,
   finite sums, chains, pairs (positional and labeled, including reordered
   and parenthesized patterns), and lists (both Cons and ListLit). Direct
   checks also use holes, empty matches, unit, singleton tuples, Void, and
   patterns of other types. Empty parts can make an arm or witness
   uninhabited (as in a field of type Void), so only uninhabited witnesses
   or uninhabited types are excused there. */

module C = Coverage.Constraint;

[@deriving show({ with_path: false })]
type ty =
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

let rec has_void = (ty: ty): bool =>
  switch (ty) {
  | Bool
  | Int
  | SInt
  | Nat
  | Float
  | String => false
  | Sum([]) => true
  | Sum(variants) =>
    List.exists(variants, ~f=((_, arg)) => Option.exists(arg, ~f=has_void))
  | Chain(ty)
  | List(ty) => has_void(ty)
  | Tuple(entries) => List.exists(entries, ~f=((_, ty)) => has_void(ty))
  };

/* Whether [ty] has at least one value. A Void inside a list or beside an
   inhabited sum variant does not make the outer type empty. */
let rec is_inhabited = (ty: ty): bool =>
  switch (ty) {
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
    Tuple(List.map(ps, ~f=p => of_example(TupleEntry.value(p))))
  | Cons(hd, tl) => C.cons(of_example(hd), of_example(tl))
  | ListLit(ps) =>
    List.fold_right(ps, ~init=C.nil, ~f=(p, tl) =>
      C.cons(of_example(p), tl)
    )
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

let rec gen_pat = (~clean=false, ty: ty): QCheck.Gen.t(C.t) =>
  QCheck.Gen.(
    clean
      ? oneof_weighted([
          (2, return(C.Truth)),
          (6, gen_own_pat(~clean, ty)),
        ])
      : oneof_weighted([
          (1, return(C.Truth)),
          (1, gen_hole),
          (1, oneof_list(small_types) >>= (ty => gen_own_pat(ty))),
          (7, gen_own_pat(ty)),
        ])
  )
/* A pattern with a constructor of [ty], if it has any */
and gen_own_pat = (~clean=false, ty: ty): QCheck.Gen.t(C.t) => {
  open QCheck.Gen;
  let gen_pat = ty => gen_pat(~clean, ty);
  let gen_hole = clean ? return(C.Truth) : gen_hole;
  let tuple = tys =>
    map(ps => C.Tuple(ps), flatten_list(List.map(tys, ~f=gen_pat)));
  switch (ty) {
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

let arb_match = (~allow_empty=false, gen_type, gen_pat) =>
  QCheck.make(
    ~print=
      ((ty, arms)) =>
        show_ty(ty)
        ++ "\n"
        ++ String.concat(~sep="\n", List.map(arms, ~f=C.show)),
    ~shrink=
      ((ty, arms)) =>
        QCheck.Iter.map(arms => (ty, arms), QCheck.Shrink.list(arms)),
    QCheck.Gen.(
      gen_type
      >>= (
        ty => {
          let size =
            allow_empty
              ? oneof_weighted([(1, return(0)), (15, int_range(1, 5))])
              : int_range(1, 6);
          map(arms => (ty, arms), list_size(size, gen_pat(ty)));
        }
      )
    ),
  );

let check = ((ty, arms)) => Coverage.check(arms, to_typ(ty));

let covered = (~holes, arms: list(C.t), v: C.t): bool =>
  List.exists(arms, ~f=matches(~holes, _, v));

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
              Bool | Int | SInt | Nat | Float | String | Sum(_) | List(_) |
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

/* Every value of a complete match has a possible arm. */
let every_value_has_a_possible_arm = (~on_exhaustive=ignore, (ty, arms)) =>
  switch (check((ty, arms)).exhaustiveness) {
  | Exhaustive =>
    on_exhaustive();
    List.for_all(values(ty), ~f=covered(~holes=true, arms));
  | Inexhaustive(_) => true
  };

/* A missing-case example has the right shape and labels, and on types without
   Void parts it stands for a value without a possible arm. A Void variant (e.g.
   B(Void) in + A + B(Void)) can make Maranget pick a witness whose only real
   instances are covered, so only the inhabitation/miss check is skipped there. */
let example_can_miss_all_arms = (~on_compared=ignore, (ty, arms)) =>
  switch (check((ty, arms)).exhaustiveness) {
  | Exhaustive => true
  | Inexhaustive(Pat(example)) =>
    if (!has_shape_of(ty, example)) {
      false;
    } else if (has_void(ty)) {
      true;
    } else {
      on_compared();
      List.exists(instances(Some(ty), of_example(example)), ~f=v =>
        !covered(~holes=true, arms, v)
      );
    }
  /* Only a pattern can witness a missing case. */
  | Inexhaustive(_) => false
  };

/* A missing-case example has the labels known of its type. */
let example_has_the_right_shape_and_labels =
    (~on_compared=ignore, (ty, arms)) =>
  switch (check((ty, arms)).exhaustiveness) {
  | Exhaustive => true
  | Inexhaustive(Pat(example)) =>
    on_compared();
    has_shape_of(ty, example);
  /* A non-pattern cannot witness the required field labels. */
  | Inexhaustive(_) => false
  };

/* Every instance of a redundant arm has a sure earlier match. */
let redundant_arms_are_surely_covered = (~on_compared=ignore, (ty, arms)) => {
  let rows = check((ty, arms)).redundant_rows;
  if (!List.is_empty(rows)) {
    on_compared();
  };
  List.for_all(
    rows,
    ~f=idx => {
      let arm = List.nth_exn(arms, idx);
      surely_covered(arms, idx, instances(Some(ty), arm));
    },
  );
};

/* An arm surely covered by earlier arms is redundant (on types without Void
   parts, where Maranget's column-by-column check does not see uninhabited
   variants such as B(Void)). */
let surely_covered_arms_are_redundant = (~on_compared=ignore, (ty, arms)) => {
  let redundant_rows = check((ty, arms)).redundant_rows;
  let ok =
    has_void(ty)
    || List.for_alli(arms, ~f=(idx, arm) =>
         List.mem(redundant_rows, idx, ~equal=Int.equal)
         || !surely_covered(arms, idx, instances(Some(ty), arm))
       );
  if (!has_void(ty) && !List.is_empty(redundant_rows)) {
    on_compared();
  };
  ok;
};

/* Mutual matching excludes holes and distinguishes the two float zeros. */
let same = (a, b) =>
  matches(~holes=false, a, b) && matches(~holes=false, b, a);

/* Repeating a hole-free arm is redundant. */
let repeated_hole_free_arms_are_redundant = (~on_compared=ignore, (ty, arms)) => {
  let redundant_rows = check((ty, arms)).redundant_rows;
  List.for_alli(arms, ~f=(idx, arm) =>
    if (!List.mem(List.take(arms, idx), arm, ~equal=same)) {
      true;
    } else {
      on_compared();
      List.mem(redundant_rows, idx, ~equal=Int.equal);
    }
  );
};

let law = (~aims=[], name, holds) =>
  QuickAndSlow.law(
    ~quick=60,
    ~count=3000,
    ~aims,
    name,
    arb_match(~allow_empty=true, gen_type, gen_arm),
    holds,
  );

module K = Test_Statics_Kinds;
module G = K.Gen;

let aim = name => QuickAndSlow.aim(~minimum=1, name);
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
let chain_spelling = (~note, rs, elem): K.ty => {
  let ty =
    switch (QCheck.Gen.int_bound(2, rs)) {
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
let rec render = (~note, ~wrap, rs, top, ty: ty): (K.ty, K.ty) => {
  let sub = render(~note, ~wrap, rs, false);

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
      (Rec("R", Sum([a, Var("R")])), chain_spelling(~note, rs, b));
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
  let (plain, written) = render(~note, ~wrap, rs, true, ty);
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

/* Render a pattern with surface variations (list literals, parenthesized
   constructor heads, labeled or reordered tuple entries) that keep the same
   semantics as [source]. */
let rec pattern_source = (rs, ty: ty, p: C.t): string => {
  let rec list_elements = (p: C.t): option(list(C.t)) =>
    switch (p) {
    | Ap("nil", None) => Some([])
    | Ap("cons", Some(Tuple([h, t]))) =>
      Option.map(list_elements(t), ~f=tl => [h, ...tl])
    | _ => None
    };
  switch (ty, p) {
  | (List(elem_ty), Ap("cons", Some(Tuple([h, t])))) =>
    switch (list_elements(p)) {
    | Some(elts) when QCheck.Gen.bool(rs) =>
      "["
      ++ K.Print.commas(List.map(elts, ~f=pattern_source(rs, elem_ty)))
      ++ "]"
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
    | _ => "(" ++ r ++ "=" ++ s2 ++ ", " ++ l ++ "=" ++ s1 ++ ")"
    };
  | (Tuple([(NoLabel, a), (NoLabel, b)]), Tuple([p1, p2])) =>
    "("
    ++ pattern_source(rs, a, p1)
    ++ ", "
    ++ pattern_source(rs, b, p2)
    ++ ")"
  | (Chain(t), Ap(c, Some(arg))) =>
    let arg_ty = String.equal(c, "C0") ? t : Chain(t);
    let s = pattern_source(rs, arg_ty, arg);
    QCheck.Gen.bool(rs) ? "(" ++ c ++ ")(" ++ s ++ ")" : c ++ "(" ++ s ++ ")";
  | (Sum(variants), Ap(c, Some(arg))) =>
    let arg_ty =
      List.Assoc.find(variants, c, ~equal=String.equal) |> Option.join;
    let s =
      Option.value_map(arg_ty, ~default=source(arg), ~f=t =>
        pattern_source(rs, t, arg)
      );
    QCheck.Gen.bool(rs) ? "(" ++ c ++ ")(" ++ s ++ ")" : c ++ "(" ++ s ++ ")";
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
  let arms = list_size(int_range(1, 5), gen_pat(~clean=true, ty), rs);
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

let is_redundant = (map, p, expected) => {
  let arm = Option.value_exn(Statics.Map.lookup_pat(Pat.rep_id(p), map));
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

let inspect = (src, arms) => {
  open Test_Statics_Prelude;
  let (map, elab) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
  collect_errors(map)
  |> Id.Map.iter(
       ~f=
         List.iter(
           ~f=
             fun
             | Mark.Redundant
             | InexhaustiveMatch(_, [], Pat(_)) => ()
             /* The generator supplies well-typed arms. Any other
                diagnostic invalidates the comparison. */
             | mark => failwith(show_issue(Marks([mark]))),
         ),
     );
  let info =
    info_where(
      map,
      fun
      | Match(_) => true
      /* Only the generated case owns the coverage verdict, even
         under declarations and a function. */
      | _ => false,
    );
  let missing =
    switch (info.marks) {
    | [] => None
    | [InexhaustiveMatch(_, [], Pat(p))] => Some(p)
    /* Redundancy belongs on the arms and all branches return Int.
       Only a single missing-case mark can remain on the case. */
    | marks => failwith(show_issue(Marks(marks)))
    };
  let redundant =
    switch (info.user_term.term) {
    | Match(_, rules) =>
      List.filter_mapi(
        List.zip_exn(rules, arms), ~f=(i, ((p, _), expected)) => {
        is_redundant(map, p, expected) ? Some(i) : None
      })
    /* The predicate passed to info_where selects only Match. */
    | _ => failwith(src)
    };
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
      && List.exists(instances(Some(ty), of_example(example)), ~f=x =>
           !covered(~holes=true, arms, x)
         )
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
    | Match(_) => None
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
  let witness_values =
    instances(Some(p.ty), of_example(example))
    |> List.filter(~f=x => !covered(~holes=true, p.arms, x));
  switch (witness_values) {
  | [] => false
  | [x, ..._] =>
    Option.is_none(eval_arm(p.annotation, plain.elab, v.elab, x))
  };
};

/* The sample distinguishes all the generated patterns, so exactly the
   arms marked redundant are never taken. */
let redundant_arms_are_exactly_the_untaken_ones = (arms, indices, redundant) =>
  List.for_alli(arms, ~f=(i, _) =>
    List.mem(redundant, i, ~equal=Int.equal)
    != List.mem(indices, i, ~equal=Int.equal)
  );

let evaluator_law = {
  let accepted = aim("accepted");
  let inexhaustive = aim("inexhaustive");
  let marked = aim("with redundancy");
  QuickAndSlow.law(
    ~quick=6,
    ~count=60,
    ~slow_cases=arb_programs(false),
    ~aims=[accepted, inexhaustive, marked],
    "an_accepted_match_takes_an_arm",
    arb_programs(true),
    p => {
      let plain = inspect(p.plain, p.arms);
      let v = inspect(p.written, p.arms);
      coverage_depends_on_what_the_type_is(p.ty, plain, v)
      && verdict_matches_oracle(p.ty, p.arms, v)
      && {
        if (!List.is_empty(v.redundant)) {
          QuickAndSlow.reach(marked);
        };
        let outcomes =
          List.map(
            values(p.ty),
            ~f=taken(p.annotation, p.arms, plain.elab, v.elab),
          );
        let indices = List.filter_opt(outcomes);
        let coverage_ok =
          switch (v.missing) {
          | None =>
            QuickAndSlow.reach(accepted);
            an_accepted_match_takes_an_arm(p.arms, outcomes);
          | Some(example) =>
            QuickAndSlow.reach(inexhaustive);
            a_missing_case_takes_no_arm(p, plain, v, example)
            || QCheck.Test.fail_report("a_missing_case_takes_no_arm");
          };
        coverage_ok
        && (
          redundant_arms_are_exactly_the_untaken_ones(
            p.arms,
            indices,
            v.redundant,
          )
          || QCheck.Test.fail_report(
               "redundant_arms_are_exactly_the_untaken_ones",
             )
        );
      };
    },
  );
};

/* Whether statics reports any InexhaustiveMatch mark on [src]. */
let has_inexhaustive_mark = (src: string): bool => {
  let (map, _) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
  Test_Statics_Prelude.collect_errors(map)
  |> Id.Map.exists(
       ~f=
         List.exists(
           ~f=
             fun
             | Mark.InexhaustiveMatch(_) => true
             | _ => false,
         ),
     );
};

/* Whether [src] marks the last arm of its `case` as Redundant. */
let last_arm_is_redundant = (src: string): bool => {
  let (map, _) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
  let info =
    Test_Statics_Prelude.info_where(
      map,
      fun
      | Match(_) => true
      | _ => false,
    );
  switch (info.user_term.term) {
  | Match(_, rules) =>
    switch (List.last(rules)) {
    | Some((p, _)) =>
      switch (Statics.Map.lookup_pat(Pat.rep_id(p), map)) {
      | Some(pat_info) =>
        List.mem(pat_info.marks, Mark.Redundant, ~equal=(==))
      | None => false
      }
    | None => false
    }
  | _ => false
  };
};

/* A single-arm `let` or `fun` is inexhaustive iff the one-arm `case` is. */
let let_and_fun_match_single_arm_case = ((ty, pat_src)) => {
  let ty_src =
    switch (ty) {
    | Bool => "Bool"
    | Int => "Int"
    | Float => "Float"
    | String => "String"
    | Sum([("A", None), ("B", Some(Bool))]) => "(+ A + B(Bool))"
    | List(Bool) => "[Bool]"
    | Tuple([(NoLabel, Bool), (NoLabel, Int)]) => "(Bool, Int)"
    | Tuple([(Named("a"), Bool), (Named("b"), Int)]) => "(a=Bool, b=Int)"
    | _ => failwith(show_ty(ty))
    };
  let case_inex =
    has_inexhaustive_mark(
      Printf.sprintf("fun (x : %s) -> case x | %s => 0 end", ty_src, pat_src),
    );
  let let_inex =
    has_inexhaustive_mark(
      Printf.sprintf("fun (x : %s) -> let %s = x in 0", ty_src, pat_src),
    );
  let fun_inex =
    has_inexhaustive_mark(
      Printf.sprintf("fun (%s : %s) -> 0", pat_src, ty_src),
    );
  Bool.equal(case_inex, let_inex) && Bool.equal(case_inex, fun_inex);
};

let arb_single_pat = {
  let types = [
    Bool,
    Int,
    Float,
    String,
    finite_sum,
    List(Bool),
    Tuple([(NoLabel, Bool), (NoLabel, Int)]),
    Tuple([(Named("a"), Bool), (Named("b"), Int)]),
  ];
  let gen =
    QCheck.Gen.(
      oneof_list(types)
      >>= (
        (ty, rs) => {
          let pat =
            switch (ty) {
            | Tuple(fields) when int_bound(3, rs) == 0 =>
              C.Tuple(List.map(fields, ~f=_ => C.Truth))
            | _ => gen_pat(~clean=true, ty, rs)
            };
          (ty, pattern_source(rs, ty, pat));
        }
      )
    );
  QCheck.make(~print=((ty, p)) => show_ty(ty) ++ ": " ++ p, gen);
};

/* An ill-fitting first arm never makes a reachable later arm redundant. */
let ill_fitting_arm_never_silences_a_later_arm = ((prefix, scrut, bad, good)) => {
  let src =
    Printf.sprintf(
      "%scase %s | %s => 0 | %s => 1 end",
      prefix,
      scrut,
      bad,
      good,
    );
  !last_arm_is_redundant(src);
};

let arb_ill_fitting_case = {
  let gen = rs => {
    let b = QCheck.Gen.bool(rs) ? "true" : "false";
    let n = Int.to_string(QCheck.Gen.int_range(1, 3, rs));
    switch (QCheck.Gen.int_bound(4, rs)) {
    | 0 => ("", Printf.sprintf("(%s : Bool)", b), n, b)
    | 1 => ("", Printf.sprintf("(%s, false)", b), "(x, x)", "_")
    | 2 => ("", Printf.sprintf("(%s : ?)", n), "NoSuch(x)", "NoSuch(y)")
    | 3 =>
      QCheck.Gen.bool(rs)
        ? ("", Printf.sprintf("(?=%s, b=false)", b), "(a=x, b=y)", "_")
        : ("", Printf.sprintf("(a=%s, b=false)", b), "(?=x, b=y)", "_")
    | _ => (
        "type T = + A + B(Bool) in ",
        "(A : T)",
        QCheck.Gen.bool(rs) ? "B(?)" : "B(" ++ n ++ ")",
        Printf.sprintf("B(%s)", b),
      )
    };
  };
  QCheck.make(
    ~print=
      ((_, scrut, bad, good)) =>
        Printf.sprintf("case %s | %s => 0 | %s => 1 end", scrut, bad, good),
    gen,
  );
};

/* An open sum type (containing `+ ?`) can be filled with more variants, so
   a trailing wildcard or variable arm is never redundant, while missing a
   known variant without a wildcard is still inexhaustive. */
let open_sum_never_makes_wildcard_redundant =
    ((ty_src, known_arms, add_wild, expect_inexhaustive)) => {
  let arms = add_wild ? known_arms @ ["y"] : known_arms;
  let rules =
    List.mapi(arms, ~f=(i, a) => Printf.sprintf("| %s => %d", a, i))
    |> String.concat(~sep=" ");
  let src =
    Printf.sprintf(
      "type T = %s in fun (x : T) -> case x %s end",
      ty_src,
      rules,
    );
  let wild_ok = !add_wild || !last_arm_is_redundant(src);
  let inex_ok = Bool.equal(has_inexhaustive_mark(src), expect_inexhaustive);
  wild_ok && inex_ok;
};

let arb_open_sum_case = {
  let gen = rs => {
    let add_wild = QCheck.Gen.bool(rs);
    switch (QCheck.Gen.int_bound(3, rs)) {
    | 0 => ("+ ?", [], true, false)
    | 1 => ("+ A + ?", ["A"], add_wild, false)
    | 2 =>
      let cover_b = QCheck.Gen.bool(rs);
      let arms = cover_b ? ["A", "B(_)"] : ["A"];
      ("+ A + B(Bool) + ?", arms, add_wild, !add_wild && !cover_b);
    | _ =>
      let cover_all = QCheck.Gen.bool(rs);
      let arms = cover_all ? ["A", "B(true)", "B(false)"] : ["A", "B(true)"];
      ("+ A + B(Bool) + ?", arms, add_wild, !add_wild && !cover_all);
    };
  };
  QCheck.make(
    ~print=
      ((ty_src, arms, add_wild, expect_inex)) =>
        Printf.sprintf(
          "type T = %s, arms=[%s], wild=%b, expect_inex=%b",
          ty_src,
          String.concat(~sep=" | ", arms),
          add_wild,
          expect_inex,
        ),
    gen,
  );
};

/* Variables refined under an unknown scrutinee keep their runtime cast so a
   mismatched value never escapes uncast. */
let bound_variables_keep_their_cast_under_unknown = ((src, expected_atom)) => {
  let (_, elab) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
  let result = Test_Evaluator_Prelude.evaluate(elab);
  switch (Exp.strip_wrappers(result).term) {
  | Atom(a) when Atom.equal(a, expected_atom) => false
  /* Retaining an Asc (failed cast) or stopping before binding is sound. */
  | _ => true
  };
};

let arb_unknown_cast_case = {
  let cases = [
    (
      "type S = + B(Int) in let v : ? = (B(1) : S) in type T = + B(Bool) in case v | B(x) => x | _ => false end",
      Atom.Int(Bigint.one),
    ),
    (
      "let v : ? = [true, 1] in case v | [x, 1] => x | _ => 0 end",
      Atom.Bool(true),
    ),
    (
      "let v : ? = [1, true] in case v | 1 :: (x :: _) => x | _ => 0 end",
      Atom.Bool(true),
    ),
    (
      "let f : Bool -> Bool = fun x -> x in (f : ?)(1)",
      Atom.Int(Bigint.one),
    ),
    (
      "let f : (Bool, Int) -> Bool = fun (x, y) -> x in (f : ?)((1, 2))",
      Atom.Int(Bigint.one),
    ),
  ];
  QCheck.make(~print=fst, QCheck.Gen.oneof_list(cases));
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
  List.is_empty(arms)
  || List.for_all(literal_examples(ty, arms), ~f=(p: Pat.t) =>
       switch (p.term) {
       | Atom(_) =>
         has_shape_of(ty, p) && !covered(~holes=true, arms, of_example(p))
       /* A wildcard can witness a gap without naming a fresh literal. */
       | _ => false
       }
     );

let tests = {
  let ev_exhaustive = aim("exhaustive");
  let ex_compared = aim("compared");
  let sh_compared = aim("compared");
  let rc_compared = aim("with redundant arm");
  let sc_compared = aim("with covered arm");
  let rep_compared = aim("with repeated arm");
  (
    "Pattern Coverage Laws",
    List.concat([
      program_law,
      evaluator_law,
      QuickAndSlow.law(
        ~quick=20,
        ~count=200,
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
        "open_sum_never_makes_wildcard_redundant",
        arb_open_sum_case,
        open_sum_never_makes_wildcard_redundant,
      ),
      QuickAndSlow.law(
        ~quick=25,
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
      law(
        ~aims=[ev_exhaustive],
        "every_value_has_a_possible_arm",
        every_value_has_a_possible_arm(~on_exhaustive=() =>
          QuickAndSlow.reach(ev_exhaustive)
        ),
      ),
      law(
        ~aims=[ex_compared],
        "example_can_miss_all_arms",
        example_can_miss_all_arms(~on_compared=() =>
          QuickAndSlow.reach(ex_compared)
        ),
      ),
      law(
        ~aims=[sh_compared],
        "example_has_the_right_shape_and_labels",
        example_has_the_right_shape_and_labels(~on_compared=() =>
          QuickAndSlow.reach(sh_compared)
        ),
      ),
      law(
        ~aims=[rc_compared],
        "redundant_arms_are_surely_covered",
        redundant_arms_are_surely_covered(~on_compared=() =>
          QuickAndSlow.reach(rc_compared)
        ),
      ),
      law(
        ~aims=[sc_compared],
        "surely_covered_arms_are_redundant",
        surely_covered_arms_are_redundant(~on_compared=() =>
          QuickAndSlow.reach(sc_compared)
        ),
      ),
      law(
        ~aims=[rep_compared],
        "repeated_hole_free_arms_are_redundant",
        repeated_hole_free_arms_are_redundant(~on_compared=() =>
          QuickAndSlow.reach(rep_compared)
        ),
      ),
    ]),
  );
};

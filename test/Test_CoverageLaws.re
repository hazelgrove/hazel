open Language;
open Poly;

/* Spelling a type differently preserves coverage. On the listed values
   an exhaustive match takes an arm, and exactly the redundant arms go
   untaken. Whole programs use well-typed patterns over Bool, Int, chains,
   pairs and lists. Direct checks also use holes and patterns of other
   types. Empty parts can make a missing case uninhabited (as in a field
   of type Void), so those checks skip the witness and earlier-arm laws. */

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

let rec has_void = (ty: ty): bool =>
  switch (ty) {
  | Unknown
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
    Tuple(List.map(ps, ~f=p => of_example(TupleEntry.value(p))))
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
  Sum([("A", None), ("B", None), ("C", None)]),
  Sum([("A", Some(Bool)), ("B", None)]),
  Tuple([(Named("c"), Bool), (NotKnown, Bool)]),
  List(Bool),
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
          (2, return(C.Truth)),
          (2, gen_hole),
          (1, oneof_list(small_types) >>= (ty => gen_own_pat(ty))),
          (6, gen_own_pat(ty)),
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
    >>= (ty => gen_own_pat(~clean, ty));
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

let gen_match = (~min_arms=1, gen_type, gen_pat) =>
  QCheck.Gen.(
    gen_type
    >>= (
      ty =>
        map(
          arms => (ty, arms),
          list_size(int_range(min_arms, 6), gen_pat(ty)),
        )
    )
  );

let arb_match = (gen_type, gen_pat) =>
  matches_from(gen_match(gen_type, gen_pat));

let check = ((ty, arms)) => Coverage.check(arms, to_typ(ty));

let covered = (~holes, arms: list(C.t), v: C.t): bool =>
  List.exists(arms, ~f=matches(~holes, _, v));

/* Try actual types in place of each ?. For a sum it suffices to try its
   variants one at a time: if every value matches, so does every value of
   the smaller sum. A constructor not in the patterns can use only wildcard
   rows. Below the first layer Bool also represents the infinite types:
   covering one of those needs wildcard rows, which cover Bool too. */
let rec candidates =
        (~conflict, ~shared=false, ~outer=true, ty: ty, arms: list(C.t))
        : list(ty) => {
  let candidates = candidates(~conflict);
  switch (ty) {
  | Unknown =>
    let shapes: list(ty) =
      List.filter_map(
        arms,
        ~f=
          fun
          | Tuple(ps) =>
            Some(Tuple(List.map(ps, ~f=_ => (NoLabel, Unknown))))
          | Ap("nil" | "cons", _) => Some(List(Unknown))
          | Ap(c, None) when c == Token.true_ || c == Token.false_ =>
            Some(Bool)
          | Ap(c, arg) when Token.is_ctr(c) =>
            Some(Sum([(c, Option.map(arg, ~f=_ => Unknown))]))
          | _ => None,
      )
      |> List.dedup_and_sort(~compare=Poly.compare);
    /* A later tuple field, a list element or a recursive payload
       can be reached in more than one branch. The converse is safe
       when all patterns at every such position offer at most one
       constructor family. Literals need a wildcard at any type. */
    if (shared && List.length(shapes) > 1) {
      conflict();
    };
    let base = outer ? [Int, SInt, Nat, Float, String, List(Bool)] : [];
    let shapes =
      List.dedup_and_sort([Bool, ...shapes], ~compare=Poly.compare);
    base
    @ List.concat_map(shapes, ~f=t =>
        candidates(~outer=false, ~shared, t, arms)
      );
  | Tuple(fields) =>
    let rows =
      List.filter_map(
        arms,
        ~f=
          fun
          | Tuple(ps) when List.length(ps) == List.length(fields) =>
            Some(ps)
          | _ => None,
      );
    List.mapi(fields, ~f=(i, (label, t)) =>
      candidates(
        ~outer,
        ~shared=shared || i > 0,
        t,
        List.map(rows, ~f=ps => List.nth_exn(ps, i)),
      )
      |> List.map(~f=t => (label, t))
    )
    |> product
    |> List.map(~f=ts => Tuple(ts));
  | List(t) =>
    let rec heads = (p: C.t) =>
      switch (p) {
      | Ap("cons", Some(Tuple([h, tl]))) => [h, ...heads(tl)]
      | _ => []
      };
    candidates(~outer, ~shared=true, t, List.concat_map(arms, ~f=heads))
    |> List.map(~f=t => List(t));
  | Sum(variants) =>
    List.map(
      variants,
      ~f=
        fun
        | (c, None) => [(c, None)]
        | (c, Some(t)) => {
            let args =
              List.filter_map(
                arms,
                ~f=
                  fun
                  | Ap(d, Some(p)) when c == d => Some(p)
                  | _ => None,
              );
            candidates(~outer, ~shared, t, args)
            |> List.map(~f=t => (c, Some(t)));
          },
    )
    |> product
    |> List.map(~f=vs => Sum(vs))
  | Chain(t) =>
    let rec payload = (p: C.t) =>
      switch (p) {
      | Ap("C0", arg) => arg
      | Ap("C1", Some(p)) => payload(p)
      | _ => None
      };
    candidates(~outer, ~shared=true, t, List.filter_map(arms, ~f=payload))
    |> List.map(~f=t => Chain(t));
  | Bool
  | Int
  | SInt
  | Nat
  | Float
  | String => [ty]
  };
};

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

/* Two groups may cover different types, or have just one in common.
   Put them on opposite sides of a Boolean, or at different positions
   of a list or chain. The branches may choose different types. */
let groups = rs => {
  let group = () =>
    QCheck.Gen.oneof_list(
      C.[
        [true_, false_],
        [nil, cons(Truth, Truth)],
        [Tuple([])],
        [Tuple([Truth, Truth])],
        [Ap("A", None)],
        [Ap("B", Some(Truth))],
        [Hole(None)],
        [big(0)],
        [true_],
        [nil],
        [cons(Truth, Truth)],
      ],
      rs,
    );
  let left = group() @ (QCheck.Gen.bool(rs) ? group() : []);
  (left, group());
};

let shared_unknown = rs => {
  let (left, right) = groups(rs);
  let tuples =
    List.map(left, ~f=p => C.Tuple([C.true_, p]))
    @ List.map(right, ~f=p => C.Tuple([C.false_, p]));
  let lists =
    [C.nil]
    @ List.map(left, ~f=p => C.cons(p, C.nil))
    @ List.map(right, ~f=p => C.cons(Truth, C.cons(p, Truth)));
  let last = p => C.Ap("C0", Some(p));
  let next = p => C.Ap("C1", Some(p));
  let chains =
    List.map(left, ~f=last)
    @ List.map(right, ~f=p => next(last(p)))
    @ [next(next(Truth))];
  QCheck.Gen.oneof_list(
    [
      (Chain(Unknown), chains),
      (pair_type(Bool, Unknown), tuples),
      (Unknown, tuples),
      (List(Unknown), lists),
      (Unknown, lists),
      (Unknown, left @ right),
    ],
    rs,
  );
};

let unknown_matches = {
  let mixed =
    gen_match(~min_arms=0, QCheck.Gen.oneof_list(unknown_types), ty =>
      QCheck.Gen.oneof_weighted([
        (1, gen_hole),
        (1, QCheck.Gen.return(C.Truth)),
        (16, gen_own_pat(~clean=true, ty)),
      ])
    );
  matches_from(
    QCheck.Gen.oneof_weighted([(3, mixed), (2, shared_unknown)]),
  );
};

let converse = QuickAndSlow.aim(~minimum=600, "both directions");
let local_only =
  QuickAndSlow.aim(~minimum=1, "only covered branch by branch");

let missing_at_every_candidate = ((ty, arms)) => {
  let complete = t =>
    switch (check((t, arms)).exhaustiveness) {
    | Exhaustive => true
    | Inexhaustive(_) => false
    };
  let shared_choice = ref(false);
  let types = candidates(~conflict=() => shared_choice := true, ty, arms);
  if (! shared_choice^) {
    QuickAndSlow.reach(converse);
  };
  let accepted = complete(ty);
  switch (List.find(types, ~f=complete)) {
  | None when accepted && shared_choice^ =>
    QuickAndSlow.reach(local_only);
    true;
  | None => !accepted
  | Some(t) =>
    /* No exception to this direction. Check the concrete candidate
       independently, too, with a value for every observable case. */
    let vs = values(t);
    accepted
    && !List.is_empty(vs)
    && List.for_all(vs, ~f=covered(~holes=true, arms))
    || QCheck.Test.fail_report("expected coverage at " ++ show_ty(t));
  };
};

/* R(a,b) = +C0(a) +C1(R(...)). Look through exactly one C1, so
   swapping the arguments exposes two independent choices, while
   growing one of them can expose a second use of a. */
[@deriving show({ with_path: false })]
type step =
  | Swap
  | Grow
  | Keep;

let recursive_application = (step, a, b) => {
  open IdTagged.FreshGrammar;
  let apply = (r, x, y) => Typ.typ_param_ap(r, Typ.typ_tuple([x, y]));
  let x = Typ.var("a");
  let y = Typ.var("b");
  let (first, second) =
    switch (step) {
    | Swap => (y, x)
    | Grow => (Typ.list(x), y)
    | Keep => (x, Typ.list(y))
    };
  let next = apply(Typ.var("R"), first, second);
  let body = variants_to_typ(chain(x, next));
  let params = TPat.tuple([TPat.var("a"), TPat.var("b")]);
  let r = Typ.rec_(TPat.var("R"), Typ.typ_abs(params, body));
  Language.Typ.normalize(Ctx.empty, apply(r, to_typ(a), to_typ(b)));
};

let recursive_matches =
  QCheck.make(
    ~print=
      ((step, left, right)) =>
        show_step(step)
        ++ "\n"
        ++ String.concat(~sep=" | ", List.map(left, ~f=C.show))
        ++ "\n"
        ++ String.concat(~sep=" | ", List.map(right, ~f=C.show)),
    rs => {
      let (left, right) = groups(rs);
      (QCheck.Gen.oneof_list([Swap, Grow, Keep], rs), left, right);
    },
  );

let swapped = QuickAndSlow.aim(~minimum=1, "swapped");
let growing = QuickAndSlow.aim(~minimum=1, "nested");
let kept = QuickAndSlow.aim(~minimum=1, "unchanged");
let recursive_converse = QuickAndSlow.aim(~minimum=1, "both directions");

let missing_at_every_application = ((step, left, right)) => {
  let last = p => C.Ap("C0", Some(p));
  let next = p => C.Ap("C1", Some(p));
  let later =
    switch (step) {
    | Grow => [C.nil, ...List.map(right, ~f=p => C.cons(p, Truth))]
    | Swap
    | Keep => right
    };
  let arms =
    List.map(left, ~f=last)
    @ List.map(later, ~f=p => next(last(p)))
    @ [next(next(Truth))];
  let complete = ((a, b)) =>
    switch (
      Coverage.check(arms, recursive_application(step, a, b)).exhaustiveness
    ) {
    | Exhaustive => true
    | Inexhaustive(_) => false
    };
  let shared_choice = ref(false);
  let choices = (~shared=false, ps) =>
    candidates(~conflict=() => shared_choice := true, ~shared, Unknown, ps);
  let (actual, types) =
    switch (step) {
    | Swap =>
      QuickAndSlow.reach(swapped);
      (
        (Unknown, Unknown),
        List.cartesian_product(choices(left), choices(right)),
      );
    | Grow
    | Keep =>
      QuickAndSlow.reach(step == Grow ? growing : kept);
      (
        (Unknown, Bool),
        List.map(choices(~shared=true, left @ right), ~f=t => (t, Bool)),
      );
    };
  if (! shared_choice^) {
    QuickAndSlow.reach(recursive_converse);
  };
  let accepted = complete(actual);
  switch (List.find(types, ~f=complete)) {
  | None => !accepted || shared_choice^
  | Some((a, b)) =>
    accepted
    || QCheck.Test.fail_reportf(
         "complete at R(%s,%s)",
         show_ty(a),
         show_ty(b),
       )
  };
};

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

/* Keep foreign constructors. Their arguments have unknown types, where
   one fresh string stands for everything no generated literal names. */
let rec instances = (ty: option(ty), p: C.t): list(C.t) => {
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
  | Hole(_) => Option.value_map(ty, ~default=[C.String("fresh")], ~f=values)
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
let every_value_has_a_possible_arm = ((ty, arms)) =>
  switch (check((ty, arms)).exhaustiveness) {
  | Exhaustive => List.for_all(values(ty), ~f=covered(~holes=true, arms))
  | Inexhaustive(_) => true
  };

/* A missing-case example stands for a value without a possible arm. */
let example_can_miss_all_arms = ((ty, arms)) =>
  switch (check((ty, arms)).exhaustiveness) {
  | Exhaustive => true
  | Inexhaustive(Pat(example)) =>
    /* Keep concrete tails and fresh literals even beyond the sample. */
    has_void(ty)
    || has_shape_of(ty, example)
    && List.exists(instances(Some(ty), of_example(example)), ~f=v =>
         !covered(~holes=true, arms, v)
       )
  /* Only a pattern can witness a missing case. */
  | Inexhaustive(_) => false
  };

/* A missing-case example has the labels known of its type. */
let example_has_the_right_shape_and_labels = ((ty, arms)) =>
  switch (check((ty, arms)).exhaustiveness) {
  | Exhaustive => true
  | Inexhaustive(Pat(example)) => has_shape_of(ty, example)
  /* A non-pattern cannot witness the required field labels. */
  | Inexhaustive(_) => false
  };

/* Every instance of a redundant arm has a sure earlier match. */
let redundant_arms_are_surely_covered = ((ty, arms)) =>
  has_void(ty)
  || List.for_all(
       check((ty, arms)).redundant_rows,
       ~f=idx => {
         let arm = List.nth_exn(arms, idx);
         surely_covered(arms, idx, instances(Some(ty), arm));
       },
     );

/* An arm surely covered by earlier arms is redundant. */
let surely_covered_arms_are_redundant = ((ty, arms)) => {
  let redundant_rows = check((ty, arms)).redundant_rows;
  List.for_alli(arms, ~f=(idx, arm) =>
    List.mem(redundant_rows, idx, ~equal=Int.equal)
    || ty != void
    && {
      let vs = instances(Some(ty), arm);
      List.is_empty(vs) || !surely_covered(arms, idx, vs);
    }
  );
};

/* Mutual matching excludes holes and distinguishes the two float zeros. */
let same = (a, b) =>
  matches(~holes=false, a, b) && matches(~holes=false, b, a);

/* Repeating a hole-free arm is redundant. */
let repeated_hole_free_arms_are_redundant = ((ty, arms)) => {
  let redundant_rows = check((ty, arms)).redundant_rows;
  List.for_alli(arms, ~f=(idx, arm) =>
    !List.mem(List.take(arms, idx), arm, ~equal=same)
    || List.mem(redundant_rows, idx, ~equal=Int.equal)
  );
};

let law = (name, holds) =>
  QuickAndSlow.law(
    ~quick=60,
    ~count=3000,
    name,
    arb_match(gen_type, gen_arm),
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
  | BigInt(n) => Bigint.to_string(n)
  | Ap("nil", None) => "[]"
  | Ap("cons", Some(Tuple([h, t]))) =>
    "(" ++ source(h) ++ " :: " ++ source(t) ++ ")"
  | Ap(c, None) => c
  | Ap(c, Some(p)) => c ++ "(" ++ source(p) ++ ")"
  | Tuple(ps) => "(" ++ K.Print.commas(List.map(ps, ~f=source)) ++ ")"
  | Hole(_)
  | SInt(_)
  | Float(_)
  | String(_) => failwith(C.show(p))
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
  let cases = Test_Statics_Prelude.numbered_arms(List.map(arms, ~f=source));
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

/* Three C1s suffice because patterns inspect a payload after at most
   two. Likewise lists reach length three for patterns of length two.
   Quick evaluation keeps just the leaves to bound the number of calls. */
let gen_programs = (~small, rs) => {
  open QCheck.Gen;
  let leaf = () => oneof_list([Bool, Int, ...chains], rs);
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
  /* Include a redundant arm even in very short evaluator runs. */
  let arms = small ? arms @ [C.Truth, List.hd_exn(arms)] : arms;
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
             | InexhaustiveMatch([], Pat(_)) => ()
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
    | [InexhaustiveMatch([], Pat(p))] => Some(p)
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

let taken = (ty, arms, plain, written, v) => {
  let input = AtOnce.exp("(" ++ source(v) ++ " : " ++ ty ++ ")");
  let (map, arg) = StandaloneProgram.statics_and_elab(input);
  if (!Id.Map.is_empty(Test_Statics_Prelude.collect_errors(map))) {
    failwith("bad argument " ++ source(v));
  };
  let run = elab => {
    let app = IdTagged.FreshGrammar.Exp.ap(Forward, elab, arg);
    let result = Test_Evaluator_Prelude.evaluate(app);
    switch (result.term) {
    | Atom(Int(n)) => Bigint.to_int(n) |> Option.value_exn
    /* Every arm returns its integer index, so no other result
       can identify a taken arm. */
    | _ => failwith("no arm on " ++ source(v))
    };
  };
  let (a, b) = (run(plain), run(written));
  if (a != b) {
    QCheck.Test.fail_reportf(
      "on %s the plain case took arm %d and the written case took arm %d",
      source(v),
      a,
      b,
    );
  };
  switch (List.findi(arms, ~f=(_, arm) => matches(~holes=false, arm, v))) {
  | Some((expected, _)) when a == expected => a
  | Some((expected, _)) =>
    QCheck.Test.fail_reportf(
      "on %s the case took arm %d, expected arm %d",
      source(v),
      a,
      expected,
    )
  | None =>
    QCheck.Test.fail_reportf(
      "on %s no arm matched, but arm %d ran",
      source(v),
      a,
    )
  };
};

/* Every listed input of an exhaustive match takes an arm. */
let an_accepted_match_takes_an_arm = (arms, indices) =>
  !List.is_empty(indices)
  && List.for_all(indices, ~f=i => i >= 0 && i < List.length(arms));

/* The sample distinguishes all the generated patterns, so exactly the
   arms marked redundant are never taken. */
let redundant_arms_are_exactly_the_untaken_ones = (arms, indices, redundant) =>
  List.for_alli(arms, ~f=(i, _) =>
    List.mem(redundant, i, ~equal=Int.equal)
    != List.mem(indices, i, ~equal=Int.equal)
  );

let evaluator_law = {
  let accepted = aim("accepted");
  let marked = aim("with redundancy");
  QuickAndSlow.law(
    ~quick=3,
    ~count=60,
    ~slow_cases=arb_programs(false),
    ~aims=[accepted, marked],
    "an_accepted_match_takes_an_arm",
    arb_programs(true),
    p => {
      let plain = inspect(p.plain, p.arms);
      let v = inspect(p.written, p.arms);
      coverage_depends_on_what_the_type_is(p.ty, plain, v)
      && verdict_matches_oracle(p.ty, p.arms, v)
      && (
        switch (v.missing) {
        | Some(_) => true
        | None =>
          QuickAndSlow.reach(accepted);
          if (!List.is_empty(v.redundant)) {
            QuickAndSlow.reach(marked);
          };
          let indices =
            List.map(
              values(p.ty),
              ~f=taken(p.annotation, p.arms, plain.elab, v.elab),
            );
          an_accepted_match_takes_an_arm(p.arms, indices)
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
        }
      );
    },
  );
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

let tests = (
  "Pattern Coverage Laws",
  List.concat([
    program_law,
    evaluator_law,
    QuickAndSlow.law(
      ~quick=30,
      ~count=1200,
      ~aims=[converse, local_only],
      "missing_at_every_candidate",
      unknown_matches,
      missing_at_every_candidate,
    ),
    QuickAndSlow.law(
      ~quick=60,
      ~count=1200,
      "redundancy_at_unknown_needs_a_sure_earlier_match",
      unknown_matches,
      m =>
      redundant_arms_are_surely_covered(m)
      && surely_covered_arms_are_redundant(m)
    ),
    QuickAndSlow.law(
      ~quick=60,
      ~count=1200,
      "an_example_at_unknown_can_miss_all_arms",
      unknown_matches,
      example_can_miss_all_arms,
    ),
    [matrix_work],
    QuickAndSlow.law(
      ~quick=6,
      ~count=180,
      ~aims=[swapped, growing, kept, recursive_converse],
      "missing_at_every_recursive_application",
      recursive_matches,
      missing_at_every_application,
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
    law("every_value_has_a_possible_arm", every_value_has_a_possible_arm),
    law("example_can_miss_all_arms", example_can_miss_all_arms),
    law(
      "example_has_the_right_shape_and_labels",
      example_has_the_right_shape_and_labels,
    ),
    law(
      "redundant_arms_are_surely_covered",
      redundant_arms_are_surely_covered,
    ),
    law(
      "surely_covered_arms_are_redundant",
      surely_covered_arms_are_redundant,
    ),
    law(
      "repeated_hole_free_arms_are_redundant",
      repeated_hole_free_arms_are_redundant,
    ),
  ]),
);

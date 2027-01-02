open Alcotest;
open Language;

let equal_match_result =
    (r1: PatternMatch.match_result, r2: PatternMatch.match_result): bool => {
  let by_name =
    List.sort(~compare=((x, _), (y, _)) => String.compare(x, y));
  switch (r1, r2) {
  | (DoesNotMatch, DoesNotMatch) => true
  | (IndetMatch, IndetMatch) => true
  | (Matches(f1), Matches(f2)) =>
    Bool.equal(f1.through_hole, f2.through_hole)
    && List.equal(
         Environment.equal_binding(Language.Exp.fast_equal),
         by_name(f1.bindings),
         by_name(f2.bindings),
       )
  | (DoesNotMatch, IndetMatch | Matches(_))
  | (IndetMatch, DoesNotMatch | Matches(_))
  | (Matches(_), DoesNotMatch | IndetMatch) => false
  };
};

let match_result = testable(PatternMatch.pp_match_result, equal_match_result);

let matches = (pat: Pat.t, exp: Exp.t): PatternMatch.match_result =>
  PatternMatch.matches(Util.Id.Map.empty, pat, exp).matches;

/* Laws of matching a value against a pattern with holes, on random values and
   patterns of one type. */
module Laws = {
  open IdTagged.FreshGrammar;

  type ty =
    | Int
    | Bool
    | Sum
    | List(ty)
    | Pair(ty, ty)
    /* A tuple whose entries have these labels */
    | Labeled(list((label, ty)))
  /* A name, `_`, `?` for a hole, or none written */
  and label = string;

  type pat =
    | Leaf(Language.Pat.t)
    | Node(list(Language.Pat.t) => Language.Pat.t, list(pat))
    /* Some form of hole, and patterns of its type to fill it with */
    | Hole(Language.Pat.t, list(pat))
    /* The labels of a tuple, and ways to fill those that are holes */
    | Entries(list(label), list(list(label)), list(pat));

  let num_fillings = 4;

  let to_label = (label: label): option(Language.Label.t) =>
    switch (label) {
    | "" => None
    | "?" => Some(Label.empty_hole())
    | "_" => Some(Label.explicit_non_label())
    | name => Some(Label.label(name))
    };

  let written = (labels, _) => labels;
  let rec to_pat =
          (
            ~hole: (Language.Pat.t, list(pat)) => Language.Pat.t,
            ~labels: (list(label), list(list(label))) => list(label),
            p: pat,
          )
          : Language.Pat.t =>
    switch (p) {
    | Leaf(p) => p
    | Node(mk, ps) => mk(List.map(ps, ~f=to_pat(~hole, ~labels)))
    | Hole(p, fillings) => hole(p, fillings)
    | Entries(ls, fillings, ps) =>
      Pat.tuple_entries(
        List.map2_exn(
          labels(ls, fillings),
          ps,
          ~f=(l, p) => {
            let p = to_pat(~hole, ~labels, p);
            switch (to_label(l)) {
            | Some(l) => Pat.labeled'(l, p)
            | None => Unlabeled(p)
            };
          },
        ),
      )
    };
  let with_holes = to_pat(~hole=(p, _) => p, ~labels=written);
  let with_wilds = to_pat(~hole=(_, _) => Pat.wild(), ~labels=written);
  let filled = (i: int) =>
    to_pat(
      ~hole=(_, fillings) => with_holes(List.nth_exn(fillings, i)),
      ~labels=(_, fillings) => List.nth_exn(fillings, i),
    );

  /* Every way to put one of [fills] for each hole among a tuple's labels. No
     tuple has a name twice. */
  let fill_labels = (~fills: list(label), labels: list(label)) =>
    List.Cartesian_product.all(
      List.map(labels, ~f=l => String.equal(l, "?") ? fills : [l]),
    )
    |> List.filter(~f=labels =>
         !
           List.contains_dup(
             List.filter(labels, ~f=l =>
               !List.mem(["", "_", "?"], l, ~equal=String.equal)
             ),
             ~compare=String.compare,
           )
       );
  let names = ["a", "b", "c", "_"];

  /* The pattern with its label holes filled in every way, and its other holes
     as they are */
  let rec label_fillings = (p: pat): list(pat) =>
    switch (p) {
    | Leaf(_)
    | Hole(_) => [p]
    | Node(mk, ps) =>
      List.Cartesian_product.all(List.map(ps, ~f=label_fillings))
      |> List.map(~f=ps => Node(mk, ps))
    | Entries(labels, _, ps) =>
      let pss = List.Cartesian_product.all(List.map(ps, ~f=label_fillings));
      List.concat_map(fill_labels(~fills=names, labels), ~f=labels =>
        List.map(pss, ~f=ps => Entries(labels, [], ps))
      );
    };

  let rec has_hole = (p: pat): bool =>
    switch (p) {
    | Leaf(_) => false
    | Node(_, ps)
    | Entries(_, _, ps) => List.exists(ps, ~f=has_hole)
    | Hole(_) => true
    };
  let rec has_label_hole = (p: pat): bool =>
    switch (p) {
    | Leaf(_)
    | Hole(_) => false
    | Node(_, ps) => List.exists(ps, ~f=has_label_hole)
    | Entries(labels, _, ps) =>
      List.mem(labels, "?", ~equal=String.equal)
      || List.exists(ps, ~f=has_label_hole)
    };

  /* Payload types of the constructors of `Sum` */
  let ctrs = [
    ("A", None),
    ("B", Some(Int)),
    ("C", Some(Pair(Int, Bool))),
  ];

  let rec gen_value = (~unfinished=false, ty: ty, st): Language.Exp.t =>
    QCheck.Gen.(
      switch (ty) {
      | Int => map(n => Exp.int(n), int_range(0, 1))
      | Bool => map(b => Exp.bool(b), bool)
      | Sum =>
        oneof_list(ctrs)
        >>= (
          ((ctr, arg)) =>
            switch (arg) {
            | None => return(Exp.constructor(ctr, None))
            | Some(ty) =>
              map(
                Exp.ap(Forward, Exp.constructor(ctr, None)),
                gen_value(ty),
              )
            }
        )
      | List(ty) =>
        map2(
          (vs, tl) =>
            List.fold_right(vs, ~init=tl, ~f=(v, tl) =>
              Exp.cons(~ty=Language.Typ.unsettled, v, tl)
            ),
          list_size(
            int_range(unfinished ? 1 : 0, unfinished ? 2 : 1),
            gen_value(ty),
          ),
          unfinished
            ? return(Exp.empty_hole())
            : map(
                vs => Exp.list_lit(~ty=Language.Typ.unsettled, vs),
                list_size(int_range(0, 2), gen_value(ty)),
              ),
        )
      | Pair(ty1, ty2) =>
        map2(
          (v1, v2) => Exp.tuple([v1, v2]),
          gen_value(ty1),
          gen_value(ty2),
        )
      | Labeled(entries) =>
        map(
          vs =>
            Exp.tuple_entries(
              List.map2_exn(entries, vs, ~f=((l, _), v) =>
                switch (to_label(l)) {
                | Some(l) => Exp.labeled'(l, v)
                | None => Unlabeled(v)
                }
              ),
            ),
          flatten_list(List.map(entries, ~f=((_, ty)) => gen_value(ty))),
        )
      }
    )(
      st,
    );

  let list_elements = sub => {
    open QCheck.Gen;
    let* n = int_range(0, 2);
    flatten_list(List.init(n, ~f=sub));
  };

  /* Its variables start with `name` and are distinct. */
  let rec gen_pat = (~holes: bool, ~name: string, ty: ty, st): pat => {
    open QCheck.Gen;
    let sub = (i, ty) =>
      gen_pat(~holes, ~name=name ++ string_of_int(i), ty);
    let node = (mk, ps) => map(ps => Node(mk, ps), flatten_list(ps));
    let own =
      switch (ty) {
      | Int => map(n => Leaf(Pat.int(n)), int_range(0, 1))
      | Bool => map(b => Leaf(Pat.bool(b)), bool)
      | Sum =>
        oneof_list(ctrs)
        >>= (
          ((ctr, arg)) => {
            let ctr = Pat.constructor(ctr, None);
            switch (arg) {
            | None => return(Leaf(ctr))
            | Some(ty) =>
              node(ps => Pat.ap(ctr, List.hd_exn(ps)), [sub(0, ty)])
            };
          }
        )
      | List(elt) =>
        oneof([
          map(ps => Node(Pat.list_lit, ps), list_elements(sub(_, elt))),
          node(
            ps => Pat.cons(List.nth_exn(ps, 0), List.nth_exn(ps, 1)),
            [sub(0, elt), sub(1, List(elt))],
          ),
        ])
      | Pair(ty1, ty2) =>
        node(ps => Pat.tuple(ps), [sub(0, ty1), sub(1, ty2)])
      | Labeled(entries) =>
        /* mostly the value's labels, in its order */
        let* entries =
          oneof_weighted([
            (3, return(entries)),
            (1, return(List.rev(entries))),
          ]);
        let label = l =>
          oneof_weighted(
            [(4, return(l)), (1, return("_")), (1, return("c"))]
            @ (List.length(entries) > 1 ? [(1, return(""))] : [])
            @ (holes ? [(5, return("?"))] : []),
          );
        let* labels =
          flatten_list(List.map(entries, ~f=((l, _)) => label(l)));
        /* no tuple has a name twice */
        let labels =
          List.folding_map(labels, ~init=[], ~f=(seen, l) =>
            String.equal(l, "c") && List.mem(seen, l, ~equal=String.equal)
              ? (seen, "_") : ([l, ...seen], l)
          );
        /* a hole may also stay one */
        let fillings = fill_labels(~fills=["?", ...names], labels);
        let* fillings =
          list_size(return(num_fillings), oneof_list(fillings));
        map(
          ps => Entries(labels, fillings, ps),
          flatten_list(List.mapi(entries, ~f=(i, (_, ty)) => sub(i, ty))),
        );
      };
    let hole =
      map2(
        (p, fillings) => Hole(p, fillings),
        oneof_list([
          Pat.empty_hole(),
          Pat.invalid("!"),
          Pat.multi_hole([Pat(Pat.wild())]),
        ]),
        list_size(
          return(num_fillings),
          gen_pat(~holes=false, ~name="filling" ++ name, ty),
        ),
      );
    oneof_weighted(
      [
        (6, own),
        (1, return(Leaf(Pat.wild()))),
        (2, return(Leaf(Pat.var(name)))),
      ]
      @ (holes ? [(2, hole)] : []),
      st,
    );
  };

  let types = [
    Int,
    Sum,
    List(Int),
    Pair(Int, Bool),
    Pair(Sum, List(Bool)),
    List(Pair(Int, Sum)),
    Pair(Pair(Int, Int), Int),
    Labeled([("a", Int)]),
    Labeled([("_", Int)]),
    Labeled([("a", Int), ("b", Int)]),
    Labeled([("", Int), ("b", Int)]),
    Labeled([("a", Int), ("b", Sum)]),
    Labeled([("a", Labeled([("a", Int), ("b", Int)])), ("b", Int)]),
    List(Labeled([("a", Int), ("b", Bool)])),
    Labeled([("a", Int), ("b", Int), ("c", Int)]),
    Labeled([("a", Int), ("", Int), ("b", Int)]),
  ];

  let arb = (types: list(ty)): QCheck.arbitrary((pat, Language.Exp.t)) =>
    QCheck.make(
      ~print=
        ((p, v)) =>
          Language.Pat.show(with_holes(p))
          ++ "\nagainst\n"
          ++ Language.Exp.show(v),
      QCheck.Gen.(
        oneof_list(types)
        >>= (ty => pair(gen_pat(~holes=true, ~name="x", ty), gen_value(ty)))
      ),
    );

  /* What a match binds outside of the fillings of holes */
  let outside_fillings = (bindings: list(Environment.binding(_))) =>
    List.filter(bindings, ~f=((x, _)) =>
      !String.is_prefix(x, ~prefix="filling")
    )
    |> List.sort(~compare=((x, _), (y, _)) => String.compare(x, y));
  let same_bindings = (env1, env2) =>
    List.equal(
      Environment.equal_binding(Language.Exp.fast_equal),
      outside_fillings(env1),
      outside_fillings(env2),
    );

  let law = (name, holds) =>
    QuickAndSlow.law(~quick=250, ~count=5000, name, arb(types), holds);

  let arb_branches: QCheck.arbitrary((list(pat), Language.Exp.t)) =
    QCheck.make(
      ~print=
        ((ps, v)) =>
          String.concat(
            ~sep="\nor\n",
            List.map(ps, ~f=p => Language.Pat.show(with_holes(p))),
          )
          ++ "\nagainst\n"
          ++ Language.Exp.show(v),
      ~shrink=QCheck.Shrink.(pair(list, nil)),
      QCheck.Gen.(
        oneof_list(types)
        >>= (
          ty =>
            pair(
              list_size(
                int_range(1, 4),
                gen_pat(~holes=true, ~name="x", ty),
              ),
              gen_value(ty),
            )
        )
      ),
    );
  let branches_law = (name, holds) =>
    QuickAndSlow.law(~quick=250, ~count=5000, name, arb_branches, holds);

  /* The number of the branch taken, and what it binds */
  let take = (v: Language.Exp.t, ps: list(Language.Pat.t)) => {
    let branches = List.mapi(ps, ~f=(i, p) => (p, Exp.int(i)));
    PatternMatch.take_branch(Util.Id.Map.empty, v, branches)
    |> Option.map(~f=(taken: PatternMatch.taken) => {
         switch (taken.body.term) {
         | Atom(Int(n)) => (Bigint.to_int_exn(n), taken.bindings)
         | _ => fail("Every branch body is its integer index")
         }
       });
  };

  /* Only a match through a hole may be lost when holes are filled. */
  let fillings_preserve_definite_matches = ((p, v)) => {
    let result = matches(with_holes(p), v);
    List.for_all(List.range(0, num_fillings), ~f=i =>
      switch (result, matches(filled(i, p), v)) {
      | (IndetMatch, _) => true
      | (DoesNotMatch, DoesNotMatch) => true
      | (DoesNotMatch, Matches(_) | IndetMatch) => false
      | (Matches(f1), Matches(f2)) => same_bindings(f1.bindings, f2.bindings)
      | (Matches({ through_hole, _ }), DoesNotMatch | IndetMatch) => through_hole
      }
    );
  };

  /* Substitute wildcards and enumerate label fillings on tuples of all generated sizes. */
  let wildcards_predict_matches = ((p, v)) => {
    let results =
      List.map(label_fillings(p), ~f=p => matches(with_wilds(p), v));
    let refuted =
      List.for_all(
        results,
        ~f=
          fun
          | DoesNotMatch => true
          | Matches(_)
          | IndetMatch => false,
      );
    let result = matches(with_holes(p), v);
    if (refuted) {
      equal_match_result(result, DoesNotMatch);
    } else if (has_label_hole(p)) {
      equal_match_result(result, IndetMatch);
    } else {
      let marked: PatternMatch.match_result => PatternMatch.match_result =
        fun
        | Matches(found) =>
          Matches({
            ...found,
            through_hole: has_hole(p),
          })
        | (DoesNotMatch | IndetMatch) as other => other;
      List.for_all(results, ~f=r => equal_match_result(result, marked(r)));
    };
  };

  /* A filling may prevent a choice, but cannot change the chosen arm or its other bindings. */
  let fillings_preserve_branch = ((ps, v)) =>
    switch (take(v, List.map(ps, ~f=with_holes))) {
    | None => true
    | Some((i, bindings)) =>
      let same = filled =>
        switch (take(v, filled)) {
        | None => true
        | Some((j, bindings')) =>
          i == j && same_bindings(bindings, bindings')
        };
      let wilds = List.map(ps, ~f=with_wilds);
      Option.is_some(take(v, wilds))
      && same(wilds)
      && List.for_all(List.range(0, num_fillings), ~f=n =>
           same(List.map(ps, ~f=filled(n)))
         );
    };

  /* Replacing pattern holes by wildcards changes the choice precisely when
     the winning arm uses a hole and another arm could take the same value. */
  let wildcards_decide_uncontested_branches = ((ps, v)) => {
    let wilds = List.map(ps, ~f=with_wilds);
    let choice = pats => Option.map(take(v, pats), ~f=fst);
    let possible = p => !equal_match_result(matches(p, v), DoesNotMatch);
    let expected =
      Option.filter(choice(wilds), ~f=i =>
        !has_hole(List.nth_exn(ps, i))
        || List.for_alli(wilds, ~f=(j, p) => i == j || !possible(p))
      );
    Option.equal(Int.equal, expected, choice(List.map(ps, ~f=with_holes)));
  };

  let unfinished_lists = {
    open QCheck.Gen;
    let elements =
      list_elements(i =>
        gen_pat(~holes=true, ~name="x" ++ string_of_int(i), Int)
      );
    QCheck.make(
      ~print=
        ((ps, v)) =>
          Language.Pat.show(Pat.list_lit(ps))
          ++ "\nagainst\n"
          ++ Language.Exp.show(v),
      pair(
        map(List.map(~f=with_holes), elements),
        gen_value(~unfinished=true, List(Int)),
      ),
    );
  };

  /* A list literal and its cons spelling rule out the same unfinished lists. */
  let list_spellings_agree = ((ps, v)) => {
    let cons = List.fold_right(ps, ~init=Pat.list_lit([]), ~f=Pat.cons);
    equal_match_result(matches(Pat.list_lit(ps), v), matches(cons, v));
  };

  let tests =
    List.concat([
      QuickAndSlow.law(
        ~quick=60,
        ~count=500,
        "list_spellings_agree",
        unfinished_lists,
        list_spellings_agree,
      ),
      law(
        "fillings_preserve_definite_matches",
        fillings_preserve_definite_matches,
      ),
      law("wildcards_predict_matches", wildcards_predict_matches),
      branches_law("fillings_preserve_branch", fillings_preserve_branch),
      branches_law(
        "wildcards_decide_uncontested_branches",
        wildcards_decide_uncontested_branches,
      ),
    ]);
};

/* Binding tests compare source programs with a typed pattern and its
   sub-values. Hole tests compare the matcher with the independent judge
   of possible steps, including on values that have no single type. */
module BindingLaw = {
  type ty =
    | TBool
    | TInt
    | TFloat
    | TString
    | TSum
    | TList(ty)
    | TPair(ty, ty)
    | TLabeledPair(ty, ty);

  type mval =
    | VBool(bool)
    | VInt(int)
    | VFloat(float)
    | VString(string)
    | VA
    | VB(bool)
    | VList(list(mval))
    | VPair(mval, mval)
    | VLabeledPair(mval, mval);

  type ctr_head =
    | PlainHead
    | ParenHead
    | FoldHead;

  type mpat =
    | PWild
    | PVar(string)
    | PBool(bool)
    | PInt(int)
    | PFloat(float)
    | PString(string)
    | PA
    | PB(ctr_head, mpat)
    | PListLit(list(mpat))
    | PCons(mpat, mpat)
    | PPair(mpat, mpat)
    | PLabeledPair(bool, mpat, mpat) /* true => reordered (b=p2, a=p1) */
    | PParens(mpat)
    | PAsc(mpat, ty);

  let qualified = QuickAndSlow.aim(~minimum=5, "with a qualified pattern");
  let reordered = QuickAndSlow.aim(~minimum=1, "reordered under ?");
  let multiple = QuickAndSlow.aim(~minimum=1, "binding several names");

  let rec uses_sum =
    fun
    | TSum => true
    | TBool
    | TInt
    | TFloat
    | TString => false
    | TList(t) => uses_sum(t)
    | TPair(a, b)
    | TLabeledPair(a, b) => uses_sum(a) || uses_sum(b);

  let rec val_to_exp = (mv: mval): Exp.t => {
    module F = IdTagged.FreshGrammar;
    switch (mv) {
    | VBool(b) => F.Exp.bool(b)
    | VInt(n) => F.Exp.int(n)
    | VFloat(x) => F.Exp.float(x)
    | VString(s) => F.Exp.string(s)
    | VA => F.Exp.constructor("A", None)
    | VB(b) =>
      F.Exp.ap(Forward, F.Exp.constructor("B", None), F.Exp.bool(b))
    | VList(vs) =>
      F.Exp.list_lit(
        ~ty=F.Typ.unknown(Internal),
        List.map(vs, ~f=val_to_exp),
      )
    | VPair(v1, v2) => F.Exp.tuple([val_to_exp(v1), val_to_exp(v2)])
    | VLabeledPair(v1, v2) =>
      F.Exp.tuple_entries([
        F.Exp.labeled("a", val_to_exp(v1)),
        F.Exp.labeled("b", val_to_exp(v2)),
      ])
    };
  };

  let exp_tuple_of = (es: list(Exp.t)): Exp.t => {
    module F = IdTagged.FreshGrammar;
    switch (es) {
    | [] => F.Exp.tuple([])
    | [e] => e
    | es => F.Exp.tuple(es)
    };
  };

  let rec ty_src =
    fun
    | TBool => "Bool"
    | TInt => "Int"
    | TFloat => "Float"
    | TString => "String"
    | TSum => "S"
    | TList(t) => "[" ++ ty_src(t) ++ "]"
    | TPair(a, b) => "(" ++ ty_src(a) ++ ", " ++ ty_src(b) ++ ")"
    | TLabeledPair(a, b) =>
      "(a=" ++ ty_src(a) ++ ", b=" ++ ty_src(b) ++ ")";

  let rec val_src =
    fun
    | VBool(b) => string_of_bool(b)
    | VInt(n) => string_of_int(n)
    | VFloat(x) => Atom.to_literal(Float(x))
    | VString(s) => Atom.to_literal(String(s))
    | VA => "A"
    | VB(b) => "B(" ++ string_of_bool(b) ++ ")"
    | VList(vs) =>
      "[" ++ String.concat(~sep=", ", List.map(vs, ~f=val_src)) ++ "]"
    | VPair(v1, v2) => "(" ++ val_src(v1) ++ ", " ++ val_src(v2) ++ ")"
    | VLabeledPair(v1, v2) =>
      "(a=" ++ val_src(v1) ++ ", b=" ++ val_src(v2) ++ ")";

  let rec pat_src = (path, p) => {
    let pat_src = pat_src(path);
    switch (p) {
    | PWild => "_"
    | PVar(x) => x
    | PBool(b) => string_of_bool(b)
    | PInt(n) => string_of_int(n)
    | PFloat(x) => Atom.to_literal(Float(x))
    | PString(s) => Atom.to_literal(String(s))
    | PA => path ++ "A"
    | PB(PlainHead, p) => path ++ "B(" ++ pat_src(p) ++ ")"
    | PB(ParenHead, p) => "(" ++ path ++ "B)(" ++ pat_src(p) ++ ")"
    | PB(FoldHead, p) => "^^fold(" ++ path ++ "B)(" ++ pat_src(p) ++ ")"
    | PListLit(ps) =>
      "[" ++ String.concat(~sep=", ", List.map(ps, ~f=pat_src)) ++ "]"
    | PCons(h, t) => "(" ++ pat_src(h) ++ " :: " ++ pat_src(t) ++ ")"
    | PPair(p1, p2) => "(" ++ pat_src(p1) ++ ", " ++ pat_src(p2) ++ ")"
    | PLabeledPair(false, p1, p2) =>
      "(a=" ++ pat_src(p1) ++ ", b=" ++ pat_src(p2) ++ ")"
    | PLabeledPair(true, p1, p2) =>
      "(b=" ++ pat_src(p2) ++ ", a=" ++ pat_src(p1) ++ ")"
    | PParens(p) => "(" ++ pat_src(p) ++ ")"
    | PAsc(p, t) => "(" ++ pat_src(p) ++ " : " ++ ty_src(t) ++ ")"
    };
  };

  /* Independent reference matcher: returns the exact variable bindings on match. */
  let rec ref_match = (p: mpat, v: mval): option(list((string, mval))) =>
    switch (p, v) {
    | (PWild, _) => Some([])
    | (PVar(x), v) => Some([(x, v)])
    | (PParens(p) | PAsc(p, _), v) => ref_match(p, v)
    | (PBool(a), VBool(b)) => Bool.equal(a, b) ? Some([]) : None
    | (PInt(a), VInt(b)) => Int.equal(a, b) ? Some([]) : None
    | (PFloat(a), VFloat(b)) => Util.FloatUtil.same(a, b) ? Some([]) : None
    | (PString(a), VString(b)) => String.equal(a, b) ? Some([]) : None
    | (PA, VA) => Some([])
    | (PB(_, p), VB(b)) => ref_match(p, VBool(b))
    | (PListLit(ps), VList(vs)) when List.length(ps) == List.length(vs) =>
      List.map2_exn(ps, vs, ~f=ref_match)
      |> Option.all
      |> Option.map(~f=List.concat)
    | (PCons(hp, tp), VList([hv, ...tv])) =>
      Option.both(ref_match(hp, hv), ref_match(tp, VList(tv)))
      |> Option.map(~f=((b1, b2)) => b1 @ b2)
    | (PPair(p1, p2), VPair(v1, v2))
    | (PPair(p1, p2) | PLabeledPair(_, p1, p2), VLabeledPair(v1, v2)) =>
      Option.both(ref_match(p1, v1), ref_match(p2, v2))
      |> Option.map(~f=((b1, b2)) => b1 @ b2)
    /* Different forms or lengths cannot match at these concrete types. */
    | _ => None
    };

  let gen_leaf_ty =
    QCheck.Gen.oneof_list([TBool, TInt, TFloat, TString, TSum]);

  let gen_ty =
    QCheck.Gen.(
      oneof_weighted([
        (3, gen_leaf_ty),
        (2, map(t => TList(t), gen_leaf_ty)),
        (2, map2((a, b) => TPair(a, b), gen_leaf_ty, gen_leaf_ty)),
        (2, map2((a, b) => TLabeledPair(a, b), gen_leaf_ty, gen_leaf_ty)),
      ])
    );

  let rec gen_val = (ty: ty): QCheck.Gen.t(mval) =>
    QCheck.Gen.(
      switch (ty) {
      | TBool => map(b => VBool(b), bool)
      | TInt => map(n => VInt(n), int_range(-1, 2))
      | TFloat => map(x => VFloat(x), oneof_list([(-1.5), (-0.), 0., 1.]))
      | TString => map(s => VString(s), oneof_list(["", "a", "b"]))
      | TSum =>
        oneof_weighted([(1, return(VA)), (2, map(b => VB(b), bool))])
      | TList(t) =>
        map(vs => VList(vs), list_size(int_range(0, 3), gen_val(t)))
      | TPair(a, b) =>
        map2((x, y) => VPair(x, y), gen_val(a), gen_val(b))
      | TLabeledPair(a, b) =>
        map2((x, y) => VLabeledPair(x, y), gen_val(a), gen_val(b))
      }
    );

  let gen_pat = (ty: ty, rs): mpat => {
    open QCheck.Gen;
    let next = ref(0);
    let fresh_var = () => {
      let i = next^;
      incr(next);
      PVar("v" ++ Int.to_string(i));
    };
    let rec go = (ty: ty): mpat => {
      let p =
        switch (int_bound(7, rs)) {
        | 0 => PWild
        | 1
        | 2 => fresh_var()
        /* The other draws inspect the value at its type. */
        | _ =>
          switch (ty) {
          | TBool => PBool(bool(rs))
          | TInt => PInt(int_range(-1, 2, rs))
          | TFloat => PFloat(oneof_list([(-1.5), (-0.), 0., 1.], rs))
          | TString => PString(oneof_list(["", "a", "b"], rs))
          | TSum =>
            int_bound(3, rs) == 0
              ? PA
              : PB(
                  oneof_list([PlainHead, ParenHead, FoldHead], rs),
                  go(TBool),
                )
          | TList(t) =>
            switch (int_bound(3, rs)) {
            | 0 => PListLit([])
            | 1 => PListLit(List.init(1 + int_bound(2, rs), ~f=_ => go(t)))
            /* Split the remaining weight between one and two cons cells. */
            | _ =>
              let tail =
                switch (int_bound(3, rs)) {
                | 0 => PListLit([])
                | 1 => fresh_var()
                /* Both other draws inspect a second element. */
                | _ => PCons(go(t), fresh_var())
                };
              PCons(go(t), tail);
            }
          | TPair(a, b) => PPair(go(a), go(b))
          | TLabeledPair(a, b) =>
            switch (int_bound(3, rs)) {
            | 0 => PPair(go(a), go(b))
            | 1 => PLabeledPair(false, go(a), go(b))
            /* Give extra weight to reordering by name. */
            | _ => PLabeledPair(true, go(a), go(b))
            }
          }
        };
      switch (int_bound(8, rs)) {
      | 0 => PParens(p)
      | 1 => PAsc(p, ty)
      /* Leave most subpatterns undecorated. */
      | _ => p
      };
    };
    go(ty);
  };

  let tuple_of = (parts: list(string)): string =>
    switch (parts) {
    | [] => "()"
    | [x] => x
    | xs => "(" ++ String.concat(~sep=", ", xs) ++ ")"
    };

  let eval_src = src => {
    let (_, elab) =
      Test_CoverageLaws.checked_program(~allow_redundant=true, src);
    Test_Evaluator_Prelude.evaluate(elab);
  };

  let same_result =
    Alcotest.equal(
      Test_Evaluator_Prelude.testable_exp(~ignore_constructor_types=true, ()),
    );

  /* All three scopes supply the same sum. A qualified pattern must name the
     constructor exported by the module, even under a fold or parentheses. */
  let scope = (ty, rs) =>
    if (uses_sum(ty)) {
      QCheck.Gen.oneof_list(
        [
          ("type S = + A + B(Bool) in ", ""),
          (
            "module Shape = { type T = + A + B(Bool) } in type S = Shape.T in ",
            "Shape.",
          ),
          ("let m = { type T = + A + B(Bool) } in type S = m.T in ", "m."),
        ],
        rs,
      );
    } else {
      ("", "");
    };

  type program = {
    prefix: string,
    scrut: string,
    annotation: string,
    arms: list(string),
    winner: int,
    bindings: list((string, mval)),
    reorder: bool,
  };

  let gen = rs => {
    /* Exercise reordering through ? even in short runs. */
    let by_name = QCheck.Gen.int_bound(4, rs) == 0;
    let ty =
      by_name
        ? TLabeledPair(gen_leaf_ty(rs), gen_leaf_ty(rs)) : gen_ty(rs);
    let v = gen_val(ty, rs);
    let n = 1 + QCheck.Gen.int_bound(3, rs);
    let arms = List.init(n, ~f=_ => gen_pat(ty, rs)) @ [PVar("v_fb")];
    let arms =
      by_name ? [PLabeledPair(true, PVar("x"), PVar("y")), ...arms] : arms;
    let (winner, pat, bindings) =
      List.find_mapi_exn(arms, ~f=(i, p) =>
        Option.map(ref_match(p, v), ~f=bs => (i, p, bs))
      );
    let (prefix, path) = scope(ty, rs);
    let arms = List.map(arms, ~f=pat_src(path));
    let annotation = ty_src(ty);
    {
      prefix,
      annotation,
      arms,
      winner,
      bindings,
      scrut: Printf.sprintf("(%s : %s)", val_src(v), annotation),
      reorder:
        switch (pat) {
        | PLabeledPair(true, _, _) => true
        /* Only this spelling asks for reordering without an annotation. */
        | _ => false
        },
    };
  };

  let arb_case =
    QCheck.make(
      ~print=
        p =>
          p.prefix ++ p.scrut ++ " with " ++ String.concat(~sep=" | ", p.arms),
      gen,
    );

  let expected = p =>
    exp_tuple_of(List.map(p.bindings, ~f=((_, v)) => val_to_exp(v)));
  let body = p => tuple_of(List.map(p.bindings, ~f=fst));
  let otherwise = p =>
    tuple_of(List.map(p.bindings, ~f=((_, v)) => val_src(v)));

  let gives = (p, src, expected) => {
    let program = p.prefix ++ src;
    let result = eval_src(program);
    same_result(result, expected)
    || QCheck.Test.fail_reportf(
         "on %s got %s, expected %s",
         program,
         Exp.show(result),
         Exp.show(expected),
       );
  };

  /* The chosen arm returns its own number and every bound value in order. */
  let first_arm_binds_its_values = p => {
    let rules =
      List.mapi(p.arms, ~f=(i, pat) =>
        Printf.sprintf(
          "| %s => (%d, %s)",
          pat,
          i,
          i == p.winner ? body(p) : otherwise(p),
        )
      )
      |> String.concat(~sep=" ");
    gives(
      p,
      Printf.sprintf("case %s %s end", p.scrut, rules),
      IdTagged.FreshGrammar.Exp.(tuple([int(p.winner), expected(p)])),
    );
  };

  /* Let and function application bind the same parts of the winning value. */
  let let_and_fun_bind_its_values = p => {
    let pat = List.nth_exn(p.arms, p.winner);
    let param = Printf.sprintf("(%s : %s)", pat, p.annotation);
    gives(
      p,
      Printf.sprintf("let %s = %s in %s", param, p.scrut, body(p)),
      expected(p),
    )
    && gives(
         p,
         Printf.sprintf("(fun %s -> %s)(%s)", param, body(p), p.scrut),
         expected(p),
       );
  };

  /* Even through ?, a reversed pair binds by name. */
  let binds_by_name = p => {
    let pat = List.nth_exn(p.arms, p.winner);
    gives(
      p,
      Printf.sprintf(
        "case (%s : ?) | %s => (0, %s) | _ => (1, %s) end",
        p.scrut,
        pat,
        body(p),
        otherwise(p),
      ),
      IdTagged.FreshGrammar.Exp.(tuple([int(0), expected(p)])),
    );
  };

  let note = p => {
    if (List.exists(p.arms, ~f=String.is_substring(_, ~substring=".B"))
        || List.exists(p.arms, ~f=String.is_substring(_, ~substring=".A"))) {
      QuickAndSlow.reach(qualified);
    };
    if (List.length(p.bindings) > 1) {
      QuickAndSlow.reach(multiple);
    };
    if (p.reorder) {
      QuickAndSlow.reach(reordered);
    };
  };

  /* Every binding form returns the sub-values selected by the reference pattern. */
  let match_binds_what_it_should = p => {
    note(p);
    first_arm_binds_its_values(p)
    && let_and_fun_bind_its_values(p)
    && (!p.reorder || binds_by_name(p));
  };
};

module HoleMatchLaw = {
  module F = IdTagged.FreshGrammar;

  let match_of = (p, d) => PatternMatch.matches(Id.Map.empty, p, d).matches;

  let same_result =
      (a: PatternMatch.match_result, b: PatternMatch.match_result) =>
    switch (a, b) {
    | (DoesNotMatch, DoesNotMatch)
    | (IndetMatch, IndetMatch) => true
    | (Matches(xs), Matches(ys)) =>
      Bool.equal(xs.through_hole, ys.through_hole)
      && List.equal(
           Environment.equal_binding(Exp.fast_equal),
           xs.bindings,
           ys.bindings,
         )
    /* Different decisions disagree even if no variables are bound. */
    | _ => false
    };

  let expect = (property, actual, expected) =>
    same_result(actual, expected)
    || QCheck.Test.fail_reportf(
         "%s gave %s, expected %s",
         property,
         PatternMatch.show_match_result(actual),
         PatternMatch.show_match_result(expected),
       );

  /* The independent judge for progress reads the type carried by a tag. */
  let sum = Test_CoverageLaws.(to_typ(finite_sum));
  let tag = F.Exp.constructor("A", Some(Some(sum)));
  let box = b =>
    F.Exp.(
      ap(
        Forward,
        constructor("B", Some(Some(F.Typ.arrow(F.Typ.bool(), sum)))),
        bool(b),
      )
    );

  let leaves =
    F.Exp.[
      int(1),
      int(2),
      bool(true),
      bool(false),
      float(-0.),
      float(0.),
      tag,
      box(true),
      box(false),
    ];
  let empty_list = F.Exp.list_lit(~ty=F.Typ.unknown(Internal), []);
  let gen_val =
    QCheck.Gen.oneof_list([F.Exp.empty_hole(), empty_list, ...leaves]);

  let gen_pat = name =>
    QCheck.Gen.oneof_list(
      F.Pat.[
        wild(),
        var(name),
        int(1),
        int(2),
        bool(true),
        bool(false),
        float(-0.),
        float(0.),
        constructor("A", None),
        ap(constructor("B", None), bool(true)),
        ap(parens(constructor("B", None)), bool(true)),
      ],
    );

  let list_of_cons = ps =>
    List.fold_right(ps, ~init=F.Pat.list_lit([]), ~f=F.Pat.cons);

  let exp_list = (~open_tail, vs) =>
    if (open_tail) {
      List.fold_right(vs, ~init=F.Exp.empty_hole(), ~f=(v, tl) =>
        F.Exp.cons(~ty=F.Typ.unknown(Internal), v, tl)
      );
    } else {
      F.Exp.list_lit(~ty=F.Typ.unknown(Internal), vs);
    };

  let fills = [empty_list, exp_list(~open_tail=false, leaves), ...leaves];

  let fill = (replacement, d) =>
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | EmptyHole => replacement
          /* Only the empty holes are inputs to this substitution. */
          | _ => continue(e)
          },
      d,
    );

  /* The same list, with a cast around each remaining list. One around the
     whole list would push all the others in before the match. */
  let rec cast_tails = (d: Exp.t): Exp.t =>
    switch (d.term) {
    | Cons(x, xs, ty) =>
      F.Exp.(
        cons(
          ~ty,
          x,
          asc(cast_tails(xs), F.Typ.list(F.Typ.unknown(Internal))),
        )
      )
    /* No other form has a remaining list of its own. */
    | _ => d
    };

  let undecided = QuickAndSlow.aim("undecided before filling");
  let decisive = QuickAndSlow.aim(~minimum=10, "mismatch beside uncertainty");
  let tails = QuickAndSlow.aim(~minimum=10, "checked tail binding");
  let open_miss =
    QuickAndSlow.aim(~minimum=10, "open tail ruled out by prefix");

  /* Filling holes preserves a definite decision and fills its bindings too. */
  let filling_preserves_the_match = (p, d, result: PatternMatch.match_result) => {
    let agrees = expected =>
      List.for_all(fills, ~f=v =>
        expect(
          "filling_preserves_the_match",
          match_of(p, fill(v, d)),
          expected(v),
        )
      );
    switch (result) {
    /* No definite decision to preserve. The judge still checks IndetMatch. */
    | IndetMatch =>
      QuickAndSlow.reach(undecided);
      true;
    | DoesNotMatch => agrees(_ => DoesNotMatch)
    | Matches(found) =>
      agrees(v =>
        Matches({
          ...found,
          bindings:
            List.map(found.bindings, ~f=((x, e)) => (x, fill(v, e))),
        })
      )
    };
  };

  /* A leaf binds only at a variable. Final.pattern decides whether it fits. */
  let judge = (p, d, bindings): PatternMatch.match_result =>
    switch (Final.pattern(p, d)) {
    | Next => DoesNotMatch
    | Blocked => IndetMatch
    | Select =>
      Matches({
        bindings,
        through_hole: false,
      })
    | ThroughHole =>
      Matches({
        bindings,
        through_hole: true,
      })
    };

  let binding = (p: Pat.t, d) =>
    switch (p.term) {
    | Var(x) => [(x, d)]
    /* The generated constructor argument is always a literal. */
    | _ => []
    };

  let show = (p, d) => Pat.show(p) ++ " against " ++ Exp.show(d);
  let arb_compound = {
    let gen = rs => {
      let a = gen_pat("x", rs);
      let b = gen_pat("y", rs);
      let x = gen_val(rs);
      let y = gen_val(rs);
      /* A variable bound to a hole can acquire a whole list on filling. */
      let (a, b, x) =
        QCheck.Gen.int_bound(9, rs) == 0
          ? (F.Pat.var("x"), F.Pat.var("y"), F.Exp.empty_hole())
          : (a, b, x);
      let (p, d) =
        switch (QCheck.Gen.int_bound(2, rs)) {
        | 0 => (F.Pat.tuple([a, b]), F.Exp.tuple([x, y]))
        /* The other draws use the two spellings of a list. */
        | i =>
          let list = i == 1 ? F.Pat.list_lit([a, b]) : list_of_cons([a, b]);
          (list, exp_list(~open_tail=false, [x, y]));
        };
      (p, d, [(a, x), (b, y)]);
    };
    QCheck.make(~print=((p, d, _)) => show(p, d), gen);
  };

  /* One definite mismatch rules out the whole arm, even beside a hole. */
  let mismatch_beats_indet = ((p, d, parts)) => {
    let actual = match_of(p, d);
    let env = List.concat_map(parts, ~f=((p, d)) => binding(p, d));
    if (Poly.equal(Final.pattern(p, d), Next)
        && List.exists(parts, ~f=((p, d)) =>
             Poly.equal(Final.pattern(p, d), Blocked)
           )) {
      QuickAndSlow.reach(decisive);
    };
    List.for_all(parts, ~f=((p, d)) =>
      expect("leaf", match_of(p, d), judge(p, d, binding(p, d)))
    )
    && expect("mismatch_beats_indet", actual, judge(p, d, env))
    && filling_preserves_the_match(p, d, actual);
  };

  let arb_list_match = {
    let gen = rs => {
      let n = QCheck.Gen.int_range(0, 3, rs);
      let m = QCheck.Gen.int_range(0, 3, rs);
      let ps = List.init(n, ~f=i => gen_pat("x" ++ Int.to_string(i), rs));
      let open_tail = QCheck.Gen.bool(rs);
      let vs = List.init(m, ~f=_ => gen_val(rs));
      /* Concentrate some draws on a hole next to a known mismatch.
         Vary its depth and whether the hole is the remaining list. */
      let (ps, vs, open_tail) =
        switch (QCheck.Gen.int_bound(7, rs)) {
        | 0 =>
          let i = QCheck.Gen.int_range(0, 3, rs);
          ([F.Pat.int(i)], [F.Exp.int(i + 1)], true);
        | 1 => ([F.Pat.int(0)], [F.Exp.empty_hole(), gen_val(rs)], false)
        /* The other draws vary the prefix, length, and tail independently. */
        | _ => (ps, vs, open_tail)
        };
      (ps, vs, open_tail, exp_list(~open_tail, vs));
    };
    QCheck.make(
      ~print=((ps, _, _, d)) => show(F.Pat.list_lit(ps), d),
      gen,
    );
  };

  /* A cons with a variable tail binds exactly the remaining list. */
  let binds_the_tail = (ps, vs, open_tail, d) =>
    switch (ps, vs) {
    | ([p, ..._], [v, ...rest]) =>
      QuickAndSlow.reach(tails);
      let env = binding(p, v) @ [("tl", exp_list(~open_tail, rest))];
      expect(
        "binds_the_tail",
        match_of(F.Pat.cons(p, F.Pat.var("tl")), d),
        judge(p, v, env),
      );
    /* No pair of heads to compare. The length check still applies. */
    | ([], _)
    | (_, []) => true
    };

  /* A cast to [?] around a remaining list changes neither decision nor
     bindings. */
  let casts_to_unknown_change_nothing = (p, d, actual) =>
    expect(
      "casts_to_unknown_change_nothing",
      match_of(p, cast_tails(d)),
      actual,
    );

  /* A list literal and its cons spelling agree on the decision and bindings. */
  let list_lit_matches_like_cons = ((ps, vs, open_tail, d)) => {
    let p = F.Pat.list_lit(ps);
    let actual = match_of(p, d);
    if (open_tail
        && List.length(ps) >= List.length(vs)
        && Poly.equal(Final.pattern(p, d), Next)) {
      QuickAndSlow.reach(open_miss);
    };
    let bindings =
      List.length(ps) == List.length(vs)
        ? List.concat(List.map2_exn(ps, vs, ~f=binding)) : [];
    expect(
      "list_lit_matches_like_cons",
      actual,
      match_of(list_of_cons(ps), d),
    )
    && expect("list literal", actual, judge(p, d, bindings))
    && casts_to_unknown_change_nothing(p, d, actual)
    && casts_to_unknown_change_nothing(list_of_cons(ps), d, actual)
    && binds_the_tail(ps, vs, open_tail, d)
    && filling_preserves_the_match(p, d, actual);
  };
};

let tests = (
  "PatternMatch",
  IdTagged.FreshGrammar.[
    test_case("Unknown tuple labels leave matching indeterminate", `Quick, () => {
      List.iter(
        [
          Label.empty_hole(),
          Label.invalid("bad"),
          Label.multi_hole([Exp(Exp.int(1))]),
        ],
        ~f=l => {
          let named_pat =
            Pat.tuple_entries([Pat.labeled("a", Pat.var("x"))]);
          let unknown_pat =
            Pat.tuple_entries([Pat.labeled'(l, Pat.var("x"))]);
          let named_value =
            Exp.tuple_entries([Exp.labeled("a", Exp.int(1))]);
          let unknown_value =
            Exp.tuple_entries([Exp.labeled'(l, Exp.int(1))]);
          List.iter(
            [
              (named_pat, unknown_value),
              (unknown_pat, named_value),
              (unknown_pat, unknown_value),
            ],
            ~f=((pat, value)) => {
              let result =
                PatternMatch.matches(Util.Id.Map.empty, pat, value).matches;
              check(
                Alcotest.bool,
                "no match committed while label is unknown",
                true,
                switch (result) {
                | IndetMatch => true
                | Matches(_)
                | DoesNotMatch => false
                },
              );
            },
          );
        },
      )
    }),
    /* Rows: what the pattern's entry writes; columns: the value's. The
       same rule as for casts (TupleEntry.line_up). A single value without a
       label may be the entry's value, so a label waits for its type; one of
       several has no label (2782/F108). */
    test_case(
      "A match follows the labels of both entries",
      `Quick,
      () => {
        let entry = (labeled', unlabeled, label) =>
          switch (label) {
          | "" => unlabeled
          | "_" => labeled'(Label.explicit_non_label())
          | "?" => labeled'(Label.empty_hole())
          | name => labeled'(Label.label(name))
          };
        let result = (p, v) =>
          switch (
            PatternMatch.matches(
              Util.Id.Map.empty,
              Pat.tuple_entries([
                entry(
                  l => Pat.labeled'(l, Pat.var("x")),
                  Unlabeled(Pat.var("x")),
                  p,
                ),
              ]),
              Exp.tuple_entries([
                entry(
                  l => Exp.labeled'(l, Exp.int(1)),
                  Unlabeled(Exp.int(1)),
                  v,
                ),
              ]),
            ).
              matches
          ) {
          | Matches(_) => "yes"
          | DoesNotMatch => "no"
          | IndetMatch => "unknown"
          };
        List.iter(
          [
            ("", ["yes", "yes", "yes", "yes", "yes"]),
            ("a", ["unknown", "yes", "no", "unknown", "unknown"]),
            ("b", ["unknown", "no", "yes", "unknown", "unknown"]),
            ("_", ["yes", "no", "no", "yes", "unknown"]),
            ("?", ["unknown", "unknown", "unknown", "unknown", "unknown"]),
          ],
          ~f=((p, expected)) =>
          check(
            list(string),
            Printf.sprintf("(%s=x) against 1, a=1, b=1, _=1, ?=1", p),
            expected,
            List.map(["", "a", "b", "_", "?"], ~f=result(p)),
          )
        );
      },
    ),
    /* Statics arranges a pattern's entries as those of the value's type, so
       where it does not know the type, names alone give the order, and a
       match that needs more than names for it waits (2782/F87) */
    test_case(
      "A match in another order goes by the names, or waits",
      `Quick,
      () => {
        let result = (ps, vs) => {
          let entries = (labeled, unlabeled, labels) =>
            List.mapi(labels, ~f=(i, label) =>
              switch (label) {
              | "" => unlabeled(i)
              | "?" => labeled(Label.empty_hole(), i)
              | name => labeled(Label.label(name), i)
              }
            );
          let var = i => Pat.var("x" ++ Int.to_string(i));
          switch (
            PatternMatch.matches(
              Util.Id.Map.empty,
              Pat.tuple_entries(
                entries(
                  (l, i) => Pat.labeled'(l, var(i)),
                  i => Unlabeled(var(i)),
                  ps,
                ),
              ),
              Exp.tuple_entries(
                entries(
                  (l, i) => Exp.labeled'(l, Exp.int(i)),
                  i => Unlabeled(Exp.int(i)),
                  vs,
                ),
              ),
            ).
              matches
          ) {
          | Matches(_) => "yes"
          | DoesNotMatch => "no"
          | IndetMatch => "unknown"
          };
        };
        List.iter(
          [
            (["a", ""], ["", "a"], "unknown"),
            (["", "a"], ["a", ""], "unknown"),
            (["a", "b"], ["b", "a"], "yes"),
            (["a", "b", ""], ["b", "a", ""], "unknown"),
            (["a", "a"], ["a", "b"], "no"),
            (["a", ""], ["b", ""], "no"),
            (["a", "b"], ["", ""], "no"),
            (["a", "b"], ["a", ""], "no"),
            (["", ""], ["", ""], "yes"),
            (["a", "b"], ["", "c"], "no"),
            (["a", "b"], ["c", "d"], "no"),
            (["a", "b"], ["a", "c"], "no"),
            (["a", ""], ["a", "b"], "yes"),
            (["", ""], ["b", "a"], "yes"),
          ],
          ~f=((ps, vs, expected)) => {
            let shown = labels => String.concat(~sep=", ", labels);
            check(
              string,
              Printf.sprintf("(%s) against (%s)", shown(ps), shown(vs)),
              expected,
              result(ps, vs),
            );
          },
        );
      },
    ),
    test_case(
      "Labeled Tuple with casts",
      `Quick,
      () => {
        let pat =
          Pat.(
            tuple_entries([
              labeled("var", var("a")),
              labeled("val", var("b")),
            ])
          );
        let expression =
          Exp.(
            asc(
              tuple_entries([
                labeled(
                  "var",
                  asc(string("get_acne"), Typ.unknown(Internal)),
                ),
                labeled("val", asc(bool(true), Typ.unknown(Internal))),
              ]),
              Typ.(
                prod_entries([
                  labeled("var", unknown(SynSwitch)),
                  labeled("val", unknown(SynSwitch)),
                ])
              ),
            )
          );
        check(
          match_result,
          "Labeled Tuple with casts",
          Matches({
            bindings: [
              ("b", Exp.(bool(true))),
              ("a", Exp.(string("get_acne"))),
            ],
            through_hole: false,
          }),
          matches(pat, expression),
        );
      },
    ),
    /* Each level of the pattern asked twice about the next. */
    test_case(
      "Nested tuples with label holes do not take exponential time",
      `Quick,
      () => {
        let nested = (entry, inner) =>
          Fn.apply_n_times(~n=60, inner => entry(inner), inner);
        let hole = (mk, labeled', inner) =>
          mk([labeled'(Label.empty_hole(), inner)]);
        let result = inner =>
          matches(
            nested(hole(Pat.tuple_entries, Pat.labeled'), inner),
            nested(
              v => Exp.tuple_entries([Exp.labeled("a", v)]),
              Exp.int(1),
            ),
          );
        check(match_result, "may match", IndetMatch, result(Pat.int(1)));
        check(match_result, "cannot", DoesNotMatch, result(Pat.int(2)));
      },
    ),
  ]
  @ Laws.tests
  @ QuickAndSlow.law(
      ~quick=4,
      ~parts=6,
      ~aims=BindingLaw.[qualified, multiple, reordered],
      ~count=300,
      "match_binds_what_it_should",
      BindingLaw.arb_case,
      BindingLaw.match_binds_what_it_should,
    )
  @ QuickAndSlow.law(
      ~quick=100,
      ~count=2000,
      ~aims=HoleMatchLaw.[decisive, undecided],
      "mismatch_beats_indet",
      HoleMatchLaw.arb_compound,
      HoleMatchLaw.mismatch_beats_indet,
    )
  @ QuickAndSlow.law(
      ~quick=100,
      ~count=2000,
      ~aims=HoleMatchLaw.[open_miss, tails, undecided],
      "list_lit_matches_like_cons",
      HoleMatchLaw.arb_list_match,
      HoleMatchLaw.list_lit_matches_like_cons,
    ),
);

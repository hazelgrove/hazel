open Poly;
let continue = x => x;
[@deriving (show({ with_path: false }), sexp, yojson)]
type any_t = DrvGrammar.any_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type exp_t = DrvGrammar.exp_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type exp_term = DrvGrammar.exp_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type pat_t = DrvGrammar.pat_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type pat_term = DrvGrammar.pat_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type typ_t = DrvGrammar.typ_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type typ_term = DrvGrammar.typ_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type tpat_t = DrvGrammar.tpat_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type tpat_term = DrvGrammar.tpat_term(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type type_hole = DrvGrammar.type_hole(IdTagged.IdTag.t);

/* What to put in place of a name that is quoted, `$x` */
type unquoted =
  | Name(Var.t)
  /* a term, which has to be of the sort that is quoted there */
  | Term(any_t)
  | NoTerm(type_hole);

/* A one-sided binding faces a blank pattern during partial grading. */
type binding =
  | Both(string, string)
  | Left(string)
  | Right(string);

module rec Any: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = any_t;

  let map_term:
    (
      ~f_exp: (exp_t => exp_t, exp_t) => exp_t=?,
      ~f_pat: (pat_t => pat_t, pat_t) => pat_t=?,
      ~f_typ: (typ_t => typ_t, typ_t) => typ_t=?,
      ~f_tpat: (tpat_t => tpat_t, tpat_t) => tpat_t=?,
      ~f_any: (any_t => any_t, any_t) => any_t=?,
      t
    ) =>
    t;

  let eq: (t, t, ~skip_hole: bool) => bool;

  let annotation_trace: t => IdTagged.annotation_trace;

  let sort: t => DrvSort.t;

  let map_quoted: (Var.t => unquoted, t) => t;
  let quoted_names: t => list(Var.t);
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = any_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_any=continue,
        x: t,
      ) => {
    let rec_call = (y: t): t =>
      switch (y) {
      | Exp(x) =>
        Exp(Exp.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any, x))
      | Pat(x) =>
        Pat(Pat.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any, x))
      | Typ(x) =>
        Typ(Typ.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any, x))
      | TPat(x) =>
        TPat(TPat.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any, x))
      };
    x |> f_any(rec_call);
  };

  let eq = (x: t, y: t, ~skip_hole: bool) =>
    switch (x, y) {
    | (Exp(e1), Exp(e2)) => Exp.eq(e1, e2, ~skip_hole)
    | (Exp(_), _) => false
    | (Pat(p1), Pat(p2)) => Pat.eq(p1, p2, ~skip_hole)
    | (Pat(_), _) => false
    | (Typ(t1), Typ(t2)) => Typ.eq(t1, t2, ~skip_hole)
    | (Typ(_), _) => false
    | (TPat(tp1), TPat(tp2)) => TPat.eq(tp1, tp2, ~skip_hole)
    | (TPat(_), _) => false
    };

  let annotation_trace = (any: t): IdTagged.annotation_trace => {
    let acc = ref(IdTagged.no_annotations);
    let f = (continue, t: IdTagged.t(_)) => {
      acc := IdTagged.trace_node(~leading_plus=false, acc^, t);
      continue(t);
    };
    let _ = map_term(~f_exp=f, ~f_pat=f, ~f_typ=f, ~f_tpat=f, any);
    acc^;
  };

  let map_quoted = (unquote: Var.t => unquoted, any: t): t => {
    /* `of_name` and `of_hole` make terms of the sort of the name, and `of_sort`
       finds the one of that sort. */
    let put = (x, ~of_name, ~of_hole, ~of_sort) =>
      switch (unquote(x)) {
      | Name(y) => of_name(y)
      | Term(any) =>
        Option.value(
          of_sort(any),
          ~default=of_hole(DrvGrammar.AbbrNotDrvTerm),
        )
      | NoTerm(hole) => of_hole(hole)
      };
    /* In each sort, no other form is a name that is quoted. */
    let f_exp = (continue, e: exp_t): exp_t =>
      switch (e.term) {
      | Quote(x) => {
          ...e,
          term:
            put(
              x,
              ~of_name=(x): exp_term => Quote(x),
              ~of_hole=(hole): exp_term => Hole(hole),
              ~of_sort=
                fun
                | Exp({ term, _ }) => Some(term)
                | Pat(_)
                | Typ(_)
                | TPat(_) => None,
            ),
        }
      | _ => continue(e)
      };
    let f_pat = (continue, p: pat_t): pat_t =>
      switch (p.term) {
      | Quote(x) => {
          ...p,
          term:
            put(
              x,
              ~of_name=(x): pat_term => Quote(x),
              ~of_hole=(hole): pat_term => Hole(hole),
              ~of_sort=
                fun
                | Pat({ term, _ }) => Some(term)
                | Exp(_)
                | Typ(_)
                | TPat(_) => None,
            ),
        }
      | _ => continue(p)
      };
    let f_typ = (continue, t: typ_t): typ_t =>
      switch (t.term) {
      | Quote(x) => {
          ...t,
          term:
            put(
              x,
              ~of_name=(x): typ_term => Quote(x),
              ~of_hole=(hole): typ_term => Hole(hole),
              ~of_sort=
                fun
                | Typ({ term, _ }) => Some(term)
                | Exp(_)
                | Pat(_)
                | TPat(_) => None,
            ),
        }
      | _ => continue(t)
      };
    let f_tpat = (continue, tp: tpat_t): tpat_t =>
      switch (tp.term) {
      | Quote(x) => {
          ...tp,
          term:
            put(
              x,
              ~of_name=(x): tpat_term => Quote(x),
              ~of_hole=(hole): tpat_term => Hole(hole),
              ~of_sort=
                fun
                | TPat({ term, _ }) => Some(term)
                | Exp(_)
                | Pat(_)
                | Typ(_) => None,
            ),
        }
      | _ => continue(tp)
      };
    map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, any);
  };

  let quoted_names = (any: t): list(Var.t) => {
    let names = ref([]);
    let note = x => {
      names := [x, ...names^];
      Name(x);
    };
    ignore(map_quoted(note, any));
    names^;
  };

  let sort = (any: t): DrvSort.t =>
    switch (any) {
    | Exp(_) => Exp
    | Pat(_) => Pat
    | Typ(_) => Typ
    | TPat(_) => TPat
    };
}
and Exp: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = exp_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = exp_t;

  let map_term:
    (
      ~f_exp: (exp_t => exp_t, exp_t) => exp_t=?,
      ~f_pat: (pat_t => pat_t, pat_t) => pat_t=?,
      ~f_typ: (typ_t => typ_t, typ_t) => typ_t=?,
      ~f_tpat: (tpat_t => tpat_t, tpat_t) => tpat_t=?,
      ~f_any: (any_t => any_t, any_t) => any_t=?,
      t
    ) =>
    t;

  let subst: (t, string, t) => t;
  let subst_pair: ((t, t), (string, string), t) => t;

  let eq: (t, t, ~skip_hole: bool) => bool;

  let eq_with_annotations: (t, t, ~skip_hole: bool) => bool;

  let mem_ctx: (t, list(t)) => bool;

  let subset_ctx: (list(t), list(t)) => bool;

  let eq_ctx: (list(t), list(t)) => bool;
  let eq_key: (~skip_hole: bool, t, t) => bool;
  let cons_ctx: (list(t), t) => list(t);
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = exp_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = exp_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_any=continue,
        x: t,
      ) => {
    let exp_map_term = Exp.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let pat_map_term = Pat.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let typ_map_term = Typ.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let any_map_term = Any.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let rec_call = ({ term, _ } as exp: t): t => {
      ...exp,
      term:
        switch (term) {
        | Hole(MultiHole(l)) =>
          Hole(MultiHole(List.map(~f=any_map_term, l)))
        | Hole(_) => term
        | Var(v) => Var(v)
        | Quote(s) => Quote(s)
        | Parens(e) => Parens(exp_map_term(e))
        | Val(e) => Val(exp_map_term(e))
        | Eval(e1, e2) => Eval(exp_map_term(e1), exp_map_term(e2))
        | Entail(e1, e2) => Entail(exp_map_term(e1), exp_map_term(e2))
        | Consistent(t1, t2) =>
          Consistent(typ_map_term(t1), typ_map_term(t2))
        | MatchedArrow(t1, t2) =>
          MatchedArrow(typ_map_term(t1), typ_map_term(t2))
        | MatchedProd(t1, t2) =>
          MatchedProd(typ_map_term(t1), typ_map_term(t2))
        | MatchedSum(t1, t2) =>
          MatchedSum(typ_map_term(t1), typ_map_term(t2))
        | Ctx(e) => Ctx(List.map(~f=exp_map_term, e))
        | Cons(e1, e2) => Cons(exp_map_term(e1), exp_map_term(e2))
        | Concat(e1, e2) => Concat(exp_map_term(e1), exp_map_term(e2))
        | Type(t) => Type(typ_map_term(t))
        | HasType(e, t) => HasType(exp_map_term(e), typ_map_term(t))
        | Syn(e, t) => Syn(exp_map_term(e), typ_map_term(t))
        | Ana(e, t) => Ana(exp_map_term(e), typ_map_term(t))
        | And(e1, e2) => And(exp_map_term(e1), exp_map_term(e2))
        | Or(e1, e2) => Or(exp_map_term(e1), exp_map_term(e2))
        | Impl(e1, e2) => Impl(exp_map_term(e1), exp_map_term(e2))
        | Truth => Truth
        | Falsity => Falsity
        | Tuple(es) => Tuple(List.map(~f=exp_map_term, es))
        | NumLit(n) => NumLit(n)
        | Neg(e) => Neg(exp_map_term(e))
        | BinOp(op, e1, e2) =>
          BinOp(op, exp_map_term(e1), exp_map_term(e2))
        | True => True
        | False => False
        | If(e1, e2, e3) =>
          If(exp_map_term(e1), exp_map_term(e2), exp_map_term(e3))
        | Let(p, e1, e2) =>
          Let(pat_map_term(p), exp_map_term(e1), exp_map_term(e2))
        | Fix(p, e) => Fix(pat_map_term(p), exp_map_term(e))
        | Fun(p, e) => Fun(pat_map_term(p), exp_map_term(e))
        | Ap(e1, e2) => Ap(exp_map_term(e1), exp_map_term(e2))
        | Pair(e1, e2) => Pair(exp_map_term(e1), exp_map_term(e2))
        | Triv => Triv
        | PrjL(e) => PrjL(exp_map_term(e))
        | PrjR(e) => PrjR(exp_map_term(e))
        | InjL(e) => InjL(exp_map_term(e))
        | InjR(e) => InjR(exp_map_term(e))
        | Case(e, p1, e1, p2, e2) =>
          Case(
            exp_map_term(e),
            pat_map_term(p1),
            exp_map_term(e1),
            pat_map_term(p2),
            exp_map_term(e2),
          )
        | Roll(e) => Roll(exp_map_term(e))
        | Unroll(e) => Unroll(exp_map_term(e))
        | ExpHole => ExpHole
        },
    };
    x |> f_exp(rec_call);
  };

  /* Keep the scope of each pattern the same for variable collection,
     renaming and substitution. Judgments, contexts and holes are opaque. */
  let rec map_vars = (~var, ~under, e: t): t => {
    let go = map_vars(~var, ~under);
    map_term(
      ~f_exp=
        (continue, e) => {
          let (term, rewrap: term => t) = IdTagged.unwrap(e);
          switch (term) {
          | Var(y) => var(y, e)
          | Let(p, def, body) =>
            let (p, body) = under(p, body);
            Let(p, go(def), body) |> rewrap;
          | Fix(p, body) =>
            let (p, body) = under(p, body);
            Fix(p, body) |> rewrap;
          | Fun(p, body) =>
            let (p, body) = under(p, body);
            Fun(p, body) |> rewrap;
          | Case(e, p, a, q, b) =>
            let (p, a) = under(p, a);
            let (q, b) = under(q, b);
            Case(go(e), p, a, q, b) |> rewrap;
          | Parens(_)
          | Tuple(_)
          | Neg(_)
          | BinOp(_)
          | If(_)
          | Ap(_)
          | Pair(_)
          | PrjL(_)
          | PrjR(_)
          | InjL(_)
          | InjR(_)
          | Roll(_)
          | Unroll(_) => continue(e)
          | Hole(_)
          | Quote(_)
          | Val(_)
          | Eval(_)
          | Entail(_)
          | Consistent(_)
          | MatchedArrow(_)
          | MatchedProd(_)
          | MatchedSum(_)
          | Ctx(_)
          | Cons(_)
          | Concat(_)
          | Type(_)
          | HasType(_)
          | Syn(_)
          | Ana(_)
          | And(_)
          | Or(_)
          | Impl(_)
          | Truth
          | Falsity
          | NumLit(_)
          | True
          | False
          | Triv
          | ExpHole => e
          };
        },
      e,
    );
  };

  let rec free_vars = e => {
    let names = ref(String.Set.empty);
    let var = (x, e) => {
      names := Set.add(names^, x);
      e;
    };
    let under = (p, body) => {
      names :=
        Set.union(names^, Set.diff(free_vars(body), Pat.bound_vars(p)));
      (p, body);
    };
    let _ = map_vars(~var, ~under, e);
    names^;
  };

  let rename_pat = (p, x, name) =>
    Pat.map_term(
      ~f_pat=
        (continue, p: pat_t) =>
          switch (IdTagged.term_of(p)) {
          | Var(y) when String.equal(x, y) => {
              ...p,
              term: Var(name),
            }
          | Hole(_) => p
          | Var(_)
          | Quote(_)
          | Parens(_)
          | Cast(_)
          | InjL(_)
          | InjR(_)
          | Pair(_) => continue(p)
          },
      ~f_typ=(_, t) => t,
      p,
    );

  /* What a variable becomes, and the free variables of that. */
  type replacement = {
    by: t => t,
    free: String.Set.t,
  };

  /* Replaces the free occurrences of the variables in [map], all at once.
     Renames a binder that would capture a variable of a replacement; [eq]
     does not see such renaming. */
  let rec replace = (map: String.Map.t(replacement), e: t): t => {
    let var = (y, e) =>
      switch (Map.find(map, y)) {
      | Some({ by, _ }) => by(e)
      | None => e
      };
    let under = (p, body) => {
      let bound = Pat.bound_vars(p);
      let reaching = Set.diff(free_vars(body), bound);
      let map = Map.filter_keys(map, ~f=Set.mem(reaching));
      let free =
        Map.data(map)
        |> List.map(~f=({ free, _ }) => free)
        |> Set.union_list((module String));
      let taken = Set.union_list((module String), [bound, free, reaching]);
      /* A renaming travels with the other substitutions. Its new name
         stays free in the replacement, so even a nested binder with that
         name cannot capture it. */
      let rename = ((p, map, taken), y) => {
        let name = Var.free_name(y, taken);
        let renamed = {
          by: e => {
            ...e,
            term: Var(name),
          },
          free: String.Set.singleton(name),
        };
        (
          rename_pat(p, y, name),
          Map.set(map, ~key=y, ~data=renamed),
          [name, ...taken],
        );
      };
      let (p, map, _) =
        Set.fold(
          Set.inter(bound, free),
          ~init=(p, map, Set.to_list(taken)),
          ~f=rename,
        );
      (p, Map.is_empty(map) ? body : replace(map, body));
    };
    map_vars(~var, ~under, e);
  };

  let replace_with = (v: t): replacement => {
    by: _ => v,
    free: free_vars(v),
  };

  let subst = (v: t, x: string, e: t): t =>
    replace(String.Map.singleton(x, replace_with(v)), e);

  let subst_pair = ((v1, v2), (x, y), e: t): t =>
    replace(
      String.Map.singleton(x, replace_with(v1))
      |> Map.set(~key=y, ~data=replace_with(v2)),
      e,
    );

  /* The first use of a missing binder determines its name. Names that
     already referred outside it must stay outside, even on a later use. */
  let infer_binder = (binder, outer) => {
    let inferred = ref(None);
    let outside = ref(String.Set.empty);
    (x, y) =>
      if (String.equal(binder, x)) {
        switch (inferred^) {
        | Some(name) => String.equal(name, y)
        | None =>
          inferred := Some(y);
          !Set.mem(outside^, y);
        };
      } else {
        outside := Set.add(outside^, y);
        !Option.exists(inferred^, ~f=String.equal(y)) && outer(x, y);
      };
  };

  let extend = (binding, outer) => {
    let flip = (f, x, y) => f(y, x);
    switch (binding) {
    | Left(x) => infer_binder(x, outer)
    | Right(y) => flip(infer_binder(y, flip(outer)))
    | Both(a, b) =>
      let pair = Alphas.singleton(a, b);
      (
        (x, y) =>
          switch (Alphas.are_alpha_equiv(~equal=String.equal, x, y, pair)) {
          | Equiv => true
          | NotEquiv => false
          | Free => outer(x, y)
          }
      );
    };
  };

  let rec eq_under = (same_name, x: t, y: t, ~skip_hole: bool) => {
    let eq = eq_under(same_name, ~skip_hole);
    let eq_body = ((p1, e1), (p2, e2)) =>
      Pat.pair_names(p1, p2, ~skip_hole)
      |> Option.exists(~f=names => {
           let same_name = List.fold_right(names, ~init=same_name, ~f=extend);
           eq_under(same_name, e1, e2, ~skip_hole);
         });
    switch (x |> IdTagged.term_of, y |> IdTagged.term_of) {
    | (Hole(_), _)
    | (_, Hole(_)) when skip_hole => true
    /* Bail out to structural equality on holes to avoid infinite loops in
       Bonsai cell updates (the [skip_hole] path short-circuits sooner). */
    | (Hole(_), _) => x == y
    | (Var(v1), Var(v2)) => same_name(v1, v2)
    | (Var(_), _) => false
    | (Quote(s1), Quote(s2)) => String.equal(s1, s2)
    | (Quote(_), _) => false
    | (Parens(e1), Parens(e2)) => eq(e1, e2)
    | (Parens(_), _) => false
    | (Val(e1), Val(e2)) => eq(e1, e2)
    | (Val(_), _) => false
    | (Eval(e11, e12), Eval(e21, e22)) => eq(e11, e21) && eq(e12, e22)
    | (Eval(_), _) => false
    | (Entail(e11, e12), Entail(e21, e22)) => eq(e11, e21) && eq(e12, e22)
    | (Entail(_), _) => false
    | (Consistent(t11, t12), Consistent(t21, t22)) =>
      Typ.eq(t11, t21, ~skip_hole) && Typ.eq(t12, t22, ~skip_hole)
    | (Consistent(_), _) => false
    | (MatchedArrow(t11, t12), MatchedArrow(t21, t22)) =>
      Typ.eq(t11, t21, ~skip_hole) && Typ.eq(t12, t22, ~skip_hole)
    | (MatchedArrow(_), _) => false
    | (MatchedProd(t11, t12), MatchedProd(t21, t22)) =>
      Typ.eq(t11, t21, ~skip_hole) && Typ.eq(t12, t22, ~skip_hole)
    | (MatchedProd(_), _) => false
    | (MatchedSum(t11, t12), MatchedSum(t21, t22)) =>
      Typ.eq(t11, t21, ~skip_hole) && Typ.eq(t12, t22, ~skip_hole)
    | (MatchedSum(_), _) => false
    | (Ctx(es1), Ctx(es2)) =>
      List.length(es1) == List.length(es2)
      && List.for_all2_exn(es1, es2, ~f=eq)
    | (Ctx(_), _) => false
    | (Cons(e11, e12), Cons(e21, e22)) => eq(e11, e21) && eq(e12, e22)
    | (Cons(_), _) => false
    | (Concat(e11, e12), Concat(e21, e22)) => eq(e11, e21) && eq(e12, e22)
    | (Concat(_), _) => false
    | (Type(t1), Type(t2)) => Typ.eq(t1, t2, ~skip_hole)
    | (Type(_), _) => false
    | (HasType(e1, t1), HasType(e2, t2)) =>
      eq(e1, e2) && Typ.eq(t1, t2, ~skip_hole)
    | (HasType(_), _) => false
    | (Syn(e1, t1), Syn(e2, t2)) =>
      eq(e1, e2) && Typ.eq(t1, t2, ~skip_hole)
    | (Syn(_), _) => false
    | (Ana(e1, t1), Ana(e2, t2)) =>
      eq(e1, e2) && Typ.eq(t1, t2, ~skip_hole)
    | (Ana(_), _) => false
    | (And(e11, e12), And(e21, e22)) => eq(e11, e21) && eq(e12, e22)
    | (And(_), _) => false
    | (Or(e11, e12), Or(e21, e22)) => eq(e11, e21) && eq(e12, e22)
    | (Or(_), _) => false
    | (Impl(e11, e12), Impl(e21, e22)) => eq(e11, e21) && eq(e12, e22)
    | (Impl(_), _) => false
    | (Truth, Truth) => true
    | (Truth, _) => false
    | (Falsity, Falsity) => true
    | (Falsity, _) => false
    | (Tuple(es1), Tuple(es2)) =>
      List.length(es1) == List.length(es2)
      && List.for_all2_exn(es1, es2, ~f=eq)
    | (Tuple(_), _) => false
    | (NumLit(n1), NumLit(n2)) => Util.Bigint.equal(n1, n2)
    | (NumLit(_), _) => false
    | (Neg(e1), Neg(e2)) => eq(e1, e2)
    | (Neg(_), _) => false
    | (BinOp(op1, e11, e12), BinOp(op2, e21, e22)) =>
      op1 == op2 && eq(e11, e21) && eq(e12, e22)
    | (BinOp(_), _) => false
    | (True, True) => true
    | (True, _) => false
    | (False, False) => true
    | (False, _) => false
    | (If(e1, e2, e3), If(e1', e2', e3')) =>
      eq(e1, e1') && eq(e2, e2') && eq(e3, e3')
    | (If(_), _) => false
    | (Let(p1, e11, e12), Let(p2, e21, e22)) =>
      eq(e11, e21) && eq_body((p1, e12), (p2, e22))
    | (Let(_), _) => false
    | (Fix(p1, e1), Fix(p2, e2)) => eq_body((p1, e1), (p2, e2))
    | (Fix(_), _) => false
    | (Fun(p1, e1), Fun(p2, e2)) => eq_body((p1, e1), (p2, e2))
    | (Fun(_), _) => false
    | (Ap(e11, e12), Ap(e21, e22)) => eq(e11, e21) && eq(e12, e22)
    | (Ap(_), _) => false
    | (Pair(e11, e12), Pair(e21, e22)) => eq(e11, e21) && eq(e12, e22)
    | (Pair(_), _) => false
    | (Triv, Triv) => true
    | (Triv, _) => false
    | (PrjL(e1), PrjL(e2)) => eq(e1, e2)
    | (PrjL(_), _) => false
    | (PrjR(e1), PrjR(e2)) => eq(e1, e2)
    | (PrjR(_), _) => false
    | (InjL(e1), InjL(e2)) => eq(e1, e2)
    | (InjL(_), _) => false
    | (InjR(e1), InjR(e2)) => eq(e1, e2)
    | (InjR(_), _) => false
    | (Case(e1, x1, e11, y1, e12), Case(e2, x2, e21, y2, e22)) =>
      eq(e1, e2)
      && eq_body((x1, e11), (x2, e21))
      && eq_body((y1, e12), (y2, e22))
    | (Case(_), _) => false
    | (Roll(e1), Roll(e2)) => eq(e1, e2)
    | (Roll(_), _) => false
    | (Unroll(e1), Unroll(e2)) => eq(e1, e2)
    | (Unroll(_), _) => false
    | (ExpHole, ExpHole) => true
    | (ExpHole, _) => false
    };
  };

  let eq = eq_under(String.equal);

  let eq_with_annotations = (x: t, y: t, ~skip_hole: bool): bool =>
    eq(~skip_hole, x, y)
    && IdTagged.equal_annotation_trace(
         Any.annotation_trace(Exp(x)),
         Any.annotation_trace(Exp(y)),
       );

  let mem_ctx = (p, ctx) => List.exists(ctx, ~f=eq(p, ~skip_hole=false));

  let subset_ctx = (ctx1, ctx2) => List.for_all(ctx1, ~f=mem_ctx(_, ctx2));

  let eq_ctx = (ctx1, ctx2) =>
    subset_ctx(ctx1, ctx2) && subset_ctx(ctx2, ctx1);

  let eq_key = (~skip_hole, p, p') => {
    let key = eq(~skip_hole);
    switch (IdTagged.term_of(p): term, IdTagged.term_of(p'): term) {
    | (HasType(a, _), HasType(b, _)) => key(a, b)
    | (Syn(a, _), Syn(b, _)) => key(a, b)
    | (Ana(a, _), Ana(b, _)) => key(a, b)
    /* Other hypotheses have no separate key. Only an equal hypothesis
       replaces one already in the set. */
    | _ => eq(~skip_hole=false, p, p')
    };
  };

  /* Add [p] to the context [ctx], in place of what [ctx] says about the same
     expression. The place it gets is only for display: a context is a set. */
  let cons_ctx = (ctx, p) => {
    let cmp = p' => show(p) < show(p');
    let rec insert =
      fun
      | [] => [p]
      | [hd, ...tl] when cmp(hd) => [p, hd, ...tl]
      | [hd, ...tl] => [hd, ...insert(tl)];
    ctx |> List.filter(~f=p' => !eq_key(~skip_hole=false, p, p')) |> insert;
  };
}
and Pat: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = pat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = pat_t;

  let map_term:
    (
      ~f_exp: (exp_t => exp_t, exp_t) => exp_t=?,
      ~f_pat: (pat_t => pat_t, pat_t) => pat_t=?,
      ~f_typ: (typ_t => typ_t, typ_t) => typ_t=?,
      ~f_tpat: (tpat_t => tpat_t, tpat_t) => tpat_t=?,
      ~f_any: (any_t => any_t, any_t) => any_t=?,
      t
    ) =>
    t;

  let bound_vars: t => String.Set.t;
  let pair_names: (t, t, ~skip_hole: bool) => option(list(binding));

  let eq: (t, t, ~skip_hole: bool) => bool;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = pat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = pat_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_any=continue,
        x: t,
      ) => {
    let pat_map_term = Pat.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let typ_map_term = Typ.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let any_map_term = Any.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let rec_call = ({ term, _ } as exp: t): t => {
      ...exp,
      term:
        switch (term) {
        | Hole(MultiHole(l)) =>
          Hole(MultiHole(List.map(~f=any_map_term, l)))
        | Hole(_) => term
        | Quote(s) => Quote(s)
        | Var(v) => Var(v)
        | Parens(p) => Parens(pat_map_term(p))
        | Cast(p, t) => Cast(pat_map_term(p), typ_map_term(t))
        | InjL(p) => InjL(pat_map_term(p))
        | InjR(p) => InjR(pat_map_term(p))
        | Pair(p1, p2) => Pair(pat_map_term(p1), pat_map_term(p2))
        },
    };
    x |> f_pat(rec_call);
  };

  let rec bound_vars = (p: pat_t): String.Set.t =>
    switch (IdTagged.term_of(p)) {
    | Var(x) => String.Set.singleton(x)
    | Parens(p)
    | Cast(p, _)
    | InjL(p)
    | InjR(p) => bound_vars(p)
    | Pair(p, q) => Set.union(bound_vars(p), bound_vars(q))
    | Hole(_)
    | Quote(_) => String.Set.empty
    };

  /* The names that two patterns bind, pairwise, if the patterns are equal up
     to those names. The last is first, as it shadows the others. */
  let rec pair_names = (x: t, y: t, ~skip_hole: bool) => {
    let go = pair_names(~skip_hole);
    let nothing_bound = equal => equal ? Some([]) : None;
    switch (x |> IdTagged.term_of, y |> IdTagged.term_of) {
    | (Hole(_), _) when skip_hole =>
      Some(Set.to_list(bound_vars(y)) |> List.map(~f=v => Right(v)))
    | (_, Hole(_)) when skip_hole =>
      Some(Set.to_list(bound_vars(x)) |> List.map(~f=v => Left(v)))
    /* Bail out to structural equality on holes to avoid infinite loops in
       Bonsai cell updates (the [skip_hole] path short-circuits sooner). */
    | (Hole(_), _) => nothing_bound(x == y)
    | (Quote(s1), Quote(s2)) => nothing_bound(String.equal(s1, s2))
    | (Quote(_), _) => None
    | (Var(v1), Var(v2)) => Some([Both(v1, v2)])
    | (Var(_), _) => None
    | (Parens(p1), Parens(p2)) => go(p1, p2)
    | (Parens(_), _) => None
    | (Cast(p1, t1), Cast(p2, t2)) =>
      Typ.eq(t1, t2, ~skip_hole) ? go(p1, p2) : None
    | (Cast(_), _) => None
    | (InjL(p1), InjL(p2)) => go(p1, p2)
    | (InjL(_), _) => None
    | (InjR(p1), InjR(p2)) => go(p1, p2)
    | (InjR(_), _) => None
    | (Pair(p1, q1), Pair(p2, q2)) =>
      Option.map2(go(p1, p2), go(q1, q2), ~f=(first, second) =>
        second @ first
      )
    | (Pair(_), _) => None
    };
  };

  let eq = (x, y, ~skip_hole) =>
    pair_names(x, y, ~skip_hole)
    |> Option.exists(
         ~f=
           List.for_all(
             ~f=
               fun
               | Both(v1, v2) => String.equal(v1, v2)
               | Left(_)
               | Right(_) => true,
           ),
       );
}
and Typ: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = typ_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = typ_t;

  let map_term:
    (
      ~f_exp: (exp_t => exp_t, exp_t) => exp_t=?,
      ~f_pat: (pat_t => pat_t, pat_t) => pat_t=?,
      ~f_typ: (typ_t => typ_t, typ_t) => typ_t=?,
      ~f_tpat: (tpat_t => tpat_t, tpat_t) => tpat_t=?,
      ~f_any: (any_t => any_t, any_t) => any_t=?,
      t
    ) =>
    t;

  let subst: (t, string, t) => t;

  let glb: (t, t) => t;
  /* Combine compatible observations of the same type, keeping the
     information each supplies at the other's blanks. */
  let fill: (t, t) => t;

  let eq: (t, t, ~skip_hole: bool) => bool;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = typ_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = typ_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_any=continue,
        x: t,
      ) => {
    let typ_map_term = Typ.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let tpat_map_term =
      TPat.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let any_map_term = Any.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let rec_call = ({ term, _ } as exp: t): t => {
      ...exp,
      term:
        switch (term) {
        | Hole(MultiHole(l)) =>
          Hole(MultiHole(List.map(~f=any_map_term, l)))
        | Hole(_) => term
        | Quote(s) => Quote(s)
        | Num => Num
        | Bool => Bool
        | Arrow(t1, t2) => Arrow(typ_map_term(t1), typ_map_term(t2))
        | Prod(t1, t2) => Prod(typ_map_term(t1), typ_map_term(t2))
        | Unit => Unit
        | Sum(t1, t2) => Sum(typ_map_term(t1), typ_map_term(t2))
        | Var(v) => Var(v)
        | Rec(tp, t) => Rec(tpat_map_term(tp), typ_map_term(t))
        | Parens(t) => Parens(typ_map_term(t))
        | TypHole => TypHole
        },
    };
    x |> f_typ(rec_call);
  };

  let bound_var = (tp: tpat_t): option(string) =>
    switch (IdTagged.term_of(tp)) {
    | Var(x) => Some(x)
    | Hole(_)
    | Quote(_) => None
    };

  /* Holes are skipped, as [subst] does not look inside them either. */
  let rec free_vars = (t: t): String.Set.t =>
    switch (IdTagged.term_of(t)) {
    | Var(x) => String.Set.singleton(x)
    | Rec(tp, body) =>
      Option.fold(bound_var(tp), ~init=free_vars(body), ~f=Set.remove)
    | Parens(t) => free_vars(t)
    | Arrow(t1, t2)
    | Prod(t1, t2)
    | Sum(t1, t2) => Set.union(free_vars(t1), free_vars(t2))
    | Hole(_)
    | Quote(_)
    | Num
    | Bool
    | Unit
    | TypHole => String.Set.empty
    };

  /* [subst(v, x, t)] replaces the free occurrences of [x] in [t] with [v].
     It renames a [rec] binder that would capture a free variable of [v];
     types are compared up to such renaming (see [eq]). */
  let rec subst = (v: t, x: string, e: t): t =>
    map_term(
      ~f_typ=
        (continue, e: t) =>
          switch (IdTagged.term_of(e)) {
          | Hole(_) => e
          | Var(y) => String.equal(x, y) ? v : e
          | Rec(tp, body) =>
            switch (bound_var(tp)) {
            | Some(y) when String.equal(x, y) => e
            | Some(y)
                when
                  Set.mem(free_vars(v), y) && Set.mem(free_vars(body), x) =>
              let taken = Set.union(free_vars(v), free_vars(body));
              let name = Var.free_name(y, Set.to_list(taken));
              let body = subst(IdTagged.fresh(Var(name): term), y, body);
              let tp: tpat_t = {
                ...tp,
                term: Var(name),
              };
              continue({
                ...e,
                term: Rec(tp, body),
              });
            | Some(_)
            | None => continue(e)
            }
          | Quote(_)
          | Num
          | Bool
          | Arrow(_)
          | Prod(_)
          | Unit
          | Sum(_)
          | Parens(_)
          | TypHole => continue(e)
          },
      ~f_tpat=(_, tp) => tp,
      e,
    );

  let fresh: term => t = IdTagged.fresh;

  /* Put the bodies of [rec a1. a2] and [rec b1. b2] under one binder name, so
     [eq] and [glb] can compare or combine them. Returns the name and the two
     renamed bodies. Keeps [a1] when that cannot capture anything ([a1] is not
     free in [b2]), so the result stays readable; otherwise renames both
     bodies to a fresh name. */
  let align_rec_binders =
      (a1: string, a2: t, b1: string, b2: t): (string, t, t) =>
    if (String.equal(a1, b1)) {
      (a1, a2, b2);
    } else if (!Set.mem(free_vars(b2), a1)) {
      (a1, a2, subst(fresh(Var(a1)), b1, b2));
    } else {
      let rep =
        Var.free_name(
          a1,
          Set.union(free_vars(a2), free_vars(b2)) |> Set.to_list,
        );
      let rep_var = fresh(Var(rep));
      (rep, subst(rep_var, a1, a2), subst(rep_var, b1, b2));
    };

  let rec eq = (x: t, y: t, ~skip_hole: bool) => {
    let eq = eq(~skip_hole);
    switch (x |> IdTagged.term_of, y |> IdTagged.term_of) {
    | (Hole(_), _)
    | (_, Hole(_)) when skip_hole => true
    /* Bail out to structural equality on holes to avoid infinite loops in
       Bonsai cell updates (the [skip_hole] path short-circuits sooner). */
    | (Hole(_), _) => x == y
    | (Quote(s1), Quote(s2)) => String.equal(s1, s2)
    | (Quote(_), _) => false
    | (Num, Num) => true
    | (Num, _) => false
    | (Bool, Bool) => true
    | (Bool, _) => false
    | (Arrow(t1, t2), Arrow(t1', t2')) => eq(t1, t1') && eq(t2, t2')
    | (Arrow(_), _) => false
    | (Prod(t1, t2), Prod(t1', t2')) => eq(t1, t1') && eq(t2, t2')
    | (Prod(_), _) => false
    | (Unit, Unit) => true
    | (Unit, _) => false
    | (Sum(t1, t2), Sum(t1', t2')) => eq(t1, t1') && eq(t2, t2')
    | (Sum(_), _) => false
    | (Var(v1), Var(v2)) => String.equal(v1, v2)
    | (Var(_), _) => false
    | (Rec({ term: Var(a1), _ }, a2), Rec({ term: Var(b1), _ }, b2)) =>
      let (_, a2, b2) = align_rec_binders(a1, a2, b1, b2);
      eq(a2, b2);
    | (Rec(_), _) => false
    | (Parens(t1), Parens(t2)) => eq(t1, t2)
    | (Parens(_), _) => false
    | (TypHole, TypHole) => true
    | (TypHole, _) => false
    };
  };

  let rec combine = (~fill_blanks, t1: t, t2: t): t => {
    let go = combine(~fill_blanks);
    switch (t1 |> IdTagged.term_of, t2 |> IdTagged.term_of) {
    /* In a partial match a blank accepts every type. In a gradual
       bound only the written unknown type has that role. */
    | (Hole(_), _) when fill_blanks => t2
    | (_, Hole(_)) when fill_blanks => t1
    | (Parens(a), Parens(b)) when fill_blanks => Parens(go(a, b)) |> fresh
    | (Parens(t1), _) => go(t1, t2)
    | (_, Parens(t2)) => go(t1, t2)
    /* [?] says nothing about a type, so the bound of [?] with any type, of
       whatever constructor, is that type: [?] is the identity of [glb]. */
    | (TypHole, _) => t2
    /* The same identity on the other side. */
    | (_, TypHole) => t1
    | (Arrow(t11, t12), Arrow(t21, t22)) =>
      Arrow(go(t11, t21), go(t12, t22)) |> fresh
    | (Prod(t11, t12), Prod(t21, t22)) =>
      Prod(go(t11, t21), go(t12, t22)) |> fresh
    | (Sum(t11, t12), Sum(t21, t22)) =>
      Sum(go(t11, t21), go(t12, t22)) |> fresh
    /* Take the glb of the bodies under a common binder (see
       [align_rec_binders]). A [rec] whose binder is not a [Var] (a hole or a
       quote) falls through to failure below: student terms always have [Var]
       binders. */
    | (Rec({ term: Var(a1), _ }, a2), Rec({ term: Var(b1), _ }, b2)) =>
      let (x, a2, b2) = align_rec_binders(a1, a2, b1, b2);
      Rec(IdTagged.fresh(Var(x): tpat_term), go(a2, b2)) |> fresh;
    | _ when eq(t1, t2, ~skip_hole=false) => t1
    | (
        Hole(_) | Quote(_) | Var(_) | Num | Bool | Arrow(_) | Prod(_) | Unit |
        Sum(_) |
        Rec(_),
        _,
      ) =>
      Hole(Invalid("Glb Failure")) |> fresh
    };
  };

  let glb = combine(~fill_blanks=false);
  let fill = combine(~fill_blanks=true);
}
and TPat: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = tpat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = tpat_t;

  let map_term:
    (
      ~f_exp: (exp_t => exp_t, exp_t) => exp_t=?,
      ~f_pat: (pat_t => pat_t, pat_t) => pat_t=?,
      ~f_typ: (typ_t => typ_t, typ_t) => typ_t=?,
      ~f_tpat: (tpat_t => tpat_t, tpat_t) => tpat_t=?,
      ~f_any: (any_t => any_t, any_t) => any_t=?,
      t
    ) =>
    t;

  let eq: (t, t, ~skip_hole: bool) => bool;
} = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type term = tpat_term;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = tpat_t;

  let map_term =
      (
        ~f_exp=continue,
        ~f_pat=continue,
        ~f_typ=continue,
        ~f_tpat=continue,
        ~f_any=continue,
        x: t,
      ) => {
    let any_map_term = Any.map_term(~f_exp, ~f_pat, ~f_typ, ~f_tpat, ~f_any);
    let rec_call = ({ term, _ } as exp: t): t => {
      ...exp,
      term:
        switch (term) {
        | Hole(MultiHole(l)) =>
          Hole(MultiHole(List.map(~f=any_map_term, l)))
        | Hole(_) => term
        | Quote(s) => Quote(s)
        | Var(v) => Var(v)
        },
    };
    x |> f_tpat(rec_call);
  };

  let eq = (x: t, y: t, ~skip_hole: bool) => {
    switch (x |> IdTagged.term_of, y |> IdTagged.term_of) {
    | (Hole(_), _)
    | (_, Hole(_)) when skip_hole => true
    /* Bail out to structural equality on holes to avoid infinite loops in
       Bonsai cell updates (the [skip_hole] path short-circuits sooner). */
    | (Hole(_), _) => x == y
    | (Quote(s1), Quote(s2)) => String.equal(s1, s2)
    | (Quote(_), _) => false
    | (Var(v1), Var(v2)) => String.equal(v1, v2)
    | (Var(_), _) => false
    };
  };
};

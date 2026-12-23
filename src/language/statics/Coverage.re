/* The pattern coverage checker implements a variant of Maranget's pattern matrix checker
   (see "Warnings for Pattern Matching", Maranget 2007).

   The main novelty here is that we handle holes following the developments in Yuan et al, OOPSLA 2023
   (the Peanut paper) + we handle unknowns in scrutinee types. */

open Util;

module Constraint = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t =
    | Truth
    | Hole(option(t))
    | BigInt(Bigint.t)
    | SInt(int)
    | Float(float)
    | String(string)
    | Ap(Constructor.t, option(t))
    | Tuple(list(t));

  let nil = Ap("nil", None);
  let cons = (hd, tl) => Ap("cons", Some(Tuple([hd, tl])));

  let true_ = Ap(Token.true_, None);
  let false_ = Ap(Token.false_, None);

  /* A constraint that matches any value of its type: coverage checking
     (and the type normalization it requires) is skippable. */
  let rec is_irrefutable =
    fun
    | Truth => true
    | Tuple(cs) => List.for_all(~f=is_irrefutable, cs)
    | Hole(_)
    | BigInt(_)
    | SInt(_)
    | Float(_)
    | String(_)
    | Ap(_) => false;

  let rec has_hole =
    fun
    | Hole(_) => true
    | Tuple(cs) => List.exists(~f=has_hole, cs)
    | Ap(_, arg) => Option.exists(~f=has_hole, arg)
    | Truth
    | BigInt(_)
    | SInt(_)
    | Float(_)
    | String(_) => false;
};

module Ctr = {
  module M = {
    // Ctrs are Constructors equipped with arities and a status.
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t = {
      ctr: Constructor.t,
      num_args: int,
      string_key: string,
    };

    let compare =
        (
          { ctr: _, num_args: _, string_key: string_key1 },
          { ctr: _, num_args: _, string_key: string_key2 },
        ) =>
      String.compare(string_key1, string_key2);

    include Comparator.Make({
      type nonrec t = t;
      let compare = compare;
      let sexp_of_t = sexp_of_t;
    });
  };

  include M;
  module Map = MapUtil.Make(M);
  module Set = Set.Make_using_comparator(M);

  let mk = (ctr, num_args) => {
    let string_key = string_of_int(num_args) ++ "~" ++ ctr;
    {
      ctr,
      num_args,
      string_key,
    };
  };
  let num_args_of = (ctr: t): int => ctr.num_args;

  // Ctrs for primitive types
  /* Names here should not be otherwise valid sum type constructor names.
     The prefixes keep primitive keys apart: a double quote for strings, f for
     floats, s for sints; ints are bare numerals. */
  let of_int = n => mk(Bigint.to_string(n), 0);
  let of_sint = n => mk("s" ++ string_of_int(n), 0);
  /* Keyed by `FloatUtil.bits`, as `Atom.equal` compares floats; the "f"
     matters since 0.0 has bits 0. */
  let of_float_bits = bits => mk("f" ++ Int64.to_string(bits), 0);
  let of_float = x => of_float_bits(FloatUtil.bits(x));
  let of_string = s => mk("\"" ++ s, 0); // don't need closing quote, just need to distinguish from others

  /* The inverse of one of the above, given a reader of the names it writes,
     with `None` for any ctr it didn't make. A reader can accept more than is
     written (e.g. "007", "+5", "0x10") and knows nothing of arguments, so the
     value has to be written as exactly `ctr` again. */
  let invert = (of_value: 'a => t, read: string => option('a), ctr: t) =>
    read(ctr.ctr) |> Option.filter(~f=x => compare(of_value(x), ctr) == 0);
  let after = (prefix, read, name) =>
    String.chop_prefix(name, ~prefix) |> Option.bind(~f=read);
  let int_of_ctr = invert(of_int, Bigint.of_string_opt);
  let sint_of_ctr = invert(of_sint, after("s", int_of_string_opt));
  let float_of_ctr = (ctr): option(float) =>
    invert(of_float_bits, after("f", Stdlib.Int64.of_string_opt), ctr)
    |> Option.map(~f=Int64.float_of_bits);
  let string_of_ctr = invert(of_string, after("\"", Option.some));
  let tuple_ctr = n => mk("tuple", n);
  let nil_ctr = mk("nil", 0);
  let cons_ctr = mk("cons", 1);
  let true_ctr = mk(Token.true_, 0);
  let false_ctr = mk(Token.false_, 0);

  // used when not all constructors have been seen to handle the unseen cases when a wildcard appears
  let default_ctr = mk("_", 0);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type arity = list(Typ.t);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type all_ctrs =
    | Unknown
    | Infinite
    | Finite(Map.t(arity));

  let arity_of = (ctr, all_ctrs: all_ctrs): arity => {
    let unknown_arity = () =>
      List.init(ctr.num_args, ~f=_ => Unknown(Internal) |> Typ.temp);
    switch (all_ctrs) {
    | Unknown
    | Infinite => unknown_arity()
    | Finite(all_ctrs) =>
      Map.find(all_ctrs, ctr)
      |> Option.value_or_thunk(~default=unknown_arity)
    };
  };

  let rec all_ctrs_of_typ = (~rec_count=0, ty: Typ.t): all_ctrs => {
    if (rec_count > 1000) {
      failwith("Recursion limit exceeded in all_ctrs_of_typ");
    };
    let all_ctrs_of_typ = all_ctrs_of_typ(~rec_count=rec_count + 1);
    switch (ty.term) {
    | Sum(map) =>
      Finite(
        map
        |> List.filter_map(
             ~f=
               fun
               | ConstructorMap.Variant(ctr, _, None) =>
                 Some((mk(ctr, 0), []))
               | Variant(ctr, _, Some(arg_ty)) =>
                 Some((mk(ctr, 1), [arg_ty]))
               | BadEntry(_) => None,
           )
        |> Map.of_list,
      )
    | Rec(_) =>
      switch (Typ.unroll(ty)) {
      | None => Unknown
      | Some(ty') => all_ctrs_of_typ(ty')
      }
    | Prod(elts) =>
      Finite(Map.singleton(tuple_ctr(List.length(elts)), elts))
    | ProofOf(_) => Infinite
    | TupLabel(_, ty) => Finite(Map.singleton(tuple_ctr(1), [ty]))
    | List(elt_ty) =>
      Finite(
        Map.of_alist_exn([
          (nil_ctr, []),
          (cons_ctr, [Prod([elt_ty, ty]) |> Typ.temp]),
        ]),
      )
    | Atom(Bool) =>
      Finite(Map.of_alist_exn([(true_ctr, []), (false_ctr, [])]))
    | Unknown(_) => Unknown
    | Atom(Int)
    | Atom(SInt) // technically sint and float are finite, but ya know
    | Atom(Float)
    | Atom(Nat)
    | Atom(String)
    | DrvQuoteTy(_)
    | Arrow(_)
    | Poly(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Var(_)
    /* Quoted-label patterns synthesize type Label(name); treat like other
       non-sum forms — not a constructor-exhaustion problem. Likewise a bare
       ExplicitNonlabel (e.g. from a pattern ascribed `(_)`) survives
       normalization. */
    | Label(_)
    | ExplicitNonlabel => Infinite
    | Parens(_)
    | Projector(_)
    | Sig(_) =>
      failwith(
        "all_ctrs_of_type called with a non-normalized type: " ++ Typ.show(ty),
      )
    };
  };

  let seen_all_ctrs = (seen_ctrs, all_ctrs: all_ctrs) => {
    switch (all_ctrs) {
    | Unknown => false
    | Infinite => false
    | Finite(all_ctrs) =>
      Map.for_alli(all_ctrs, ~f=(~key, ~data as _)
        /* `Core.` because `Set` is shadowed by `Ctr.Set` above. */
        => Core.Set.mem(seen_ctrs, key))
    };
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type redundant_rows = list(int);

module Matrix = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type col = Constraint.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type row = {
    idx: int, // retaining row index from original matrix when constructing submatrices
    cols: list(col),
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = list(row);

  let of_constraints = (xis: list(Constraint.t)): t => {
    List.mapi(
      ~f=
        (idx, xi) =>
          {
            idx,
            cols: [xi],
          },
      xis,
    );
  };

  let contains_row = (idx: int, m: t): bool =>
    List.exists(~f=(row: row) => row.idx == idx, m);

  let rev = (m: t): t => List.rev(m);
};

/* Holds Core sets, which carry comparator closures: do not derive eq or
   compare, or use `==` / `=`, on `Seen.t`. */
module Seen = {
  // [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    seen_ints: Bigint.Set.t,
    seen_sints: Int.Set.t,
    seen_floats: Int64.Set.t, // by `FloatUtil.bits`: -0.0 is not 0.0
    seen_strings: String.Set.t,
    seen_ctrs: Ctr.Set.t,
    seen_all_ctrs: bool,
    seen_truth: bool,
    seen_hole: bool,
    first_col_redundant_rows: redundant_rows,
  };

  let init: t = {
    seen_ints: Bigint.Set.empty,
    seen_sints: Int.Set.empty,
    seen_floats: Int64.Set.empty,
    seen_strings: String.Set.empty,
    seen_ctrs: Ctr.Set.empty,
    seen_all_ctrs: false,
    seen_truth: false,
    seen_hole: false,
    first_col_redundant_rows: [],
  };
};

module type UnseenPatternList = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type pat_t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t;

  let empty: t;

  let is_empty: t => bool;

  /* Whether values of the column type can have the constructor. A pattern
     ascribed `?` can put any constructor in any column.
     Here and below, the `Ctr.all_ctrs` are those of the column type: the
     caller has them, and listing them for each constructor of a large sum
     is slow. */
  let ctr_belongs: (Ctr.t, Typ.t, Ctr.all_ctrs) => bool;

  /* Prepend the constructor, which must belong to the column type, to the
     unseen pattern list, in place of its arguments. */
  let cons_ctr: (Ctr.t, Typ.t, Ctr.all_ctrs, t) => t;

  /* Adds a wildcard with the given status to the beginning of the list*/
  let cons_wild: t => t;

  /* A wildcard for each of the given columns */
  let wilds: list(Typ.t) => t;

  /*
   Generate and prepend the new item to the list based on the type of the column.
   */
  let cons_from_type: (Seen.t, Typ.t, Ctr.all_ctrs, Ctr.t, t) => t;

  /*
   Generate's a type's "default" constructor and adds it to the beginning of thhe
   unseen pattern list.
   */
  let cons_type_default: (Typ.t, Ctr.all_ctrs, Ctr.t, t) => t;

  /*The unseen list as a grammatical pattern*/
  let to_pat: t => Grammar.any_t(IdTagged.IdTag.t);
};

/* A list of expressions that represents an unseen pattern: one for each column
   of the matrix it was found in. So the list found under a constructor starts
   with that constructor's arguments, which `drop_args` relies on. */
module UnseenPatternList: UnseenPatternList = {
  open IdTagged.FreshGrammar.Pat;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type pat_t = Grammar.pat_t(IdTagged.IdTag.t);

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {pat: list(pat_t)};

  let empty = { pat: [] };

  let is_empty = unseen_pat => {
    switch (unseen_pat.pat) {
    | [] => true
    | _ => false
    };
  };

  let cons_pat_t = (pat: pat_t, unseen_pat: t) => {
    pat: [pat, ...unseen_pat.pat],
  };

  /* Removes the arguments of [ctr], the constructor this list was found under */
  let drop_args = (ctr: Ctr.t, unseen_pat: t) => {
    pat: List.drop(unseen_pat.pat, Ctr.num_args_of(ctr)),
  };

  /* How a value of [col_type] with the constructor [ctr] is written, given one
     pattern for each of its arguments, or `None` if no value of the type has
     it. Only a type whose constructors are known, or one of literals, can lack
     one: whatever stands at any other type is written `_`. */
  let value_of_ctr =
      (ctr: Ctr.t, col_type: Typ.t, all_ctrs: Ctr.all_ctrs)
      : option(list(pat_t) => pat_t) => {
    let hidden = Some(_ => wild());
    let literal = (value, to_pat) =>
      Option.map(value, ~f=(x, _) => to_pat(x));

    let lacks_ctr =
      switch (all_ctrs) {
      | Finite(ctrs) => !Ctr.Map.mem(ctrs, ctr)
      | Unknown
      | Infinite => false
      };

    if (Ctr.compare(ctr, Ctr.default_ctr) == 0) {
      // the values with none of the constructors seen
      hidden;
    } else if (lacks_ctr) {
      None;
    } else {
      switch (col_type.term) {
      | Sum(_) =>
        let pat_ctr = constructor(ctr.ctr, None);
        Some(
          (
            fun
            | [] => pat_ctr
            | [arg, ..._] => ap(pat_ctr, arg)
          ),
        );
      | Prod(_) => Some(elts => tuple(elts))
      | TupLabel(label_pos, _) =>
        let entry =
          switch (IdTagged.term_of(label_pos)) {
          | Label(name) => (value => tup_label(label(name), value))
          // Only `Label` names a label. Without a name to show, whatever the
          // type there is, the entry's value alone stands for the column.
          | _ => (value => value)
          };
        Some(
          (
            fun
            | [] => wild()
            | [value, ..._] => entry(value)
          ),
        );
      | List(_) =>
        Some(
          (
            fun
            | [] => list_lit([])
            | [arg, ..._] =>
              switch (IdTagged.term_of(arg)) {
              | Tuple([hd, tl]) => cons(hd, tl)
              // Only a pair names a head and a tail. Whatever else stands for
              // the two, `_ :: _` is the list it is an example of.
              | _ => cons(wild(), wild())
              }
          ),
        )
      | Atom(Bool) =>
        let value = Ctr.compare(ctr, Ctr.true_ctr) == 0;
        Some(_ => bool(value));
      | Atom(Int) => literal(Ctr.int_of_ctr(ctr), n => big_int(n))
      | Atom(SInt) => literal(Ctr.sint_of_ctr(ctr), n => sint(n))
      | Atom(Float) => literal(Ctr.float_of_ctr(ctr), x => float(x))
      | Atom(Nat) =>
        literal(
          Ctr.int_of_ctr(ctr) |> Option.filter(~f=Bigint.(n => n >= zero)), n =>
          nat(n)
        )
      | Atom(String) => literal(Ctr.string_of_ctr(ctr), s => string(s))
      | Unknown(_)
      | Rec(_)
      | Arrow(_)
      | Poly(_)
      | ProofOf(_)
      | DrvQuoteTy(_)
      | Var(_)
      | Label(_)
      | ExplicitNonlabel => hidden
      | Parens(_)
      | Projector(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Sig(_) =>
        failwith(
          "value_of_ctr called with a non-normalized type: "
          ++ Typ.show(col_type),
        )
      };
    };
  };

  let ctr_belongs = (ctr, col_type, all_ctrs) =>
    Option.is_some(value_of_ctr(ctr, col_type, all_ctrs));

  let cons_ctr =
      (ctr: Ctr.t, col_type: Typ.t, all_ctrs: Ctr.all_ctrs, unseen_pattern: t) => {
    let (args, rest) =
      List.split_n(unseen_pattern.pat, Ctr.num_args_of(ctr));
    switch (value_of_ctr(ctr, col_type, all_ctrs)) {
    | Some(value) => { pat: [value(args), ...rest] }
    | None =>
      failwith(
        "cons_ctr called with a constructor of another type: " ++ ctr.ctr,
      )
    };
  };

  let cons_wild = cons_pat_t(wild());

  let wilds = (col_tys: list(Typ.t)) => {
    pat: List.map(col_tys, ~f=_ => wild()),
  };

  let find_first_unseen_ctr = (seen_in_col: Seen.t, all_ctrs: Ctr.Map.t('a)) => {
    seen_in_col.seen_all_ctrs
      ? Ctr.default_ctr
      : Ctr.Map.keys(all_ctrs)
        |> List.find_exn(~f=ctr => !Set.mem(seen_in_col.seen_ctrs, ctr));
  };

  /* Adds a constructor of [col_type] that the list was not found under, with
     wildcards for its arguments */
  let cons_new_ctr =
      (ctr: Ctr.t, col_type: Typ.t, all_ctrs: Ctr.all_ctrs, unseen_pattern: t) =>
    cons_ctr(
      ctr,
      col_type,
      all_ctrs,
      Fn.apply_n_times(~n=Ctr.num_args_of(ctr), cons_wild, unseen_pattern),
    );

  /* Takes a type appends it to the start of the list. The list
     may receive additional modifications outside of just the type
     being appended. This behavior is type dependent*/
  let cons_from_type =
      (
        seen_in_col: Seen.t,
        col_type: Typ.t,
        all_ctrs: Ctr.all_ctrs,
        col_ctr: Ctr.t,
        unseen_pattern: t,
      )
      : t => {
    let rest = drop_args(col_ctr, unseen_pattern);

    switch (col_type.term) {
    | Sum(_)
    | Atom(Bool)
    | List(_) =>
      switch (all_ctrs) {
      | Unknown
      | Infinite => cons_wild(rest)
      | Finite(ctrs) =>
        cons_new_ctr(
          find_first_unseen_ctr(seen_in_col, ctrs),
          col_type,
          all_ctrs,
          rest,
        )
      }
    // these have one constructor, whose arguments hold what is unseen
    | Prod(_)
    | TupLabel(_) => cons_ctr(col_ctr, col_type, all_ctrs, unseen_pattern)
    | Atom(Int)
    | Atom(Nat) =>
      let rec first_unused_bigint = n => {
        let big_int = Bigint.of_int(n);
        Set.mem(seen_in_col.seen_ints, big_int)
          ? first_unused_bigint(n + 1) : Ctr.of_int(Bigint.of_int(n));
      };

      cons_ctr(first_unused_bigint(0), col_type, all_ctrs, rest);
    | Atom(SInt) =>
      let rec first_unused_sint = n => {
        Set.mem(seen_in_col.seen_sints, n)
          ? first_unused_sint(n + 1) : Ctr.of_sint(n);
      };

      cons_ctr(first_unused_sint(0), col_type, all_ctrs, rest);
    | Atom(Float) =>
      let rec first_unused_float = n => {
        Set.mem(seen_in_col.seen_floats, FloatUtil.bits(n))
          ? first_unused_float(n +. 1.) : Ctr.of_float(n);
      };

      cons_ctr(first_unused_float(0.), col_type, all_ctrs, rest);
    | Atom(String) =>
      let rec first_unused_str = n => {
        Set.mem(seen_in_col.seen_strings, n)
          ? first_unused_str(n ++ "*") : Ctr.of_string(n);
      };

      cons_ctr(first_unused_str(""), col_type, all_ctrs, rest);
    | Unknown(_)
    | Rec(_)
    | Arrow(_)
    | Poly(_)
    | ProofOf(_)
    | DrvQuoteTy(_)
    | Var(_)
    | Label(_)
    | ExplicitNonlabel => cons_wild(rest)
    | Parens(_)
    | Projector(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) =>
      failwith(
        "cons_from_type called with a non-normalized type: "
        ++ Typ.show(col_type),
      )
    };
  };

  let cons_type_default =
      (
        col_type: Typ.t,
        all_ctrs: Ctr.all_ctrs,
        col_ctr: Ctr.t,
        unseen_pattern: t,
      ) => {
    let rest = drop_args(col_ctr, unseen_pattern);

    switch (col_type.term) {
    | Sum(_) =>
      switch (all_ctrs) {
      | Unknown
      | Infinite => cons_wild(rest)
      | Finite(ctrs) =>
        cons_new_ctr(
          Ctr.Map.min_elt_exn(ctrs) |> fst,
          col_type,
          all_ctrs,
          rest,
        )
      }
    | Atom(Bool) => cons_new_ctr(Ctr.false_ctr, col_type, all_ctrs, rest)
    | Prod(_)
    | TupLabel(_) => cons_ctr(col_ctr, col_type, all_ctrs, unseen_pattern)
    | List(_)
    | Unknown(_)
    | Atom(Int | Nat | SInt | Float | String)
    | Rec(_)
    | Arrow(_)
    | Poly(_)
    | ProofOf(_)
    | DrvQuoteTy(_)
    | Var(_)
    | Label(_)
    | ExplicitNonlabel => cons_wild(rest)
    | Parens(_)
    | Projector(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_) =>
      failwith(
        "prepend_from_type called with a non-normalized type: "
        ++ Typ.show(col_type),
      )
    };
  };

  let to_pat = (unseen_pattern: t) => {
    let pat_list = unseen_pattern.pat;
    Grammar.Pat(
      switch (List.length(pat_list)) {
      | 1 => List.hd_exn(pat_list)
      | 0 => wild()
      | _ => tuple(pat_list)
      },
    );
  };
};

module Submatrices = {
  // [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    /* by the constructors that belong to the column's type */
    ctrs: Ctr.Map.t(Matrix.t),
    /* by the others: no value has them, so they neither leave a case missing
       nor give an example, and only tell which rows repeat earlier ones */
    foreign_ctrs: Ctr.Map.t(Matrix.t),
    first_col_exhaustive: bool,
    first_col_redundant_rows: redundant_rows,
    seen_data: Seen.t,
  };

  let rev = (s: t): t => {
    ...s,
    ctrs: Ctr.Map.map(s.ctrs, ~f=Matrix.rev),
    foreign_ctrs: Ctr.Map.map(s.foreign_ctrs, ~f=Matrix.rev),
  };

  let empty = {
    ctrs: Ctr.Map.empty,
    foreign_ctrs: Ctr.Map.empty,
    first_col_exhaustive: false,
    first_col_redundant_rows: [],
    seen_data: Seen.init,
  };

  let add_redundant_row_if = (cond: bool, idx: int, redundant_rows) =>
    if (cond) {
      [idx, ...redundant_rows];
    } else {
      redundant_rows;
    };

  // data accumulation pass over the first column of the matrix
  let seen =
      (
        ~hole_rows: Int.Set.t=Int.Set.empty,
        m: Matrix.t,
        all_ctrs: Ctr.all_ctrs,
      )
      : Seen.t => {
    let seen' = (seen: Seen.t, row: Matrix.row) => {
      let updated =
        switch (row.cols) {
        | [] => seen
        | [BigInt(n), ..._] => {
            ...seen,
            seen_ints: Set.add(seen.seen_ints, n),
            first_col_redundant_rows:
              add_redundant_row_if(
                Set.mem(seen.seen_ints, n) || seen.seen_truth,
                row.idx,
                seen.first_col_redundant_rows,
              ),
          }
        | [SInt(n), ..._] => {
            ...seen,
            seen_sints: Set.add(seen.seen_sints, n),
            first_col_redundant_rows:
              add_redundant_row_if(
                Set.mem(seen.seen_sints, n) || seen.seen_truth,
                row.idx,
                seen.first_col_redundant_rows,
              ),
          }
        | [Float(x), ..._] => {
            ...seen,
            seen_floats: seen.seen_floats |> Set.add(_, FloatUtil.bits(x)),
            first_col_redundant_rows:
              add_redundant_row_if(
                Set.mem(seen.seen_floats, FloatUtil.bits(x))
                || seen.seen_truth,
                row.idx,
                seen.first_col_redundant_rows,
              ),
          }
        | [String(s), ..._] => {
            ...seen,
            seen_strings: seen.seen_strings |> Set.add(_, s),
            first_col_redundant_rows:
              add_redundant_row_if(
                Set.mem(seen.seen_strings, s) || seen.seen_truth,
                row.idx,
                seen.first_col_redundant_rows,
              ),
          }
        | [Tuple(elts), ..._] =>
          let ctr = Ctr.tuple_ctr(List.length(elts));
          let seen_ctrs = Set.add(seen.seen_ctrs, ctr);
          let seen_all_ctrs =
            seen.seen_all_ctrs || Ctr.seen_all_ctrs(seen_ctrs, all_ctrs);
          {
            ...seen,
            seen_ctrs,
            seen_all_ctrs,
            first_col_redundant_rows:
              add_redundant_row_if(
                Set.mem(seen.seen_ctrs, ctr) || seen.seen_truth,
                row.idx,
                seen.first_col_redundant_rows,
              ),
          };
        | [Ap(c, arg), ..._] =>
          let ctr =
            Ctr.mk(
              c,
              switch (arg) {
              | Some(_) => 1
              | None => 0
              },
            );
          let seen_ctrs = Set.add(seen.seen_ctrs, ctr);
          let seen_all_ctrs =
            seen.seen_all_ctrs || Ctr.seen_all_ctrs(seen_ctrs, all_ctrs);
          {
            ...seen,
            seen_ctrs,
            seen_all_ctrs,
            first_col_redundant_rows:
              add_redundant_row_if(
                Set.mem(seen.seen_ctrs, ctr) || seen.seen_truth,
                row.idx,
                seen.first_col_redundant_rows,
              ),
          };
        | [Truth, ..._] => {
            ...seen,
            seen_truth: true,
            first_col_redundant_rows:
              add_redundant_row_if(
                seen.seen_truth || seen.seen_all_ctrs,
                row.idx,
                seen.first_col_redundant_rows,
              ),
          }
        | [Hole(_), ..._] => {
            ...seen,
            seen_hole: true,
            first_col_redundant_rows:
              add_redundant_row_if(
                seen.seen_truth || seen.seen_all_ctrs,
                row.idx,
                seen.first_col_redundant_rows,
              ),
          }
        };
      Set.mem(hole_rows, row.idx)
        ? {
          ...seen,
          first_col_redundant_rows: updated.first_col_redundant_rows,
        }
        : updated;
    };
    List.fold_left(
      ~f=(seen, row: Matrix.row) => {seen'(seen, row)},
      ~init=Seen.init,
      m,
    );
  };

  let add_row =
      (idx: int, cols: list(Matrix.col), data: option(Matrix.t))
      : option(Matrix.t) =>
    switch (data) {
    | Some(matrix) =>
      Some([
        {
          idx,
          cols,
        },
        ...matrix,
      ])
    | None =>
      Some([
        {
          idx,
          cols,
        },
      ])
    };

  let add_col = (cols, cons) => {
    [cons, ...cols];
  };

  let update_ctrs =
      (
        ctr: Ctr.t,
        idx: int,
        cols: list(Matrix.col),
        ctrs: Ctr.Map.t(Matrix.t),
      )
      : Ctr.Map.t(Matrix.t) => {
    Ctr.Map.change(ctrs, ctr, ~f=add_row(idx, cols));
  };

  let of_matrix =
      (
        ~hole_rows: Int.Set.t=Int.Set.empty,
        m: Matrix.t,
        col_type: Typ.t,
        all_ctrs: Ctr.all_ctrs,
      )
      : t => {
    let seen_data = seen(~hole_rows, m, all_ctrs);
    let { seen_all_ctrs, seen_truth, seen_hole, first_col_redundant_rows, _ }: Seen.t = seen_data;
    /* In redundancy mode (~hole_rows non-empty), a hole row not already
       covered in this column cannot become redundant in a submatrix and never
       covers later rows, so drop it; collect expansion constructors from all
       remaining rows so wildcards expand into every constructor they match. */
    let (m, expand) =
      if (Set.is_empty(hole_rows)) {
        (m, seen_data);
      } else {
        let redundant_set = Int.Set.of_list(first_col_redundant_rows);
        let m =
          List.filter(m, ~f=(row: Matrix.row) =>
            !Set.mem(hole_rows, row.idx) || Set.mem(redundant_set, row.idx)
          );
        (m, seen(m, all_ctrs));
      };
    let { seen_ints, seen_sints, seen_floats, seen_strings, seen_ctrs, _ }: Seen.t = expand;

    let include_default =
      switch (all_ctrs) {
      | Unknown => true
      | Infinite => true
      | Finite(_) => !seen_all_ctrs
      };

    let ctr_set_of_list = (to_ctr, elts) => {
      Ctr.Set.of_list(List.map(~f=to_ctr, elts));
    };

    let submatrices = {
      open Matrix;

      let submatrix = (submatrices, row: Matrix.row) => {
        switch (row.cols) {
        | [] => submatrices
        | [SInt(n), ...cols] => {
            ...submatrices,
            ctrs:
              update_ctrs(Ctr.of_sint(n), row.idx, cols, submatrices.ctrs),
          }
        | [BigInt(n), ...cols] => {
            ...submatrices,
            ctrs:
              update_ctrs(Ctr.of_int(n), row.idx, cols, submatrices.ctrs),
          }
        | [Float(x), ...cols] => {
            ...submatrices,
            ctrs:
              update_ctrs(Ctr.of_float(x), row.idx, cols, submatrices.ctrs),
          }
        | [String(s), ...cols] => {
            ...submatrices,
            ctrs:
              update_ctrs(Ctr.of_string(s), row.idx, cols, submatrices.ctrs),
          }
        | [Tuple(xis), ...cols] =>
          let cols' = List.map(~f=cons => {cons}, xis) @ cols;
          {
            ...submatrices,
            ctrs:
              update_ctrs(
                Ctr.tuple_ctr(List.length(xis)),
                row.idx,
                cols',
                submatrices.ctrs,
              ),
          };
        | [Ap(c, arg), ...cols] =>
          let (ctr, cols') =
            switch (arg) {
            | Some(cons) => (Ctr.mk(c, 1), add_col(cols, cons))
            | None => (Ctr.mk(c, 0), cols)
            };
          {
            ...submatrices,
            ctrs: update_ctrs(ctr, row.idx, cols', submatrices.ctrs),
          };
        | [Truth | Hole(_), ...cols] =>
          // holes act like truth for the purposes of exhaustiveness checking
          // update all submatrices for seen ctrs
          let update_ctrs_with_truth = (seen_ctrs, ctrs) =>
            Set.fold(
              seen_ctrs,
              ~init=ctrs,
              ~f=(ctrs, ctr) => {
                let num_args = Ctr.num_args_of(ctr);
                let cols =
                  List.init(num_args, ~f=_ => Constraint.Truth) @ cols;
                update_ctrs(ctr, row.idx, cols, ctrs);
              },
            );

          // update seen ctrs, ints, sints, floats, and strings to be truths
          let ctrs =
            update_ctrs_with_truth(seen_ctrs, submatrices.ctrs)
            |> update_ctrs_with_truth(
                 ctr_set_of_list(
                   elt => {Ctr.of_int(elt)},
                   Set.to_list(seen_ints),
                 ),
               )
            |> update_ctrs_with_truth(
                 ctr_set_of_list(
                   elt => {Ctr.of_sint(elt)},
                   Set.to_list(seen_sints),
                 ),
               )
            |> update_ctrs_with_truth(
                 ctr_set_of_list(
                   Ctr.of_float_bits,
                   Set.to_list(seen_floats),
                 ),
               )
            |> update_ctrs_with_truth(
                 ctr_set_of_list(
                   elt => {Ctr.of_string(elt)},
                   Set.to_list(seen_strings),
                 ),
               );

          let ctrs =
            include_default
              ? update_ctrs(Ctr.default_ctr, row.idx, cols, ctrs) : ctrs;

          {
            ...submatrices,
            ctrs,
          };
        };
      };

      List.fold_left(~f=(sm, row) => {submatrix(sm, row)}, ~init=empty, m);
    };

    let submatrices = rev(submatrices); // needed so that rows show up in order for redundancy checking

    let first_col_exhaustive =
      switch (all_ctrs) {
      | Unknown => true
      | Infinite => seen_truth || seen_hole
      | Finite(_) => seen_truth || seen_hole || seen_all_ctrs
      };

    let (ctrs, foreign_ctrs) =
      Ctr.Map.partitioni_tf(submatrices.ctrs, ~f=(~key as ctr, ~data as _) =>
        UnseenPatternList.ctr_belongs(ctr, col_type, all_ctrs)
      );

    {
      ctrs,
      foreign_ctrs,
      first_col_exhaustive,
      first_col_redundant_rows,
      seen_data,
    };
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type result = {
  is_exhaustive: bool,
  unseen_pattern: UnseenPatternList.t,
  redundant_rows,
};

module type CheckMatrix = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type exhaustiveness =
    | Exhaustive
    | Inexhaustive(Any.t);

  type t = {
    exhaustiveness,
    redundant_rows,
  };

  let check: (list(Constraint.t), Typ.t) => t;
};

module CheckMatrix: CheckMatrix = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type exhaustiveness =
    | Exhaustive
    | Inexhaustive(Any.t);

  type t = {
    exhaustiveness,
    redundant_rows,
  };

  let extend_empty_unseen_pat =
      (
        ctr: Ctr.t,
        first_col_exhaustive: bool,
        first_col_ty: Typ.t,
        all_ctrs: Ctr.all_ctrs,
        seen_data: Seen.t,
      ) =>
    if (first_col_exhaustive) {
      UnseenPatternList.cons_type_default(
        first_col_ty,
        all_ctrs,
        ctr,
        UnseenPatternList.empty,
      );
    } else {
      UnseenPatternList.cons_from_type(
        seen_data,
        first_col_ty,
        all_ctrs,
        ctr,
        UnseenPatternList.empty,
      );
    };

  let extend_unseen_pat =
      (
        ctr: Ctr.t,
        first_col_ty: Typ.t,
        all_ctrs: Ctr.all_ctrs,
        seen_data: Seen.t,
        is_still_exhaustive: bool,
        first_col_exhaustive: bool,
        (is_submatrix_exhaustive, submatrix_unseen_pattern): (
          bool,
          UnseenPatternList.t,
        ),
        unseen_pattern: UnseenPatternList.t,
      ) =>
    // update the unseen list based on exhaustiveness
    if (is_still_exhaustive && !first_col_exhaustive) {
      // if the following column did not break exhaustiveness, but this one does,
      // we place the unseen value into the list
      UnseenPatternList.cons_from_type(
        seen_data,
        first_col_ty,
        all_ctrs,
        ctr,
        submatrix_unseen_pattern,
      );
    } else if (is_still_exhaustive && first_col_exhaustive) {
      // If the following column did not break exhaustiveness,
      // and this one also doesn't, use the default unseen value
      // for the type
      UnseenPatternList.cons_type_default(
        first_col_ty,
        all_ctrs,
        ctr,
        submatrix_unseen_pattern,
      );
    } else if (!is_submatrix_exhaustive) {
      // otherwise, we just use a default/known to exist ctr
      // from an inexhaustive pattern.
      // This effectively builds a chain of "known" values that
      // are already in a pattern, so we don't have to "make stuff up".
      UnseenPatternList.cons_ctr(
        ctr,
        first_col_ty,
        all_ctrs,
        submatrix_unseen_pattern,
      );
    } else {
      unseen_pattern;
    };

  // We assume col_tys is already normalized.
  let rec check_matrix =
          (
            ~hole_rows: Int.Set.t=Int.Set.empty,
            m: Matrix.t,
            col_tys: list(Typ.t),
          )
          : result => {
    switch (col_tys) {
    | [] => failwith("Empty column types.")
    | [first_col_ty, ...rem_col_tys] =>
      /* A recursive type has the constructors of the type it unrolls to, which
         need not be a sum: `type R = (Bool, [R])` has a tuple. One with no
         unrolling stays a `Rec`, whose constructors are unknown. */
      let first_col_ty =
        Typ.unroll(first_col_ty) |> Option.value(~default=first_col_ty);
      switch (Ctr.all_ctrs_of_typ(first_col_ty)) {
      | Finite(map) when Ctr.Map.is_empty(map) =>
        /* No constructors (e.g. Void): no value of this type can exist, so
           every row is unreachable and the match is vacuously exhaustive. */
        {
          is_exhaustive: true,
          unseen_pattern: UnseenPatternList.wilds(col_tys),
          redundant_rows: List.map(m, ~f=(row: Matrix.row) => row.idx),
        }
      | all_ctrs =>
        let Submatrices.{
          ctrs,
          foreign_ctrs,
          first_col_exhaustive,
          first_col_redundant_rows,
          seen_data,
        } =
          Submatrices.of_matrix(~hole_rows, m, first_col_ty, all_ctrs);

        let col_tys_of = ctr => Ctr.arity_of(ctr, all_ctrs) @ rem_col_tys;

        // a row stays redundant if it is so in each submatrix it is in
        let still_redundant =
            (submatrix, submatrix_redundant_rows, redundant_rows) =>
          List.filter(redundant_rows, ~f=idx =>
            !Matrix.contains_row(idx, submatrix)
            || List.mem(submatrix_redundant_rows, idx, ~equal=Int.equal)
          );

        let (is_exhaustive, unseen_pattern, redundant_rows) =
          Ctr.Map.fold(
            ctrs,
            ~init=(
              true, // fold initialized to true regardless of current column so unseen checks work.
              // stays if no row has a constructor of the type: any value will do
              UnseenPatternList.wilds(col_tys),
              first_col_redundant_rows,
            ),
            ~f=(
                 ~key as ctr,
                 ~data as submatrix,
                 (is_exhaustive, unseen_pattern, redundant_rows),
               ) => {
            // for each submatrix, recursively check_matrix, computing the col_tys based
            // on the first_col_ty and the constructor name.
            switch (col_tys_of(ctr)) {
            | [] =>
              let unseen_pattern' =
                extend_empty_unseen_pat(
                  ctr,
                  first_col_exhaustive,
                  first_col_ty,
                  all_ctrs,
                  seen_data,
                );
              (is_exhaustive, unseen_pattern', redundant_rows);
            | [_, ..._] as col_tys =>
              let {
                is_exhaustive: is_submatrix_exhaustive,
                unseen_pattern: submatrix_unseen_pattern,
                redundant_rows: submatrix_redundant_rows,
              } =
                check_matrix(~hole_rows, submatrix, col_tys);

              let is_still_exhaustive =
                is_exhaustive && is_submatrix_exhaustive;

              let unseen_pattern' =
                extend_unseen_pat(
                  ctr,
                  first_col_ty,
                  all_ctrs,
                  seen_data,
                  is_still_exhaustive,
                  first_col_exhaustive,
                  (is_submatrix_exhaustive, submatrix_unseen_pattern),
                  unseen_pattern,
                );

              let redundant_rows =
                still_redundant(
                  submatrix,
                  submatrix_redundant_rows,
                  redundant_rows,
                );

              (is_still_exhaustive, unseen_pattern', redundant_rows);
            }
          });

        let redundant_rows =
          Ctr.Map.fold(
            foreign_ctrs,
            ~init=redundant_rows,
            ~f=(~key as ctr, ~data as submatrix, redundant_rows) =>
            switch (col_tys_of(ctr)) {
            | [] => redundant_rows
            | [_, ..._] as col_tys =>
              still_redundant(
                submatrix,
                check_matrix(~hole_rows, submatrix, col_tys).redundant_rows,
                redundant_rows,
              )
            }
          );

        {
          is_exhaustive: is_exhaustive && first_col_exhaustive,
          unseen_pattern,
          redundant_rows,
        };
      };
    };
  };

  // IMPORTANT: ty should already be fully normalized.
  let check = (xis: list(Constraint.t), ty: Typ.t): t => {
    let m = Matrix.of_constraints(xis);
    let { is_exhaustive, unseen_pattern, redundant_rows: rows } =
      check_matrix(m, [ty]);
    /* A row is redundant only "if that branch will never be matched no matter
       how the pattern holes are filled" (Yuan et al., OOPSLA 2023, Theorem 4.10):
       its own holes count as wildcards, and those of the rows before it as
       refuted. Rows in [hole_rows] are checked against earlier complete rows
       without covering later ones, in a single pass. */
    let hole_rows =
      List.filter_map(m, ~f=(row: Matrix.row) =>
        List.exists(row.cols, ~f=Constraint.has_hole) ? Some(row.idx) : None
      )
      |> Int.Set.of_list;
    let redundant_rows =
      Set.is_empty(hole_rows)
        ? rows : check_matrix(~hole_rows, m, [ty]).redundant_rows;
    {
      exhaustiveness:
        is_exhaustive
          ? Exhaustive
          : Inexhaustive(UnseenPatternList.to_pat(unseen_pattern)),
      redundant_rows,
    };
  };
};

let check = CheckMatrix.check;

/* The pattern coverage checker implements a variant of Maranget's pattern matrix checker
   (see "Warnings for Pattern Matching", Maranget 2007).

   The main novelty here is that we handle holes following the developments in Yuan et al, OOPSLA 2023
   (the Peanut paper). A `?` in the scrutinee's type is what the patterns say of that
   place, before the matrix is made (CoverageTyp). At one that is left there are always
   more constructors than were seen, as at Int. */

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

  /* Whether some part of it is a hole. A value matches only if it matches each
     part, so it may then miss any value. */
  let rec may_miss =
    fun
    | Hole(_) => true
    | Tuple(cs) => List.exists(~f=may_miss, cs)
    | Ap(_, arg) => Option.exists(~f=may_miss, arg)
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
  let is_default = ctr => compare(ctr, default_ctr) == 0;

  /* Share each column and its argument columns across every branch that
     reaches them. Unfold on demand so recursive types have finite tables. */
  type col_ty = Lazy.t((Typ.t, Typ.t, bool, all_ctrs))
  and all_ctrs =
    | Infinite
    | Finite(Map.t(list(col_ty)));

  /* A missing variant is no witness of a missing case, but it can
     reach a later arm. A sum without one is closed, even when empty. */
  let open_sum = (ty: Typ.t) =>
    switch (Typ.written_term(ty)) {
    | Sum(entries) => ConstructorMap.has_bad_entry(entries)
    /* Only a sum can have an unwritten variant. */
    | _ => false
    };

  let rec col_ty = (ctx, ty: Typ.t): col_ty =>
    lazy({
      let head = Typ.head(ctx, ty);
      (ty, head, open_sum(head), all_ctrs_of_typ(ctx, head));
    })
  and all_ctrs_of_typ = (ctx, ty: Typ.t): all_ctrs => {
    let col_ty = col_ty(ctx);
    switch (Typ.written_term(ty)) {
    | Sum(map) =>
      Finite(
        map
        |> List.filter_map(
             ~f=
               fun
               | ConstructorMap.Variant(ctr, _, None) =>
                 Some((mk(ctr, 0), []))
               | Variant(ctr, _, Some(arg_ty)) =>
                 Some((mk(ctr, 1), [col_ty(arg_ty)]))
               | BadEntry(_) => None,
           )
        |> Map.of_list,
      )
    | Prod(elts) =>
      Finite(
        Map.singleton(
          tuple_ctr(List.length(elts)),
          List.map(
            ~f=entry => col_ty(Typ.strip_wrappers(TupleEntry.value(entry))),
            elts,
          ),
        ),
      )
    | List(elt_ty) =>
      Finite(
        Map.of_alist_exn([
          (nil_ctr, []),
          (
            cons_ctr,
            [
              Prod([Unlabeled(elt_ty), Unlabeled(ty)]) |> Typ.temp |> col_ty,
            ],
          ),
        ]),
      )
    | Atom(Bool) =>
      Finite(Map.of_alist_exn([(true_ctr, []), (false_ctr, [])]))
    | Unknown(_)
    | Atom(Int)
    | Atom(SInt) // technically sint and float are finite, but ya know
    | Atom(Float)
    | Atom(Nat)
    | Atom(String)
    /* It has one value, but no pattern for it: a label is no pattern of its
       own, so only a wildcard or a variable covers it */
    | Deferral
    | Label(_)
    | DrvQuoteTy(_)
    | Arrow(_)
    | Rec(_)
    | Poly(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Sig(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypeMember(_)
    | Var(_) => Infinite
    | Parens(_)
    | Projector(_) =>
      failwith(
        "all_ctrs_of_type called with a non-normalized type: " ++ Typ.show(ty),
      )
    };
  };

  let arg_cols = (ctx, ctr, all_ctrs: all_ctrs) => {
    // A constructor from outside the table has arguments of unknown type.
    let unknown = () =>
      List.init(ctr.num_args, ~f=_ =>
        Unknown(Internal) |> Typ.temp |> col_ty(ctx)
      );
    switch (all_ctrs) {
    | Infinite => unknown()
    | Finite(ctrs) =>
      Map.find(ctrs, ctr) |> Option.value_or_thunk(~default=unknown)
    };
  };

  let remove = (all_ctrs: all_ctrs, ctr: t): all_ctrs =>
    switch (all_ctrs) {
    | Infinite => Infinite
    | Finite(ctrs) => Finite(Map.remove(ctrs, ctr))
    };

  /* Whether it is known that there are no constructors. */
  let is_none = (all_ctrs: all_ctrs): bool =>
    switch (all_ctrs) {
    | Infinite => false
    | Finite(ctrs) => Map.is_empty(ctrs)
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
    /* The constructors of the column's type less `seen_ctrs`. Kept as rows
       are seen: working it out again for each row, or for each constructor,
       would be quadratic in the size of a sum type. */
    unseen_ctrs: Ctr.all_ctrs,
    seen_truth: bool,
    seen_hole: bool,
    first_col_redundant_rows: redundant_rows,
  };

  let init = (all_ctrs: Ctr.all_ctrs): t => {
    seen_ints: Bigint.Set.empty,
    seen_sints: Int.Set.empty,
    seen_floats: Int64.Set.empty,
    seen_strings: String.Set.empty,
    seen_ctrs: Ctr.Set.empty,
    unseen_ctrs: all_ctrs,
    seen_truth: false,
    seen_hole: false,
    first_col_redundant_rows: [],
  };

  let add_ctr = (seen: t, ctr: Ctr.t): t => {
    ...seen,
    seen_ctrs: Set.add(seen.seen_ctrs, ctr),
    unseen_ctrs: Ctr.remove(seen.unseen_ctrs, ctr),
  };

  /* Whether every constructor of the column's type has been seen. */
  let all_ctrs = (seen: t): bool => Ctr.is_none(seen.unseen_ctrs);
};

module type UnseenPatternList = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type pat_t;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t;

  let empty: t;

  /* Whether values of the column type can have the constructor. A pattern
     ascribed `?` can put any constructor in any column.
     Here and below, the `Ctr.all_ctrs` are those of the column type: the
     caller has them, and listing them for each constructor of a large sum
     is slow. */
  let ctr_belongs: (Ctr.t, Typ.t, Ctr.all_ctrs) => bool;

  /* Prepend the constructor, which must belong to the column type, to the
     unseen pattern list, in place of its arguments. */
  let cons_ctr: (Ctr.t, Typ.t, Ctr.all_ctrs, t) => t;

  /* A wildcard for each of the given columns */
  let wilds: list('a) => t;
  let empty_witness: (Ctx.t, Typ.t, Typ.t, Ctr.all_ctrs) => t;

  /*
   Generate and prepend the new item to the list based on the type of the column.
   */
  let cons_from_type: (Seen.t, Typ.t, Ctr.all_ctrs, Ctr.t, t) => t;

  /* Prepend a value with a constructor that is not in the column */
  let cons_unseen: (Seen.t, Typ.t, Ctr.all_ctrs, t) => t;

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

  let cons_pat_t = (pat: pat_t, unseen_pat: t) => {
    pat: [pat, ...unseen_pat.pat],
  };

  /* Removes the arguments of [ctr], the constructor this list was found under */
  let drop_args = (ctr: Ctr.t, unseen_pat: t) => {
    pat: List.drop(unseen_pat.pat, Ctr.num_args_of(ctr)),
  };

  /* An abstract type, including a type selected through a sibling
     module, is already in normal form. Like a type variable it has
     no visible constructors. */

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
      | Infinite => false
      };

    if (Ctr.is_default(ctr)) {
      // the values with none of the constructors seen
      hidden;
    } else if (lacks_ctr) {
      None;
    } else {
      switch (Typ.written_term(col_type)) {
      | Sum(_) =>
        let pat_ctr = constructor(ctr.ctr, None);
        Some(
          (
            fun
            | [] => pat_ctr
            | [arg, ..._] => ap(pat_ctr, arg)
          ),
        );
      | Prod(fields) =>
        /* Each entry has its field's label, if that is known. One without a
           label matches a field whose label is not, or that has none. */
        let entry = (field, value) =>
          switch (Typ.match_tup_label(field)) {
          | Some((name, _)) => labeled(name, value)
          | None => Grammar.Unlabeled(value)
          };
        Some(
          values => tuple_entries(List.map2_exn(fields, values, ~f=entry)),
        );
      | List(_) =>
        Some(
          (
            fun
            | [] => list_lit([])
            | [arg, ..._] =>
              switch (IdTagged.term_of(arg)) {
              | Tuple([Unlabeled(hd), Unlabeled(tl)]) => cons(hd, tl)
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
      | TypAbs(_)
      | TypParamAp(_)
      | TypTuple(_)
      | DrvQuoteTy(_)
      | Deferral
      | Sig(_)
      | Path(Select(_, TypeStep, _))
      | TypeMember(_)
      | Var(_)
      | Label(_) => hidden
      | Parens(_)
      | Projector(_)
      | Path(_)
      | ProdProjection(_)
      | ProdExtension(_) =>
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

  let wilds = (col_tys: list('a)) => {
    pat: List.map(col_tys, ~f=_ => wild()),
  };

  /* Called only for an incomplete finite column. */
  let first_unseen_ctr = (unseen_ctrs: Ctr.Map.t('a)): Ctr.t =>
    Ctr.Map.min_elt_exn(unseen_ctrs) |> fst;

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

  /* [of_int] gives distinct candidates for 0 through the size of [seen].
     There is one more candidate than there are entries, so the search
     must find a gap. */
  let first_unused = (seen, of_int) =>
    Sequence.range(0, Set.length(seen), ~stop=`inclusive)
    |> Sequence.map(~f=of_int)
    |> Sequence.find_exn(~f=n => !Set.mem(seen, n));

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

    switch (Typ.written_term(col_type)) {
    | Sum(_)
    | Atom(Bool)
    | List(_) =>
      switch (seen_in_col.unseen_ctrs) {
      | Infinite => cons_wild(rest)
      | Finite(unseen_ctrs) =>
        cons_new_ctr(first_unseen_ctr(unseen_ctrs), col_type, all_ctrs, rest)
      }
    // it has one constructor, whose arguments hold what is unseen
    | Prod(_) => cons_ctr(col_ctr, col_type, all_ctrs, unseen_pattern)
    | Atom(Int)
    | Atom(Nat) =>
      let n = first_unused(seen_in_col.seen_ints, Bigint.of_int);
      cons_ctr(Ctr.of_int(n), col_type, all_ctrs, rest);
    | Atom(SInt) =>
      let n = first_unused(seen_in_col.seen_sints, Fn.id);
      cons_ctr(Ctr.of_sint(n), col_type, all_ctrs, rest);
    | Atom(Float) =>
      let bits =
        first_unused(seen_in_col.seen_floats, n =>
          FloatUtil.bits(Float.of_int(n))
        );
      cons_ctr(Ctr.of_float_bits(bits), col_type, all_ctrs, rest);
    | Atom(String) =>
      let s =
        first_unused(seen_in_col.seen_strings, n => String.make(n, '*'));
      cons_ctr(Ctr.of_string(s), col_type, all_ctrs, rest);
    | Unknown(_)
    | Rec(_)
    | Arrow(_)
    | Poly(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | DrvQuoteTy(_)
    | Deferral
    | Sig(_)
    | Path(Select(_, TypeStep, _))
    | TypeMember(_)
    | Var(_)
    | Label(_) => cons_wild(rest)
    | Parens(_)
    | Projector(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_) =>
      failwith(
        "cons_from_type called with a non-normalized type: "
        ++ Typ.show(col_type),
      )
    };
  };

  let cons_unseen =
      (seen_in_col: Seen.t, col_type, all_ctrs: Ctr.all_ctrs, rest) =>
    switch (seen_in_col.unseen_ctrs) {
    | Finite(ctrs) =>
      cons_new_ctr(first_unseen_ctr(ctrs), col_type, all_ctrs, rest)
    | Infinite =>
      cons_from_type(seen_in_col, col_type, all_ctrs, Ctr.default_ctr, rest)
    };

  /* The empty matrix starts with one column. Only products need examples
     for their fields. Share the space equally among siblings and stop on
     returning to a recursive definition, even with different arguments. */
  let empty_witness = (ctx, first, head, ctrs) => {
    let rec column = (sites, space, ty, head: Typ.t, ctrs: Ctr.all_ctrs, tail) =>
      switch (ctrs, Typ.written_term(head)) {
      /* Whatever the type, an empty map gives find_first_unseen_ctr
         nothing to pick. A wildcard fills just this field, even for an
         open sum whose only variants are unknown. */
      | (Finite(map), _) when Ctr.Map.is_empty(map) => cons_wild(tail)
      | (Finite(map), Prod(_)) =>
        let (ctr, fields) = Ctr.Map.min_elt_exn(map);
        let width = List.length(fields);
        let site = Typ.recursive_site(ctx, ty);
        if (width >= space
            || Option.exists(site, ~f=id =>
                 List.mem(sites, id, ~equal=Id.equal)
               )) {
          cons_wild(tail);
        } else {
          let sites = Option.to_list(site) @ sites;
          let share = (space - 1) / max(1, width);
          let field = (ty, tail) => {
            let (ty, head, _, ctrs) = Lazy.force(ty);
            column(sites, share, ty, head, ctrs, tail);
          };
          cons_ctr(
            ctr,
            head,
            ctrs,
            List.fold_right(fields, ~init=tail, ~f=field),
          );
        };
      /* Only products need field examples. For any other finite type the
         map is nonempty and Seen.init leaves every constructor available,
         so cons_unseen can pick one and wildcard its arguments. Infinite
         types use cons_from_type's exhaustive literal or wildcard rules. */
      | (Finite(_) | Infinite, _) =>
        cons_unseen(Seen.init(ctrs), head, ctrs, tail)
      };
    /* 63 positions fit five complete levels of pairs and their leaves. */
    column([], 63, first, head, ctrs, empty);
  };

  let cons_type_default =
      (
        col_type: Typ.t,
        all_ctrs: Ctr.all_ctrs,
        col_ctr: Ctr.t,
        unseen_pattern: t,
      ) => {
    let rest = drop_args(col_ctr, unseen_pattern);

    switch (Typ.written_term(col_type)) {
    | Sum(_) =>
      switch (all_ctrs) {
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
    | Prod(_) => cons_ctr(col_ctr, col_type, all_ctrs, unseen_pattern)
    | List(_)
    | Unknown(_)
    | Atom(Int | Nat | SInt | Float | String)
    | Rec(_)
    | Arrow(_)
    | Poly(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | DrvQuoteTy(_)
    | Deferral
    | Sig(_)
    | Path(Select(_, TypeStep, _))
    | TypeMember(_)
    | Var(_)
    | Label(_) => cons_wild(rest)
    | Parens(_)
    | Projector(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_) =>
      failwith(
        "prepend_from_type called with a non-normalized type: "
        ++ Typ.show(col_type),
      )
    };
  };

  /* check starts with one column. Each step replaces a constructor's
     argument columns with one pattern, restoring that width. */
  let to_pat = (unseen_pattern: t) =>
    switch (unseen_pattern.pat) {
    | [pat] => Grammar.Pat(pat)
    | []
    | [_, _, ..._] =>
      failwith(
        "Coverage.to_pat expected one column, got "
        ++ string_of_int(List.length(unseen_pattern.pat)),
      )
    };
};

module Submatrices = {
  // [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    /* by the constructors that belong to the column's type */
    ctrs: Ctr.Map.t(Matrix.t),
    /* By the others, including a sum's unwritten variants. They
       cannot supply a missing case, but can tell which rows repeat. */
    foreign_ctrs: Ctr.Map.t(Matrix.t),
    /* Rows headed by a wildcard or hole, copied into every submatrix. */
    copied: list(int),
    first_col_exhaustive: bool,
    seen_data: Seen.t,
  };

  let add_redundant_row_if = (cond: bool, idx: int, redundant_rows) =>
    if (cond) {
      [idx, ...redundant_rows];
    } else {
      redundant_rows;
    };

  // data accumulation pass over the first column of the matrix
  let seen =
      (~may_miss: Int.Set.t, ~open_sum, m: Matrix.t, all_ctrs: Ctr.all_ctrs)
      : Seen.t => {
    let covered = (seen: Seen.t) =>
      seen.seen_truth || Seen.all_ctrs(seen) && !open_sum;
    let seen' = (seen: Seen.t, row: Matrix.row) => {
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
              Set.mem(seen.seen_floats, FloatUtil.bits(x)) || seen.seen_truth,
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
        {
          ...Seen.add_ctr(seen, ctr),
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
        {
          ...Seen.add_ctr(seen, ctr),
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
              covered(seen),
              row.idx,
              seen.first_col_redundant_rows,
            ),
        }
      | [Hole(_), ..._] => {
          ...seen,
          seen_hole: true,
          first_col_redundant_rows:
            add_redundant_row_if(
              covered(seen),
              row.idx,
              seen.first_col_redundant_rows,
            ),
        }
      };
    };
    /* A row that may miss counts for exhaustiveness, but makes no later row
       redundant, also by the columns where it has no hole. */
    let init = Seen.init(all_ctrs);
    if (Set.is_empty(may_miss)) {
      List.fold_left(~f=seen', ~init, m);
    } else {
      let (seen, surely_seen) =
        List.fold_left(
          ~f=
            ((seen, surely_seen), row: Matrix.row) => {
              let with_row = seen'(surely_seen, row);
              (
                seen'(seen, row),
                Set.mem(may_miss, row.idx)
                  ? {
                    ...surely_seen,
                    first_col_redundant_rows:
                      with_row.first_col_redundant_rows,
                  }
                  : with_row,
              );
            },
          ~init=(init, init),
          m,
        );
      {
        ...seen,
        first_col_redundant_rows: surely_seen.first_col_redundant_rows,
      };
    };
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
        ~may_miss,
        ~open_sum,
        m: Matrix.t,
        col_type: Typ.t,
        all_ctrs: Ctr.all_ctrs,
      )
      : t => {
    let seen_data = seen(~may_miss, ~open_sum, m, all_ctrs);
    let {
      seen_ints,
      seen_sints,
      seen_floats,
      seen_strings,
      seen_ctrs,
      unseen_ctrs: _,
      seen_truth,
      seen_hole,
      first_col_redundant_rows: _,
    }: Seen.t = seen_data;
    let seen_all_ctrs = Seen.all_ctrs(seen_data);

    let ctr_set_of_list = (to_ctr, elts) => {
      Ctr.Set.of_list(List.map(~f=to_ctr, elts));
    };

    let copied = ref([]);
    let ctrs = {
      open Matrix;

      let submatrix = (row: Matrix.row, ctrs) => {
        switch (row.cols) {
        | [] => ctrs
        | [SInt(n), ...cols] =>
          update_ctrs(Ctr.of_sint(n), row.idx, cols, ctrs)
        | [BigInt(n), ...cols] =>
          update_ctrs(Ctr.of_int(n), row.idx, cols, ctrs)
        | [Float(x), ...cols] =>
          update_ctrs(Ctr.of_float(x), row.idx, cols, ctrs)
        | [String(s), ...cols] =>
          update_ctrs(Ctr.of_string(s), row.idx, cols, ctrs)
        | [Tuple(xis), ...cols] =>
          update_ctrs(
            Ctr.tuple_ctr(List.length(xis)),
            row.idx,
            xis @ cols,
            ctrs,
          )
        | [Ap(c, arg), ...cols] =>
          let (ctr, cols') =
            switch (arg) {
            | Some(cons) => (Ctr.mk(c, 1), add_col(cols, cons))
            | None => (Ctr.mk(c, 0), cols)
            };
          update_ctrs(ctr, row.idx, cols', ctrs);
        | [Truth | Hole(_), ...cols] =>
          copied := [row.idx, ...copied^];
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
            update_ctrs_with_truth(seen_ctrs, ctrs)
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

          seen_all_ctrs && !open_sum
            ? ctrs : update_ctrs(Ctr.default_ctr, row.idx, cols, ctrs);
        };
      };

      /* add_row prepends. Keep the original order for redundancy. */
      List.fold_right(m, ~f=submatrix, ~init=Ctr.Map.empty);
    };

    let first_col_exhaustive = seen_truth || seen_hole || seen_all_ctrs;

    let (ctrs, foreign_ctrs) =
      Ctr.Map.partitioni_tf(ctrs, ~f=(~key as ctr, ~data as _)
        /* Once all known tags are present the default can only be
           reached through a variant left open. */
        =>
          !(seen_all_ctrs && Ctr.is_default(ctr))
          && UnseenPatternList.ctr_belongs(ctr, col_type, all_ctrs)
        );

    {
      ctrs,
      foreign_ctrs,
      copied: copied^,
      first_col_exhaustive,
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

  let check:
    (
      ~ctx: Ctx.t=?,
      ~on_call: unit => unit=?,
      ~concrete: bool=?,
      list(Constraint.t),
      Typ.t
    ) =>
    t;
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

  /* A row is redundant when it is so for every constructor it applies to.
     Gathering the rows that are not, a submatrix at a time, goes through each
     submatrix once; asking of each row whether each submatrix has it would go
     through all the rows for each constructor. */
  let add_useful_rows =
      (
        ~skip: Int.Set.t=Int.Set.empty,
        submatrix: Matrix.t,
        submatrix_redundant_rows: redundant_rows,
        useful_rows: Int.Set.t,
      )
      : Int.Set.t => {
    let redundant = Int.Set.of_list(submatrix_redundant_rows);
    List.fold(submatrix, ~init=useful_rows, ~f=(useful_rows, row: Matrix.row) =>
      Set.mem(skip, row.idx) || Set.mem(redundant, row.idx)
        ? useful_rows : Set.add(useful_rows, row.idx)
    );
  };

  let rec check_matrix =
          (
            ~concrete,
            ~ctx,
            ~may_miss: Int.Set.t,
            ~on_call,
            m: Matrix.t,
            col_tys: list(Ctr.col_ty),
          )
          : result => {
    on_call();
    let check_matrix = check_matrix(~ctx, ~concrete, ~may_miss, ~on_call);
    switch (col_tys) {
    | [] => failwith("Empty column types.")
    | [first_col_ty, ...rem_col_tys] =>
      let (first, first_col_ty, open_sum, all_ctrs) =
        Lazy.force(first_col_ty);
      switch (all_ctrs) {
      | Finite(map) when Ctr.Map.is_empty(map) && !open_sum =>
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
          copied,
          first_col_exhaustive,
          seen_data,
        } =
          Submatrices.of_matrix(
            ~may_miss,
            ~open_sum,
            m,
            first_col_ty,
            all_ctrs,
          );

        let col_tys_of = ctr =>
          Ctr.arg_cols(ctx, ctr, all_ctrs) @ rem_col_tys;
        let first_col_redundant_rows = seen_data.first_col_redundant_rows;
        let track_redundant = !List.is_empty(first_col_redundant_rows);

        /* With [concrete], a value that no row names, where some row names one,
           if only one of another type. */
        let unnamed_value = rest =>
          concrete
          /* A wildcard can reach an unwritten variant of an open sum,
             but only a known, unseen constructor can supply a witness. */
          && !Seen.all_ctrs(seen_data)
          && (Ctr.Map.length(ctrs) > 1 || !Ctr.Map.is_empty(foreign_ctrs))
            ? Some(
                UnseenPatternList.cons_unseen(
                  seen_data,
                  first_col_ty,
                  all_ctrs,
                  rest,
                ),
              )
            : None;

        let (is_exhaustive, unseen_pattern, useful_rows) =
          Ctr.Map.fold(
            ctrs,
            ~init=(
              true, // fold initialized to true regardless of current column so unseen checks work.
              // stays if no row has a constructor of the type
              if (!Ctr.Map.is_empty(ctrs)) {
                UnseenPatternList.wilds(col_tys);
              } else if (List.is_empty(m) && !first_col_exhaustive) {
                UnseenPatternList.empty_witness(
                  ctx,
                  first,
                  first_col_ty,
                  all_ctrs,
                );
              } else {
                unnamed_value(UnseenPatternList.wilds(rem_col_tys))
                |> Option.value(~default=UnseenPatternList.wilds(col_tys));
              },
              Int.Set.empty,
            ),
            ~f=(
                 ~key as ctr,
                 ~data as submatrix,
                 (is_exhaustive, unseen_pattern, useful_rows),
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
              (is_exhaustive, unseen_pattern', useful_rows);
            | [_, ..._] as col_tys =>
              let {
                is_exhaustive: is_submatrix_exhaustive,
                unseen_pattern: submatrix_unseen_pattern,
                redundant_rows: submatrix_redundant_rows,
              } =
                check_matrix(submatrix, col_tys);

              let is_still_exhaustive =
                is_exhaustive && is_submatrix_exhaustive;

              let unnamed =
                !is_submatrix_exhaustive
                && Ctr.compare(ctr, Ctr.default_ctr) == 0
                  ? unnamed_value(submatrix_unseen_pattern) : None;
              let unseen_pattern' =
                switch (unnamed) {
                | Some(unseen_pattern) => unseen_pattern
                | None =>
                  extend_unseen_pat(
                    ctr,
                    first_col_ty,
                    all_ctrs,
                    seen_data,
                    is_still_exhaustive,
                    first_col_exhaustive,
                    (is_submatrix_exhaustive, submatrix_unseen_pattern),
                    unseen_pattern,
                  )
                };

              let useful_rows =
                track_redundant
                  ? add_useful_rows(
                      submatrix,
                      submatrix_redundant_rows,
                      useful_rows,
                    )
                  : useful_rows;

              (is_still_exhaustive, unseen_pattern', useful_rows);
            }
          });

        /* Wildcards and holes are copied into every branch. Keep them in
           the recursive check so a wildcard can hide a later foreign arm.
           Only rows headed by that constructor need to be redundant there.
           The default of an open sum can reach the copied rows themselves. */
        let useful_rows =
          if (!track_redundant || Ctr.Map.is_empty(foreign_ctrs)) {
            useful_rows;
          } else {
            let copied = Int.Set.of_list(copied);
            Ctr.Map.fold(
              foreign_ctrs,
              ~init=useful_rows,
              ~f=(~key as ctr, ~data as submatrix, useful_rows) =>
              switch (col_tys_of(ctr)) {
              | [] => useful_rows
              | [_, ..._] as col_tys =>
                add_useful_rows(
                  ~skip=Ctr.is_default(ctr) ? Int.Set.empty : copied,
                  submatrix,
                  check_matrix(submatrix, col_tys).redundant_rows,
                  useful_rows,
                )
              }
            );
          };

        {
          is_exhaustive: is_exhaustive && first_col_exhaustive,
          unseen_pattern,
          redundant_rows:
            List.filter(first_col_redundant_rows, ~f=idx =>
              !Set.mem(useful_rows, idx)
            ),
        };
      };
    };
  };

  // IMPORTANT: ty should already be fully normalized.
  let check =
      (
        ~ctx=Ctx.empty,
        ~on_call=ignore,
        ~concrete=false,
        xis: list(Constraint.t),
        ty: Typ.t,
      )
      : t => {
    let may_miss =
      List.filter_mapi(xis, ~f=(idx, xi) =>
        Constraint.may_miss(xi) ? Some(idx) : None
      )
      |> Int.Set.of_list;
    let { is_exhaustive, unseen_pattern, redundant_rows } =
      check_matrix(
        ~ctx,
        ~concrete,
        ~may_miss,
        ~on_call,
        Matrix.of_constraints(xis),
        [Ctr.col_ty(ctx, ty)],
      );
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

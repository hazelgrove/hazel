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
     floats; ints are bare numerals. */
  let of_int = n => mk(Bigint.to_string(n), 0);
  let of_sint = n => mk(string_of_int(n), 0);
  /* Keyed by `FloatUtil.bits`, as `Atom.equal` compares floats; the "f"
     matters since 0.0 has bits 0. `float_of_ctr` inverts it, with `None`
     for any ctr it didn't make: one without the "f" prefix, with a payload
     that isn't an int64, or with one `of_float` wouldn't write (e.g. "f007",
     "f+5", "f0x10", which `Int64.of_string` accepts) or with arguments. So
     it checks the payload re-encodes to exactly `ctr`. */
  let of_float_bits = bits => mk("f" ++ Int64.to_string(bits), 0);
  let of_float = x => of_float_bits(FloatUtil.bits(x));
  let float_of_ctr = (ctr): option(float) =>
    String.chop_prefix(ctr.ctr, ~prefix="f")
    |> Option.bind(~f=Stdlib.Int64.of_string_opt)
    |> Option.filter(~f=bits => compare(of_float_bits(bits), ctr) == 0)
    |> Option.map(~f=Int64.float_of_bits);
  let of_string = s => mk("\"" ++ s, 0); // don't need closing quote, just need to distinguish from others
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
    | Var(_) => Infinite
    | Parens(_)
    | Projector(_)
    | ExplicitNonlabel
    | Label(_)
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

  /* prepend the constructor to the unseen pattern list. Based on the constructor
     amd the column type, the list will be modified in different ways.*/
  let cons_ctr: (Ctr.t, Typ.t, t) => t;

  /* Adds a wildcard with the given status to the beginning of the list*/
  let cons_wild: t => t;

  /* Concatenates two unseen pattern lists (witnesses for adjacent columns). */
  let append: (t, t) => t;

  /*
   Generate and prepend the new item to the list based on the type of the column.
   */
  let cons_from_type: (Seen.t, Typ.t, Ctr.t, t) => t;

  /*
   Generate's a type's "default" constructor and adds it to the beginning of thhe
   unseen pattern list.
   */
  let cons_type_default: (Typ.t, Ctr.t, t) => t;

  /*The unseen list as a grammatical pattern*/
  let to_pat: t => Grammar.any_t(IdTagged.IdTag.t);
};

// A list of expressions that represents an unseen pattern.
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

  /* Appends any Ctr to the beginning of the unseen pattern list*/
  let rec cons_ctr = (ctr: Ctr.t, col_type: Typ.t, unseen_pattern: t) => {
    let pat_list = unseen_pattern.pat;
    let cons_pat_t = (pat, unseen_pattern) =>
      cons_pat_t(pat, unseen_pattern);

    switch (col_type.term) {
    // wildcards do nothing special
    // also resolves an edge case with ctr/col_type mismatch
    | _ when Ctr.compare(ctr, Ctr.default_ctr) == 0 =>
      cons_pat_t(wild(), unseen_pattern)
    // ctrs of a recursive type are those of its unrolling (all_ctrs_of_typ)
    | Rec(_) =>
      switch (Typ.unroll(col_type)) {
      | Some(col_type) => cons_ctr(ctr, col_type, unseen_pattern)
      | None => cons_pat_t(wild(), unseen_pattern)
      }
    | Sum(_) =>
      let pat_ctr = constructor(ctr.ctr, None);
      if (Ctr.num_args_of(ctr) == 0) {
        cons_pat_t(pat_ctr, unseen_pattern);
      } else {
        // absorb the args of the constructor
        // the empty case can happen if the example is providing a constructor
        // that has args, but no args are provided
        switch (pat_list) {
        | [] => cons_pat_t(ap(pat_ctr, wild()), unseen_pattern)
        | [hd, ...tl] =>
          cons_pat_t(
            // absorb the args of the constructor
            ap(pat_ctr, hd),
            { pat: tl },
          )
        };
      };
    | Prod(_) =>
      // take the number of elements we need from the unseen list
      // and package them into the tuple
      let num_elts = Ctr.num_args_of(ctr);
      let rec partition_first_n = (n, list, acc) =>
        if (n == 0) {
          (acc, list);
        } else {
          switch (list) {
          | [] => (acc, list)
          | [hd, ...tl] => partition_first_n(n - 1, tl, [hd, ...acc])
          };
        };

      let (first_n, tl) = partition_first_n(num_elts, pat_list, []);

      cons_pat_t(tuple(List.rev(first_n)), { pat: tl });
    | TupLabel(label_pos, _) =>
      // associate the tuple's labels to element in the unseen list
      switch (IdTagged.term_of(label_pos)) {
      | Label(pat_label) =>
        switch (pat_list) {
        | [] =>
          cons_pat_t(wild(), unseen_pattern) |> cons_pat_t(label(pat_label))
        | [hd, ...tl] =>
          cons_pat_t(tup_label(label(pat_label), hd), { pat: tl })
        }
      // No label (e.g. label_pos is EmptyHole) — skip this column.
      | _ => unseen_pattern
      }
    | List(_) =>
      switch (ctr.ctr) {
      | "nil" => cons_pat_t(list_lit([]), unseen_pattern)
      | "cons" =>
        switch (pat_list) {
        | [] => cons_pat_t(cons(wild(), wild()), unseen_pattern) // this shouldn't happen
        | [hd, ...tl] =>
          // the structure of the list should have a tuple that contains
          // the element in the first position, and a cons in the second.
          // Everything else is just making sure weird errors don't happen.
          let term = IdTagged.term_of(hd);
          let cons =
            switch (term) {
            | Tuple([fst, snd]) => cons(fst, snd)
            | _ => cons(wild(), hd)
            };

          cons_pat_t(cons, { pat: tl });
        }
      | _ => cons_pat_t(wild(), unseen_pattern)
      }
    | Atom(Bool) =>
      let boolTyp =
        switch (ctr.ctr) {
        | s when String.equal(s, Token.true_) => bool(true)
        | s when String.equal(s, Token.false_) => bool(false)
        | _ => wild()
        };
      cons_pat_t(boolTyp, unseen_pattern);
    | Unknown(_) => cons_pat_t(wild(), unseen_pattern)
    | Atom(Int) =>
      cons_pat_t(
        // while the user is perfroming actions, parse errors can occur.
        // this just inserts a wildcard instead of that happens.
        try(big_int(Bigint.of_string(ctr.ctr))) {
        | _ => wild()
        },
        unseen_pattern,
      )
    | Atom(SInt) =>
      cons_pat_t(
        try(sint(int_of_string(ctr.ctr))) {
        | _ => wild()
        },
        unseen_pattern,
      )
    | Atom(Float) =>
      cons_pat_t(
        switch (Ctr.float_of_ctr(ctr)) {
        | Some(x) => float(x)
        | None => wild() // not a float ctr: show a wildcard, as for Int
        },
        unseen_pattern,
      )
    | Atom(Nat) =>
      cons_pat_t(
        try(nat(Bigint.of_string(ctr.ctr))) {
        | _ => wild()
        },
        unseen_pattern,
      )
    | Atom(String) =>
      cons_pat_t(
        // treat any string wildcard as a normal wildcard
        if (Ctr.compare(ctr, Ctr.default_ctr) == 0) {
          wild();
        } else {
          // ctr has a " as the first character
          string(
            String.sub(ctr.ctr, ~pos=1, ~len=String.length(ctr.ctr) - 1),
          );
        },
        unseen_pattern,
      )
    | Arrow(_)
    | Poly(_)
    | ProofOf(_)
    | DrvQuoteTy(_)
    | Var(_) => unseen_pattern
    | Parens(_)
    | Projector(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | ExplicitNonlabel
    | Label(_)
    | Sig(_) =>
      failwith(
        "prepend_ctr called with a non-normalized type: "
        ++ Typ.show(col_type),
      )
    };
  };

  let cons_wild = cons_ctr(Ctr.default_ctr, Typ.temp(Unknown(Internal)));

  let append = (unseen_pattern: t, unseen_pattern': t) => {
    pat: unseen_pattern.pat @ unseen_pattern'.pat,
  };

  let find_first_unseen_ctr = (seen_in_col: Seen.t, all_ctrs: Ctr.Map.t('a)) => {
    seen_in_col.seen_all_ctrs
      ? Ctr.default_ctr
      : Ctr.Map.keys(all_ctrs)
        |> List.find_exn(~f=ctr => !Set.mem(seen_in_col.seen_ctrs, ctr));
  };

  // add a sum type constructor to the unseen pattern list
  let cons_sum =
      (col_ctr: Ctr.t, col_type: Typ.t, new_ctr: Ctr.t, unseen_pattern: t) => {
    // handle the case where the old constructor has arguments
    // that have accumulated in the list
    // Do this by just removing them, since the args will
    // be packaged into a tuple
    let unseen_pattern_list =
      switch (unseen_pattern.pat) {
      | [_, ...tl] when Ctr.num_args_of(col_ctr) > 0 => { pat: tl }
      | _ => unseen_pattern
      };

    if (Ctr.num_args_of(new_ctr) > 0) {
      cons_ctr(new_ctr, col_type, cons_wild(unseen_pattern_list));
    } else {
      cons_ctr(new_ctr, col_type, unseen_pattern_list);
    };
  };

  /* Takes a type appends it to the start of the list. The list
     may receive additional modifications outside of just the type
     being appended. This behavior is type dependent*/
  let rec cons_from_type =
          (
            seen_in_col: Seen.t,
            col_type: Typ.t,
            col_ctr: Ctr.t,
            unseen_pattern: t,
          )
          : t => {
    let all_ctrs = Ctr.all_ctrs_of_typ(col_type);
    let pat_list = unseen_pattern.pat;

    switch (col_type.term) {
    | Rec(_) =>
      switch (Typ.unroll(col_type)) {
      | Some(col_type) =>
        cons_from_type(seen_in_col, col_type, col_ctr, unseen_pattern)
      | None => cons_wild(unseen_pattern)
      }
    | Sum(_) =>
      switch (all_ctrs) {
      | Unknown
      | Infinite => cons_wild(unseen_pattern)
      | Finite(all_ctrs) =>
        let new_ctr = find_first_unseen_ctr(seen_in_col, all_ctrs);
        cons_sum(col_ctr, col_type, new_ctr, unseen_pattern);
      }
    | Atom(Bool) =>
      switch (all_ctrs) {
      | Unknown
      | Infinite => cons_wild(unseen_pattern)
      | Finite(all_ctrs) =>
        cons_ctr(
          find_first_unseen_ctr(seen_in_col, all_ctrs),
          col_type,
          unseen_pattern,
        )
      }
    | List(_) =>
      switch (all_ctrs) {
      | Unknown
      | Infinite => cons_ctr(col_ctr, col_type, unseen_pattern)
      | Finite(all_ctrs) =>
        let unseen_ctr = find_first_unseen_ctr(seen_in_col, all_ctrs);
        let is_unseen_ctr_nil = Ctr.compare(unseen_ctr, Ctr.nil_ctr) == 0;
        if (Ctr.compare(col_ctr, Ctr.nil_ctr) == 0 && !is_unseen_ctr_nil) {
          // only the cons needs a wildcard for its (head, tail) argument
          cons_ctr(
            unseen_ctr,
            col_type,
            cons_wild(unseen_pattern),
          );
        } else if (Ctr.num_args_of(col_ctr) > 0 && is_unseen_ctr_nil) {
          // if the unseen ctr is a nil, and the current ctr has args,
          // it's a cons and we need to get rid of those args
          // it's guaranteed to be a tuple of whatever.
          // when the user is performing actions, unseen_pattern may be empty
          switch (pat_list) {
          | [] => cons_ctr(unseen_ctr, col_type, unseen_pattern)
          | [_, ...tl] => cons_ctr(unseen_ctr, col_type, { pat: tl })
          };
        } else {
          cons_ctr(unseen_ctr, col_type, unseen_pattern);
        };
      }
    | Prod(_) => cons_ctr(col_ctr, col_type, unseen_pattern)
    | Unknown(_) => cons_ctr(col_ctr, col_type, unseen_pattern)
    | TupLabel(_) => cons_ctr(col_ctr, col_type, unseen_pattern)
    | Atom(Int)
    | Atom(Nat) =>
      let rec first_unused_bigint = n => {
        let big_int = Bigint.of_int(n);
        Set.mem(seen_in_col.seen_ints, big_int)
          ? first_unused_bigint(n + 1) : Ctr.of_int(Bigint.of_int(n));
      };

      cons_ctr(first_unused_bigint(0), col_type, unseen_pattern);
    | Atom(SInt) =>
      let rec first_unused_sint = n => {
        Set.mem(seen_in_col.seen_sints, n)
          ? first_unused_sint(n + 1) : Ctr.of_sint(n);
      };

      cons_ctr(first_unused_sint(0), col_type, unseen_pattern);
    | Atom(Float) =>
      let rec first_unused_float = n => {
        Set.mem(seen_in_col.seen_floats, FloatUtil.bits(n))
          ? first_unused_float(n +. 1.) : Ctr.of_float(n);
      };

      cons_ctr(first_unused_float(0.), col_type, unseen_pattern);
    | Atom(String) =>
      let rec first_unused_str = n => {
        Set.mem(seen_in_col.seen_strings, n)
          ? first_unused_str(n ++ "*") : Ctr.of_string(n);
      };

      cons_ctr(first_unused_str(""), col_type, unseen_pattern);
    | Arrow(_)
    | Poly(_)
    | ProofOf(_)
    | DrvQuoteTy(_)
    | Var(_) => cons_wild(unseen_pattern)
    | Parens(_)
    | Projector(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | ExplicitNonlabel
    | Label(_)
    | Sig(_) =>
      failwith(
        "cons_from_type called with a non-normalized type: "
        ++ Typ.show(col_type),
      )
    };
  };

  let rec cons_type_default =
          (col_type: Typ.t, col_ctr: Ctr.t, unseen_pattern: t) => {
    let all_ctrs = Ctr.all_ctrs_of_typ(col_type);
    let pat_list = unseen_pattern.pat;

    switch (col_type.term) {
    | Rec(_) =>
      switch (Typ.unroll(col_type)) {
      | Some(col_type) =>
        cons_type_default(col_type, col_ctr, unseen_pattern)
      | None => cons_wild(unseen_pattern)
      }
    | Sum(_) =>
      switch (all_ctrs) {
      | Unknown
      | Infinite => cons_wild(unseen_pattern)
      | Finite(all_ctrs) =>
        let new_ctr = Ctr.Map.min_elt_exn(all_ctrs) |> fst;
        cons_sum(col_ctr, col_type, new_ctr, unseen_pattern);
      }
    | Atom(Bool) =>
      switch (all_ctrs) {
      | Unknown
      | Infinite => cons_wild(unseen_pattern)
      | Finite(_) => cons_ctr(Ctr.false_ctr, col_type, unseen_pattern)
      }
    | List(_) =>
      switch (all_ctrs) {
      | Unknown
      | Infinite => unseen_pattern
      | Finite(_) =>
        // the terminal cons/nil case will have 0 arguments,
        // so we want to generate a default constructor for it
        if (Ctr.num_args_of(col_ctr) <= 0) {
          cons_wild(unseen_pattern);
        } else {
          // otherwise, the non-terminal ctr wants to generate
          // a new argument. So, discard the existing arg
          switch (pat_list) {
          | [] => cons_wild(unseen_pattern)
          | [_, ...tl] => cons_wild({ pat: tl })
          };
        }
      }
    | Prod(_) => cons_ctr(col_ctr, col_type, unseen_pattern)
    | Unknown(_) => unseen_pattern
    | TupLabel(_) => cons_ctr(col_ctr, col_type, unseen_pattern)
    | Atom(Int)
    | Atom(Nat) => cons_wild(unseen_pattern)
    | Atom(SInt) => cons_wild(unseen_pattern)
    | Atom(Float) => cons_wild(unseen_pattern)
    | Atom(String) => cons_wild(unseen_pattern)
    | Arrow(_)
    | Poly(_)
    | ProofOf(_)
    | DrvQuoteTy(_)
    | Var(_) => cons_wild(unseen_pattern)
    | Parens(_)
    | Projector(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | ExplicitNonlabel
    | Label(_)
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
    ctrs: Ctr.Map.t(Matrix.t),
    first_col_exhaustive: bool,
    first_col_redundant_rows: redundant_rows,
    seen_data: Seen.t,
  };

  let rev = (s: t): t => {
    ...s,
    ctrs: Ctr.Map.map(s.ctrs, ~f=Matrix.rev),
  };

  let empty = {
    ctrs: Ctr.Map.empty,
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
  let seen = (m: Matrix.t, all_ctrs: Ctr.all_ctrs): Seen.t => {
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

  let of_matrix = (m: Matrix.t, all_ctrs: Ctr.all_ctrs): t => {
    let seen_data = seen(m, all_ctrs);
    let {
      seen_ints,
      seen_sints,
      seen_floats,
      seen_strings,
      seen_ctrs,
      seen_all_ctrs,
      seen_truth,
      seen_hole,
      first_col_redundant_rows,
    }: Seen.t = seen_data;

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

    {
      ...submatrices,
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
        seen_data: Seen.t,
      ) =>
    if (first_col_exhaustive) {
      UnseenPatternList.cons_type_default(
        first_col_ty,
        ctr,
        UnseenPatternList.empty,
      );
    } else {
      UnseenPatternList.cons_from_type(
        seen_data,
        first_col_ty,
        ctr,
        UnseenPatternList.empty,
      );
    };

  let extend_unseen_pat =
      (
        ctr: Ctr.t,
        first_col_ty: Typ.t,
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
        ctr,
        submatrix_unseen_pattern,
      );
    } else if (is_still_exhaustive && first_col_exhaustive) {
      // If the following column did not break exhaustiveness,
      // and this one also doesn't, use the default unseen value
      // for the type
      UnseenPatternList.cons_type_default(
        first_col_ty,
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
        submatrix_unseen_pattern,
      );
    } else {
      unseen_pattern;
    };

  // Max unrollings of a recursive type along any path of an empty witness.
  let max_witness_unrolls = 3;

  /* Witness for columns that no row covers, e.g. the scrutinee of a case
     with no rules: nothing is covered, so witness a constructor rather than
     collapsing to a wildcard. Each column gets its type's least constructor
     in Ctr.Map order, which is "<num_args>~<name>", so nullary constructors
     are preferred over ones with arguments. Sum constructor arguments are
     witnessed by `_` (as in cons_sum), so only products recurse into their
     elements, each element independently of its siblings. A recursive type
     can still unfold forever (rec T -> (Int, T) has no finite values), so it
     is unrolled at most max_witness_unrolls times along a path, then `_`. */
  let rec empty_witness =
          (~unrolls=0, col_tys: list(Typ.t)): UnseenPatternList.t =>
    switch (col_tys) {
    | [] => UnseenPatternList.empty
    | [col_ty, ...rem_col_tys] =>
      UnseenPatternList.append(
        empty_col_witness(~unrolls, col_ty),
        empty_witness(~unrolls, rem_col_tys),
      )
    }
  and empty_col_witness = (~unrolls, col_ty: Typ.t): UnseenPatternList.t => {
    let wild = UnseenPatternList.(cons_wild(empty));
    let wilds = tys =>
      List.fold(tys, ~init=UnseenPatternList.empty, ~f=(acc, _) =>
        UnseenPatternList.cons_wild(acc)
      );
    let witness_ctr = arg_witness => {
      let all_ctrs = Ctr.all_ctrs_of_typ(col_ty);
      let ctr =
        switch (all_ctrs) {
        | Finite(map) => Ctr.Map.min_elt(map) |> Option.map(~f=fst)
        | Unknown
        | Infinite => Some(Ctr.default_ctr)
        };
      switch (ctr) {
      | Some(ctr) =>
        UnseenPatternList.cons_from_type(
          Seen.init,
          col_ty,
          ctr,
          arg_witness(Ctr.arity_of(ctr, all_ctrs)),
        )
      // No constructors (e.g. Void): no value to witness.
      | None => wild
      };
    };
    switch (col_ty.term) {
    | Rec(_) when unrolls >= max_witness_unrolls => wild
    | Rec(_) =>
      switch (Typ.unroll(col_ty)) {
      | Some(col_ty) => empty_col_witness(~unrolls=unrolls + 1, col_ty)
      | None => wild
      }
    | Sum(_) => witness_ctr(wilds)
    | Unknown(_)
    | Atom(_)
    | List(_)
    | Prod(_)
    | TupLabel(_)
    | Arrow(_)
    | Poly(_)
    | ProofOf(_)
    | DrvQuoteTy(_)
    | Var(_)
    | Parens(_)
    | Projector(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | ExplicitNonlabel
    | Label(_)
    | Sig(_) => witness_ctr(empty_witness(~unrolls))
    };
  };

  // We assume col_tys is already normalized.
  let rec check_matrix = (m: Matrix.t, col_tys: list(Typ.t)): result => {
    switch (col_tys) {
    | [] => failwith("Empty column types.")
    | [first_col_ty, ...rem_col_tys] =>
      switch (Ctr.all_ctrs_of_typ(first_col_ty)) {
      | Finite(map) when Ctr.Map.is_empty(map) =>
        /* No constructors (e.g. Void): no value of this type can exist, so
           every row is unreachable and the match is vacuously exhaustive. */
        {
          is_exhaustive: true,
          unseen_pattern: UnseenPatternList.empty,
          redundant_rows: List.range(0, List.length(m)),
        }
      | Finite(_)
      | Unknown
      | Infinite when List.is_empty(m) => {
          is_exhaustive: false,
          unseen_pattern: empty_witness(col_tys),
          redundant_rows: [],
        }
      | all_ctrs =>
        let Submatrices.{
          ctrs,
          first_col_exhaustive,
          first_col_redundant_rows,
          seen_data,
        } =
          Submatrices.of_matrix(m, all_ctrs);

        let (is_exhaustive, unseen_pattern, redundant_rows) =
          Ctr.Map.fold(
            ctrs,
            ~init=(
              true, // fold initialized to true regardless of current column so unseen checks work.
              UnseenPatternList.empty,
              first_col_redundant_rows,
            ),
            ~f=(
                 ~key as ctr,
                 ~data as submatrix,
                 (is_exhaustive, unseen_pattern, redundant_rows),
               ) => {
              // for each submatrix, recursively check_matrix, computing the col_tys based
              // on the first_col_ty and the constructor name.
              let arity = Ctr.arity_of(ctr, all_ctrs);
              let col_tys = arity @ rem_col_tys;
              switch (col_tys) {
              | [] =>
                let unseen_pattern' =
                  extend_empty_unseen_pat(
                    ctr,
                    first_col_exhaustive,
                    first_col_ty,
                    seen_data,
                  );
                (is_exhaustive, unseen_pattern', redundant_rows);
              | _ =>
                let {
                  is_exhaustive: is_submatrix_exhaustive,
                  unseen_pattern: submatrix_unseen_pattern,
                  redundant_rows: submatrix_redundant_rows,
                } =
                  check_matrix(submatrix, col_tys);

                let is_still_exhaustive =
                  is_exhaustive && is_submatrix_exhaustive;

                let unseen_pattern' =
                  extend_unseen_pat(
                    ctr,
                    first_col_ty,
                    seen_data,
                    is_still_exhaustive,
                    first_col_exhaustive,
                    (is_submatrix_exhaustive, submatrix_unseen_pattern),
                    unseen_pattern,
                  );

                let redundant_rows =
                  List.filter(
                    ~f=
                      (idx: int) => {
                        !Matrix.contains_row(idx, submatrix)
                        || List.mem(
                             submatrix_redundant_rows,
                             idx,
                             ~equal=Int.equal,
                           )
                      },
                    redundant_rows,
                  );

                (is_still_exhaustive, unseen_pattern', redundant_rows);
              };
            },
          );

        {
          is_exhaustive: is_exhaustive && first_col_exhaustive,
          unseen_pattern,
          redundant_rows,
        };
      }
    };
  };

  // IMPORTANT: ty should already be fully normalized.
  let check = (xis: list(Constraint.t), ty: Typ.t): t => {
    let { is_exhaustive, unseen_pattern, redundant_rows } =
      check_matrix(Matrix.of_constraints(xis), [ty]);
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

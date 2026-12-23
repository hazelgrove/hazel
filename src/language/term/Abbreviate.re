/* Abbreviate a term for display, specifically for the live
 * value probe projector. This is currently specialized for
 * expressions which are (at least partially) values.
 *
 * This is an ugly rough approach, and should be rewritten when
 * we have projectors (in particular, fold) within value displays.
 *
 * This approach ends up duplicating way too much info
 * with ExpToSeg. This should probably be rewritten to
 * use that somehow. */

open Util;

let flat_ellipses = "…"; //"⋱"; // "┄"
let flat_ellipses_term = () =>
  IdTagged.fresh(Invalid(flat_ellipses): Exp.term);
let flat_ellipses_term_pat = (): TermBase.pat_t =>
  IdTagged.fresh(Invalid(flat_ellipses): Pat.term);
let available = ref(0);

/* What ExpToSegment prints for label `s` (its label_to_pretty): quoted
   in backticks unless, in a label position (`s=…`, `e.s`), it is an
   identifier and no keyword of `sort`. Abbreviated labels drop any
   recorded lexeme (`label_node`), so print this under either lexeme
   setting. */
let printed_label = (~sort: Sort.t, ~label_position: bool, s: string): string =>
  label_position
    ? Token.quote_label_when_necessary(~sort, s) : Token.label_quote(s);

/* The label node `node` now holding `term`, printed from its term alone. */
let label_node =
    (node: Annotated.t('term, IdTagged.IdTag.t), term: 'term)
    : Annotated.t('term, IdTagged.IdTag.t) => {
  term,
  annotation: {
    ...node.annotation,
    lexeme: None,
  },
};

module AbbrevBudget = {
  /* Display columns, matching the rest of the budget accounting. */
  let label_estimated_length = (~label: Exp.t): int =>
    switch (label |> Exp.term_of) {
    | Label(name) =>
      Unicode.Width.columns_of_string(
        printed_label(~sort=Exp, ~label_position=true, name),
      )
    | Var(name) => Unicode.Width.columns_of_string(name)
    | Invalid(str)
    | Atom(String(str)) => Unicode.Width.columns_of_string(str)
    | _ => 0
    };

  let with_budget = (~budget: int, ~run: unit => 'a): ('a, int) => {
    let prev: int = available^;
    let limited: int =
      if (budget < 0) {
        0;
      } else if (budget > prev) {
        prev;
      } else {
        budget;
      };
    available := limited;
    let result: 'a = run();
    let remaining: int = available^;
    let consumed: int = limited - remaining;
    let next_total: int = {
      let diff: int = prev - consumed;
      diff < 0 ? 0 : diff;
    };
    available := next_total;
    (result, consumed);
  };

  let split_evenly = (~total: int, ~parts: int): list(int) =>
    if (parts <= 0) {
      [];
    } else if (total <= 0) {
      let rec zeros = (count: int, acc: list(int)): list(int) =>
        count <= 0 ? acc : zeros(count - 1, [0, ...acc]);
      zeros(parts, []);
    } else {
      let base: int = total / parts;
      let remainder: int = total mod parts;
      let rec distribute = (index: int, acc: list(int)): list(int) =>
        index < 0
          ? acc
          : distribute(
              index - 1,
              [base + (index < remainder ? 1 : 0), ...acc],
            );
      distribute(parts - 1, []);
    };
};

module AbbrevSequence = {
  let separator_cost: int = 2;
  let ellipsis_cost: int = 1;

  /* Minimum display cost for an item when it renders structurally
     (not collapsed to bare ellipsis). Used to ensure items_to_show
     doesn't over-commit. Safety net will collapse to 1 (ellipsis)
     for any item that can't render at its minimum. */
  let min_display_cost = (item: Exp.t): int =>
    switch (item.term) {
    | Atom(String(_)) => 3 /* "…" */
    | TupLabel(_, _) => 3 /* …=… (label 1 + "=" 1 + value 1) */
    | Ap(Forward, { term: Constructor(_, _), _ }, _) => 4 /* …(…) */
    | Parens(_) => 3 /* (…) */
    | ListLit([_, ..._]) => 3 /* […] */
    | Tuple([_, _, ..._]) => 1 /* bare tuple has no parens */
    | _ => 1
    };

  /* Display cost of "…+N" count annotation: …(1) + +(1) + digits */
  let count_annotation_cost = (remaining: int): int =>
    1 + 1 + String.length(string_of_int(remaining));

  let count_annotation_term = (remaining: int): Exp.t =>
    IdTagged.fresh(
      Invalid(flat_ellipses ++ "+" ++ string_of_int(remaining)): Exp.term,
    );

  /* Pre-compute how many items to show: choose largest c where
     c items + separators + trailing annotation fits in budget.
     Uses per-item "useful" cost (2x min for composites, 1x for atomics)
     to avoid committing to items that would render as empty shells. */
  let items_to_show = (~total: int, ~budget: int, ~useful_item: int): int => {
    let rec try_count = (c: int): int =>
      if (c <= 0) {
        0;
      } else {
        /* When c < total, there's a trailing annotation with a separator
           before it. So separators = c, not c-1. */
        let unshown = total - c;
        let seps =
          if (unshown > 0) {
            c * separator_cost;
          } else {
            (c - 1) * separator_cost;
          };
        let trailing =
          if (unshown > 0) {
            count_annotation_cost(unshown);
          } else {
            0;
          };
        let needed = c * useful_item + seps + trailing;
        if (needed <= budget) {
          c;
        } else {
          try_count(c - 1);
        };
      };
    try_count(total);
  };

  /* Greedy left-to-right: each item gets all available budget minus
     what's reserved (at min cost) for remaining items + trailing. */
  let rec consume =
          (
            items: list(Exp.t),
            ~items_left_to_show: int,
            ~total_remaining: int,
            ~min_per_item: int,
            ~abbreviate: Exp.t => Exp.t,
          )
          : list(Exp.t) =>
    switch (items) {
    | [] => []
    | _ when items_left_to_show <= 0 =>
      if (total_remaining > 0) {
        let cost = count_annotation_cost(total_remaining);
        available := available^ - cost;
        [count_annotation_term(total_remaining)];
      } else {
        [];
      }
    | [item, ...rest] =>
      let remaining_shown = items_left_to_show - 1;
      let unshown = total_remaining - items_left_to_show;
      let trailing_exists = unshown > 0;
      let has_more = remaining_shown > 0 || trailing_exists;

      /* Reserve: min budget for remaining shown items, seps between
         remaining outputs, and trailing annotation cost. */
      let remaining_outputs = remaining_shown + (trailing_exists ? 1 : 0);
      let seps_between_remaining = max(0, remaining_outputs - 1);
      let trailing_cost =
        trailing_exists ? count_annotation_cost(unshown) : 0;
      let reserve =
        remaining_shown
        * min_per_item
        + seps_between_remaining
        * separator_cost
        + trailing_cost;
      let sep_here = has_more ? separator_cost : 0;
      let this_budget = max(min_per_item, available^ - sep_here - reserve);

      let (abbreviated_item: Exp.t, _): (Exp.t, int) =
        AbbrevBudget.with_budget(~budget=this_budget, ~run=() =>
          abbreviate(item)
        );

      if (!has_more) {
        [abbreviated_item];
      } else {
        available := available^ - separator_cost;
        [
          abbreviated_item,
          ...consume(
               rest,
               ~items_left_to_show=items_left_to_show - 1,
               ~total_remaining=total_remaining - 1,
               ~min_per_item,
               ~abbreviate,
             ),
        ];
      };
    };

  /* Even distribution: each shown item gets an equal share of the budget.
     Used for all-labeled tuples so field names become visible simultaneously.
     Deducts separator + trailing costs upfront, splits remainder evenly. */
  let consume_even =
      (
        items: list(Exp.t),
        ~show_count: int,
        ~total_count: int,
        ~abbreviate: Exp.t => Exp.t,
      )
      : list(Exp.t) => {
    let unshown = total_count - show_count;
    let trailing_exists = unshown > 0;
    let num_seps = trailing_exists ? show_count : max(0, show_count - 1);
    let trailing_cost = trailing_exists ? count_annotation_cost(unshown) : 0;
    /* Deduct overhead upfront, split remainder evenly */
    available := available^ - num_seps * separator_cost - trailing_cost;
    let pool = max(0, available^);
    let budgets = AbbrevBudget.split_evenly(~total=pool, ~parts=show_count);
    let rec go = (idx: int, rest: list(Exp.t)): list(Exp.t) =>
      switch (rest) {
      | [] => trailing_exists ? [count_annotation_term(unshown)] : []
      | _ when idx >= show_count =>
        trailing_exists ? [count_annotation_term(unshown)] : []
      | [item, ...rest'] =>
        let b = List.nth_exn(budgets, idx);
        let (abbr, _) =
          AbbrevBudget.with_budget(~budget=b, ~run=() => abbreviate(item));
        [abbr, ...go(idx + 1, rest')];
      };
    go(0, items);
  };

  let run = (~items: list(Exp.t), ~abbreviate: Exp.t => Exp.t): list(Exp.t) => {
    let count: int = List.length(items);
    if (count <= 0) {
      [];
    } else {
      let available_now: int = available^;
      /* Compute min_item from the maximum per-item minimum cost. */
      let min_item: int =
        List.fold_left(
          ~f=(acc, item) => max(acc, min_display_cost(item)),
          ~init=1,
          items,
        );
      /* Check if all items are TupLabels (record-like). If so, use even
         distribution so all field names become visible simultaneously. */
      let all_labeled: bool =
        List.for_all(
          ~f=
            item =>
              switch (item |> Exp.term_of) {
              | TupLabel(_, _) => true
              | _ => false
              },
          items,
        );
      /* Useful cost: same as min — items are shown when they can render
         at least their minimum structural form. For TupLabels (min=3) that's
         "…=…", for Parens (min=3) that's "(…)", for atomics it's the value. */
      let useful_item: int = min_item;
      /* Pre-decide how many items to show */
      let show_count: int =
        items_to_show(~total=count, ~budget=available_now, ~useful_item);
      if (show_count <= 0) {
        /* Tier 2: try showing items as bare ellipses (cost 1 each).
           This adds intermediates like (…, …+2) between (…) and (…= …, …+2)
           for composite items like TupLabels that have high structural min. */
        let fallback_count: int =
          min_item > 1
            ? items_to_show(
                ~total=count,
                ~budget=available_now,
                ~useful_item=1,
              )
            : 0;
        if (fallback_count <= 0) {
          /* Try count annotation (…+N) if budget allows, else bare … */
          let ann_cost = count_annotation_cost(count);
          if (available^ >= ann_cost) {
            available := available^ - ann_cost;
            [count_annotation_term(count)];
          } else {
            available := available^ - ellipsis_cost;
            [flat_ellipses_term()];
          };
        } else {
          consume(
            items,
            ~items_left_to_show=fallback_count,
            ~total_remaining=count,
            ~min_per_item=1,
            ~abbreviate,
          );
        };
      } else if (all_labeled) {
        consume_even(items, ~show_count, ~total_count=count, ~abbreviate);
      } else {
        consume(
          items,
          ~items_left_to_show=show_count,
          ~total_remaining=count,
          ~min_per_item=min_item,
          ~abbreviate,
        );
      };
    };
  };
};

/* Display width of the ellipsis character: 1 column on screen,
   even though it's 3 UTF-8 bytes. All budget accounting uses
   display characters, not bytes. */
let ellipsis_cost = 1;

let is_comment_token = (s: string): bool => {
  let len: int = String.length(s);
  if (len == 1) {
    String.equal(s, "#");
  } else if (len >= 2
             && Char.equal(s.[0], '#')
             && Char.equal(s.[len - 1], '#')) {
    let rec loop = (idx: int): bool =>
      if (idx >= len - 1) {
        true;
      } else {
        let ch: char = s.[idx];
        Char.equal(ch, '#') || Char.equal(ch, '\n') ? false : loop(idx + 1);
      };
    loop(1);
  } else {
    false;
  };
};

let take_grapheme_prefix =
    (budget: int, clusters: list(string)): list(string) => {
  let rec loop =
          (remaining: int, rest: list(string), acc: list(string))
          : list(string) =>
    if (remaining <= 0) {
      List.rev(acc);
    } else {
      switch (rest) {
      | [] => List.rev(acc)
      | [hd, ...tl] =>
        let w = Unicode.Width.columns_of_cluster(hd);
        if (w > remaining) {
          List.rev(acc);
        } else {
          loop(remaining - w, tl, [hd, ...acc]);
        };
      };
    };
  loop(budget, clusters, []);
};

let abbreviate_string_token = (~min_len: int, s: string): string => {
  let col_len: int = Unicode.Width.columns_of_string(s);
  if (col_len < 2 || col_len <= min_len) {
    available := available^ - col_len;
    s;
  } else {
    let prefix_budget = max(0, min_len - 1);
    let truncated_display_len = prefix_budget + ellipsis_cost;
    /* If truncation+ellipsis would be >= full string, just use full string */
    if (truncated_display_len >= col_len) {
      available := available^ - col_len;
      s;
    } else {
      let clusters: list(string) = Unicode.to_list(s);
      let prefix_clusters: list(string) =
        take_grapheme_prefix(prefix_budget, clusters);
      let prefix: string = String.concat(~sep="", prefix_clusters);
      let truncated: string = prefix ++ flat_ellipses;
      let actual_len =
        Unicode.Width.columns_of_string(prefix) + ellipsis_cost;
      available := available^ - actual_len;
      truncated;
    };
  };
};

/* Truncation for the non-string tokens (vars, constructors, invalid text).
   Same budget arithmetic as `abbreviate_string_token`: display columns, cut
   on grapheme boundaries so we never emit half a codepoint. */
let abbreviate_str = (min_len: int, s: string): string =>
  abbreviate_string_token(~min_len, s);

/* A type variable keeps its identity unless its name is shortened. */
let abbreviate_tyvar = (min_len: int, x: TyVar.t): TyVar.t => {
  let written = TyVar.written(x);
  let shown = abbreviate_str(min_len, written);
  String.equal(shown, written) ? x : TyVar.of_written(shown);
};

/* Whether ExpToSegment spaces the tokens `s1` and `s2` apart (its
   should_add_space). A token not known here, None, is taken to be: the
   space is then charged even if it is not printed, never the reverse. */
let spaced = (s1: option(string), s2: string): bool =>
  switch (s1) {
  | Some(s1) => Token.should_add_space(s1, s2)
  | None => true
  };

/* Whether ExpToSegment spaces text `s` off a `.` before it: `t.x`,
   `t.a…` and `t.:a…`, but `t. my…`. */
let spaced_after_dot = (s: string): bool => spaced(Some("."), s);

/* Abbreviate a label printed as `printed` (see `printed_label`), which
   it is charged in full, with the space `spaced` says goes before it.
   Returns `Label(s) if that fits, or `Invalid(s) if shortened: shown as
   invalid text, a shortened label is printed as it is, unquoted. */
let abbreviate_label =
    (~printed: string, ~spaced: string => bool=_ => false, s: string)
    : [
        | `Label(string)
        | `Invalid(string)
      ] => {
  let cost = (shown: string): int =>
    Unicode.Width.columns_of_string(shown) + (spaced(shown) ? 1 : 0);
  let budget = available^;
  if (budget >= cost(printed)) {
    available := available^ - cost(printed);
    `Label(s);
  } else {
    /* Shortened form: a proper prefix + ellipsis */
    let clusters = Unicode.to_list(s);
    let shorten = (budget: int): string => {
      let prefix_budget =
        min(budget - ellipsis_cost, Unicode.Width.columns_of_string(s) - 1);
      String.concat(~sep="", take_grapheme_prefix(prefix_budget, clusters))
      ++ flat_ellipses;
    };
    let str = shorten(budget);
    let str = spaced(str) ? shorten(budget - 1) : str;
    available := available^ - cost(str);
    `Invalid(str);
  };
};

let indet_term: Exp.term = Invalid("?");
let indet_term_typ: Typ.term = Unknown(Internal);
let indet_term_pat: Pat.term = Invalid("?");
let indet_term_tpat: TPat.term = Invalid("?");

/* ExpToSegment's type precedences (Haz3lcore.Precedence, out of this
   library's reach): lower binds tighter. */
let typ_prec_max = 0;
let typ_prec_dot = 10;
let typ_prec_sum_ap = 11;
let typ_prec_arrow = 13;
let typ_prec_prod = 14;
let typ_prec_binder = 15;
let typ_prec_ap = 23;
let typ_prec_comma = 44;
let typ_prec_let = 45;
let typ_prec_min = 49;

let is_tup_label = (t: Typ.t): bool =>
  switch (Typ.term_of(t)) {
  | TupLabel(_) => true
  /* The predicate asks for a `TupLabel` node itself, which no other form is. */
  | _ => false
  };

/* ExpToSegment.external_precedence_typ, after its Defensive pass: a
   product not already in parentheses gets its own, so is atomic. */
let typ_precedence = (~in_parens: bool, t: Typ.t): int =>
  switch (Typ.term_of(t)) {
  | Unknown(Hole(MultiHole(_)))
  | Sum([_, ..._]) => typ_prec_min
  | Unknown(_)
  | Var(_)
  | Atom(_)
  | DrvQuoteTy(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | TypeMember(_)
  | ProofOf(_)
  | List(_)
  | Prod([])
  | Sig(_)
  | Sum([]) => typ_prec_max
  | Prod([t]) when !is_tup_label(t) => typ_prec_max
  | Prod(_) => in_parens ? typ_prec_comma : typ_prec_max
  | ProdProjection(_) => typ_prec_dot
  | ProdExtension(_) => typ_prec_ap
  | TypParamAp(_) => typ_prec_sum_ap
  | TypTuple(_) => typ_prec_comma
  | Arrow(_) => typ_prec_arrow
  | Rec(_)
  | Poly(_)
  | TypAbs(_) => typ_prec_let
  };

/* ExpToSegment prints no space after a token ending in `…`, so an
   operator after a shortened name loses its leading space. */
let ends_in_ellipsis = (s: string): bool =>
  String.is_suffix(s, ~suffix=flat_ellipses);

let tpat_ends_in_ellipsis = (tp: TPat.t): bool =>
  switch (tp.term) {
  | Var(v) => ends_in_ellipsis(TyVar.written(v))
  | Invalid(s) => ends_in_ellipsis(s)
  /* Answering false charges the space after the pattern, which at worst
     overestimates the width. */
  | _ => false
  };

/* Whether ExpToSegment parenthesizes `t` in an operand slot of
   precedence `at` (its paren_typ_at, or paren_typ_assoc_at if `assoc`). */
let typ_parenthesized =
    (~at: int, ~assoc: bool, ~in_parens: bool, t: Typ.t): bool => {
  let p = typ_precedence(~in_parens, t);
  assoc ? p > at : p >= at;
};

/* Whether ExpToSegment prints `e` without parentheses in any operand
   slot: its external_precedence is Precedence.max. */
let rec exp_atomic = (e: Exp.t): bool =>
  switch (e.term) {
  | Var(_)
  | Invalid(_)
  | Atom(_)
  | DrvQuote(_)
  | EmptyHole
  | Deferral(_)
  | ExplicitNonlabel
  | BuiltinFun(_)
  | Undefined
  | Label(_)
  | Constructor(_)
  | LivelitName(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | ListLit(_)
  | Test(_)
  | HintedTest(_)
  | ProofObject(_)
  | Module(_)
  | Match(_)
  | Tuple([]) => true
  /* Printed as what they hold. */
  | Closure(_, e)
  | DynamicErrorHole(e, _) => exp_atomic(e)
  | Tuple([_, ..._])
  | MultiHole(_)
  | Fun(_)
  | TypFun(_)
  | Dot(_)
  | Let(_)
  | Theorem(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Filter(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | TupleExtension(_)
  | Asc(_)
  | ModuleExp(_) => false
  };

/* The last token ExpToSegment prints for a term, for the space it puts
   after it (see `spaced`): for a type, by the parentheses this module
   charges for (see `typ_parenthesized`). None where that rests on
   parentheses not modelled here. */
let rec typ_last_token = (t: Typ.t): option(string) =>
  switch (Typ.term_of(t)) {
  | Var(v) => Some(TyVar.written(v))
  | Unknown(Hole(Invalid(s))) => Some(s)
  | Unknown(Hole(MultiHole(things))) =>
    Option.bind(List.last(things), ~f=any_last_token)
  | Unknown(Hole(EmptyHole) | Internal | SynSwitch) => Some("?")
  | Atom(a) => Some(BaseAtom.atom_token(a))
  | DrvQuoteTy(s) => Some(DrvSort.to_string(s))
  | ExplicitNonlabel => Some(Token.wild)
  | Label(s) => Some(printed_label(~sort=Typ, ~label_position=false, s))
  | Sum([]) => Some(BaseAtom.void_token)
  | Prod([]) => Some(Token.empty_tuple)
  | Sig(s) => Some(List.is_empty(Sig.items(s)) ? Token.empty_module : "}")
  | TypeMember(r) => typ_last_token(Typ.member_as_written(r))
  | List(_) => Some("]")
  | Parens(_)
  | Prod([_, ..._])
  | TypParamAp(_) => Some(")")
  | ProofOf(_) => Some("end")
  | Projector(_) => None
  | TypTuple(ts) =>
    Option.bind(List.last(ts), ~f=t =>
      typ_operand_last_token(
        ~at=typ_prec_comma,
        ~assoc=false,
        Typ.entry_of_arg(t),
      )
    )
  | Arrow(_, t2) =>
    typ_operand_last_token(~at=typ_prec_arrow, ~assoc=true, t2)
  | ProdProjection(_, t2) =>
    typ_operand_last_token(~at=typ_prec_dot, ~assoc=false, t2)
  | ProdExtension(_, t2) =>
    typ_operand_last_token(~at=typ_prec_ap, ~assoc=false, t2)
  | TupLabel(_, t2) =>
    typ_operand_last_token(~at=typ_prec_prod, ~assoc=false, t2)
  | Rec(_, t2)
  | Poly(_, t2)
  | TypAbs(_, t2) =>
    typ_operand_last_token(~at=typ_prec_binder, ~assoc=true, t2)
  | Sum([_, ..._] as variants) =>
    switch (List.last_exn(variants)) {
    | Variant(c, _, None) => Some(c)
    | Variant(_, _, Some(_)) => Some(")")
    | BadEntry(t) => typ_last_token(t)
    }
  }
/* `t` in an operand slot of precedence `at`: its last token, or the `)`
   of the parentheses it gets there. */
and typ_operand_last_token = (~at: int, ~assoc: bool, t: Typ.t) =>
  typ_parenthesized(~at, ~assoc, ~in_parens=false, t)
    ? Some(")") : typ_last_token(t)
and tpat_last_token = (tp: TPat.t): option(string) =>
  switch (tp.term) {
  | Var(v) => Some(TyVar.written(v))
  | Invalid(s) => Some(s)
  | EmptyHole => Some("?")
  | Param(_)
  | Parens(_) => Some(")")
  | Tuple(tps) => Option.bind(List.last(tps), ~f=tpat_last_token)
  | MultiHole(things) => Option.bind(List.last(things), ~f=any_last_token)
  }
and pat_last_token = (p: Pat.t): option(string) =>
  switch (p.term) {
  | Var(s)
  | Invalid(s)
  | Constructor(s, _) => Some(s)
  | Wild
  | ExplicitNonlabel => Some(Token.wild)
  | EmptyHole => Some("?")
  | Label(s) => Some(Token.label_quote(s))
  | ListLit(_) => Some("]")
  | Parens(_)
  | Ap(_)
  | Tuple(_) => Some(")")
  | Asc(_, t) => typ_last_token(t)
  | MultiHole(things) => Option.bind(List.last(things), ~f=any_last_token)
  | Atom(_)
  | Projector(_)
  | Cons(_)
  | TupLabel(_) => None
  }
and sig_item_last_token = (item: Sig.t): option(string) =>
  switch (item.term) {
  | Invalid(s) => Some(s)
  | EmptyHole => Some("?")
  | MultiHole(things) => Option.bind(List.last(things), ~f=any_last_token)
  | SigLet(p) => pat_last_token(p)
  | SigType(_, t) =>
    typ_operand_last_token(~at=typ_prec_min, ~assoc=false, t)
  | SigTypeAbstract(tp) => tpat_last_token(tp)
  | SigModule(mp) => mpat_last_token(mp)
  }
and mod_last_token = (item: Mod.t): option(string) =>
  switch (item.term) {
  | Invalid(s) => Some(s)
  | EmptyHole => Some("?")
  | MultiHole(things) => Option.bind(List.last(things), ~f=any_last_token)
  | ModType(_, t) => typ_last_token(t)
  | ModLet(_, e)
  | ModRenamed(_, _, e)
  | ModExp(e)
  | ModuleMod(_, e)
  | ModVal(_, e) => exp_last_token(e)
  }
and mpat_last_token = (mp: MPat.t): option(string) =>
  switch (mp.term) {
  | Var(s)
  | Invalid(s) => Some(s)
  | EmptyHole => Some("?")
  | MultiHole(things) => Option.bind(List.last(things), ~f=any_last_token)
  | Asc(_, t) => typ_last_token(t)
  }
and exp_last_token = (e: Exp.t): option(string) =>
  switch (e.term) {
  | Var(s)
  | Invalid(s)
  | Constructor(s, _)
  | LivelitName(s) => Some(s)
  | EmptyHole => Some("?")
  | Deferral(_)
  | ExplicitNonlabel => Some(Token.wild)
  | Undefined => Some(Token.undefined)
  | Label(s) => Some(Token.label_quote(s))
  | Tuple([]) => Some(Token.empty_tuple)
  | ListLit(_) => Some("]")
  /* A tuple is in its own parentheses or another form's. */
  | Parens(_)
  | Tuple([_, ..._])
  | Ap(Forward, _, _)
  | DeferredAp(_) => Some(")")
  | TypAp(_) => Some(">")
  | Test(_)
  | HintedTest(_)
  | ProofObject(_)
  | Match(_) => Some("end")
  | Module(_) => Some("}")
  | Dot(_, l) => exp_last_token(l)
  | MultiHole(things) => Option.bind(List.last(things), ~f=any_last_token)
  | Closure(_, e)
  | DynamicErrorHole(e, _) => exp_last_token(e)
  /* Literals, whose lexemes never end in a token that drops a space. */
  | Atom(_)
  | DrvQuote(_)
  | BuiltinFun(_)
  | Projector(_)
  | Filter(_)
  /* Ending in an operand ExpToSegment may parenthesize. */
  | Fun(_)
  | TypFun(_)
  | Let(_)
  | Theorem(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | ModuleExp(_)
  | Ap(Reverse, _, _)
  | If(_)
  | Seq(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | TupleExtension(_)
  | TupLabel(_)
  | Asc(_) => None
  }
and any_last_token = (any: Any.t): option(string) =>
  switch (any) {
  | Exp(e) => exp_last_token(e)
  | Pat(p) => pat_last_token(p)
  | Typ(t) => typ_last_token(t)
  | TPat(tp) => tpat_last_token(tp)
  | Mod(m) => mod_last_token(m)
  | Sig(s) => sig_item_last_token(s)
  | MPat(mp) => mpat_last_token(mp)
  | Rul(_)
  | Drv(_)
  | Any(_) => None
  };

let is_flat_ellipses = (s: string): bool => String.equal(s, flat_ellipses);

/* A signature item reduced to a bare `…`, or to one whose name is a
   bare `…`: `let …:?`, `type …= ?`. */
let sig_item_collapsed = (item: Sig.t): bool => {
  let rec pat_collapsed = (p: Pat.t): bool =>
    switch (p.term) {
    | Var(s)
    | Invalid(s)
    | Constructor(s, _) => is_flat_ellipses(s)
    /* Named by what they wrap; an application by its head. */
    | Asc(p, _)
    | Parens(p)
    | Projector(_, p)
    | Ap(p, _) => pat_collapsed(p)
    /* Shown whole, or by their shape. */
    | EmptyHole
    | Wild
    | ExplicitNonlabel
    | Atom(_)
    | Label(_)
    | MultiHole(_)
    | ListLit(_)
    | Cons(_)
    | Tuple(_)
    | TupLabel(_) => false
    };
  let rec tpat_collapsed = (tp: TPat.t): bool =>
    switch (tp.term) {
    | Var(v) => is_flat_ellipses(TyVar.written(v))
    | Invalid(s) => is_flat_ellipses(s)
    /* Named by their head. */
    | Param(tp, _)
    | Parens(tp) => tpat_collapsed(tp)
    | EmptyHole
    | MultiHole(_)
    | Tuple(_) => false
    };
  let rec mpat_collapsed = (mp: MPat.t): bool =>
    switch (mp.term) {
    | Var(s)
    | Invalid(s) => is_flat_ellipses(s)
    | Asc(mp, _) => mpat_collapsed(mp)
    | EmptyHole
    | MultiHole(_) => false
    };
  switch (item.term) {
  | Invalid(s) => is_flat_ellipses(s)
  | SigLet(p) => pat_collapsed(p)
  | SigModule(mp) => mpat_collapsed(mp)
  | SigType(tp, _)
  | SigTypeAbstract(tp) => tpat_collapsed(tp)
  | EmptyHole
  | MultiHole(_) => false
  };
};

/* `in_parens` is ExpToSegment's `already_paren`: a tuple there is
   printed without parentheses of its own. */
let rec abbreviate_exp = (~in_parens: bool=false, exp: Exp.t): Exp.t => {
  let initial = available^;
  if (initial <= 0) {
    /* Unit-cost atoms: don't replace with ellipsis (same cost, less informative) */
    switch (exp.term) {
    | EmptyHole
    | Deferral(_) =>
      available := available^ - 1;
      exp;
    | _ =>
      available := available^ - ellipsis_cost;
      flat_ellipses_term();
    };
  } else {
    let rewrap = (term: Exp.term): Exp.t => {
      {
        ...exp,
        term,
      };
    };
    let wrap_or = (term, str): Exp.term =>
      if (available^ >= String.length(str)) {
        available := available^ - String.length(str);
        term;
      } else {
        Invalid(abbreviate_str(available^, str));
      };

    let abbreviate_list_seq = (xs: list(Exp.t)): list(Exp.t) =>
      AbbrevSequence.run(~items=xs, ~abbreviate=abbreviate_exp);
    let abbreviate_tuple_seq = (xs: list(Exp.t)): list(Exp.t) =>
      AbbrevSequence.run(~items=xs, ~abbreviate=abbreviate_exp);

    // Helper to handle cases where we need to check available space and potentially return indet_term
    let handle_op_indet =
        (
          ~cost: int,
          ~make_term: (Exp.t, Exp.t) => Exp.term,
          e1: Exp.t,
          e2: Exp.t,
        )
        : Exp.term =>
      if (available^ <= cost) {
        available := available^ - ellipsis_cost;
        Invalid(flat_ellipses);
      } else {
        available := available^ - cost;
        let e1' = abbreviate_exp(e1);
        if (available^ > 0) {
          let e2' = abbreviate_exp(e2);
          make_term(e1', e2');
        } else {
          e1'.term;
        };
      };

    // Helper for unary operations
    let handle_unary =
        (~cost: int, ~make_term: Exp.t => Exp.term, e: Exp.t): Exp.term =>
      if (available^ <= cost) {
        available := available^ - ellipsis_cost;
        Invalid(flat_ellipses);
      } else {
        available := available^ - cost;
        make_term(abbreviate_exp(e));
      };

    let term: Exp.term =
      switch (exp |> Exp.term_of) {
      | Fun(_p, _e, _, Some(s)) => Invalid("<" ++ s ++ ">")
      | Fun(_p, _e, _, None) => Invalid("<function>")
      | BuiltinFun(f) => Invalid("<" ++ f ++ ">")
      | Tuple([{ term: TupLabel(_), _ } as e]) =>
        /* `(x=e)`, its parentheses reserved. A collapsed field would
           print as the one-tuple `(_=…)`, wider than the `…` it is
           charged: drop the tuple, and its parentheses, instead. */
        let parens = in_parens ? 0 : 2;
        let (e', _) =
          AbbrevBudget.with_budget(~budget=available^ - parens, ~run=() =>
            abbreviate_exp(e)
          );
        switch (e'.term) {
        | TupLabel(_) =>
          available := available^ - parens;
          Tuple([e']);
        /* Only a field that kept its label needs the one-tuple to print as
           `(x=e)`; anything it collapsed to stands alone. */
        | term => term
        };
      | Tuple([e]) =>
        /* `(_=e)`, or `_=e` in parentheses already. */
        let cost = (in_parens ? 0 : 2) + 2;
        if (available^ < cost + 1) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - cost;
          Tuple([abbreviate_exp(e)]);
        };
      | DynamicErrorHole(_exp, err) =>
        Invalid("<" ++ InvalidOperationError.show(err) ++ ">")

      // Atomic string cases
      | Invalid(x) =>
        let abbreviated =
          is_comment_token(x)
            ? abbreviate_string_token(~min_len=available^, x)
            : abbreviate_str(available^, x);
        Invalid(abbreviated);
      | Atom(String(s)) =>
        available := available^ - 2; // deduct quotes first for honest budget accounting
        if (available^ <= 0) {
          available := available^ - ellipsis_cost;
          Atom(String(flat_ellipses));
        } else {
          let str = abbreviate_string_token(~min_len=available^, s);
          Atom(String(str));
        };
      | DrvQuote(_, _) => Invalid("<drv term>")
      | Var(v) => Var(abbreviate_str(available^, v))
      | Label(_) => abbreviate_exp_label(~label_position=false, exp).term
      | ExplicitNonlabel => ExplicitNonlabel
      | Constructor(c, t) => Constructor(abbreviate_str(available^, c), t)
      | LivelitName(v) => LivelitName(abbreviate_str(available^, v))

      // Other atomic cases
      | EmptyHole =>
        available := available^ - 1;
        EmptyHole;
      | ListLit([]) =>
        if (available^ < 2) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 2;
          ListLit([]);
        }
      | Tuple([]) =>
        if (available^ < 2) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 2;
          Tuple([]);
        }
      | Deferral(pos) =>
        available := available^ - 1;
        Deferral(pos);
      | Undefined => wrap_or(Undefined, "undefined")
      | Atom(Bool(b)) => wrap_or(Atom(Bool(b)), string_of_bool(b))
      | Atom(Int(n) | Nat(n)) =>
        //TODO: smarter number summarization?
        wrap_or(Atom(Int(n)), Bigint.to_string(n))
      | Atom(SInt(n)) => wrap_or(Atom(SInt(n)), string_of_int(n))
      | Atom(Float(f)) =>
        Invalid(abbreviate_str(available^, string_of_float(f)))

      // composite literal cases
      | ListLit(xs) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 2; /* brackets */
          ListLit(abbreviate_list_seq(xs));
        }
      | Tuple([_, _, ..._] as xs) =>
        /* `a, b` in the parentheses ExpToSegment adds unless it is in
           some already (a `Parens`, which charges its own). */
        let parens = in_parens ? 0 : 2;
        if (available^ < parens + 1) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          let (abbreviated, _) =
            AbbrevBudget.with_budget(~budget=available^ - parens, ~run=() =>
              abbreviate_tuple_seq(xs)
            );
          /* Avoid producing single-element tuples from multi-element inputs,
             since ExpToSegment renders Tuple([e]) as (_ = e) which can be
             longer than the abbreviated content. Extract the text from the
             single Invalid element to preserve count annotations (…+N).
             Unparenthesized, they are charged no parentheses. */
          switch (abbreviated) {
          | [{ term: Invalid(s), _ }] => Invalid(s)
          | [single] => single.term
          /* A wildcard on purpose: the arm above unwraps every singleton,
             labeled or not. Any other count prints as a tuple, so keeps its
             parentheses. */
          | _ =>
            available := available^ - parens;
            Tuple(abbreviated);
          };
        };
      | TupLabel(e1, e2) =>
        /* Min TupLabel: label (1) + "=" (1) + value (1) = 3.
           Truncated labels use Invalid (no backtick quoting). */
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 1; /* "=" */
          let remaining: int = available^;
          /* Give label its estimated length if possible, else at least 1. */
          let label_est = AbbrevBudget.label_estimated_length(~label=e1);
          let label_budget =
            if (remaining >= label_est) {
              label_est;
            } else {
              max(1, remaining - 1);
            };
          let label_budget = min(label_budget, remaining - 1);
          let (label', _): (Exp.t, int) =
            AbbrevBudget.with_budget(~budget=label_budget, ~run=() =>
              abbreviate_exp_label(~label_position=true, e1)
            );
          let (value', _): (Exp.t, int) =
            AbbrevBudget.with_budget(~budget=available^, ~run=() =>
              abbreviate_exp(e2)
            );
          TupLabel(label', value');
        }
      | Dot(e1, e2) =>
        /* `e1.l`: a compound `e1` in the parentheses ExpToSegment adds,
           then the `.`, spaced off it as `spaced` says. */
        if (available^ <= 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          let parens = exp_atomic(e1) ? 0 : 2;
          available := available^ - 1 - parens; /* "." */
          /* Leave a space and a one-column label. These parentheses are
             a tuple's own. */
          let (e1', _) =
            AbbrevBudget.with_budget(~budget=available^ - 2, ~run=() =>
              abbreviate_exp(~in_parens=parens > 0, e1)
            );
          let wrapped = parens > 0 && !exp_atomic(e1');
          if (parens > 0 && !wrapped) {
            available := available^ + parens;
          };
          if (spaced(wrapped ? Some(")") : exp_last_token(e1'), ".")) {
            available := available^ - 1;
          };
          Dot(
            e1',
            abbreviate_exp_label(~label_position=true, ~after_dot=true, e2),
          );
        }
      | Ap(Forward, { term: Constructor(_str, _), _ } as konst, arg) =>
        if (available^ < 4) {
          /* Min: 1 name + ( + 1 arg + ) = 4 */
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          let name_budget = available^ - 3; /* reserve ( + 1 arg + ) */
          let (konst, _) =
            AbbrevBudget.with_budget(~budget=name_budget, ~run=() =>
              abbreviate_exp(konst)
            );
          available := available^ - 2; /* parens */
          let arg = abbreviate_exp(~in_parens=true, arg);
          Ap(Forward, konst, arg);
        }
      | Parens(e) =>
        if (available^ < 3) {
          /* Min: ( + 1 content + ) = 3 */
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 2;
          Parens(abbreviate_exp(~in_parens=true, e));
        }

      // Ascriptions

      | Asc(e, t1) =>
        handle_op_indet(
          ~cost=3, // " : "
          ~make_term=(e', _) => Asc(e', t1),
          e,
          e // dummy second arg since Asc only has one expression
        )
      // Indeterminant forms

      // List operations
      | Cons(e1, e2) =>
        handle_op_indet(
          ~cost=4, // " :: "
          ~make_term=(e1', e2') => Cons(e1', e2'),
          e1,
          e2,
        )
      | ListConcat(e1, e2) =>
        handle_op_indet(
          ~cost=3, // " @ "
          ~make_term=(e1', e2') => ListConcat(e1', e2'),
          e1,
          e2,
        )

      // Unary operations
      | UnOp(Bool(Not), e) =>
        handle_unary(
          ~cost=2, // "! " (op + space)
          ~make_term=e' => UnOp(Bool(Not), e'),
          e,
        )
      | UnOp(SInt(Minus), e) =>
        handle_unary(
          ~cost=2, // "- " (op + space)
          ~make_term=e' => UnOp(SInt(Minus), e'),
          e,
        )
      | UnOp(Float(Minus), e) =>
        handle_unary(
          ~cost=2, // "~. " (op + space) -- actually "-. " is 3 chars
          ~make_term=e' => UnOp(Float(Minus), e'),
          e,
        )
      | UnOp(Nat(Minus), e) =>
        handle_unary(
          ~cost=2, // "- " (op + space)
          ~make_term=e' => UnOp(Nat(Minus), e'),
          e,
        )
      | UnOp(Int(Minus), e) =>
        handle_unary(
          ~cost=2, // "- " (op + space)
          ~make_term=e' => UnOp(Int(Minus), e'),
          e,
        )
      // Binary operations
      | BinOp(op, e1, e2) =>
        let op_str = FormId.bin_op_to_string(op);
        /* Display cost: " op " = op_len + 2 spaces */
        let op_cost = String.length(op_str) + 2;

        if (available^ < op_cost + 2) {
          /* Not enough for op + minimum 1-char operands */
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - op_cost;
          let e1' = abbreviate_exp(e1);
          if (available^ > 0) {
            let e2' = abbreviate_exp(e2);
            BinOp(op, e1', e2');
          } else {
            e1'.term;
          };
        };

      | TupleExtension(e1, e2) =>
        if (available^ <= 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 3; // "..."
          let e1' = abbreviate_exp(e1);
          if (available^ > 0) {
            let e2' = abbreviate_exp(e2);
            TupleExtension(e1', e2');
          } else {
            e1'.term;
          };
        }
      | Ap(Forward, e1, e2) =>
        if (available^ <= 1) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 1; // space between terms
          let e1' = abbreviate_exp(e1);
          if (available^ > 0) {
            let e2' = abbreviate_exp(~in_parens=true, e2);
            Ap(Forward, e1', e2');
          } else {
            e1'.term;
          };
        }

      //similar to ap, except with builtin tuple for args
      | DeferredAp(e, es) =>
        if (available^ <= 1) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 1; // space between terms
          let e' = abbreviate_exp(e);
          if (available^ > 0) {
            let es' = List.map(~f=(e: Exp.t) => abbreviate_exp(e), es);
            DeferredAp(e', es');
          } else {
            e'.term;
          };
        }

      | Test(e) =>
        handle_unary(
          ~cost=9, // "test " + " end"
          ~make_term=e' => Test(e'),
          e,
        )
      | HintedTest(e, hint) =>
        handle_op_indet(
          ~cost=15, // "hint " + " test " + " end"
          ~make_term=(e', hint') => HintedTest(e', hint'),
          e,
          hint,
        )
      | Seq(e1, e2) =>
        handle_op_indet(
          ~cost=2, // "; "
          ~make_term=(e1', e2') => Seq(e1', e2'),
          e1,
          e2,
        )
      | If(e1, e2, e3) =>
        if (available^ <= 14) {
          // "if then else "
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 14;
          let e1' = abbreviate_exp(e1);
          if (available^ > 0) {
            let e2' = abbreviate_exp(e2);
            if (available^ > 0) {
              let e3' = abbreviate_exp(e3);
              If(e1', e2', e3');
            } else {
              e2'.term;
            };
          } else {
            e1'.term;
          };
        }
      | Ap(Reverse, e1, e2) =>
        handle_op_indet(
          ~cost=1, // space between terms
          ~make_term=(e1', e2') => Ap(Reverse, e1', e2'),
          e1,
          e2,
        )

      | Let(p, e1, e2) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ < 4) {
          available := available^ - 3;
          Invalid("let");
        } else if (available^ < 6) {
          available := available^ - 4;
          Invalid("let…");
        } else if (available^ < 7) {
          available := available^ - 6;
          Invalid("let…in");
        } else if (available^ < 14) {
          available := available^ - 7;
          Invalid("let…in…");
        } else {
          /* Full form: "let " (4) + p + " = " (3) + e1 + " in " (4) + e2 */
          available := available^ - 11; /* 4 + 3 + 4 overhead */
          let pool = available^;
          let budgets = AbbrevBudget.split_evenly(~total=pool, ~parts=3);
          let (p', _) =
            AbbrevBudget.with_budget(~budget=List.hd_exn(budgets), ~run=() =>
              abbreviate_pat(p)
            );
          let (e1', _) =
            AbbrevBudget.with_budget(
              ~budget=List.nth_exn(budgets, 1), ~run=() =>
              abbreviate_exp(e1)
            );
          let (e2', _) =
            AbbrevBudget.with_budget(
              ~budget=List.nth_exn(budgets, 2), ~run=() =>
              abbreviate_exp(e2)
            );
          Let(p', e1', e2');
        }

      | Theorem(p, e1, e2) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ < 8) {
          available := available^ - 3;
          Invalid("thm");
        } else if (available^ < 10) {
          available := available^ - 8;
          Invalid("theorem…");
        } else if (available^ < 11) {
          available := available^ - 10;
          Invalid("theorem…in");
        } else if (available^ < 18) {
          available := available^ - 11;
          Invalid("theorem…in…");
        } else {
          /* Full: "theorem " (8) + p + " = " (3) + e1 + " in " (4) + e2 */
          available := available^ - 15;
          let pool = available^;
          let budgets = AbbrevBudget.split_evenly(~total=pool, ~parts=3);
          let (p', _) =
            AbbrevBudget.with_budget(~budget=List.hd_exn(budgets), ~run=() =>
              abbreviate_pat(p)
            );
          let (e1', _) =
            AbbrevBudget.with_budget(
              ~budget=List.nth_exn(budgets, 1), ~run=() =>
              abbreviate_exp(e1)
            );
          let (e2', _) =
            AbbrevBudget.with_budget(
              ~budget=List.nth_exn(budgets, 2), ~run=() =>
              abbreviate_exp(e2)
            );
          Theorem(p', e1', e2');
        }

      | ProofObject(t) =>
        if (available^ < 8) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 12) {
          Invalid("proof_object");
        } else if (available^ <= 13) {
          Invalid("proof_object…");
        } else if (available^ <= 18) {
          Invalid("proof_object…end");
        } else {
          available := available^ - 16;
          let t' = abbreviate_exp(t);
          ProofObject(t');
        }

      | Use(t1, e1) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 3) {
          Invalid("use");
        } else if (available^ <= 4) {
          Invalid("use…");
        } else if (available^ <= 6) {
          Invalid("use…in");
        } else if (available^ <= 8) {
          Invalid("use…in…");
        } else {
          available := available^ - 8;
          let t1' = abbreviate_typ(t1);
          if (available^ > 3) {
            // " = "
            available := available^ - 3;
            let e1' = abbreviate_exp(e1);
            Use(t1', e1');
          } else {
            Use(
              t1',
              {
                ...e1,
                term: indet_term,
              },
            );
          };
        }

      | TyAlias(tp, t, e) =>
        /* `type ? = ? in ?` */
        let min_cost = 15;
        if (available^ < 4) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 4) {
          Invalid("type");
        } else if (available^ <= 6) {
          Invalid("type…");
        } else if (available^ <= 7) {
          Invalid("type…in");
        } else if (available^ < min_cost) {
          Invalid("type…in…");
        } else {
          available := available^ - 12; // "type " " = " " in "
          let (tp', _) =
            AbbrevBudget.with_budget(~budget=available^ - 2, ~run=() =>
              abbreviate_tpat(tp)
            );
          if (tpat_ends_in_ellipsis(tp')) {
            available := available^ + 1; /* `type T…= t` */
          };
          let (t', _) =
            AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
              abbreviate_typ(t)
            );
          TyAlias(tp', t', abbreviate_exp(e));
        };

      | FixF(p, e, t) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 3) {
          Invalid("fix");
        } else if (available^ <= 5) {
          Invalid("fix…");
        } else if (available^ <= 6) {
          Invalid("fix…→");
        } else if (available^ <= 7) {
          Invalid("fix…→…");
        } else {
          available := available^ - 7;
          let p' = abbreviate_pat(p);
          if (available^ > 4) {
            // " -> "
            available := available^ - 4;
            let e' = abbreviate_exp(e);
            FixF(p', e', t);
          } else {
            FixF(
              p',
              {
                ...e,
                term: indet_term,
              },
              t,
            );
          };
        }

      | Match(exp, pat_exp_pairs) =>
        if (available^ <= 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 4) {
          Invalid("case");
        } else if (available^ <= 7) {
          Invalid("case…");
        } else if (available^ <= 8) {
          Invalid("case…end");
        } else {
          available := available^ - 8;
          let exp' = abbreviate_exp(exp);
          let abbreviate_pair = ((p, e)) => (
            abbreviate_pat(p),
            abbreviate_exp(e),
          );
          let rec go = pairs =>
            switch (pairs) {
            | [] => []
            | [pair, ...pairs] =>
              let hd = abbreviate_pair(pair);
              if (available^ > 12) {
                available := available^ - 6; // "| " " => "
                [hd, ...go(pairs)];
                // } else if (available^ > 6) {
                //   available := available^ - 6; // "| " " => "
                //   [hd, (flat_ellipses_term_pat(), flat_ellipses_term())];
              } else if (available^ > 6) {
                [hd];
              } else {
                [];
              };
            };
          let pairs = go(pat_exp_pairs);
          Match(exp', pairs);
        }

      | TypAp(e, t) =>
        /* Auto-formatted as `<e> @< <t> >`: 6 columns around the operands,
           the smallest whole form `f @< ? >` taking 8. Below that, the
           5-column `…@<…>` stands for it. */
        let typ_ap_cost = 6;
        let elided = flat_ellipses ++ "@<" ++ flat_ellipses ++ ">";
        let elided_cost = Unicode.Width.columns_of_string(elided);
        if (available^ < elided_cost) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ < typ_ap_cost + 2) {
          available := available^ - elided_cost;
          Invalid(elided);
        } else {
          available := available^ - typ_ap_cost;
          /* Leave the type argument at least its `?`. */
          let (e', _) =
            AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
              abbreviate_exp(e)
            );
          /* A shortened head is printed without its space: `f…@< t >`. */
          switch (e'.term) {
          | Var(s)
          | Invalid(s) when ends_in_ellipsis(s) => available := available^ + 1
          /* Any other head stays charged for its space, which at worst
             overestimates the width. */
          | _ => ()
          };
          let t' =
            abbreviate_typ_at(
              ~at=typ_prec_min,
              ~assoc=false,
              ~in_parens=false,
              t,
            );
          TypAp(e', t');
        };

      | TypFun(tpat, e, name) =>
        /* `typfun ? -> ?` */
        let min_cost = 13;
        if (available^ < 6) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 6) {
          Invalid("typfun");
        } else if (available^ <= 7) {
          Invalid("typfun…");
        } else if (available^ <= 8) {
          Invalid("typfun…→");
        } else if (available^ < min_cost) {
          Invalid("typfun…→…");
        } else {
          available := available^ - 11; // "typfun " " -> "
          let (tpat', _) =
            AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
              abbreviate_tpat(tpat)
            );
          if (tpat_ends_in_ellipsis(tpat')) {
            available := available^ + 1; /* `typfun a…-> e` */
          };
          TypFun(tpat', abbreviate_exp(e), name);
        };

      | Forall(p, e) =>
        if (available^ < 6) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 6) {
          Invalid("forall");
        } else if (available^ <= 7) {
          Invalid("forall…");
        } else if (available^ <= 8) {
          Invalid("forall…→");
        } else if (available^ <= 9) {
          Invalid("forall…→…");
        } else {
          available := available^ - 7;
          let p' = abbreviate_pat(p);
          if (available^ > 4) {
            // " -> "
            available := available^ - 4;
            let e' = abbreviate_exp(e);
            Forall(p', e');
          } else {
            Forall(
              p',
              {
                ...e,
                term: indet_term,
              },
            );
          };
        }

      | Closure(env, exp) =>
        handle_unary(
          ~cost=1, // space between terms
          ~make_term=e' => Closure(env, e'),
          exp,
        )

      | MultiHole(things) =>
        if (available^ <= 1) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 1; // space
          MultiHole(List.map(~f=abbreviate_any, things));
        }
      | Filter(_) =>
        //TODO

        available := available^ - ellipsis_cost;
        Invalid(flat_ellipses);
      | Projector(data, e) => Projector(data, abbreviate_exp(e))
      | Module(items) =>
        /* Modules should typically be expanded to labeled tuples before
           abbreviation runs (in probe values). Handle gracefully anyway. */
        if (available^ <= 2) {
          indet_term;
        } else {
          available := available^ - 2; // { }
          Module(
            List.map(
              ~f=abbreviate_mod_item,
              Exp.module_items_as_written(items),
            ),
          );
        }
      | ModuleExp(mp, def, body) =>
        if (available^ <= 12) {
          indet_term;
        } else {
          available := available^ - 13; /* "module " " = " " in " */
          ModuleExp(
            abbreviate_mpat(mp),
            abbreviate_exp(def),
            abbreviate_exp(body),
          );
        }
      };
    let result = rewrap(term);
    /* Safety net: if the form overspent, retry with budget-1.
       This ensures monotonicity: output at budget B is at least as wide
       as output at budget B-1, since we fall back to exactly that. */
    if (available^ < 0) {
      /* Restore available to initial before retrying */
      available := initial;
      let retry_budget = initial - 1;
      if (retry_budget <= 0) {
        available := initial - ellipsis_cost;
        flat_ellipses_term();
      } else {
        let (retried, _) =
          AbbrevBudget.with_budget(~budget=retry_budget, ~run=() =>
            abbreviate_exp(~in_parens, exp)
          );
        retried;
      };
    } else {
      result;
    };
  };
}
/* A label `l`, charged as printed (see `printed_label`, and
   `abbreviate_label` for `after_dot`); other terms are abbreviated as
   usual. */
and abbreviate_exp_label =
    (~label_position: bool, ~after_dot: bool=false, l: Exp.t): Exp.t =>
  switch (l.term) {
  | Label(s) =>
    let printed = printed_label(~sort=Exp, ~label_position, s);
    let spaced = after_dot ? spaced_after_dot : (_ => false);
    label_node(
      l,
      switch (abbreviate_label(~printed, ~spaced, s)) {
      | `Label(s) => Label(s)
      | `Invalid(s) => Invalid(s)
      },
    );
  /* Only a `Label` is in label position; anything else is a term. */
  | _ => abbreviate_exp(l)
  }
and abbreviate_mod_item = (item: Mod.t): Mod.t => {
  let rewrap = (term: Mod.term): Mod.t => {
    ...item,
    term,
  };
  let term: Mod.term =
    switch (item.term) {
    | Invalid(s) => Invalid(abbreviate_str(available^, s))
    | EmptyHole => EmptyHole
    | MultiHole(things) => MultiHole(List.map(~f=abbreviate_any, things))
    | ModLet(p, e) =>
      if (available^ <= 5) {
        Invalid(flat_ellipses);
      } else {
        available := available^ - 6; // "let " " = "
        let p' = abbreviate_pat(p);
        let e' = abbreviate_exp(e);
        ModLet(p', e');
      }
    | ModRenamed(labels, p, e) =>
      abbreviate_mod_item({
        ...item,
        term: Mod.renamed_as_written(labels, p, e),
      }).
        term
    | ModType(tp, t) =>
      if (available^ <= 6) {
        Invalid(flat_ellipses);
      } else {
        available := available^ - 7; // "type " " = "
        let tp' = abbreviate_tpat(tp);
        let t' = abbreviate_typ(t);
        ModType(tp', t');
      }
    | ModExp(e) => ModExp(abbreviate_exp(e))
    | ModuleMod(mp, e) =>
      if (available^ <= 9) {
        Invalid(flat_ellipses);
      } else {
        available := available^ - 10; // "module " " = "
        ModuleMod(abbreviate_mpat(mp), abbreviate_exp(e));
      }
    /* Abbreviated as the `module` item it prints as: a cut name need not
       read as a module's any more. */
    | ModVal(x, e) when Token.is_ctr(x) =>
      abbreviate_mod_item({
        ...item,
        term: ModuleMod(MPat.fresh(Var(x)), e),
      }).
        term
    | ModVal(x, e) =>
      if (available^ <= 5) {
        Invalid(flat_ellipses);
      } else {
        available := available^ - 6; // "let " " = "
        let x' = abbreviate_str(available^, x);
        ModVal(x', abbreviate_exp(e));
      }
    };
  rewrap(term);
}
/* A signature item, charged as printed, or a bare `…` if not even
   `let ` or `type  = ?` around a one-column name fits. */
and abbreviate_sig_item = (item: Sig.t): Sig.t => {
  let rewrap = (term: Sig.term): Sig.t => {
    ...item,
    term,
  };
  let elide = (): Sig.term => {
    available := available^ - ellipsis_cost;
    Invalid(flat_ellipses);
  };
  let term: Sig.term =
    switch (item.term) {
    | Invalid(s) => Invalid(abbreviate_str(available^, s))
    | EmptyHole =>
      available := available^ - 1; /* "?" */
      EmptyHole;
    | MultiHole(things) =>
      let gaps = max(0, List.length(things) - 1);
      if (available^ <= gaps + 1) {
        elide();
      } else {
        available := available^ - gaps; /* spaces */
        MultiHole(List.map(~f=abbreviate_any, things));
      };
    | SigLet(p) =>
      /* "let " <p> */
      if (available^ < 5) {
        elide();
      } else {
        available := available^ - 4;
        SigLet(abbreviate_pat(p));
      }
    | SigType(tp, t) =>
      /* "type " <tp> " = " <t>, the space before `=` dropped after a
         name ending in `…`. */
      if (available^ < 10) {
        elide();
      } else {
        available := available^ - 5;
        let (tp', _) =
          AbbrevBudget.with_budget(~budget=available^ - 4, ~run=() =>
            abbreviate_tpat(tp)
          );
        available := available^ - (tpat_ends_in_ellipsis(tp') ? 2 : 3);
        SigType(
          tp',
          abbreviate_typ_at(
            ~at=typ_prec_min,
            ~assoc=false,
            ~in_parens=false,
            t,
          ),
        );
      }
    | SigModule(mp) =>
      if (available^ <= 6) {
        Invalid(flat_ellipses);
      } else {
        available := available^ - 7; /* "module " */
        SigModule(abbreviate_mpat(mp));
      }
    | SigTypeAbstract(tp) =>
      if (available^ <= 4) {
        Invalid(flat_ellipses);
      } else {
        available := available^ - 5; /* "type " */
        SigTypeAbstract(abbreviate_tpat(tp));
      }
    };
  rewrap(term);
}
and abbreviate_mpat = (mp: MPat.t): MPat.t => {
  let rewrap = (term: MPat.term): MPat.t => {
    ...mp,
    term,
  };
  let term: MPat.term =
    switch (mp.term) {
    | Var(v) => Var(abbreviate_str(available^, v))
    | Asc(inner, typ) =>
      if (available^ <= 2) {
        Var(flat_ellipses);
      } else {
        available := available^ - 2; /* ": " */
        Asc(abbreviate_mpat(inner), abbreviate_typ(typ));
      }
    | EmptyHole => EmptyHole
    | Invalid(s) => Invalid(abbreviate_str(available^, s))
    | MultiHole(things) => MultiHole(List.map(~f=abbreviate_any, things))
    };
  rewrap(term);
}
and abbreviate_pat = (pat: Pat.t): Pat.t => {
  let initial = available^;
  if (initial <= 0) {
    switch (pat.term) {
    | EmptyHole =>
      available := available^ - 1;
      pat;
    | _ =>
      available := available^ - ellipsis_cost;
      flat_ellipses_term_pat();
    };
  } else {
    let rewrap = (term: Pat.term): Pat.t => {
      {
        ...pat,
        term,
      };
    };

    let wrap_or = (term, str): Pat.term =>
      if (available^ >= String.length(str)) {
        available := available^ - String.length(str);
        term;
      } else {
        Invalid(abbreviate_str(available^, str));
      };

    let term: Pat.term =
      switch (pat.term) {
      | Wild =>
        available := available^ - 1; /* "_" */
        Wild;
      | ExplicitNonlabel =>
        available := available^ - 1; /* "_" */
        ExplicitNonlabel;
      | Var(v) => Var(abbreviate_str(available^, v))
      | Label(_) => abbreviate_pat_label(~label_position=false, pat).term
      | Atom(Int(n)) => wrap_or(Atom(Int(n)), Bigint.to_string(n))
      | Atom(Nat(n)) => wrap_or(Atom(Nat(n)), Bigint.to_string(n))
      | Atom(SInt(n)) => wrap_or(Atom(SInt(n)), string_of_int(n))
      | Atom(Float(f)) =>
        Invalid(abbreviate_str(available^, string_of_float(f)))
      | Atom(String(s)) =>
        available := available^ - 2; // deduct quotes first for honest budget accounting
        if (available^ <= 0) {
          available := available^ - ellipsis_cost;
          Atom(String(flat_ellipses));
        } else {
          let str = abbreviate_string_token(~min_len=available^, s);
          Atom(String(str));
        };
      | Atom(Bool(b)) => wrap_or(Atom(Bool(b)), string_of_bool(b))
      | Cons(p1, p2) =>
        if (available^ < 4) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 4) {
          Invalid("…::…");
        } else {
          available := available^ - 2; // "::"
          let p1' = abbreviate_pat(p1);
          if (available^ > 1) {
            available := available^ - 1;
            let p2' = abbreviate_pat(p2);
            Cons(p1', p2');
          } else {
            Cons(
              p1',
              {
                ...p2,
                term: indet_term_pat,
              },
            );
          };
        }

      | Ap(p1, p2) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 3) {
          Invalid("(…)");
        } else {
          available := available^ - 2; // "()"
          let p1' = abbreviate_pat(p1);
          if (available^ > 1) {
            available := available^ - 1;
            let p2' = abbreviate_pat(p2);
            Ap(p1', p2');
          } else {
            Ap(
              p1',
              {
                ...p2,
                term: indet_term_pat,
              },
            );
          };
        }

      | Asc(p, t1) =>
        /* `p:t`: ExpToSegment spaces neither side of the `:`. */
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 1; /* ":" */
          let (p', _) =
            AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
              abbreviate_pat(p)
            );
          Asc(p', abbreviate_typ(t1));
        }

      | ListLit(ps) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 3) {
          Invalid("[…]");
        } else {
          available := available^ - 2; // "[]"
          let ps' = List.map(~f=abbreviate_pat, ps);
          ListLit(ps');
        }

      | Tuple(ps) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else if (available^ <= 3) {
          Invalid("(…)");
        } else {
          available := available^ - 2; // "()"
          let ps' = List.map(~f=abbreviate_pat, ps);
          Tuple(ps');
        }

      | TupLabel(p1, p2) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 1; /* "=" */
          let p1' = abbreviate_pat_label(~label_position=true, p1);
          TupLabel(p1', abbreviate_pat(p2));
        }

      | MultiHole(things) =>
        if (available^ <= 1) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 1; // space
          MultiHole(List.map(~f=abbreviate_any, things));
        }

      | Invalid(str) =>
        let abbreviated =
          is_comment_token(str)
            ? abbreviate_string_token(~min_len=available^, str)
            : abbreviate_str(available^, str);
        Invalid(abbreviated);
      | EmptyHole =>
        available := available^ - 1;
        EmptyHole;
      | Constructor(name, typ) =>
        /* Printed as its name alone. */
        Constructor(abbreviate_str(available^, name), typ)
      | Parens(p) =>
        if (available^ <= 3) {
          available := available^ - ellipsis_cost;
          Invalid(flat_ellipses);
        } else {
          available := available^ - 3; // "()"
          Parens(abbreviate_pat(p));
        }
      | Projector(data, p) => Projector(data, abbreviate_pat(p))
      };
    let result = rewrap(term);
    if (available^ < 0) {
      available := initial;
      let retry_budget = initial - 1;
      if (retry_budget <= 0) {
        available := initial - ellipsis_cost;
        flat_ellipses_term_pat();
      } else {
        let (retried, _) =
          AbbrevBudget.with_budget(~budget=retry_budget, ~run=() =>
            abbreviate_pat(pat)
          );
        retried;
      };
    } else {
      result;
    };
  };
}
/* A label `l`, charged as printed (see `printed_label`); other patterns
   are abbreviated as usual. */
and abbreviate_pat_label = (~label_position: bool, l: Pat.t): Pat.t =>
  switch (l.term) {
  | Label(s) =>
    let printed = printed_label(~sort=Pat, ~label_position, s);
    label_node(
      l,
      switch (abbreviate_label(~printed, s)) {
      | `Label(s) => Label(s)
      | `Invalid(s) => Invalid(s)
      },
    );
  /* Only a `Label` is in label position; anything else is a pattern. */
  | _ => abbreviate_pat(l)
  }
and abbreviate_typ = (typ: Typ.t): Typ.t =>
  abbreviate_typ_ctx(~in_parens=false, typ)
/* A label `l`, charged as printed (see `printed_label`); other types are
   abbreviated as usual. Typ has no Invalid: a shortened label is an
   invalid hole, printed unquoted (see `abbreviate_label` for
   `after_dot`). */
and abbreviate_typ_label =
    (~label_position: bool, ~after_dot: bool=false, l: Typ.t): Typ.t =>
  switch (l.term) {
  | Label(s) =>
    let printed = printed_label(~sort=Typ, ~label_position, s);
    let spaced = after_dot ? spaced_after_dot : (_ => false);
    label_node(
      l,
      switch (abbreviate_label(~printed, ~spaced, s)) {
      | `Label(s) => Label(s)
      | `Invalid(s) => Unknown(Hole(Invalid(s)))
      },
    );
  /* Only a `Label` is in label position; anything else is a type. */
  | _ => abbreviate_typ(l)
  }
/* A type in an operand slot of precedence `at` (see `typ_precedence`),
   charged for the parentheses ExpToSegment adds around it there. They
   are refunded if it collapses to a form that needs none, such as `?`. */
and abbreviate_typ_at =
    (~at: int, ~assoc: bool, ~in_parens: bool, typ: Typ.t): Typ.t => {
  let wrapped = (t: Typ.t): bool =>
    typ_parenthesized(~at, ~assoc, ~in_parens, t);
  if (!wrapped(typ)) {
    abbreviate_typ_ctx(~in_parens, typ);
  } else if (available^ < 3) {
    available := available^ - 1;
    {
      ...typ,
      term: indet_term_typ,
    };
  } else {
    available := available^ - 2; /* "(" ")" */
    let typ' = abbreviate_typ_ctx(~in_parens, typ);
    if (!wrapped(typ')) {
      available := available^ + 2;
    };
    typ';
  };
}
/* Every case charges what ExpToSegment prints for it (Defensive
   parenthesization, auto-formatted spacing); `in_parens` is its
   `already_paren`: a product there prints without its own parentheses. */
and abbreviate_typ_ctx = (~in_parens: bool, typ: Typ.t): Typ.t => {
  let initial = available^;
  if (initial <= 0) {
    available := available^ - 1;
    {
      ...typ,
      term: indet_term_typ,
    };
  } else {
    let rewrap = (term: Typ.term): Typ.t => {
      {
        ...typ,
        term,
      };
    };
    let indet = (): Typ.term => {
      available := available^ - 1;
      indet_term_typ;
    };
    let operand = (~at: int, ~assoc=false, ~in_parens=false, t: Typ.t) =>
      abbreviate_typ_at(~at, ~assoc, ~in_parens, t);
    /* An indivisible token: shown whole or as `?`. */
    let token = (term: Typ.term, text: string): Typ.term => {
      let width = Unicode.Width.columns_of_string(text);
      if (available^ < width) {
        indet();
      } else {
        available := available^ - width;
        term;
      };
    };
    /* `t1 <op> t2`, the left operand leaving at least a `?` for the
       right. `op` is charged `after`, the space after it, and, with
       `~before=(at, assoc)` for the slot its left operand is printed in,
       the space ExpToSegment puts before it (see `spaced`) after the last
       token printed there: reserved if `t1` in full would get it, then
       settled by what `t1` is shortened to. */
    let infix =
        (
          ~op: string,
          ~before: option((int, bool)),
          ~after: int,
          ~lhs: Typ.t => Typ.t,
          ~rhs: Typ.t => Typ.t,
          ~make: (Typ.t, Typ.t) => Typ.term,
          t1: Typ.t,
          t2: Typ.t,
        )
        : Typ.term => {
      let space_before = (t: Typ.t): int =>
        switch (before) {
        | Some((at, assoc)) =>
          spaced(typ_operand_last_token(~at, ~assoc, t), op) ? 1 : 0
        | None => 0
        };
      let reserved = space_before(t1);
      let cost = Unicode.Width.columns_of_string(op) + reserved + after;
      if (available^ < cost + 2) {
        indet();
      } else {
        available := available^ - cost;
        let (t1', _) =
          AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
            lhs(t1)
          );
        available := available^ + reserved - space_before(t1');
        make(t1', rhs(t2));
      };
    };
    /* `<keyword> <tp> -> <t>`. */
    let binder =
        (
          ~keyword: string,
          ~make: (TPat.t, Typ.t) => Typ.term,
          tp: TPat.t,
          t: Typ.t,
        )
        : Typ.term => {
      let cost = Unicode.Width.columns_of_string(keyword ++ " " ++ " -> ");
      if (available^ < cost + 2) {
        indet();
      } else {
        available := available^ - cost;
        let (tp', _) =
          AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
            abbreviate_tpat(tp)
          );
        if (tpat_ends_in_ellipsis(tp')) {
          available := available^ + 1; /* `rec a…-> t` */
        };
        make(tp', operand(~at=typ_prec_binder, ~assoc=true, t));
      };
    };
    /* Items `a, b, c` left to right, each charged for what it keeps and
       the ", " before it. An item is kept only while one `…` standing for
       all after it still fits; the first that collapses ends the list
       with `…`. */
    let sequence = (ts: list(Typ.t)): list(Typ.t) => {
      let elided = (): Typ.t =>
        Typ.fresh(Var(TyVar.of_written(flat_ellipses)));
      let rec go = (~first: bool, ts: list(Typ.t)): list(Typ.t) =>
        switch (ts) {
        | [] => []
        | [t, ...rest] =>
          let sep = first ? 0 : AbbrevSequence.separator_cost;
          let reserve =
            List.is_empty(rest)
              ? 0 : AbbrevSequence.separator_cost + ellipsis_cost;
          available := available^ - sep;
          let t' =
            available^ - reserve < 1
              ? None
              : {
                let (t', consumed) =
                  AbbrevBudget.with_budget(
                    ~budget=available^ - reserve, ~run=() =>
                    operand(~at=typ_prec_comma, t)
                  );
                switch (Typ.term_of(t'), Typ.term_of(t)) {
                | (Unknown(_), Unknown(_)) => Some(t')
                | (Unknown(_), _) =>
                  /* Collapsed: refund it, as the `…` replaces it. */
                  available := available^ + consumed;
                  None;
                /* A wildcard on purpose: the refund above is only for an
                   argument that was replaced by an unknown. Any other result
                   still shows something of the argument, so it is kept and
                   stays charged. */
                | _ => Some(t')
                };
              };
          switch (t') {
          | Some(t') => [t', ...go(~first=false, rest)]
          | None =>
            available := available^ - ellipsis_cost;
            [elided()];
          };
        };
      go(~first=true, ts);
    };
    /* `C` or `C(t)` within `budget`; None if not even `C(?)` fits or
       the name shrinks to a bare `…`. */
    let variant =
        (~budget: int, v: ConstructorMap.variant(Typ.t))
        : option(ConstructorMap.variant(Typ.t)) => {
      let (v', consumed) =
        AbbrevBudget.with_budget(~budget, ~run=() =>
          switch (v) {
          | BadEntry(t) =>
            let t' = abbreviate_typ(t);
            switch (Typ.term_of(t'), Typ.term_of(t)) {
            | (Unknown(_), Unknown(_)) => Some(ConstructorMap.BadEntry(t'))
            /* A type that collapsed to unknown shows nothing of the entry, so
               it is dropped. */
            | (Unknown(_), _) => None
            /* The entry still shows something of its type: keep it. */
            | _ => Some(ConstructorMap.BadEntry(t'))
            };
          | Variant(c, ann, None) =>
            let c' = abbreviate_str(available^, c);
            String.equal(c', flat_ellipses) && !String.equal(c, c')
              ? None : Some(ConstructorMap.Variant(c', ann, None));
          | Variant(c, ann, Some(t)) =>
            if (available^ < 4) {
              None;
            } else {
              let c' = abbreviate_str(available^ - 3, c);
              if (String.equal(c', flat_ellipses) && !String.equal(c, c')) {
                None;
              } else {
                available := available^ - 2; /* "(" ")" */
                let t' = operand(~at=typ_prec_min, ~in_parens=true, t);
                Some(ConstructorMap.Variant(c', ann, Some(t')));
              };
            }
          }
        );
      if (Option.is_none(v')) {
        /* Collapsed: refund it, as the `…` replaces it. */
        available := available^ + consumed;
      };
      v';
    };
    let term: Typ.term =
      switch (typ |> Typ.term_of) {
      | Unknown(Hole(Invalid(s))) =>
        Unknown(Hole(Invalid(abbreviate_str(available^, s))))
      | Unknown(Hole(MultiHole(things))) =>
        let gaps = max(0, List.length(things) - 1);
        if (available^ <= gaps + 1) {
          indet();
        } else {
          available := available^ - gaps;
          Unknown(Hole(MultiHole(List.map(~f=abbreviate_any, things))));
        };
      | Unknown(prov) => token(Unknown(prov), "?")
      | ExplicitNonlabel => token(ExplicitNonlabel, "_")
      | DrvQuoteTy(s) => token(DrvQuoteTy(s), DrvSort.to_string(s))
      | Atom(a) => token(Atom(a), BaseAtom.atom_token(a))
      | Sum([]) => token(Sum([]), BaseAtom.void_token)
      | Prod([]) => token(Prod([]), "()")
      | Var(v) => Var(abbreviate_tyvar(available^, v))
      | Label(_) => abbreviate_typ_label(~label_position=false, typ).term
      | TypeMember({ up, path }) =>
        TypeMember({
          up,
          path: List.map(~f=abbreviate_str(available^), path),
        })
      | List(t) =>
        if (available^ < 3) {
          indet();
        } else {
          available := available^ - 2; /* "[" "]" */
          List(operand(~at=typ_prec_min, t));
        }
      | Parens(t) =>
        if (available^ < 3) {
          indet();
        } else {
          available := available^ - 2; /* "(" ")" */
          Parens(operand(~at=typ_prec_min, ~in_parens=true, t));
        }
      | Arrow(t1, t2) =>
        infix(
          ~op="->",
          ~before=Some((typ_prec_arrow, false)),
          ~after=1,
          ~lhs=t => operand(~at=typ_prec_arrow, t),
          ~rhs=t => operand(~at=typ_prec_arrow, ~assoc=true, t),
          ~make=(t1, t2) => Arrow(t1, t2),
          t1,
          t2,
        )
      | ProdProjection(t1, t2) =>
        /* The space after the `.` is the label's: see
           `abbreviate_typ_label`. */
        infix(
          ~op=".",
          ~before=Some((typ_prec_dot, false)),
          ~after=0,
          ~lhs=t => operand(~at=typ_prec_dot, t),
          ~rhs=
            t =>
              switch (Typ.term_of(t)) {
              | Label(_) =>
                abbreviate_typ_label(~label_position=true, ~after_dot=true, t)
              /* Any other right-hand side is an ordinary operand of the `.`. */
              | _ => operand(~at=typ_prec_dot, t)
              },
          ~make=(t1, t2) => ProdProjection(t1, t2),
          t1,
          t2,
        )
      | ProdExtension(t1, t2) =>
        infix(
          ~op="...",
          ~before=Some((typ_prec_ap, true)),
          ~after=1,
          ~lhs=t => operand(~at=typ_prec_ap, ~assoc=true, t),
          ~rhs=t => operand(~at=typ_prec_ap, t),
          ~make=(t1, t2) => ProdExtension(t1, t2),
          t1,
          t2,
        )
      | TupLabel(t1, t2) =>
        /* Printed `x=t`, joined without spaces. */
        infix(
          ~op="=",
          ~before=None,
          ~after=0,
          ~lhs=t => abbreviate_typ_label(~label_position=true, t),
          ~rhs=t => operand(~at=typ_prec_prod, t),
          ~make=(t1, t2) => TupLabel(t1, t2),
          t1,
          t2,
        )
      | TypAbs(tp, t) =>
        binder(~keyword="abs", ~make=(tp, t) => TypAbs(tp, t), tp, t)
      | Rec(tp, t) =>
        binder(~keyword="rec", ~make=(tp, t) => Rec(tp, t), tp, t)
      | Poly(tp, t) =>
        binder(~keyword="poly", ~make=(tp, t) => Poly(tp, t), tp, t)
      | TypParamAp(t1, t2) =>
        if (available^ < 4) {
          indet();
        } else {
          available := available^ - 2; /* "(" ")" */
          /* A lone tuple argument keeps its own parentheses: `T((a, b))`. */
          let tuple_arg = Option.is_some(Typ.tuple_elements(t2));
          let (t1', _) =
            AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
              operand(~at=typ_prec_sum_ap, ~assoc=true, t1)
            );
          TypParamAp(
            t1',
            operand(~at=typ_prec_min, ~in_parens=!tuple_arg, t2),
          );
        }
      /* The bare arguments `a, b` of `T(a, b)`: the parens are the
         application's. A labeled one is printed as an entry is. */
      | TypTuple(ts) =>
        TypTuple(
          List.map(~f=Typ.entry_of_arg, ts)
          |> sequence
          |> List.map(~f=Typ.arg_of_entry),
        )
      | Prod([t]) when !is_tup_label(t) =>
        /* Printed as `(_=t)`. */
        let parens = in_parens ? 0 : 2;
        if (available^ < parens + 3) {
          indet();
        } else {
          available := available^ - parens - 2; /* "_=" */
          Prod([operand(~at=typ_prec_comma, t)]);
        };
      | Prod(ts) =>
        let parens = in_parens ? 0 : 2;
        if (available^ < parens + 1) {
          indet();
        } else {
          let before = available^;
          available := available^ - parens;
          switch (sequence(ts)) {
          | [t'] when !is_tup_label(t') =>
            /* Even the first item collapsed: `(…)` would print as the
               one-tuple `(_=…)`, so the whole product becomes `?`. */
            available := before;
            indet();
          /* The arm above unwraps nothing: it turns the whole product into
             `?`. Every other result stays a product, including unit and a
             one-field record. */
          | ts' => Prod(ts')
          };
        };
      | Sum(variants) =>
        /* `A + B(t) + …`, or `+ A` with a leading plus: always for one
           variant, and for parsed `+ A + B` (one id per variant). */
        let ids = List.length(IdTagged.ids(typ));
        let leading = (n: int) => ids >= max(1, n);
        let lead_cost = 2; /* "+ " */
        /* "+ ", after a space unless the variant before it ends in a
           token such as `…`; ExpToSegment spaces off only the first `+`
           between variants (`A + B+ C`). */
        let sep_cost = (~index: int, v: ConstructorMap.variant(Typ.t)): int => {
          let last =
            switch (v) {
            | Variant(c, _, None) => Some(c)
            | Variant(_, _, Some(_)) => Some(")")
            | BadEntry(t) => typ_last_token(t)
            };
          index == 0 && spaced(last, "+") ? 3 : 2;
        };
        /* The most `sep_cost` can be after the variant at `index`. */
        let max_sep_cost = (~index: int): int => index == 0 ? 3 : 2;
        let lead_reserved =
          List.length(variants) == 1 || ids >= 2 ? lead_cost : 0;
        let elided = () =>
          ConstructorMap.Variant(
            flat_ellipses,
            ConstructorMap.empty_variant_ann,
            None,
          );
        /* The variant at `index`, `sep` after the one before it. */
        let rec go = (~index: int, ~sep: int, vs) =>
          switch (vs) {
          | [] => []
          | [v, ...rest] =>
            let reserve =
              List.is_empty(rest) ? 0 : max_sep_cost(~index) + ellipsis_cost;
            available := available^ - sep;
            let budget = available^ - reserve;
            switch (budget < 1 ? None : variant(~budget, v)) {
            | Some(v') => [
                v',
                ...go(~index=index + 1, ~sep=sep_cost(~index, v'), rest),
              ]
            | None when index == 0 => []
            | None =>
              available := available^ - ellipsis_cost;
              [elided()];
            };
          };
        if (available^ < lead_reserved + 1) {
          indet();
        } else {
          let before = available^;
          available := available^ - lead_reserved;
          switch (go(~index=0, ~sep=0, variants)) {
          | [] =>
            available := before;
            indet();
          /* Any non-empty result still shows a variant, so it stays a sum. */
          | variants' =>
            if (lead_reserved > 0 && !leading(List.length(variants'))) {
              available := available^ + lead_reserved;
            };
            Sum(variants');
          };
        };
      | ProofOf(e) =>
        /* "proof_of " <e> " end" */
        if (available^ <= 13) {
          indet();
        } else {
          available := available^ - 13;
          ProofOf(abbreviate_exp(e));
        }
      | Projector(data, t) => Projector(data, abbreviate_typ(t))
      | Sig(s) =>
        let with_items = (items): TermBase.signature =>
          switch (s) {
          | Open(_) => Open(items)
          | Closed(_) => Closed(ClosedSig.of_items(items))
          };
        switch (Sig.items(s)) {
        | [] => token(Sig(s), "{}")
        | [item, ...rest] =>
          /* `{ a; b }`. An item is kept only while `; …` standing for all
             after it still fits; the first that collapses ends the list
             with `…`. ExpToSegment drops the space before `}` after a
             token ending in `…`: `{ a; …}`. */
          let open_cost = 2; /* "{ " */
          /* `}`, after a space unless `last`, the last item printed, ends
             in a token such as `…`. */
          let close_cost = (last: Sig.t): int =>
            spaced(sig_item_last_token(last), "}") ? 2 : 1;
          let elided = (): Sig.t => Sig.fresh(Invalid(flat_ellipses));
          /* The items printed for `item` and the `rest` after it, and the
             last of them. */
          let rec go =
                  (~first: bool, item: Sig.t, rest: list(Sig.t))
                  : (list(Sig.t), Sig.t) => {
            let sep = first ? 0 : AbbrevSequence.separator_cost;
            /* What follows it: ` }`, or at least `; …}`. */
            let reserve =
              List.is_empty(rest)
                ? 2 : AbbrevSequence.separator_cost + ellipsis_cost + 1;
            available := available^ - sep;
            let budget = available^ - reserve;
            let item' =
              budget < 1
                ? None
                : {
                  let (item', consumed) =
                    AbbrevBudget.with_budget(~budget, ~run=() =>
                      abbreviate_sig_item(item)
                    );
                  if (sig_item_collapsed(item')) {
                    /* Refund it, as the `…` replaces it. */
                    available := available^ + consumed;
                    None;
                  } else {
                    Some(item');
                  };
                };
            switch (item') {
            | Some(item') =>
              switch (rest) {
              | [] => ([item'], item')
              | [next, ...rest] =>
                let (items', last) = go(~first=false, next, rest);
                ([item', ...items'], last);
              }
            | None =>
              available := available^ - ellipsis_cost;
              let last = elided();
              ([last], last);
            };
          };
          /* The narrowest: `{ …}`. */
          if (available^ < open_cost + ellipsis_cost + 1) {
            indet();
          } else {
            available := available^ - open_cost;
            let (items', last) = go(~first=true, item, rest);
            available := available^ - close_cost(last);
            Sig(with_items(items'));
          };
        };
      };
    let result = rewrap(term);
    if (available^ < 0) {
      available := initial;
      let retry_budget = initial - 1;
      if (retry_budget <= 0) {
        available := initial - 1;
        {
          ...typ,
          term: indet_term_typ,
        };
      } else {
        let (retried, _) =
          AbbrevBudget.with_budget(~budget=retry_budget, ~run=() =>
            abbreviate_typ_ctx(~in_parens, typ)
          );
        retried;
      };
    } else {
      result;
    };
  };
}
and abbreviate_tpat = (tpat: TPat.t): TPat.t =>
  if (available^ <= 0) {
    available := available^ - ellipsis_cost;
    {
      ...tpat,
      term: Invalid(flat_ellipses),
    };
  } else {
    let rewrap = term => {
      ...tpat,
      term,
    };
    let indet = (): TPat.term => {
      available := available^ - 1;
      indet_term_tpat;
    };
    /* Items `a, b, c`, each leaving at least one column for every item
       after it. */
    let rec items = (~first: bool, tps: list(TPat.t)): list(TPat.t) =>
      switch (tps) {
      | [] => []
      | [tp, ...rest] =>
        if (!first) {
          available := available^ - AbbrevSequence.separator_cost;
        };
        let reserve = List.length(rest) * (1 + AbbrevSequence.separator_cost);
        let (tp', _) =
          AbbrevBudget.with_budget(~budget=available^ - reserve, ~run=() =>
            abbreviate_tpat(tp)
          );
        [tp', ...items(~first=false, rest)];
      };
    /* The narrowest `a, b, c`: one column per item. */
    let min_items = (tps: list(TPat.t)): int =>
      List.length(tps)
      + AbbrevSequence.separator_cost
      * max(0, List.length(tps) - 1);
    let term =
      switch (tpat.term) {
      | EmptyHole =>
        available := available^ - 1; /* "?" */
        tpat.term;
      | Invalid(str) =>
        let abbreviated =
          is_comment_token(str)
            ? abbreviate_string_token(~min_len=available^, str)
            : abbreviate_str(available^, str);
        Invalid(abbreviated);
      | Var(v) => Var(abbreviate_tyvar(available^, v))
      | Param(head, params) =>
        /* `F(a, b)` */
        if (available^ < 3 + min_items(params)) {
          indet();
        } else {
          available := available^ - 2; /* "(" ")" */
          let (head', _) =
            AbbrevBudget.with_budget(
              ~budget=available^ - min_items(params), ~run=() =>
              abbreviate_tpat(head)
            );
          Param(head', items(~first=true, params));
        }
      | Tuple(tps) =>
        /* `a, b`: bare, as `Parens` brings any parentheses. */
        if (available^ < min_items(tps)) {
          indet();
        } else {
          Tuple(items(~first=true, tps));
        }
      | Parens(tp) =>
        if (available^ < 3) {
          indet();
        } else {
          available := available^ - 2; /* "(" ")" */
          Parens(abbreviate_tpat(tp));
        }
      | MultiHole(things) =>
        let gaps = max(0, List.length(things) - 1);
        if (available^ <= gaps + 1) {
          indet();
        } else {
          available := available^ - gaps; /* spaces */
          MultiHole(List.map(~f=abbreviate_any, things));
        };
      };
    rewrap(term);
  }
and abbreviate_any = (any: Any.t): Any.t =>
  switch (any) {
  | Exp(e) => Exp(abbreviate_exp(e))
  | Pat(p) => Pat(abbreviate_pat(p))
  | Typ(t) => Typ(abbreviate_typ(t))
  | TPat(tp) => TPat(abbreviate_tpat(tp))
  | Rul(_) => any
  | Drv(_) => any
  | Mod(m) => Mod(abbreviate_mod_item(m))
  | Sig(s) => Sig(abbreviate_sig_item(s))
  | MPat(mp) => MPat(abbreviate_mpat(mp))
  | Any(_) => any
  };

let abbreviate_exp = (~available as a=12, exp: Exp.t): (Exp.t, int) => {
  available := a;
  let exp = abbreviate_exp(exp);
  let length_exp = a - available^;
  if (a < 0) {
    (flat_ellipses_term(), ellipsis_cost);
  } else {
    (exp, length_exp);
  };
};

let abbreviate_pat = (~available as a=12, pat: Pat.t): (Pat.t, int) => {
  available := a;
  let pat = abbreviate_pat(pat);
  let length_pat = a - available^;
  if (a < 0) {
    (flat_ellipses_term_pat(), ellipsis_cost);
  } else {
    (pat, length_pat);
  };
};

let abbreviate_typ = (~available as a=12, typ: Typ.t): (Typ.t, int) => {
  available := a;
  let typ = abbreviate_typ(typ);
  (typ, a - available^);
};

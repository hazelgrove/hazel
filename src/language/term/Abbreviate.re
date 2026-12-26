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

/* What stands for something cut (`…`, `0.33…`, `<f>`) is a Var, which prints
   as an ordinary token. An Invalid prints as an error, so only what was one
   before the cut is one after it. */
let flat_ellipses = "…"; //"⋱"; // "┄"
let flat_ellipses_term = () => IdTagged.fresh(Var(flat_ellipses): Exp.term);
let flat_ellipses_term_pat = (): TermBase.pat_t =>
  IdTagged.fresh(Var(flat_ellipses): Pat.term);
let available = ref(0);

module AbbrevBudget = {
  /* Display columns, matching the rest of the budget accounting. */
  let label_estimated_length = (~label: TermBase.Label.t): int =>
    switch (label.term) {
    | Label(str) =>
      Unicode.Width.columns_of_string(Token.quote_label_when_necessary(str))
    | Invalid(str) => Unicode.Width.columns_of_string(str)
    | ExplicitNonlabel => 1
    | EmptyHole
    | MultiHole(_) => 0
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
    | Ap(Forward, { term: Constructor(_, _), _ }, _) => 4 /* …(…) */
    | Parens(_) => 3 /* (…) */
    | ListLit(([_, ..._], _)) => 3 /* […] */
    | Tuple([_, _, ..._]) => 1 /* `…` */
    | _ => 1
    };

  /* Display cost of "…+N" count annotation: …(1) + +(1) + digits */
  let count_annotation_cost = (remaining: int): int =>
    1 + 1 + String.length(string_of_int(remaining));

  let count_annotation_term = (remaining: int): Exp.t =>
    IdTagged.fresh(
      Var(flat_ellipses ++ "+" ++ string_of_int(remaining)): Exp.term,
    );

  /* What the sequence needs to know about its items: list elements are
     expressions, tuple elements are entries */
  type item('a) = {
    of_exp: Exp.t => 'a,
    min_cost: 'a => int,
    labeled: 'a => bool,
  };
  let exp_item: item(Exp.t) = {
    of_exp: Fn.id,
    min_cost: min_display_cost,
    labeled: _ => false,
  };
  let entry_item: item(TupleEntry.t(Exp.t)) = {
    of_exp: e => Unlabeled(e),
    min_cost:
      fun
      | Labeled(_) => 3 /* …=… (label 1 + "=" 1 + value 1) */
      | Unlabeled(e) => min_display_cost(e),
    labeled:
      fun
      | Labeled(_) => true
      | Unlabeled(_) => false,
  };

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
            ~kind: item('a),
            items: list('a),
            ~items_left_to_show: int,
            ~total_remaining: int,
            ~min_per_item: int,
            ~abbreviate: 'a => 'a,
          )
          : list('a) =>
    switch (items) {
    | [] => []
    | _ when items_left_to_show <= 0 =>
      if (total_remaining > 0) {
        let cost = count_annotation_cost(total_remaining);
        available := available^ - cost;
        [kind.of_exp(count_annotation_term(total_remaining))];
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

      let (abbreviated_item, _) =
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
               ~kind,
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
        ~kind: item('a),
        items: list('a),
        ~show_count: int,
        ~total_count: int,
        ~abbreviate: 'a => 'a,
      )
      : list('a) => {
    let unshown = total_count - show_count;
    let trailing_exists = unshown > 0;
    let num_seps = trailing_exists ? show_count : max(0, show_count - 1);
    let trailing_cost = trailing_exists ? count_annotation_cost(unshown) : 0;
    /* Deduct overhead upfront, split remainder evenly */
    available := available^ - num_seps * separator_cost - trailing_cost;
    let pool = max(0, available^);
    let budgets = AbbrevBudget.split_evenly(~total=pool, ~parts=show_count);
    let rec go = (idx: int, rest: list('a)): list('a) =>
      switch (rest) {
      | [] =>
        trailing_exists ? [kind.of_exp(count_annotation_term(unshown))] : []
      | _ when idx >= show_count =>
        trailing_exists ? [kind.of_exp(count_annotation_term(unshown))] : []
      | [item, ...rest'] =>
        let b = List.nth_exn(budgets, idx);
        let (abbr, _) =
          AbbrevBudget.with_budget(~budget=b, ~run=() => abbreviate(item));
        [abbr, ...go(idx + 1, rest')];
      };
    go(0, items);
  };

  let run =
      (~kind: item('a), ~items: list('a), ~abbreviate: 'a => 'a): list('a) => {
    let count: int = List.length(items);
    if (count <= 0) {
      [];
    } else {
      let available_now: int = available^;
      /* Compute min_item from the maximum per-item minimum cost. */
      let min_item: int =
        List.fold(items, ~init=1, ~f=(acc, i) =>
          max(acc, kind.min_cost(i))
        );
      /* Check if all items are labeled entries (record-like). If so, use even
         distribution so all field names become visible simultaneously. */
      let all_labeled: bool = List.for_all(~f=kind.labeled, items);
      /* Useful cost: same as min — items are shown when they can render
         at least their minimum structural form. For labeled entries (min=3) that's
         "…=…", for Parens (min=3) that's "(…)", for atomics it's the value. */
      let useful_item: int = min_item;
      /* Pre-decide how many items to show */
      let show_count: int =
        items_to_show(~total=count, ~budget=available_now, ~useful_item);
      if (show_count <= 0) {
        /* Tier 2: try showing items as bare ellipses (cost 1 each).
           This adds intermediates like (…, …+2) between (…) and (…= …, …+2)
           for composite items like labeled entries that have high structural min. */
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
            [kind.of_exp(count_annotation_term(count))];
          } else {
            available := available^ - ellipsis_cost;
            [kind.of_exp(flat_ellipses_term())];
          };
        } else {
          consume(
            ~kind,
            items,
            ~items_left_to_show=fallback_count,
            ~total_remaining=count,
            ~min_per_item=1,
            ~abbreviate,
          );
        };
      } else if (all_labeled) {
        consume_even(
          ~kind,
          items,
          ~show_count,
          ~total_count=count,
          ~abbreviate,
        );
      } else {
        consume(
          ~kind,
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

/* Whether the first characters of a decimal show its size: a point is among
   them, and not only zeros. */
let shows_size = (head: string): bool =>
  String.contains(head, '.')
  && String.exists(head, ~f=c => Char.between(c, ~low='1', ~high='9'));

/* The text of a number, cut to `width` columns. Digits are cut off its end
   (`0.333…`) unless that hides its size: when no point is left, so that any
   number of digits could follow, or nothing but zeros. Then it is a mantissa
   and a power of ten (`1.234…e19`), with an ellipsis if digits are missing,
   and with no room for that a bare ellipsis. */
let shorten_number = (~width: int, text: string): string => {
  let is_nonzero = c => Char.between(c, ~low='1', ~high='9');
  let cut = String.prefix(text, width - ellipsis_cost);
  if (String.length(text) <= width) {
    text;
  } else if (shows_size(cut)) {
    cut ++ flat_ellipses;
  } else {
    let (sign, unsigned) =
      switch (String.chop_prefix(text, ~prefix="-")) {
      | Some(unsigned) => ("-", unsigned)
      | None => ("", text)
      };
    let (whole, fraction) =
      String.lsplit2(unsigned, ~on='.')
      |> Option.value(~default=(unsigned, ""));
    let digits = whole ++ fraction;
    switch (String.lfindi(digits, ~f=(_, c) => is_nonzero(c))) {
    /* zero, an infinity or nan */
    | None => flat_ellipses
    | Some(first) =>
      let digits =
        String.drop_prefix(digits, first)
        |> String.rstrip(~drop=Char.equal('0'));
      let power = "e" ++ string_of_int(String.length(whole) - 1 - first);
      let mantissa = n =>
        sign
        ++ String.prefix(digits, 1)
        ++ (n > 1 ? "." ++ String.sub(digits, ~pos=1, ~len=n - 1) : "");
      let count = String.length(digits);
      let exact = mantissa(count) ++ power;
      if (String.length(exact) <= width) {
        exact;
      } else {
        /* The columns left for a mantissa: one digit takes one, and `n` of
           them take `n + 1`, for the point. */
        let room =
          width - ellipsis_cost - String.length(power) - String.length(sign);
        room >= 1 && count >= 2
          ? mantissa(min(count - 1, max(1, room - 1)))
            ++ flat_ellipses
            ++ power
          : flat_ellipses;
      };
    };
  };
};

/* What stands for the number in the space available, or None if it fits. */
let abbreviate_number = (number: Atom.t): option(string) => {
  let text = Atom.to_literal(number);
  let shown = shorten_number(~width=available^, text);
  available := available^ - Unicode.Width.columns_of_string(shown);
  String.equal(shown, text) ? None : Some(shown);
};

/* A type variable keeps its identity unless its name is shortened. */
let abbreviate_tyvar = (min_len: int, x: TyVar.t): TyVar.t => {
  let written = TyVar.written(x);
  let shown = abbreviate_str(min_len, written);
  String.equal(shown, written) ? x : TyVar.of_written(shown);
};

/* Abbreviate a label. Returns `Label(s) if the full label fits,
   or `Cut(s) if truncated. ExpToSegment quotes a label with a character
   like "…" in it, which would take two more columns. So a cut label
   literal is a Var, and a cut label in an entry or after a dot is as
   abbreviate_label_term makes it.

   `quote` is how the full label is printed, with its backticks if it has any. */
let abbreviate_label =
    (~quote: string => string, s: string)
    : [
        | `Label(string)
        | `Cut(string)
      ] => {
  let len = Unicode.Width.columns_of_string(quote(s));
  let budget = available^;
  if (budget >= len) {
    available := available^ - len;
    `Label(s);
  } else {
    /* Truncated form: prefix + ellipsis, rendered without quotes. Where only
       the quotes do not fit, the name is still cut. */
    let prefix_budget =
      min(budget - ellipsis_cost, Unicode.Width.columns_of_string(s) - 1)
      |> max(0);
    let prefix =
      String.concat(
        ~sep="",
        take_grapheme_prefix(prefix_budget, Unicode.to_list(s)),
      );
    let cost = Unicode.Width.columns_of_string(prefix) + ellipsis_cost;
    let str = prefix ++ flat_ellipses;
    available := available^ - cost;
    `Cut(str);
  };
};

/* [xs] one after another, `sep` columns apart, and `elided`, a `…`, for those
   that there is no room for. */
let rec abbreviate_items =
        (~sep: int, ~elided: unit => 'a, abbreviate: 'a => 'a, xs: list('a))
        : list('a) =>
  switch (xs) {
  | [] => []
  | [x] => [abbreviate(x)]
  | [x, ...rest] when available^ > sep + ellipsis_cost =>
    let (x, _) =
      AbbrevBudget.with_budget(
        ~budget=available^ - sep - ellipsis_cost, ~run=() =>
        abbreviate(x)
      );
    available := available^ - sep;
    [x, ...abbreviate_items(~sep, ~elided, abbreviate, rest)];
  | [_, _, ..._] =>
    available := available^ - ellipsis_cost;
    [elided()];
  };

/* The items of a module or a signature, `{ a; b }`, with one `…` for all those
   next to each other of which nothing is left. None where there is no room for
   one. */
let abbreviate_braced =
    (
      ~elided: unit => 'a,
      ~is_elided: 'a => bool,
      abbreviate: 'a => 'a,
      items: list('a),
    )
    : option(list('a)) =>
  switch (items) {
  | [] =>
    available := available^ - 2; /* "{}" */
    Some([]);
  | [_, ..._] when available^ < 6 => None
  | [_, ..._] =>
    available := available^ - 4; /* "{ " " }" */
    abbreviate_items(~sep=2, ~elided, abbreviate, items)
    |> List.group(~break=(x, y) => !(is_elided(x) && is_elided(y)))
    |> List.map(~f=List.hd_exn)
    |> Option.some;
  };

/* A prefix goes with its item. If there is no room, leave the
   whole budget for the one ellipsis that replaces the item. */
let reserve_item_prefix = (q: Grammar.modifier, minimum) => {
  let prefix =
    switch (q) {
    | Plain => 0
    | Private => String.length("private ")
    | Readonly => String.length("readonly ")
    };
  if (available^ < prefix + minimum) {
    false;
  } else {
    available := available^ - prefix;
    true;
  };
};

/* Keep at least a column for each side of a parameter group. In the
   inline rendering a type group reads "f @< a >" and ">" separates
   from the next "(". Both pattern sorts use the same spelling. */
let parameter_group = (~group, ~head, ~argument, ~make, ~elide) => {
  let punctuation =
    switch (group) {
    | `Types => String.length(" @<  >")
    | `Values(after_types) => after_types ? 3 : 2
    };
  if (available^ < punctuation + 2) {
    available := available^ - ellipsis_cost;
    elide;
  } else {
    available := available^ - punctuation;
    let (fn, _) =
      AbbrevBudget.with_budget(~budget=available^ - 1, ~run=head);
    make(fn, argument());
  };
};

let indet_term: Exp.term = Invalid("?");
let indet_term_typ: Typ.term = Unknown(Internal);
let indet_term_pat: Pat.term = Invalid("?");
let indet_term_tpat: TPat.term = Invalid("?");

let rec abbreviate_exp = (exp: Exp.t): Exp.t => {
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
        Var(abbreviate_str(available^, str));
      };

    let abbreviate_list_seq = (xs: list(Exp.t)): list(Exp.t) =>
      AbbrevSequence.run(
        ~kind=AbbrevSequence.exp_item,
        ~items=xs,
        ~abbreviate=abbreviate_exp,
      );
    let abbreviate_tuple_seq =
        (xs: list(TupleEntry.t(Exp.t))): list(TupleEntry.t(Exp.t)) =>
      AbbrevSequence.run(
        ~kind=AbbrevSequence.entry_item,
        ~items=xs,
        ~abbreviate=abbreviate_entry,
      );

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
        Var(flat_ellipses);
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
        Var(flat_ellipses);
      } else {
        available := available^ - cost;
        make_term(abbreviate_exp(e));
      };

    let term: Exp.term =
      switch (exp |> Exp.term_of) {
      | Fun(_p, _e, _, Some(s)) => Var("<" ++ s ++ ">")
      | Fun(_p, _e, _, None) => Var("<function>")
      | BuiltinFun(f) => Var("<" ++ f ++ ">")
      | Tuple([_]) when available^ < 5 =>
        available := available^ - ellipsis_cost;
        Var(flat_ellipses);
      | Tuple([e]) =>
        available := available^ - 2; /* the parentheses */
        Tuple([abbreviate_entry(e)]);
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
      | DrvQuote(_, _) => Var("<drv term>")
      | Var(v) => Var(abbreviate_str(available^, v))
      | LabelLit(v) =>
        switch (abbreviate_label(~quote=Token.label_quote, v)) {
        | `Label(s) => LabelLit(s)
        | `Cut(s) => Var(s)
        }
      | Constructor(c, t) => Constructor(abbreviate_str(available^, c), t)
      | LivelitName(v) => LivelitName(abbreviate_str(available^, v))

      // Other atomic cases
      | EmptyHole =>
        available := available^ - 1;
        EmptyHole;
      | ListLit(([], t)) =>
        if (available^ < 2) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else {
          available := available^ - 2;
          ListLit(([], t));
        }
      | Tuple([]) =>
        if (available^ < 2) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else {
          available := available^ - 2;
          Tuple([]);
        }
      | Deferral(pos) =>
        available := available^ - 1;
        Deferral(pos);
      | Undefined => wrap_or(Undefined, "undefined")
      | Atom(Bool(b)) => wrap_or(Atom(Bool(b)), string_of_bool(b))
      | Atom((Int(_) | Nat(_) | SInt(_) | Float(_)) as number) =>
        switch (abbreviate_number(number)) {
        | None => Atom(number)
        | Some(shown) => Var(shown)
        }

      // composite literal cases
      | ListLit((xs, t)) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else {
          available := available^ - 2; /* brackets */
          ListLit((abbreviate_list_seq(xs), t));
        }
      | Tuple([_, _, ..._] as xs) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else {
          /* The parentheses. In a `Parens`, or as an argument, it has none of
             its own, and is cut two columns early. */
          available := available^ - 2;
          let abbreviated = abbreviate_tuple_seq(xs);
          /* Avoid producing single-element tuples from multi-element inputs,
             since ExpToSegment renders Tuple([e]) as (_ = e) which can be
             longer than the abbreviated content. Extract the text from the
             single element to preserve count annotations (…+N). */
          switch (abbreviated) {
          | [Unlabeled(single)] => single.term
          | _ => Tuple(abbreviated)
          };
        }
      | Dot(e, l) =>
        if (available^ <= 3) {
          Var(flat_ellipses);
        } else {
          available := available^ - 3;
          Dot(abbreviate_exp(e), abbreviate_label_term(l));
        }
      | Ap(Forward, { term: Constructor(_str, _), _ } as konst, arg) =>
        if (available^ < 4) {
          /* Min: 1 name + ( + 1 arg + ) = 4 */
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else {
          let name_budget = available^ - 3; /* reserve ( + 1 arg + ) */
          let (konst, _) =
            AbbrevBudget.with_budget(~budget=name_budget, ~run=() =>
              abbreviate_exp(konst)
            );
          available := available^ - 2; /* parens */
          let arg = abbreviate_exp(arg);
          Ap(Forward, konst, arg);
        }
      | Parens(e) =>
        if (available^ < 3) {
          /* Min: ( + 1 content + ) = 3 */
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else {
          available := available^ - 2;
          Parens(abbreviate_exp(e));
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
      | Cons(e1, e2, t) =>
        handle_op_indet(
          ~cost=4, // " :: "
          ~make_term=(e1', e2') => Cons(e1', e2', t),
          e1,
          e2,
        )
      | ListConcat(e1, e2, t) =>
        handle_op_indet(
          ~cost=3, // " @ "
          ~make_term=(e1', e2') => ListConcat(e1', e2', t),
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
          Var(flat_ellipses);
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
          Var(flat_ellipses);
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
          Var(flat_ellipses);
        } else {
          available := available^ - 1; // space between terms
          let e1' = abbreviate_exp(e1);
          if (available^ > 0) {
            let e2' = abbreviate_exp(e2);
            Ap(Forward, e1', e2');
          } else {
            e1'.term;
          };
        }

      //similar to ap, except with builtin tuple for args
      | DeferredAp(e, es) =>
        if (available^ <= 1) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else {
          available := available^ - 1; // space between terms
          let e' = abbreviate_exp(e);
          if (available^ > 0) {
            let es' = List.map(~f=abbreviate_entry, es);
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
          Var(flat_ellipses);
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
          Var(flat_ellipses);
        } else if (available^ < 4) {
          available := available^ - 3;
          Var("let");
        } else if (available^ < 6) {
          available := available^ - 4;
          Var("let…");
        } else if (available^ < 7) {
          available := available^ - 6;
          Var("let…in");
        } else if (available^ < 14) {
          available := available^ - 7;
          Var("let…in…");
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
          Var(flat_ellipses);
        } else if (available^ < 8) {
          available := available^ - 3;
          Var("thm");
        } else if (available^ < 10) {
          available := available^ - 8;
          Var("theorem…");
        } else if (available^ < 11) {
          available := available^ - 10;
          Var("theorem…in");
        } else if (available^ < 18) {
          available := available^ - 11;
          Var("theorem…in…");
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
          Var(flat_ellipses);
        } else if (available^ <= 12) {
          Var("proof_object");
        } else if (available^ <= 13) {
          Var("proof_object…");
        } else if (available^ <= 18) {
          Var("proof_object…end");
        } else {
          available := available^ - 16;
          let t' = abbreviate_exp(t);
          ProofObject(t');
        }

      | Use(t1, e1) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else if (available^ <= 3) {
          Var("use");
        } else if (available^ <= 4) {
          Var("use…");
        } else if (available^ <= 6) {
          Var("use…in");
        } else if (available^ <= 8) {
          Var("use…in…");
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
        if (available^ < 4) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else if (available^ <= 4) {
          Var("type");
        } else if (available^ <= 6) {
          Var("type…");
        } else if (available^ <= 7) {
          Var("type…in");
        } else if (available^ < 15) {
          Var("type…in…");
        } else {
          /* "type " " = " " in ", and a column each for the type and the body */
          available := available^ - 14;
          let tp' = abbreviate_tpat(tp);
          available := available^ + 1;
          let t' = abbreviate_typ(t);
          available := available^ + 1;
          TyAlias(tp', t', abbreviate_exp(e));
        }

      | FixF(p, e, t) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else if (available^ <= 3) {
          Var("fix");
        } else if (available^ <= 5) {
          Var("fix…");
        } else if (available^ <= 6) {
          Var("fix…→");
        } else if (available^ <= 7) {
          Var("fix…→…");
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
          Var(flat_ellipses);
        } else if (available^ <= 4) {
          Var("case");
        } else if (available^ <= 7) {
          Var("case…");
        } else if (available^ <= 8) {
          Var("case…end");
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
        // <e> "@<"" <t> ">"
        if (available^ < 5) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else if (available^ < 8) {
          Var("…@<…>");
        } else {
          /* " @< " " >", and a column for the type */
          available := available^ - 7;
          let e' = abbreviate_exp(e);
          available := available^ + 1;
          TypAp(e', abbreviate_typ(t));
        }

      | TypFun(tpat, e, name) =>
        if (available^ < 6) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else if (available^ <= 6) {
          Var("typfun");
        } else if (available^ <= 7) {
          Var("typfun…");
        } else if (available^ <= 8) {
          Var("typfun…→");
        } else if (available^ < 13) {
          Var("typfun…→…");
        } else {
          /* "typfun " " -> ", and a column for the body */
          available := available^ - 12;
          let tp' = abbreviate_tpat(tpat);
          available := available^ + 1;
          TypFun(tp', abbreviate_exp(e), name);
        }

      | Forall(p, e) =>
        if (available^ < 6) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else if (available^ <= 6) {
          Var("forall");
        } else if (available^ <= 7) {
          Var("forall…");
        } else if (available^ <= 8) {
          Var("forall…→");
        } else if (available^ <= 9) {
          Var("forall…→…");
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
          Var(flat_ellipses);
        } else {
          available := available^ - 1; // space
          MultiHole(List.map(~f=abbreviate_any, things));
        }
      | Filter(_) =>
        //TODO

        available := available^ - ellipsis_cost;
        Var(flat_ellipses);
      | Projector(data, e) => Projector(data, abbreviate_exp(e))
      | Module(items) =>
        let items = Exp.module_items_as_written(items);
        let elided = () => Mod.fresh(Invalid(flat_ellipses));
        let is_elided = (item: Mod.t) =>
          switch (item.term) {
          | Invalid(s) => String.equal(s, flat_ellipses)
          /* It says something of the item. */
          | _ => false
          };
        switch (
          abbreviate_braced(~elided, ~is_elided, abbreviate_mod_item, items)
        ) {
        | Some(items) => Module(items)
        | None =>
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        };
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
            abbreviate_exp(exp)
          );
        retried;
      };
    } else {
      result;
    };
  };
}
/* A module's item, or a bare `…` if not even its keyword and
   a one-column name and definition fit. */
and abbreviate_mod_item = (item: Mod.t): Mod.t => {
  let rewrap = (term: Mod.term): Mod.t => {
    ...item,
    term,
  };
  let elide = (): Mod.term => {
    available := available^ - ellipsis_cost;
    Invalid(flat_ellipses);
  };
  /* "let ", " = " and the name and definition, which leaves both a column. */
  let binding = (~keyword: int, ~name, e: Exp.t) => {
    available := available^ - keyword;
    let (name', _) =
      AbbrevBudget.with_budget(~budget=available^ - 4, ~run=name);
    available := available^ - 3;
    (name', abbreviate_exp(e));
  };
  let term: Mod.term =
    switch (item.term) {
    | Invalid(s) => Invalid(abbreviate_str(available^, s))
    | EmptyHole =>
      available := available^ - 1; /* "?" */
      EmptyHole;
    | MultiHole(things) =>
      let gaps = max(0, List.length(things) - 1);
      if (available^ <= gaps) {
        elide();
      } else {
        available := available^ - gaps; /* spaces */
        MultiHole(List.map(~f=abbreviate_any, things));
      };
    | ModLet(q, p, e) =>
      if (!reserve_item_prefix(q, 9)) {
        elide();
      } else {
        let (p', e') =
          binding(~keyword=4, ~name=() => abbreviate_pat(p), e);
        ModLet(q, p', e');
      }
    | ModRenamed(labels, p, e) =>
      abbreviate_mod_item({
        ...item,
        term: Mod.renamed_as_written(labels, p, e),
      }).
        term
    | ModType(q, tp, t) =>
      if (!reserve_item_prefix(q, 10)) {
        elide();
      } else {
        /* "type " " = ", and a column for the type */
        available := available^ - 9;
        let tp' = abbreviate_tpat(tp);
        available := available^ + 1;
        ModType(q, tp', abbreviate_typ(t));
      }
    | ModExp(e) => ModExp(abbreviate_exp(e))
    | ModuleMod(q, mp, e) =>
      if (!reserve_item_prefix(q, 12)) {
        elide();
      } else {
        let (mp', e') =
          binding(~keyword=7, ~name=() => abbreviate_mpat(mp), e);
        ModuleMod(q, mp', e');
      }
    /* One of a module's name is the `module` item it reads as
       (Exp.module_items_as_written). */
    | ModVal(x, e) =>
      if (available^ < 9) {
        elide();
      } else {
        let (x', e') =
          binding(~keyword=4, ~name=() => abbreviate_str(available^, x), e);
        ModVal(x', e');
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
  let term: Sig.term =
    switch (item.term) {
    | Invalid(s) => Invalid(abbreviate_str(available^, s))
    | EmptyHole =>
      available := available^ - 1;
      EmptyHole;
    | MultiHole(things) => MultiHole(List.map(~f=abbreviate_any, things))
    | SigLet(q, p) =>
      if (!reserve_item_prefix(q, 5)) {
        available := available^ - ellipsis_cost;
        Invalid(flat_ellipses);
      } else {
        available := available^ - 4; /* "let " */
        SigLet(q, abbreviate_pat(p));
      }
    | SigType(q, tp, None) =>
      if (!reserve_item_prefix(q, 6)) {
        available := available^ - ellipsis_cost;
        Invalid(flat_ellipses);
      } else {
        available := available^ - 5;
        SigType(q, abbreviate_tpat(tp), None);
      }
    | SigType(q, tp, Some(t)) =>
      if (!reserve_item_prefix(q, 10)) {
        available := available^ - ellipsis_cost;
        Invalid(flat_ellipses);
      } else {
        /* "type " " = ", and a column for the type */
        available := available^ - 9;
        let tp' = abbreviate_tpat(tp);
        available := available^ + 1;
        SigType(q, tp', Some(abbreviate_typ(t)));
      }
    | SigModule(q, mp) =>
      /* "module " <mp> */
      if (!reserve_item_prefix(q, 8)) {
        available := available^ - ellipsis_cost;
        Invalid(flat_ellipses);
      } else {
        available := available^ - 7;
        SigModule(q, abbreviate_mpat(mp));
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
    | Arguments(inner, p) =>
      parameter_group(
        ~group=
          `Values(
            switch (inner.term) {
            | TypeParams(_) => true
            | _ => false
            },
          ),
        ~head=() => abbreviate_mpat(inner),
        ~argument=() => abbreviate_pat(p),
        ~make=(fn, p): MPat.term => Arguments(fn, p),
        ~elide=Var(flat_ellipses),
      )
    | TypeParams(inner, tp) =>
      parameter_group(
        ~group=`Types,
        ~head=() => abbreviate_mpat(inner),
        ~argument=() => abbreviate_tpat(tp),
        ~make=(fn, tp): MPat.term => TypeParams(fn, tp),
        ~elide=Var(flat_ellipses),
      )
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
and abbreviate_entry = (entry: TupleEntry.t(Exp.t)): TupleEntry.t(Exp.t) =>
  switch (entry) {
  | Unlabeled(e) => Unlabeled(abbreviate_exp(e))
  | Labeled(eq, l, v) =>
    /* Min: label (1) + "=" (1) + value (1) = 3 */
    if (available^ < 3) {
      available := available^ - ellipsis_cost;
      Unlabeled(flat_ellipses_term());
    } else {
      available := available^ - 1; /* "=" */
      let remaining: int = available^;
      /* Give label its estimated length if possible, else at least 1. */
      let label_est = AbbrevBudget.label_estimated_length(~label=l);
      let label_budget =
        remaining >= label_est ? label_est : max(1, remaining - 1);
      let label_budget = min(label_budget, remaining - 1);
      let (l', _) =
        AbbrevBudget.with_budget(~budget=label_budget, ~run=() =>
          abbreviate_label_term(l)
        );
      let (v', _) =
        AbbrevBudget.with_budget(~budget=available^, ~run=() =>
          abbreviate_exp(v)
        );
      Labeled(eq, l', v');
    }
  }
and abbreviate_label_term = (l: TermBase.Label.t): TermBase.Label.t => {
  /* A cut label's recorded spelling has no backticks, which its name would
     need: ExpToSegment prints it as it is, and still as a label. */
  let cut = (shown: string): TermBase.Label.t => {
    term: Label(shown),
    annotation: {
      ...l.annotation,
      lexeme: Some(shown),
    },
  };
  let rewrap = (term: TermBase.Label.term): TermBase.Label.t => {
    ...l,
    term,
  };
  switch (l.term) {
  | Label(name) =>
    switch (abbreviate_label(~quote=Token.quote_label_when_necessary, name)) {
    /* Printed as its name needs, not as it was typed: backticks that it does
       not need have not been counted. */
    | `Label(_) => {
        ...l,
        annotation: {
          ...l.annotation,
          lexeme: None,
        },
      }
    | `Cut(shown) => cut(shown)
    }
  | Invalid(s) => rewrap(Invalid(abbreviate_str(available^, s)))
  | ExplicitNonlabel
  | EmptyHole =>
    available := available^ - 1;
    l;
  | MultiHole(_) =>
    available := available^ - ellipsis_cost;
    cut(flat_ellipses);
  };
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
        Var(abbreviate_str(available^, str));
      };

    let term: Pat.term =
      switch (pat.term) {
      | Wild =>
        available := available^ - 1;
        Wild;
      | Var(v) => Var(abbreviate_str(available^, v))
      | LabelLit(v) =>
        switch (abbreviate_label(~quote=Token.label_quote, v)) {
        | `Label(s) => LabelLit(s)
        | `Cut(s) => Var(s)
        }
      | Atom((Int(_) | Nat(_) | SInt(_) | Float(_)) as number) =>
        switch (abbreviate_number(number)) {
        | None => Atom(number)
        | Some(shown) => Var(shown)
        }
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
          Var(flat_ellipses);
        } else if (available^ <= 4) {
          Var("…::…");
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

      | TypeParams(p, tp) =>
        parameter_group(
          ~group=`Types,
          ~head=() => abbreviate_pat(p),
          ~argument=() => abbreviate_tpat(tp),
          ~make=(fn, tp): Pat.term => TypeParams(fn, tp),
          ~elide=Var(flat_ellipses),
        )
      | Ap(p1, p2) =>
        parameter_group(
          ~group=
            `Values(
              switch (p1.term) {
              | TypeParams(_) => true
              | _ => false
              },
            ),
          ~head=() => abbreviate_pat(p1),
          ~argument=() => abbreviate_pat(p2),
          ~make=(fn, p): Pat.term => Ap(fn, p),
          ~elide=Var(flat_ellipses),
        )
      | Asc(p, t1) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else if (available^ <= 3) {
          available := available^ - 3;
          Var("…:…");
        } else {
          available := available^ - 1; // ":"
          let p' = abbreviate_pat(p);
          if (available^ > 1) {
            available := available^ - 1;
            let t' = abbreviate_typ(t1);
            Asc(p', t');
          } else {
            Asc(p', t1);
          };
        }

      | ListLit(ps) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else if (available^ <= 3) {
          Var("[…]");
        } else {
          available := available^ - 2; // "[]"
          let ps' = List.map(~f=abbreviate_pat, ps);
          ListLit(ps');
        }

      | Tuple(ps) =>
        if (available^ < 3) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
        } else if (available^ <= 3) {
          Var("(…)");
        } else {
          available := available^ - 2; // "()"
          let ps' =
            List.map(
              ~f=
                fun
                | Grammar.Unlabeled(p) =>
                  Grammar.Unlabeled(abbreviate_pat(p))
                | Labeled(_) when available^ < 3 => {
                    available := available^ - ellipsis_cost;
                    Grammar.Unlabeled(flat_ellipses_term_pat());
                  }
                | Labeled(eq, l, p) => {
                    available := available^ - 1; /* "=" */
                    Labeled(
                      eq,
                      abbreviate_label_term(l),
                      abbreviate_pat(p),
                    );
                  },
              ps,
            );
          Tuple(ps');
        }

      | MultiHole(things) =>
        if (available^ <= 1) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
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
        Constructor(abbreviate_str(available^, name), typ)
      | Parens(p) =>
        if (available^ <= 3) {
          available := available^ - ellipsis_cost;
          Var(flat_ellipses);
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
and abbreviate_typ = (typ: Typ.t): Typ.t => {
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

    let handle_unary =
        (~cost: int, ~make_term: Exp.t => Typ.term, t: Exp.t): Typ.term =>
      if (available^ <= cost) {
        available := available^ - 1;
        indet_term_typ;
      } else {
        available := available^ - cost;
        make_term(abbreviate_exp(t));
      };

    let indet = () => {
      available := available^ - 1;
      indet_term_typ;
    };
    /* Shown whole, or as `?`. */
    let token = (text: string): Typ.term => {
      let width = Unicode.Width.columns_of_string(text);
      if (available^ < width) {
        indet();
      } else {
        available := available^ - width;
        typ.term;
      };
    };
    /* A part that others come before, which can have left no room. */
    let last = (t: Typ.t): Typ.t =>
      available^ > 0
        ? abbreviate_typ(t)
        : {
          ...t,
          term: indet_term_typ,
        };
    let infix = (op: string, make: (Typ.t, Typ.t) => Typ.term, t1, t2) => {
      /* A left operand with parts may be put in parentheses. */
      let cost =
        String.length(op) + (List.is_empty(TypWalk.parts(t1)) ? 0 : 2);
      if (available^ < cost + 2) {
        indet();
      } else {
        available := available^ - cost;
        let (t1, _) =
          AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
            abbreviate_typ(t1)
          );
        make(t1, last(t2));
      };
    };
    let binder = (keyword: string, make: (TPat.t, Typ.t) => Typ.term, tp, t) => {
      let cost = String.length(keyword ++ "  -> ");
      if (available^ < cost + 2) {
        indet();
      } else {
        available := available^ - cost;
        let (tp, _) =
          AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
            abbreviate_tpat(tp)
          );
        make(tp, last(t));
      };
    };
    let entries =
      abbreviate_items(
        ~sep=2,
        ~elided=
          () =>
            Grammar.Unlabeled(
              Typ.fresh(Var(TyVar.of_written(flat_ellipses))),
            ),
        fun
        | Grammar.Unlabeled(t) => Grammar.Unlabeled(abbreviate_typ(t))
        | Labeled(eq, _, _) when available^ < 3 =>
          Unlabeled({
            term: indet(),
            annotation: eq,
          })
        | Labeled(eq, l, t) => {
            available := available^ - 1; /* "=" */
            let (l, _) =
              AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
                abbreviate_label_term(l)
              );
            Labeled(eq, l, last(t));
          },
      );
    let variant = (v: ConstructorMap.variant(Typ.t)) =>
      switch (v) {
      | BadEntry(t) => ConstructorMap.BadEntry(abbreviate_typ(t))
      | Variant(c, ann, None) =>
        Variant(abbreviate_str(available^, c), ann, None)
      | Variant(_, ann, Some(_)) when available^ < 4 =>
        available := available^ - ellipsis_cost;
        Variant(flat_ellipses, ann, None);
      | Variant(c, ann, Some(t)) =>
        let (c, _) =
          AbbrevBudget.with_budget(~budget=available^ - 3, ~run=() =>
            abbreviate_str(available^, c)
          );
        available := available^ - 2; // "()"
        Variant(c, ann, Some(abbreviate_typ(t)));
      };

    let term: Typ.term =
      switch (typ |> Typ.term_of) {
      | Unknown(Hole(Invalid(s))) =>
        Unknown(Hole(Invalid(abbreviate_str(available^, s))))
      | Unknown(_) => token("?")
      | DrvQuoteTy(s) => token(DrvSort.to_string(s))
      | Deferral => token(Token.wild)
      | Atom(a) => token(BaseAtom.atom_token(a))
      | Prod([]) => token(Token.empty_tuple)
      | Sum([]) => token(BaseAtom.void_token)
      | Var(v) => Var(abbreviate_tyvar(available^, v))
      | Label(v) =>
        switch (abbreviate_label(~quote=Token.label_quote, v)) {
        | `Label(s) => Label(s)
        | `Cut(s) => Var(TyVar.of_written(s))
        }
      | Path(Literal(a)) => token(Atom.to_literal(a))
      | Path(Instantiate(p, t)) =>
        available := available^ - 3;
        Path(Instantiate(abbreviate_typ(p), abbreviate_typ(t)));
      | Path(Narrow(p, t)) =>
        available := available^ - 5;
        Path(Narrow(abbreviate_typ(p), abbreviate_typ(t)));
      | TypeMember({ up, root, path }) =>
        TypeMember({
          up,
          root:
            switch (root) {
            | ValueRoot(name) => ValueRoot(abbreviate_str(available^, name))
            | TypeRoot(name) => TypeRoot(abbreviate_str(available^, name))
            },
          path: List.map(~f=abbreviate_str(available^), path),
        })
      | List(t) =>
        if (available^ <= 2) {
          indet();
        } else {
          available := available^ - 2; // "[]"
          List(abbreviate_typ(t));
        }
      | Parens(t) =>
        if (available^ <= 2) {
          indet();
        } else {
          available := available^ - 2; // "()"
          Parens(abbreviate_typ(t));
        }
      | Arrow(t1, t2) => infix(" -> ", (t1, t2) => Arrow(t1, t2), t1, t2)
      | ProdExtension(t1, t2) =>
        infix(" ... ", (t1, t2) => ProdExtension(t1, t2), t1, t2)
      | ProdProjection(t, l) =>
        if (available^ <= 3) {
          indet();
        } else {
          available := available^ - 1; // "."
          let (t, _) =
            AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
              abbreviate_typ(t)
            );
          ProdProjection(t, abbreviate_label_term(l));
        }
      | TypAbs(tp, t) => binder("abs", (tp, t) => TypAbs(tp, t), tp, t)
      | Rec(tp, t) => binder("rec", (tp, t) => Rec(tp, t), tp, t)
      | Poly(tp, t) => binder("poly", (tp, t) => Poly(tp, t), tp, t)
      | TypParamAp(fn, arg) =>
        if (available^ < 4) {
          indet();
        } else {
          available := available^ - 2; // "()"
          let (fn, _) =
            AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
              abbreviate_typ(fn)
            );
          TypParamAp(fn, last(arg));
        }
      /* The narrowest that is not all left out: `(?, …)`. */
      | Prod(ts) =>
        if (available^ < 6) {
          indet();
        } else {
          available := available^ - 2; // "()"
          Prod(entries(ts));
        }
      | TypTuple(ts) =>
        if (available^ < 4) {
          indet();
        } else {
          TypTuple(
            List.map(ts, ~f=Typ.entry_of_arg)
            |> entries
            |> List.map(~f=Typ.arg_of_entry),
          );
        }
      | Sum(variants) =>
        if (available^ < 9) {
          indet();
        } else {
          available := available^ - 4; // "(+ " ")", though it may have none
          let elided = () =>
            ConstructorMap.Variant(
              flat_ellipses,
              ConstructorMap.empty_variant_ann,
              None,
            );
          Sum(abbreviate_items(~sep=3, ~elided, variant, variants));
        }
      | Sig(s) =>
        let elided = () => Sig.fresh(Invalid(flat_ellipses));
        let is_elided = (item: Sig.t) =>
          switch (item.term) {
          | Invalid(s) => String.equal(s, flat_ellipses)
          /* It says something of the item. */
          | _ => false
          };
        switch (
          abbreviate_braced(
            ~elided,
            ~is_elided,
            abbreviate_sig_item,
            Sig.items(s),
          )
        ) {
        | Some(items) =>
          Sig(
            switch (s) {
            | Open(_) => Open(items)
            | Closed(_) => Closed(ClosedSig.of_items(items))
            },
          )
        | None => indet()
        };
      | Projector(data, t) => Projector(data, abbreviate_typ(t))
      | ProofOf(e) =>
        handle_unary(
          ~cost=13, // "proof_of " + " end"
          ~make_term=e' => ProofOf(e'),
          e,
        )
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
            abbreviate_typ(typ)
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
    let items =
      abbreviate_items(
        ~sep=2,
        ~elided=() => TPat.fresh(Var(TyVar.of_written(flat_ellipses))),
        abbreviate_tpat,
      );
    let term =
      switch (tpat.term) {
      | EmptyHole => tpat.term
      | Invalid(str) =>
        let abbreviated =
          is_comment_token(str)
            ? abbreviate_string_token(~min_len=available^, str)
            : abbreviate_str(available^, str);
        Invalid(abbreviated);
      | Var(v) => Var(abbreviate_tyvar(available^, v))
      | Parens(_)
      | Param(_) when available^ < 4 =>
        available := available^ - ellipsis_cost;
        Var(TyVar.of_written(flat_ellipses));
      | Parens(tp) =>
        available := available^ - 2; // "()"
        Parens(abbreviate_tpat(tp));
      | Tuple(tps) => Tuple(items(tps))
      | Param(head, params) =>
        available := available^ - 2; // "()"
        let (head, _) =
          AbbrevBudget.with_budget(~budget=available^ - 1, ~run=() =>
            abbreviate_tpat(head)
          );
        Param(head, items(params));
      | MultiHole(things) =>
        if (available^ <= 1) {
          indet_term_tpat;
        } else {
          available := available^ - 1; // space
          MultiHole(List.map(~f=abbreviate_any, things));
        }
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
  | Label(l) => Label(abbreviate_label_term(l))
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

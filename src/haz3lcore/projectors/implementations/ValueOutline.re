/* Fold-aware layout of probe sample values in the drawer.

   A value's aggregates — lists, tuples (labeled or not), constructor
   applications, deferred applications, and operator chains (`::`, `@`,
   `...`) — are groups. An open group prints like the drawer's pretty-printer:
   opening delimiter on the label line, one item per line, closing delimiter
   on its own line (chains omit delimiters and carry their operator as an item
   suffix). A folded group prints a summary on the rest of its line.
   Anything else is a leaf, printed flat by the Hazel printer, or
   pretty-printed when it is opened.

   Which groups are open: a fit that opens groups breadth-first while the
   rows stay within the drawer, with the user's toggles on top. Folds are
   keyed by path into the value ("0.3" is item 3 of item 0) because every
   run makes fresh ids; a probe's samples share them. */

open Util;
open Language;
open Poly;

module SMap = Stdlib.Map.Make(String);
module SSet = Stdlib.Set.Make(String);

type kind =
  | List
  | Tuple
  | Ctor(string)
  | App(node)
  | Chain(string)
and node = {
  exp: Exp.t,
  shape,
  mutable text: option(string),
  /* exact flat width once known, else -1 */
  mutable width: int,
  /* a flat width this node is known to exceed */
  mutable wider_than: int,
  /* pretty-printed form at a width: (width, segment, rows) */
  mutable pretty: option((int, Segment.t, int)),
}
and shape =
  | Leaf
  | Group(kind, array(item))
and item = {
  label: option(string),
  node,
};

let cols = Unicode.Width.columns_of_string;
let ellipsis = "…";
let count_note = (k: int): string => ellipsis ++ "+" ++ string_of_int(k);
let label_sep = " = ";
let prefix = (label: option(string)): string =>
  switch (label) {
  | Some(l) => l ++ label_sep
  | None => ""
  };

let rec strip_parens = (e: Exp.t): Exp.t =>
  switch (Exp.term_of(e)) {
  | Parens(e') => strip_parens(e')
  | _ => e
  };

let label_name = (l: Exp.t): option(string) =>
  switch (Exp.term_of(strip_parens(l))) {
  | Label(s) => Some(s)
  | _ => None
  };

let rec collect_cons = (e: Exp.t): list(Exp.t) =>
  switch (Exp.term_of(strip_parens(e))) {
  | Cons(hd, tl) => [hd, ...collect_cons(tl)]
  | _ => [e]
  };

let rec collect_concat = (e: Exp.t): list(Exp.t) =>
  switch (Exp.term_of(strip_parens(e))) {
  | ListConcat(l, r) => collect_concat(l) @ collect_concat(r)
  | _ => [e]
  };

let rec collect_tuple_ext = (e: Exp.t): list(Exp.t) =>
  switch (Exp.term_of(strip_parens(e))) {
  | TupleExtension(l, r) => collect_tuple_ext(l) @ collect_tuple_ext(r)
  | _ => [e]
  };

let rec build = (e: Exp.t): node => {
  let e = strip_parens(e);
  let mk = shape => {
    exp: e,
    shape,
    text: None,
    width: (-1),
    wider_than: (-1),
    pretty: None,
  };
  let item = (e: Exp.t): item =>
    switch (Exp.term_of(strip_parens(e))) {
    | TupLabel(l, v) when label_name(l) != None => {
        label: label_name(l),
        node: build(v),
      }
    | _ => {
        label: None,
        node: build(e),
      }
    };
  let group = (kind, es) =>
    mk(Group(kind, Array.of_list(List.map(~f=item, es))));
  switch (Exp.term_of(e)) {
  | ListLit([_, ..._] as es) => group(List, es)
  | Tuple([_, ..._] as es) => group(Tuple, es)
  | Ap(Forward, ctor, arg) =>
    switch (Exp.term_of(strip_parens(ctor))) {
    | Constructor(name, _) =>
      switch (Exp.term_of(strip_parens(arg))) {
      | Tuple([_, ..._] as es) => group(Ctor(name), es)
      | _ => group(Ctor(name), [arg])
      }
    | _ => mk(Leaf)
    }
  | Cons(hd, tl) => group(Chain("::"), [hd, ...collect_cons(tl)])
  | ListConcat(l, r) =>
    group(Chain("@"), collect_concat(l) @ collect_concat(r))
  | TupleExtension(l, r) =>
    group(Chain("..."), collect_tuple_ext(l) @ collect_tuple_ext(r))
  | DeferredAp(fn, [_, ..._] as args) => group(App(build(fn)), args)
  /* Modules are expanded before dynamics and only ever reach probes as Indet
     (Transition.re:1327-1334), so keep them as Leaf. */
  | Module(_)
  | ModuleExp(_)
  /* the rest have no items */
  | DeferredAp(_, [])
  | ListLit([])
  | Tuple([])
  | Ap(Reverse, _, _)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | Label(_)
  | ExplicitNonlabel
  | TupLabel(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | TypAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Parens(_)
  | Projector(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | Asc(_) => mk(Leaf)
  };
};

let one_line = (s: string): string =>
  String.map(s, ~f=c => Char.equal(c, '\n') ? ' ' : c);

let leaf_text = (u: ProjectorBase.utility, n: node): string =>
  switch (n.text) {
  | Some(t) => t
  | None =>
    let t = u.term_to_seg(~inline=true, Exp(n.exp)) |> u.seg_to_string;
    let t = one_line(t);
    n.text = Some(t);
    t;
  };

let rec needs_ap_parens = (e: Exp.t): bool =>
  switch (Exp.term_of(strip_parens(e))) {
  | Closure(_, inner)
  | DynamicErrorHole(inner, _) => needs_ap_parens(inner)
  | Var(_)
  | BuiltinFun(_)
  | Constructor(_)
  | LivelitName(_)
  | Atom(_)
  | Label(_)
  | ExplicitNonlabel
  | EmptyHole
  | Deferral(_)
  | Undefined
  | Invalid(_)
  | ListLit(_)
  | Tuple(_)
  | Dot(_)
  | Ap(_)
  | DeferredAp(_)
  | TypAp(_)
  | Projector(_)
  | Parens(_)
  | MultiHole(_) => false
  | Fun(_)
  | TypFun(_)
  | FixF(_)
  | Cons(_)
  | ListConcat(_)
  | TupleExtension(_)
  | TupLabel(_)
  | BinOp(_)
  | UnOp(_)
  | If(_)
  | Let(_)
  | Match(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | TyAlias(_)
  | Use(_)
  | Asc(_)
  | Module(_)
  | ModuleExp(_)
  | Theorem(_)
  | ProofObject(_)
  | Forall(_)
  | DrvQuote(_) => true
  };

let app_fn_text = (u: ProjectorBase.utility, fn: node): string => {
  let s = leaf_text(u, fn);
  needs_ap_parens(fn.exp) ? "(" ++ s ++ ")" : s;
};

/* (opener, inline separator, item suffix in multiline, closer) */
let punctuation = (u: ProjectorBase.utility) =>
  fun
  | List => ("[", ", ", ",", "]")
  | Tuple => ("(", ", ", ",", ")")
  | Ctor(name) => (name ++ "(", ", ", ",", ")")
  | App(fn) => (app_fn_text(u, fn) ++ "(", ", ", ",", ")")
  | Chain(op) => ("", " " ++ op ++ " ", " " ++ op, "");

/* The flat width if it is at most `cap`, else some number above `cap`.
   Stops early, so a huge list costs only what fits. */
let rec flat_width = (u, n: node, cap: int): int =>
  switch (n.shape) {
  | Leaf =>
    if (n.width < 0) {
      n.width = cols(leaf_text(u, n));
    };
    n.width;
  | Group(_) when n.width >= 0 => n.width
  | Group(_) when n.wider_than >= cap => cap + 1
  | Group(kind, items) =>
    let (o, sep, _, c) = punctuation(u, kind);
    let sep_w = cols(sep);
    let acc = ref(cols(o) + cols(c));
    let i = ref(0);
    let len = Array.length(items);
    while (i^ < len && acc^ <= cap) {
      let it = items[i^];
      acc := acc^ + (i^ > 0 ? sep_w : 0) + cols(prefix(it.label));
      if (acc^ <= cap) {
        acc := acc^ + flat_width(u, it.node, cap - acc^);
      };
      incr(i);
    };
    if (acc^ <= cap) {
      n.width = acc^;
    } else {
      n.wider_than = max(n.wider_than, cap);
    };
    acc^;
  };

let fits = (u, n, b) => b >= 0 && flat_width(u, n, b) <= b;

let rec flat_text = (u, n: node): string =>
  switch (n.shape) {
  | Leaf => leaf_text(u, n)
  | Group(kind, items) =>
    let (o, sep, _, c) = punctuation(u, kind);
    o
    ++ String.concat(
         ~sep,
         Array.to_list(items)
         |> List.map(~f=it => prefix(it.label) ++ flat_text(u, it.node)),
       )
    ++ c;
  };

/* ===== Summaries: a node on one line within b columns ===== */

let join_width = (~sep_w: int, parts: list(string)): int =>
  List.fold_left(~f=(acc, s) => acc + cols(s), ~init=0, parts)
  + sep_w
  * max(0, List.length(parts) - 1);

let shorten_exp = (u: ProjectorBase.utility, exp: Exp.t, b: int): string => {
  let (seg, _) = ProbeUtil.abbreviated_seg_of(u, b, exp);
  let s = one_line(u.seg_to_string(seg));
  cols(s) <= b ? s : ellipsis;
};

let rec summary = (u, n: node, b: int): string =>
  if (fits(u, n, b)) {
    flat_text(u, n);
  } else if (b < 1) {
    "";
  } else {
    switch (n.shape) {
    | Leaf =>
      switch (Exp.term_of(n.exp)) {
      /* strings and code shorten */
      | Atom(String(_))
      | Fun(_)
      | Closure(_)
      | TypFun(_)
      | FixF(_)
      | TupLabel(_)
      | BinOp(_)
      | UnOp(_)
      | Ap(_)
      | TypAp(_)
      | Dot(_)
      | If(_)
      | Let(_)
      | Match(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
      | Filter(_)
      | TyAlias(_)
      | Use(_)
      | Asc(_)
      | Parens(_)
      | Projector(_)
      | Module(_)
      | ModuleExp(_)
      | Theorem(_)
      | ProofObject(_)
      | Forall(_)
      | DrvQuote(_)
      | MultiHole(_)
      | DynamicErrorHole(_) => shorten_exp(u, n.exp, b)
      /* names, numbers and holes don't */
      | Atom(Int(_) | SInt(_) | Nat(_) | Float(_) | Bool(_))
      | Var(_)
      | Constructor(_)
      | Label(_)
      | LivelitName(_)
      | BuiltinFun(_)
      | ListLit(_)
      | Tuple(_)
      | Cons(_)
      | ListConcat(_)
      | TupleExtension(_)
      | DeferredAp(_)
      | ExplicitNonlabel
      | EmptyHole
      | Deferral(_)
      | Undefined
      | Invalid(_) => ellipsis
      }
    | Group(kind, items) =>
      let (o, sep, _, c) = punctuation(u, kind);
      let inner = b - cols(o) - cols(c);
      let all_labeled =
        Array.for_all(items, ~f=(it: item) => Option.is_some(it.label));
      if (inner < 1) {
        switch (kind) {
        | App(_) => shorten_exp(u, n.exp, b)
        | List
        | Tuple
        | Ctor(_)
        | Chain(_) => ellipsis
        };
      } else {
        o
        ++ (
          switch (kind) {
          | List
          | Chain(_) => prefix_body(u, ~sep, items, inner)
          | Tuple when all_labeled => prefix_body(u, ~sep, items, inner)
          | Tuple
          | Ctor(_)
          | App(_) => slot_body(u, ~sep, items, inner)
          }
        )
        ++ c;
      };
    };
  }

/* Whole items in order while they fit, one partial item, then …+N. */
and prefix_body = (u, ~sep: string, items: array(item), b: int): string => {
  let sep_w = cols(sep);
  let n = Array.length(items);
  let all_labeled =
    Array.for_all(items, ~f=(it: item) => Option.is_some(it.label));
  let rec go = (i: int, shown: list(string)): string =>
    if (i == n) {
      String.concat(~sep, shown);
    } else {
      let rest = n - i - 1;
      let tail = rest > 0 ? [count_note(rest)] : [];
      let it = items[i];
      let pre = prefix(it.label);
      let room = b - join_width(~sep_w, shown @ [pre] @ tail);
      if (fits(u, it.node, room)) {
        go(i + 1, shown @ [pre ++ flat_text(u, it.node)]);
      } else {
        let partial = room >= 1 ? Some(summary(u, it.node, room)) : None;
        /* unlabeled, a partial must say more than "…" or [<…>] */
        switch (partial) {
        | Some(s) when s != "" && (Option.is_some(it.label) || cols(s) >= 4) =>
          String.concat(~sep, shown @ [pre ++ s] @ tail)
        | _ =>
          let rec trim = (shown: list(string)) =>
            switch (shown) {
            | [] => []
            | _ =>
              let k = n - List.length(shown);
              join_width(~sep_w, shown @ [count_note(k)]) <= b
                ? shown : trim(fst(ListUtil.split_last(shown)));
            };
          let shown = trim(shown);
          let note = count_note(n - List.length(shown));
          /* a record's field count says little: (…) rather than (…+3) */
          shown == [] && all_labeled
            ? ellipsis
            : join_width(~sep_w, shown @ [note]) <= b
                ? String.concat(~sep, shown @ [note]) : ellipsis;
        };
      };
    };
  go(0, []);
}

/* Positional items (tuples, constructor/deferred arguments): every slot first,
   then whole values where they fit, then partial ones. */
and slot_body = (u, ~sep: string, items: array(item), b: int): string => {
  let sep_w = cols(sep);
  let pres = Array.map(items, ~f=(it: item) => prefix(it.label));
  let vals = Array.map(items, ~f=_ => ellipsis);
  let whole = Array.map(items, ~f=_ => false);
  let width = () =>
    join_width(
      ~sep_w,
      Array.to_list(Array.mapi(pres, ~f=(i, p) => p ++ vals[i])),
    );
  if (width() > b) {
    ellipsis;
  } else {
    Array.iteri(
      items,
      ~f=(i, it: item) => {
        let room = b - width() + cols(vals[i]);
        if (fits(u, it.node, room)) {
          vals[i] = flat_text(u, it.node);
          whole[i] = true;
        };
      },
    );
    Array.iteri(items, ~f=(i, it: item) =>
      if (!whole[i]) {
        let room = b - width() + cols(vals[i]);
        if (room > 1) {
          let s = summary(u, it.node, room);
          if (cols(s) > 1) {
            vals[i] = s;
          };
        };
      }
    );
    String.concat(
      ~sep,
      Array.to_list(Array.mapi(pres, ~f=(i, p) => p ++ vals[i])),
    );
  };
};

/* ===== Layout ===== */

type body =
  /* a leaf, or a group shown whole */
  | Text(Lazy.t(string))
  /* a folded group, or a leaf too wide for its line */
  | Summary(string, Lazy.t(string))
  /* an opened wide leaf, pretty-printed: path, segment, rows */
  | Pretty(string, Segment.t, int)
  /* hidden items of the sequence at path; clicking shows `next` items */
  | More(string, int, int);

type out =
  | Row(option(string), body, string)
  | Block(block)
  /* short items packed across rows */
  | Packed(list(list(packed)))
and block = {
  key: string,
  label: option(string),
  opener: string,
  kids: list(out),
  closer: string,
  suffix: string,
}
and packed =
  | Item(string)
  | PackedMore(string, int, int);

let block_has_opener = (b: block): bool =>
  b.opener != "" || Option.is_some(b.label);

let block_has_closer = (b: block): bool => b.closer != "";

let rec rows = (o: out): int =>
  switch (o) {
  | Row(_, Pretty(_, _, r), _) => max(1, r)
  | Row(_) => 1
  | Block(b) =>
    let header = block_has_opener(b) ? 1 : 0;
    let footer = block_has_closer(b) ? 1 : 0;
    List.fold_left(
      ~f=(acc, k) => acc + rows(k),
      ~init=header + footer,
      b.kids,
    );
  | Packed(rs) => List.length(rs)
  };

let child_key = (key: string, i: int): string =>
  key == "" ? string_of_int(i) : key ++ "." ++ string_of_int(i);

/* An opened leaf folds back, except the root: a root leaf prints as the
   drawer did before folds, always open. */
let can_fold_leaf = (key: string): bool => key != "";

/* Every interactive fold head in visual order: summaries to open,
   block/pretty openers to fold, and counts to show more items. */
let rec heads =
        (o: out)
        : list(
            (
              string,
              [
                | `Open
                | `Fold
                | `More(int)
              ],
            ),
          ) =>
  switch (o) {
  | Row(_, Text(_), _) => []
  | Row(_, Summary(key, _), _) => [(key, `Open)]
  | Row(_, Pretty(key, _, _), _) =>
    can_fold_leaf(key) ? [(key, `Fold)] : []
  | Row(_, More(key, _, next), _) => [(key, `More(next))]
  | Block(b) => [(b.key, `Fold), ...List.concat_map(b.kids, ~f=heads)]
  | Packed(rs) =>
    List.concat_map(
      rs,
      ~f=
        List.filter_map(
          ~f=
            fun
            | Item(_) => None
            | PackedMore(key, _, next) => Some((key, `More(next))),
        ),
    )
  };

let key_depth = (key: string): int =>
  key == "" ? 0 : List.length(String.split(key, ~on='.'));

/* The narrowest drawer: opened leaves pretty-print at least this wide, and
   the probe's width doesn't go below it. */
let min_width = 20;

type cfg = {
  width: int,
  is_open: (string, node) => bool,
  /* items a sequence shows */
  limit: (string, node) => int,
  /* items `…+N` adds when clicked */
  step: (string, node) => int,
  /* folded groups, in document order (reversed), with their depth */
  folded: ref(list((string, int))),
};

/* Row count via Measured (a naive top-level linebreak scan undercounts
   because reassemble re-nests the formatter's flat output). */
let row_count = (seg: Segment.t): int =>
  Measured.of_segment(seg, ProjectorCore.Shape.Map.empty, Id.Map.empty)
  |> Measured.total_rows;

let pretty = (u: ProjectorBase.utility, n: node, width: int) =>
  switch (n.pretty) {
  | Some((w, seg, r)) when w == width => (seg, r)
  | _ =>
    let seg =
      u.term_to_seg(~inline=false, Exp(n.exp))
      |> PrettySegment.prettify(~width);
    let r = row_count(seg);
    n.pretty = Some((width, seg, r));
    (seg, r);
  };

let packable = (u, items: array(item), shown: int, line_w: int): bool =>
  shown >= 2
  && {
    let ok = ref(true);
    for (i in 0 to shown - 1) {
      let it = items[i];
      let leaf =
        switch (it.node.shape) {
        | Leaf => true
        | Group(_) => false
        };
      if (Option.is_some(it.label)
          || !leaf
          || flat_width(u, it.node, line_w)
          + 1 > line_w) {
        ok := false;
      };
    };
    ok^;
  };

let pack =
    (u, items, ~shown, ~hidden, ~key, ~next, line_w): list(list(packed)) => {
  /* an item carries its comma; the count, when there is one, is last */
  let toks =
    List.init(shown, ~f=i =>
      Item(
        flat_text(u, items[i].node)
        ++ (i < shown - 1 || hidden > 0 ? "," : ""),
      )
    )
    @ (hidden > 0 ? [PackedMore(key, hidden, next)] : []);
  let text_w =
    fun
    | Item(s) => cols(s)
    | PackedMore(_, h, _) => cols(count_note(h));
  let (rows, cur, _) =
    List.fold_left(
      ~f=
        ((rows, cur, col), tok) => {
          let w = text_w(tok);
          cur != [] && col + 1 + w > line_w
            ? ([List.rev(cur), ...rows], [tok], w)
            : (rows, [tok, ...cur], col + (cur == [] ? 0 : 1) + w);
        },
      ~init=([], [], 0),
      toks,
    );
  List.rev(cur == [] ? rows : [List.rev(cur), ...rows]);
};

let rec emit =
        (
          u,
          cfg: cfg,
          n: node,
          ~key: string,
          ~indent: int,
          ~label: option(string),
          ~suffix: string,
        )
        : out => {
  let pre = prefix(label);
  let avail = cfg.width - indent - cols(pre) - cols(suffix);
  if (fits(u, n, avail)) {
    Row(label, Text(lazy(flat_text(u, n))), suffix);
  } else {
    switch (n.shape) {
    | Leaf =>
      cfg.is_open(key, n)
        ? {
          let (seg, r) =
            pretty(u, n, max(min_width, cfg.width - indent - cols(pre)));
          Row(label, Pretty(key, seg, r), suffix);
        }
        : Row(
            label,
            Summary(key, lazy(summary(u, n, max(1, avail)))),
            suffix,
          )
    | Group(kind, items) =>
      if (!cfg.is_open(key, n)) {
        cfg.folded := [(key, key_depth(key)), ...cfg.folded^];
        Row(
          label,
          Summary(key, lazy(summary(u, n, max(3, avail)))),
          suffix,
        );
      } else {
        let (raw_opener, _, item_suf, closer) = punctuation(u, kind);
        let opener =
          switch (kind) {
          | App(fn) =>
            let avail_opener = cfg.width - indent - cols(pre);
            if (cols(raw_opener) <= avail_opener) {
              raw_opener;
            } else {
              let short = summary(u, fn, max(1, avail_opener - 1));
              (cols(short) + 1 <= avail_opener ? short : ellipsis) ++ "(";
            };
          | List
          | Tuple
          | Ctor(_)
          | Chain(_) => raw_opener
          };
        let has_opener = opener != "" || Option.is_some(label);
        let has_closer = closer != "";
        let child_indent = has_opener ? indent + 2 : indent;
        let count = Array.length(items);
        let shown = max(1, min(count, cfg.limit(key, n)));
        let hidden = count - shown;
        let next = min(count, shown + cfg.step(key, n));
        let line_w = cfg.width - child_indent;
        let kids =
          if (kind == List && packable(u, items, shown, line_w)) {
            [Packed(pack(u, items, ~shown, ~hidden, ~key, ~next, line_w))];
          } else {
            let more =
              hidden > 0
                ? [
                  Row(
                    None,
                    More(key, hidden, next),
                    has_closer ? "" : suffix,
                  ),
                ]
                : [];
            /* left to right: emit records folds in document order */
            List.rev(
              List.fold(
                List.range(0, shown),
                ~init=[],
                ~f=(acc, i) => {
                  let it_suffix =
                    if (i == count - 1) {
                      has_closer ? "" : suffix;
                    } else {
                      item_suf;
                    };
                  [
                    emit(
                      u,
                      cfg,
                      items[i].node,
                      ~key=child_key(key, i),
                      ~indent=child_indent,
                      ~label=items[i].label,
                      ~suffix=it_suffix,
                    ),
                    ...acc,
                  ];
                },
              ),
            )
            @ more;
          };
        Block({
          key,
          label,
          opener,
          kids,
          closer,
          suffix: has_closer ? suffix : "",
        });
      }
    };
  };
};

/* ===== Fit ===== */

type base = {
  opened: SSet.t,
  limits: SMap.t(int),
};

let run = (u, root, ~width, ~is_open, ~limit, ~step) => {
  let folded = ref([]);
  let cfg = {
    width,
    is_open,
    limit,
    step,
    folded,
  };
  let o = emit(u, cfg, root, ~key="", ~indent=0, ~label=None, ~suffix="");
  (o, List.rev(folded^));
};

let fit = (u, root: node, ~width: int, ~rows as h: int): base => {
  let opened = ref(SSet.singleton(""));
  let limits = ref(SMap.empty);
  let go = () =>
    run(
      u,
      root,
      ~width,
      ~is_open=(k, _) => SSet.mem(k, opened^),
      ~limit=
        (k, _) =>
          SMap.find_opt(k, limits^) |> Option.value(~default=Int.max_value),
      ~step=(_, _) => 0,
    );
  /* a packed row holds at most width / 3 items ("1, "), so a list longer
     than that many rows' worth is cut before the first layout */
  let most = h * max(1, width / 3);
  switch (root.shape) {
  | Group(List, items) when Array.length(items) > most =>
    limits := SMap.add("", most, limits^)
  | _ => ()
  };
  let (o, folded) = go();
  let folded = ref(folded);
  switch (root.shape) {
  | Group(List, items) when rows(o) > h =>
    let rec bisect = (lo, hi) =>
      if (lo >= hi) {
        lo;
      } else {
        let mid = (lo + hi + 1) / 2;
        limits := SMap.add("", mid, limits^);
        rows(fst(go())) <= h ? bisect(mid, hi) : bisect(lo, mid - 1);
      };
    let lim = bisect(1, min(most, Array.length(items)));
    limits := SMap.add("", lim, limits^);
    folded := snd(go());
  | _ => ()
  };
  /* a group that can't open within the drawer even cut short stays folded */
  switch (root.shape) {
  | Group(_) when rows(fst(go())) > h =>
    opened := SSet.empty;
    folded := [];
  | _ => ()
  };
  let depth = ref(1);
  while (List.exists(folded^, ~f=((_, d)) => d >= depth^)) {
    let d = depth^;
    List.filter(folded^, ~f=((_, d')) => d' == d)
    |> List.iter(~f=((k, _)) => {
         opened := SSet.add(k, opened^);
         let (o, f) = go();
         if (rows(o) <= h) {
           folded := f;
         } else {
           opened := SSet.remove(k, opened^);
         };
       });
    incr(depth);
  };
  {
    opened: opened^,
    limits: limits^,
  };
};

/* A sequence the user opens shows a chunk at a time. */
let chunk = (u, n: node, ~line_w: int): int =>
  switch (n.shape) {
  | Group(kind, items) =>
    let count = Array.length(items);
    if (count <= 14) {
      Int.max_value;
    } else if (kind == List && packable(u, items, min(count, 400), line_w)) {
      /* about six packed rows */
      let col = ref(0);
      let rows = ref(1);
      let i = ref(0);
      while (i^ < count && rows^ <= 6) {
        let w = flat_width(u, items[i^].node, line_w) + 1;
        if (col^ > 0 && col^ + 1 + w > line_w) {
          incr(rows);
          col := 0;
        };
        if (rows^ <= 6) {
          col := col^ + (col^ > 0 ? 1 : 0) + w;
          incr(i);
        };
      };
      /* all of them fit: nothing to count. Otherwise one back, for the
         `…+N` */
      i^ >= count ? Int.max_value : max(1, i^ - 1);
    } else {
      10;
    };
  | Leaf => Int.max_value
  };

/* ===== Entry point, with structural LRU memos =====
   The memos leave out `utility` because `ProjectorInfo.utility` is a single
   constant built with fixed settings (ProjectorInfo.re:8-19); if per-user
   printer settings are ever passed through `utility`, include those settings
   in the memo keys. */

type folds = {
  opened: list((string, bool)),
  shown: list((string, int)),
};

let no_folds = {
  opened: [],
  shown: [],
};

/* Enough for several Many-mode probes (30 samples each) across width/row
   variants without thrashing. */
let memo_size = 256;
let trees: ref(list((Exp.t, node))) = ref([]);
let fits_memo: ref(list(((Exp.t, int, int), base))) = ref([]);
let layouts: ref(list(((Exp.t, int, int, folds), out))) = ref([]);

let exp_eq = (a: Exp.t, b: Exp.t): bool =>
  phys_equal(a, b) || Exp.fast_equal(a, b);

let lookup =
    (
      memo: ref(list(('k, 'v))),
      ~eq: ('k, 'k) => bool,
      k: 'k,
      compute: unit => 'v,
    )
    : 'v => {
  let rec find_and_remove = (acc, xs) =>
    switch (xs) {
    | [] => None
    | [(k', v), ...rest] when eq(k', k) =>
      Some((v, List.rev_append(acc, rest)))
    | [entry, ...rest] => find_and_remove([entry, ...acc], rest)
    };
  switch (find_and_remove([], memo^)) {
  | Some((v, rest)) =>
    memo := [(k, v), ...rest];
    v;
  | None =>
    let v = compute();
    memo := [(k, v), ...ListUtil.take(memo_size - 1, memo^)];
    v;
  };
};

let tree = (exp: Exp.t): node =>
  lookup(trees, ~eq=exp_eq, exp, () =>
    build(exp |> DHExp.strip_ascriptions |> Exp.strip_projectors)
  );

let base_for = (u, exp, ~width, ~rows): base =>
  lookup(
    fits_memo,
    ~eq=
      ((e1, w1, r1), (e2, w2, r2)) =>
        w1 == w2 && r1 == r2 && exp_eq(e1, e2),
    (exp, width, rows),
    () => fit(u, tree(exp), ~width, ~rows),
  );

let layout =
    (
      u: ProjectorBase.utility,
      exp: Exp.t,
      ~width: int,
      ~rows: int,
      ~folds: folds,
    )
    : out =>
  lookup(
    layouts,
    ~eq=
      ((e1, w1, r1, f1), (e2, w2, r2, f2)) =>
        w1 == w2 && r1 == r2 && f1 == f2 && exp_eq(e1, e2),
    (exp, width, rows, folds),
    () => {
      let root = tree(exp);
      let base = base_for(u, exp, ~width, ~rows);
      let opened = SMap.of_seq(Stdlib.List.to_seq(folds.opened));
      let shown = SMap.of_seq(Stdlib.List.to_seq(folds.shown));
      let line_w = key => width - 2 * (key_depth(key) + 1);
      let is_open = (k, _) =>
        switch (SMap.find_opt(k, opened)) {
        | Some(b) => b
        | None => SSet.mem(k, base.opened)
        };
      let limit = (k, n) => {
        let fit_limit =
          switch (SMap.find_opt(k, base.limits)) {
          | Some(l) => l
          | None =>
            SMap.find_opt(k, opened) == Some(true)
              ? chunk(u, n, ~line_w=line_w(k)) : Int.max_value
          };
        /* samples share `shown`, so a count clicked in one only ever raises
           what another shows */
        switch (SMap.find_opt(k, shown)) {
        | Some(s) => max(s, fit_limit)
        | None => fit_limit
        };
      };
      let step = (k, n) =>
        switch (SMap.find_opt(k, base.limits)) {
        | Some(l) => l
        | None =>
          let c = chunk(u, n, ~line_w=line_w(k));
          c == Int.max_value ? 10 : c;
        };
      let (o, _) = run(u, root, ~width, ~is_open, ~limit, ~step);
      o;
    },
  );

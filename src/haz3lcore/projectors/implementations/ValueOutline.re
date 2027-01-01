/* Fold-aware layout of probe sample values in the drawer.

   A value's lists, tuples (labeled or not), modules and constructor
   applications are groups. An open group prints like the drawer's pretty-printer: opening
   delimiter on the label line, one item per line, closing delimiter on its
   own line. A folded group prints a summary on the rest of its line.
   Anything else is a leaf, printed flat by the Hazel printer, or
   pretty-printed when it is opened. A string with line breaks of its own
   is never flat: it shows them when open, and is cut at the first in a
   summary.

   Which groups are open: a fit that goes level by level, left to right,
   opening each group if all of it still fits in the drawer and skipping
   any that don't, with the user's toggles on top. Folds are keyed by path
   into the value because every run makes fresh ids; a probe's samples share
   them. */

open Util;
open Language;
open Poly;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type kind =
  | List
  | Tuple
  /* the arguments of a constructor or a builtin function */
  | Ctor(string)
  | Module;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type step = {
  through: kind,
  name: option(string),
  nth: int,
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type path = {
  up: list(step),
  part: option(kind),
};

module PathOrd = {
  type t = path;
  /* By length first: a chain of like parts (Node in Node) has like steps, and
     a path of another length would only end its walk at the top. The paths of
     one value share their steps, where Stdlib.compare, being total, stops. */
  let compare = (a, b) =>
    switch (Stdlib.List.compare_lengths(a.up, b.up)) {
    | 0 => Stdlib.compare(a, b)
    | c => c
    };
};
module PMap = Stdlib.Map.Make(PathOrd);
module PSet = Stdlib.Set.Make(PathOrd);

/* A leaf pretty-printed to a width. */
type pretty = {
  width: int,
  seg: Segment.t,
  rows: int,
  /* the columns of its widest line, which can be more than `width` */
  widest: int,
};

type node = {
  exp: Exp.t,
  /* made once, so that layouts of the value share its steps */
  key: path,
  shape,
  mutable text: option(string),
  /* exact flat width once known, else -1 */
  mutable width: int,
  /* a flat width this node is known to exceed */
  mutable wider_than: int,
  mutable pretty: option(pretty),
}
and shape =
  | Leaf
  /* at least one item: made by `group_of` alone */
  | Group(kind, array(item))
and item = {
  /* as printed: a word that isn't a name is quoted, and the name of a
     module's binding comes after its keyword */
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

let delims =
  fun
  | List => ("[", "]")
  | Tuple => ("(", ")")
  | Ctor(name) => (name ++ "(", ")")
  | Module => ("{", "}");

/* What is printed after an item that isn't the last. */
let separator =
  fun
  | List
  | Tuple
  | Ctor(_) => ","
  | Module => ";";

/* A callee that a group's opening delimiter can name. */
let callee_name = (e: Exp.t): option(string) =>
  switch (Exp.term_of(e)) {
  | Constructor(name, _)
  | BuiltinFun(name) => Some(name)
  /* Any other form, now or later, is code that can be wider than the drawer,
     so its application is a leaf, which shortens as a whole. */
  | _ => None
  };

/* The bindings of a module, each with what is printed before its `=`. */
let bindings = (items: list(Mod.t)): option(list((string, Var.t, Exp.t))) =>
  List.map(items, ~f=item =>
    switch (item.term) {
    | ModVal(x, e) =>
      let keyword = Token.is_ctr(x) ? "module " : "let ";
      Some((keyword ++ x, x, e));
    /* evaluation stopped before these, so the module is code */
    | ModLet(_)
    | ModType(_)
    | ModExp(_)
    | ModuleMod(_)
    | ModRenamed(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => None
    }
  )
  |> Option.all;

/* [e] is a part of the term that the printer prints (printed_term), so that the outline
   shows what the printer prints, by its rules for parentheses: a tuple
   comes in a Parens, unless it is the whole argument of an application.
   The steps `up` lead from it to the top. */
let rec build_printed =
        (u: ProjectorBase.utility, ~up: list(step), e: Exp.t): node => {
  let mk = shape => {
    exp: e,
    key: {
      up,
      part:
        switch (shape) {
        | Leaf => None
        | Group(kind, _) => Some(kind)
        },
    },
    shape,
    text: None,
    width: (-1),
    wider_than: (-1),
    pretty: None,
  };
  /* `seen` counts the items so far by name. */
  let named = (through, seen, ~label, ~name, value) => {
    let nth = Map.find(seen, name) |> Option.value(~default=0);
    let step = {
      through,
      name,
      nth,
    };
    (
      Map.set(seen, ~key=name, ~data=nth + 1),
      {
        label,
        node: build_printed(u, ~up=[step, ...up], value),
      },
    );
  };
  let entry = (through, seen, entry: TupleEntry.t(Exp.t)) => {
    let (label, name, value) =
      switch (entry) {
      | Unlabeled(v) => (None, None, v)
      | Labeled(_, l, v) =>
        switch (Label.name(l)) {
        | Some(s) => (
            Some(Token.quote_label_when_necessary(s)),
            Some(s),
            v,
          )
        /* marked as having none, or one not known yet: as it is printed */
        | None => (
            Some(
              u.label_to_seg(~inline=true, l)
              |> PrettySegment.on_one_line
              |> u.seg_to_string,
            ),
            None,
            v,
          )
        }
      };
    named(through, seen, ~label, ~name, value);
  };
  let binding = (seen, (label, name, value)) =>
    named(Module, seen, ~label=Some(label), ~name=Some(name), value);
  let unlabeled = List.map(~f=(e): TupleEntry.t(Exp.t) => Unlabeled(e));
  /* Without items there is nothing to open or fold: a leaf. */
  let group_of = (kind, item, items) =>
    mk(
      List.is_empty(items)
        ? Leaf
        : Group(
            kind,
            List.fold_map(items, ~init=Map.Poly.empty, ~f=item)
            |> snd
            |> Array.of_list,
          ),
    );
  let group = (kind, es) => group_of(kind, entry(kind), es);
  switch (Exp.term_of(e)) {
  | ListLit((es, _)) => group(List, unlabeled(es))
  | Parens(inner) =>
    switch (Exp.term_of(inner)) {
    | Tuple([_, ..._] as es) => group(Tuple, es)
    /* Around any other form, now or later, they are not a tuple's. */
    | _ => mk(Leaf)
    }
  | Ap(Forward, callee, arg) =>
    switch (callee_name(callee), Exp.term_of(arg)) {
    | (Some(name), Tuple([_, ..._] as es)) => group(Ctor(name), es)
    /* `Foo()`, which has no item, unlike `Foo(())` */
    | (Some(_), Tuple([])) when IdTagged.IdTag.is_nullary_ap(arg.annotation) =>
      mk(Leaf)
    | (Some(name), _) => group(Ctor(name), unlabeled([arg]))
    | (None, _) => mk(Leaf)
    }
  | DeferredAp(callee, args) =>
    switch (callee_name(callee)) {
    | Some(name) => group(Ctor(name), args)
    | None => mk(Leaf)
    }
  | Module(items) =>
    switch (bindings(items)) {
    | Some(bindings) => group_of(Module, binding, bindings)
    | None => mk(Leaf)
    }
  /* Operands with an operator between them, not items between brackets: an
     indeterminate list or tuple extension prints flat. */
  | Cons(_)
  | ListConcat(_)
  | TupleExtension(_)
  /* the rest have no items; a tuple is handled with what is around it */
  | ModuleExp(_)
  | Tuple(_)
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
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Let(_)
  | Theorem(_)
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
  | Projector(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | Asc(_) => mk(Leaf)
  };
};

let build = (u: ProjectorBase.utility, value: Exp.t): node =>
  value
  |> DHExp.strip_ascriptions
  |> Exp.strip_projectors
  |> u.printed_term
  |> build_printed(u, ~up=[]);

/* Without a line break, but for those inside a token: a string's. */
let leaf_text = (u: ProjectorBase.utility, n: node): string =>
  switch (n.text) {
  | Some(t) => t
  | None =>
    /* by the pretty-printer, whose spacing an opened group has too */
    let t =
      u.exp_to_seg(~inline=true, n.exp)
      |> PrettySegment.on_one_line
      |> u.seg_to_string;
    n.text = Some(t);
    t;
  };

let has_line_break = String.mem(_, '\n');

/* The width of what no line can hold, however wide: text with line breaks of
   its own. So whatever has such a part is not flat. */
let no_line = 1_000_000_000;

/* The flat width if it is at most `cap`, else some number above `cap`.
   Stops early, so a huge list costs only what fits. */
let rec flat_width = (u, n: node, cap: int): int =>
  switch (n.shape) {
  | Leaf =>
    if (n.width < 0) {
      let text = leaf_text(u, n);
      n.width = has_line_break(text) ? no_line : cols(text);
    };
    n.width;
  | Group(_) when n.width >= 0 => n.width
  | Group(_) when n.wider_than >= cap => cap + 1
  | Group(kind, items) =>
    let (o, c) = delims(kind);
    let acc = ref(cols(o) + cols(c));
    let i = ref(0);
    let len = Array.length(items);
    while (i^ < len && acc^ <= cap) {
      let it = items[i^];
      acc := acc^ + (i^ > 0 ? 2 : 0) + cols(prefix(it.label));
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
    let (o, c) = delims(kind);
    o
    ++ String.concat(
         ~sep=separator(kind) ++ " ",
         Array.to_list(items)
         |> List.map(~f=it => prefix(it.label) ++ flat_text(u, it.node)),
       )
    ++ c;
  };

/* ===== Summaries: a node on one line within b columns ===== */

let join_width = (parts: list(string)): int =>
  List.fold_left(~f=(acc, s) => acc + cols(s), ~init=0, parts)
  + 2
  * max(0, List.length(parts) - 1);

/* A cut list, string or piece of code that says less than this many columns
   of the value reads as noise after a label: tags = ["v…", …+2]. A tuple's
   or a constructor's slots say something by themselves. */
let min_said = 4;

let is_scrap = (n: node, s: string): bool =>
  switch (n.shape) {
  | Group(Tuple | Ctor(_) | Module, _) => false
  | Group(List, _)
  | Leaf =>
    let drop_count = (after_ellipsis: string) =>
      switch (String.chop_prefix(after_ellipsis, ~prefix="+")) {
      | Some(rest) => String.lstrip(rest, ~drop=Char.is_digit)
      | None => after_ellipsis
      };
    let said =
      switch (
        String.substr_replace_all(s, ~pattern=ellipsis, ~with_="\n")
        |> String.split(~on='\n')
      ) {
      | [] => ""
      | [first, ...rest] =>
        String.concat([first, ...List.map(rest, ~f=drop_count)])
      };
    let said =
      String.filter(said, ~f=c => !String.mem("[]\"", c))
      |> String.strip(~drop=c => String.mem(", ", c));
    cols(said) < min_said;
  };

/* A string with line breaks is cut at its first: "ab…". */
let cut_strings: Exp.t => Exp.t = {
  let cut = (s: string): string =>
    switch (String.lsplit2(s, ~on='\n')) {
    | Some((first, _)) => first ++ ellipsis
    | None => s
    };
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (Exp.term_of(e)) {
        | Atom(String(s)) => {
            ...e,
            term: Atom(String(cut(s))),
          }
        /* airtight: only a String atom is a string */
        | _ => continue(e)
        },
    ~f_pat=
      (continue, p) =>
        switch (Pat.term_of(p)) {
        | Atom(String(s)) => {
            ...p,
            term: Atom(String(cut(s))),
          }
        /* as above */
        | _ => continue(p)
        },
    _,
  );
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
      /* strings, numbers and code shorten */
      | Atom(String(_) | Int(_) | SInt(_) | Nat(_) | Float(_))
      | Fun(_)
      | Closure(_)
      | TypFun(_)
      | FixF(_)
      | Cons(_)
      | ListConcat(_)
      | TupleExtension(_)
      | BinOp(_)
      | UnOp(_)
      | Ap(_)
      | DeferredAp(_)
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
      | Forall(_)
      | DrvQuote(_)
      | MultiHole(_)
      | DynamicErrorHole(_) =>
        let exp =
          has_line_break(leaf_text(u, n)) ? cut_strings(n.exp) : n.exp;
        let (seg, _) = ProbeUtil.abbreviated_seg_of(u, b, exp);
        let s = u.seg_to_string(seg);
        cols(s) <= b && !has_line_break(s) ? s : ellipsis;
      /* names, truth values and holes don't */
      | Atom(Bool(_))
      | Var(_)
      | Constructor(_)
      | LabelLit(_)
      | LivelitName(_)
      | BuiltinFun(_)
      | ListLit(_)
      | Tuple(_)
      | EmptyHole
      | Deferral(_)
      | Undefined
      | Invalid(_) => ellipsis
      }
    | Group(kind, items) =>
      let (o, c) = delims(kind);
      let sep = separator(kind) ++ " ";
      let inner = b - cols(o) - cols(c);
      let all_labeled =
        Array.for_all(items, ~f=(it: item) => Option.is_some(it.label));
      inner < 1
        ? ellipsis
        : o
          ++ (
            switch (kind) {
            | List
            | Module => prefix_body(u, ~sep, items, inner)
            | Tuple when all_labeled => prefix_body(u, ~sep, items, inner)
            | Tuple
            | Ctor(_) => slot_body(u, ~sep, items, inner)
            }
          )
          ++ c;
    };
  }

/* Whole items in order while they fit, one partial item, then …+N. */
and prefix_body = (u, ~sep, items: array(item), b: int): string => {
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
      let room = b - join_width(shown @ [pre] @ tail);
      if (fits(u, it.node, room)) {
        go(i + 1, shown @ [pre ++ flat_text(u, it.node)]);
      } else {
        let partial = room >= 1 ? Some(summary(u, it.node, room)) : None;
        /* unlabeled, a partial must say more than "…" or [<…>] */
        switch (partial) {
        | Some(s) when s != "" && (Option.is_some(it.label) || cols(s) >= 4) =>
          let s =
            Option.is_some(it.label) && is_scrap(it.node, s) ? ellipsis : s;
          String.concat(~sep, shown @ [pre ++ s] @ tail);
        | _ =>
          let rec trim = (shown: list(string)) =>
            switch (shown) {
            | [] => []
            | _ =>
              let k = n - List.length(shown);
              join_width(shown @ [count_note(k)]) <= b
                ? shown : trim(fst(ListUtil.split_last(shown)));
            };
          let shown = trim(shown);
          let note = count_note(n - List.length(shown));
          /* a record's field count says little: (…) rather than (…+3) */
          shown == [] && all_labeled
            ? ellipsis
            : join_width(shown @ [note]) <= b
                ? String.concat(~sep, shown @ [note]) : ellipsis;
        };
      };
    };
  go(0, []);
}

/* Positional items (tuples, constructor arguments): every slot first,
   then whole values where they fit, then partial ones. */
and slot_body = (u, ~sep, items: array(item), b: int): string => {
  let pres = Array.map(items, ~f=(it: item) => prefix(it.label));
  let vals = Array.map(items, ~f=_ => ellipsis);
  let whole = Array.map(items, ~f=_ => false);
  let width = () =>
    join_width(Array.to_list(Array.mapi(pres, ~f=(i, p) => p ++ vals[i])));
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
          if (cols(s) > 1
              && !(Option.is_some(it.label) && is_scrap(it.node, s))) {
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
  | Summary(path, Lazy.t(string))
  /* an opened wide leaf, pretty-printed with its suffix: path, segment,
     rows */
  | Pretty(path, Segment.t, int)
  /* the first lines of an opened leaf at path, in a preview */
  | Cut(path, list(string))
  /* hidden items of the sequence at path; clicking shows `next` items */
  | More(path, int, int);

type out =
  | Row(option(string), body, string)
  | Block(block)
  /* short items packed across rows */
  | Packed(list(list(packed)))
and block = {
  key: path,
  label: option(string),
  opener: string,
  kids: list(out),
  /* none where a preview ends before it */
  closer: option(string),
  suffix: string,
}
and packed =
  | Item(string)
  | PackedMore(path, int, int);

let rec rows = (o: out): int =>
  switch (o) {
  | Row(_, Pretty(_, _, r), _) => max(1, r)
  | Row(_, Cut(_, lines), _) => List.length(lines)
  | Row(_, Text(_) | Summary(_) | More(_), _) => 1
  | Block(b) =>
    List.fold_left(
      ~f=(acc, k) => acc + rows(k),
      ~init=Option.is_some(b.closer) ? 2 : 1,
      b.kids,
    )
  | Packed(rs) => List.length(rs)
  };

/* The first `n` rows, at least one, of an outline that has more. */
let rec first_rows = (u: ProjectorBase.utility, o: out, n: int): out =>
  switch (o) {
  | Row(label, Pretty(key, seg, _), suffix) =>
    /* in plain text, as a segment can't end inside a piece of code */
    let lines = List.take(String.split(u.seg_to_string(seg), ~on='\n'), n);
    Row(label, Cut(key, lines), suffix);
  | Block(b) =>
    let rec go = (kids, n) =>
      switch (kids) {
      | [kid, ...rest] when n > 0 =>
        let r = rows(kid);
        r <= n ? [kid, ...go(rest, n - r)] : [first_rows(u, kid, n)];
      | []
      | [_, ..._] => []
      };
    Block({
      ...b,
      kids: go(b.kids, n - 1),
      closer: None,
      suffix: "",
    });
  | Packed(rs) => Packed(List.take(rs, n))
  | Row(_, Text(_) | Summary(_) | More(_) | Cut(_), _) => o
  };

type drawn = {
  outline: out,
  left_out: int,
};

let whole = (outline: out): drawn => {
  outline,
  left_out: 0,
};

let preview = (u: ProjectorBase.utility, o: out, ~max_rows: int): drawn => {
  let total = rows(o);
  let shown = max(1, max_rows - 1);
  total <= max(2, max_rows)
    ? whole(o)
    : {
      outline: first_rows(u, o, shown),
      left_out: total - shown,
    };
};

let drawn_rows = ({ outline, left_out }: drawn): int =>
  rows(outline) + (left_out > 0 ? 1 : 0);

let depth = (key: path): int => List.length(key.up);

/* An opened leaf folds back, except the root: a root leaf prints as the
   drawer did before folds, always open. */
let can_fold_leaf = (key: path): bool => !List.is_empty(key.up);

/* The narrowest drawer: opened leaves pretty-print at least this wide, and
   the probe's width doesn't go below it. */
let min_width = 20;

type cfg = {
  width: int,
  is_open: (path, node) => bool,
  /* items a sequence shows */
  limit: (path, node) => int,
  /* items `…+N` adds when clicked */
  step: (path, node) => int,
  /* folded groups, and leaves that open as they do, in document order
     (reversed) */
  folded: ref(list((path, node))),
};

let pretty = (u: ProjectorBase.utility, n: node, width: int): pretty =>
  switch (n.pretty) {
  | Some(p) when p.width == width => p
  | _ =>
    let seg =
      u.exp_to_seg(~inline=false, n.exp) |> PrettySegment.prettify(~width);
    /* counted in the text, as Measured gives a string one row */
    let lines = String.split(u.seg_to_string(seg), ~on='\n');
    let p = {
      width,
      seg,
      rows: List.length(lines),
      widest:
        List.fold(lines, ~init=0, ~f=(widest, line) =>
          max(widest, cols(line))
        ),
    };
    n.pretty = Some(p);
    p;
  };

/* Whether the fit may open the leaf, as it does a group: it has line breaks
   of its own, and its lines fit. A leaf that is only too wide says enough in
   its summary. */
let opens_as_group = (u, n: node, avail: int): bool =>
  has_line_break(leaf_text(u, n))
  && avail >= min_width
  && pretty(u, n, avail).widest <= avail;

/* Whether an item can share a row this wide with others. */
let packs = (u, line_w: int, it: item): bool =>
  Option.is_none(it.label)
  && (
    switch (it.node.shape) {
    | Leaf => true
    | Group(_) => false
    }
  )
  && flat_width(u, it.node, line_w)
  + 1 <= line_w;

/* Whether the first `shown` items are packed: every one of them must fit in. */
let packable = (u, items: array(item), shown: int, line_w: int): bool =>
  shown >= 2
  && List.for_all(List.range(0, shown), ~f=i => packs(u, line_w, items[i]));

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

/* [seg] with the suffix, which is part of its last line, wherever that ends. */
let with_suffix = (seg: Segment.t, after: option(kind)): Segment.t => {
  let tile = (form, sort: Sort.t): Segment.t => [
    Tile({
      id: Id.mk(),
      form: Form.Compound(form),
      sort,
      shards: [0],
      children: [],
    }),
  ];
  switch (after) {
  | None => seg
  | Some(List | Tuple | Ctor(_)) => seg @ tile(Comma, Exp)
  | Some(Module) => seg @ tile(CellJoin, Mod)
  };
};

let rec emit =
        (
          u,
          cfg: cfg,
          n: node,
          ~indent: int,
          ~label: option(string),
          /* the group that this is in, unless it is the last there */
          ~before_next: option(kind),
        )
        : out => {
  let key = n.key;
  let pre = prefix(label);
  let suffix = Option.value_map(before_next, ~default="", ~f=separator);
  let avail = cfg.width - indent - cols(pre) - cols(suffix);
  if (fits(u, n, max(1, avail))) {
    Row(label, Text(lazy(flat_text(u, n))), suffix);
  } else {
    switch (n.shape) {
    | Leaf =>
      cfg.is_open(key, n)
        ? {
          let { seg, rows, _ } = pretty(u, n, max(min_width, avail));
          Row(label, Pretty(key, with_suffix(seg, before_next), rows), "");
        }
        : {
          if (opens_as_group(u, n, avail)) {
            cfg.folded := [(key, n), ...cfg.folded^];
          };
          Row(
            label,
            Summary(key, lazy(summary(u, n, max(1, avail)))),
            suffix,
          );
        }
    | Group(kind, items) =>
      if (!cfg.is_open(key, n)) {
        cfg.folded := [(key, n), ...cfg.folded^];
        Row(
          label,
          Summary(key, lazy(summary(u, n, max(1, avail)))),
          suffix,
        );
      } else {
        let (opener, closer) = delims(kind);
        let count = Array.length(items);
        let shown = max(1, min(count, cfg.limit(key, n)));
        let hidden = count - shown;
        let next = shown + cfg.step(key, n);
        /* the last item, not a count that stands for it alone */
        let next = next >= count - 1 ? count : next;
        let line_w = cfg.width - indent - 2;
        let kids =
          if (kind == List && packable(u, items, shown, line_w)) {
            [Packed(pack(u, items, ~shown, ~hidden, ~key, ~next, line_w))];
          } else {
            let more =
              hidden > 0 ? [Row(None, More(key, hidden, next), "")] : [];
            /* left to right: emit records folds in document order */
            List.rev(
              List.fold(List.range(0, shown), ~init=[], ~f=(acc, i) =>
                [
                  emit(
                    u,
                    cfg,
                    items[i].node,
                    ~indent=indent + 2,
                    ~label=items[i].label,
                    ~before_next=i == count - 1 ? None : Some(kind),
                  ),
                  ...acc,
                ]
              ),
            )
            @ more;
          };
        Block({
          key,
          label,
          opener,
          kids,
          closer: Some(closer),
          suffix,
        });
      }
    };
  };
};

/* ===== Fit ===== */

type base = {
  opened: PSet.t,
  limits: PMap.t(int),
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
  let o = emit(u, cfg, root, ~indent=0, ~label=None, ~before_next=None);
  (o, List.rev(folded^));
};

/* Goes level by level, left to right, opening each group (or string with line
   breaks) if all of it still fits and skipping one that does not to try the
   next. A group
   longer than the drawer can only open cut short, down to a count:
   - the root, when it doesn't fit whole: its first items say more than its
     one-line summary;
   - after that, long lists further in, on the rows still free. A record's
     fields differ, so one that doesn't fit stays folded: its summary names
     more of them than a cut would. */
let fit = (u, root: node, ~width: int, ~rows as h: int): base => {
  let top = root.key;
  let opened = ref(PSet.empty);
  let limits = ref(PMap.empty);
  /* A packed row holds at most width / 3 items ("1, "), and any other row one,
     so this many never fit: no layout below looks at more. */
  let most = h * max(1, width / 3);
  let go = () =>
    run(
      u,
      root,
      ~width,
      ~is_open=(k, _) => PSet.mem(k, opened^),
      ~limit=
        (k, _) => PMap.find_opt(k, limits^) |> Option.value(~default=most),
      ~step=(_, _) => 0,
    );
  let height = () => rows(fst(go()));
  let folded = ref([(top, root)]);
  let open_whole = (key: path): bool => {
    opened := PSet.add(key, opened^);
    let (o, f) = go();
    let whole = rows(o) <= h;
    if (whole) {
      folded := f;
    } else {
      opened := PSet.remove(key, opened^);
    };
    whole;
  };
  let open_cut = (key: path, items: array(item)): unit => {
    opened := PSet.add(key, opened^);
    let fits_at = n => {
      limits := PMap.add(key, n, limits^);
      height() <= h;
    };
    let longest =
      ProbeUtil.passing_boundary(
        fits_at,
        1,
        min(most, Array.length(items)),
      );
    if (fits_at(longest)) {
      folded := snd(go());
    } else {
      opened := PSet.remove(key, opened^);
      limits := PMap.remove(key, limits^);
    };
  };
  let rec open_from = (level: int): unit =>
    if (List.exists(folded^, ~f=((k, _)) => depth(k) >= level)) {
      List.filter(folded^, ~f=((k, _)) => depth(k) == level)
      |> List.iter(~f=((k, _)) => ignore(open_whole(k): bool));
      open_from(level + 1);
    };
  switch (root.shape) {
  | Leaf => opened := PSet.singleton(top)
  | Group(_, items) =>
    if (!open_whole(top)) {
      open_cut(top, items);
    };
    if (PSet.mem(top, opened^)) {
      open_from(1);
      List.stable_sort(folded^, ~compare=((k, _), (k', _)) =>
        Int.compare(depth(k), depth(k'))
      )
      |> List.iter(~f=((k, n: node)) =>
           switch (n.shape) {
           /* its delimiters and two rows of items: with fewer, it shows
              little more than its summary */
           | Group(List, items) when h - height() >= 3 => open_cut(k, items)
           | Group(List | Tuple | Ctor(_) | Module, _)
           | Leaf => ()
           }
         );
    };
  };
  {
    opened: opened^,
    limits: limits^,
  };
};

/* A sequence the user opens shows a chunk at a time: about six packed rows,
   if each of its items can be packed, as `emit` then does; else ten items,
   which take a row each at most. */
let chunk = (u, n: node, ~line_w: int): int =>
  switch (n.shape) {
  | Group(kind, items) =>
    let count = Array.length(items);
    /* the items from `i` on, the rows so far ending at column `col` */
    let rec packed = (i, ~row, ~col): int =>
      if (i >= count) {
        Int.max_value; /* all of them fit: nothing to count */
      } else if (!packs(u, line_w, items[i])) {
        10;
      } else {
        let w = flat_width(u, items[i].node, line_w) + 1;
        if (col == 0 || col + 1 + w <= line_w) {
          packed(i + 1, ~row, ~col=col == 0 ? w : col + 1 + w);
        } else if (row < 6) {
          packed(i + 1, ~row=row + 1, ~col=w);
        } else {
          max(
            1,
            i - 1 /* one back, for the `…+N` */
          );
        };
      };
    if (count <= 14) {
      Int.max_value;
    } else {
      switch (kind) {
      | List => packed(0, ~row=1, ~col=0)
      | Tuple
      | Ctor(_)
      | Module => 10
      };
    };
  | Leaf => Int.max_value
  };

/* ===== Entry point, with memos ===== */

type folds = {
  opened: list((path, bool)),
  shown: list((path, int)),
};

let no_folds = {
  opened: [],
  shown: [],
};

/* What is known about one value, as this utility prints it. */
type seen = {
  utility: ProjectorBase.utility,
  closed: Exp.t,
  fingerprint: int,
  root: node,
  mutable fits: list(((int, int), base)),
  mutable layouts: list(((int, int, folds), out)),
};

/* Every render asks for the layout of each sample in an open drawer, up to
   30 a probe, in the same order each time. So there must be room for them
   all: past the limit, each would push out the next one asked for. */
let max_values = 512;
/* A value has one size and set of folds at a time, but for a drag. */
let max_layouts = 8;

let values: ref(list((Exp.t, seen))) = ref([]);

/* Whether two closed values print the same, so that what is known about one
   holds for the other. All that the printer shows has to be equal, annotations
   too: a hole's own text is one. Ids, which a new run makes afresh, are left
   out. The rest that the printer doesn't show, such as types, comes out the
   same in each run. */
let prints_same: (Exp.t, Exp.t) => bool =
  Equality.equality({
    ...Equality.syntactic_settings,
    compare_annotations: true,
  }).
    exp;

/* A number that closed values which print the same (prints_same) share, and
   others hardly ever: it depends on every form, name, literal and length in
   the value. A probe's samples are often alike for most of their length (a
   loop's state, step after step), so comparing a new value in full with each
   one kept would cost more than laying it out.

   Patterns, types and what derivations quote are left out, which is safe:
   values that share a fingerprint are still compared in full.

   And whether the value may not be closed. */
let walk = (exp: Exp.t): (int, bool) => {
  let acc = ref(0);
  let captures = ref(false);
  let add = (n: int) => acc := (acc^ * 1_000_003 + n) land 0x3fffffff;
  let name = (s: string) => add(String.hash(s));
  let label = (l: Label.t) =>
    switch (l.term) {
    | Label(s)
    | Invalid(s) => name(s)
    | EmptyHole => add(10)
    | ExplicitNonlabel => add(13)
    | MultiHole(_) => add(14)
    };
  let rec go = (e: Exp.t): unit => {
    /* a form's number, then its parts */
    let form = (n: int, es: list(Exp.t)) => {
      add(n);
      List.iter(es, ~f=go);
    };
    /* as many parts as it has, so the number goes with them */
    let sequence = (n: int, es: list(Exp.t)) => {
      add(List.length(es));
      form(n, es);
    };
    let entries = (n: int, es: list(TupleEntry.t(Exp.t))) => {
      add(List.length(es));
      add(n);
      List.iter(
        es,
        ~f=
          fun
          | Unlabeled(v) => go(v)
          | Labeled(_, l, v) => {
              add(6);
              label(l);
              go(v);
            },
      );
    };
    switch (Exp.term_of(e)) {
    | Atom(Int(n) | Nat(n)) =>
      switch (Bigint.to_int(n)) {
      | Some(n) => add(n)
      | None => name(Bigint.to_string(n))
      }
    | Atom(SInt(n)) => add(n)
    | Atom(Float(x)) => add(Hashtbl.hash(x))
    | Atom(Bool(b)) => add(b ? 1 : 2)
    | Atom(String(s)) => name(s)
    | Constructor(s, _)
    | BuiltinFun(s)
    | LabelLit(s)
    | LivelitName(s)
    | Var(s)
    | Invalid(s) => name(s)
    | ListLit((es, _)) => sequence(3, es)
    | Tuple(es) => entries(4, es)
    | DeferredAp(f, es) =>
      go(f);
      entries(5, es);
    | Ap(Forward, f, arg) => form(7, [f, arg])
    | Ap(Reverse, f, arg) => form(8, [f, arg])
    | Fun(_, body, _, fn_name) =>
      Option.iter(fn_name, ~f=name);
      form(9, [body]);
    /* equality leaves out its name */
    | TypFun(_, body, _) => form(43, [body])
    | EmptyHole => add(10)
    | Undefined => add(11)
    | Deferral(_) => add(12)
    | MultiHole(_) =>
      captures := true;
      add(14);
    | DrvQuote(_) => add(15)
    | Module(items) =>
      add(List.length(items));
      add(16);
      switch (bindings(items)) {
      | Some(bindings) =>
        List.iter(
          bindings,
          ~f=((_, x, value)) => {
            name(x);
            go(value);
          },
        )
      | None => captures := true
      };
    | Cons(a, b, _) => form(17, [a, b])
    | ListConcat(a, b, _) => form(18, [a, b])
    | TupleExtension(a, b) => form(19, [a, b])
    | BinOp(op, a, b) =>
      add(Hashtbl.hash(op));
      form(20, [a, b]);
    | UnOp(op, a) =>
      add(Hashtbl.hash(op));
      form(21, [a]);
    | Dot(a, l) =>
      form(22, [a]);
      label(l);
    | Seq(a, b) => form(23, [a, b])
    | If(a, b, c) => form(24, [a, b, c])
    | Let(_, a, b) => form(25, [a, b])
    | Theorem(_, a, b) => form(26, [a, b])
    | ModuleExp(_, a, b) => form(27, [a, b])
    | Match(a, rules) => sequence(28, [a, ...List.map(rules, ~f=snd)])
    | HintedTest(a, b) => form(29, [a, b])
    | Test(a) => form(30, [a])
    | Forall(_, a) => form(31, [a])
    | FixF(_, a, env) =>
      captures := captures^ || Option.is_some(env);
      form(32, [a]);
    | TyAlias(_, _, a) => form(33, [a])
    | Use(_, a) => form(34, [a])
    | TypAp(a, _) => form(35, [a])
    | DynamicErrorHole(a, _) => form(37, [a])
    | Filter(_, a) => form(38, [a])
    | Closure(_, a) =>
      captures := true;
      form(39, [a]);
    | Parens(a) => form(40, [a])
    | Projector(_, a) => form(41, [a])
    | Asc(a, _) => form(42, [a])
    };
  };
  go(exp);
  (acc^, captures^);
};
let fingerprint = exp => fst(walk(exp));

/* A value with what its closures hold put in, which is how it prints
   (ExpToSegment), and its fingerprint. Another run makes the environments
   themselves afresh, with names in them that do not print. Most values have
   none, and are not copied. */
let close = (exp: Exp.t): (Exp.t, int) => {
  let (fingerprint, captures) = walk(exp);
  if (captures) {
    /* Only there, as the printer does: what is put in loses the notes of its
       patterns. */
    let closed =
      Exp.map_term(
        ~f_exp=
          (continue, e) =>
            switch (Exp.term_of(e)) {
            | Closure(_)
            | FixF(_, _, Some(_)) =>
              Substitution.in_exp(Environment.empty, e)
            | _ => continue(e)
            },
        exp,
      );
    (closed, fst(walk(closed)));
  } else {
    (exp, fingerprint);
  };
};
let closed = exp => fst(close(exp));

/* Whether a value has no part whose text can depend on the scope that it is
   printed in, by which the printer names types and keeps the binders of types
   apart. The forms that can have a type or a binder are all taken to. */
let rec reads_no_scope = (e: Exp.t): bool =>
  switch (Exp.term_of(e)) {
  | Invalid(_)
  | EmptyHole
  | Deferral(_)
  | Undefined
  | Atom(_)
  | LabelLit(_)
  | LivelitName(_)
  | Var(_)
  | BuiltinFun(_) => true
  | ListLit((es, _)) => List.for_all(es, ~f=reads_no_scope)
  | Tuple(es) => List.for_all(es, ~f=entry_reads_no_scope)
  | DeferredAp(f, es) =>
    reads_no_scope(f) && List.for_all(es, ~f=entry_reads_no_scope)
  | Parens(a)
  /* `build` strips it */
  | Asc(a, _)
  | UnOp(_, a)
  | Dot(a, _) => reads_no_scope(a)
  | Ap(_, a, b)
  | Cons(a, b, _)
  | ListConcat(a, b, _)
  | TupleExtension(a, b)
  | BinOp(_, a, b) => reads_no_scope(a) && reads_no_scope(b)
  | If(a, b, c) =>
    reads_no_scope(a) && reads_no_scope(b) && reads_no_scope(c)
  /* printed with its type where that isn't in scope */
  | Constructor(_)
  | MultiHole(_)
  | DynamicErrorHole(_)
  | DrvQuote(_)
  | Module(_)
  | ModuleExp(_)
  | Fun(_)
  | TypFun(_)
  | TypAp(_)
  | Let(_)
  | Theorem(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Filter(_)
  | Closure(_)
  | Projector(_)
  | Match(_) => false
  }
and entry_reads_no_scope = (entry: TupleEntry.t(Exp.t)): bool =>
  switch (entry) {
  | Unlabeled(v)
  | Labeled(_, _, v) => reads_no_scope(v)
  };

/* An edit re-runs the program and makes every value afresh, most of them
   the same as before: those keep what is known about them. Statics make the
   scope afresh, too, and with it the utility, so what is known about a value
   holds for another scope only if the value reads nothing there. */
let seen = (u: ProjectorBase.utility, exp: Exp.t): seen =>
  switch (
    List.find(values^, ~f=((e, s)) =>
      phys_equal(e, exp) && phys_equal(s.utility, u)
    )
  ) {
  | Some((_, s)) => s
  | None =>
    let (closed, fingerprint) = close(exp);
    let s =
      switch (
        List.find(values^, ~f=((_, s)) =>
          s.fingerprint == fingerprint
          && Bool.equal(
               s.utility.show_implicit_quantifiers,
               u.show_implicit_quantifiers,
             )
          && prints_same(s.closed, closed)
          && (phys_equal(s.utility, u) || reads_no_scope(closed))
        )
      ) {
      | Some((_, s)) => s
      | None => {
          utility: u,
          closed,
          fingerprint,
          root: build(u, closed),
          fits: [],
          layouts: [],
        }
      };
    values := [(exp, s), ...List.take(values^, max_values - 1)];
    s;
  };

let tree = (u, exp: Exp.t): node => seen(u, exp).root;

let base_for = (u, s: seen, ~width, ~rows): base =>
  switch (List.find(s.fits, ~f=((k, _)) => k == (width, rows))) {
  | Some((_, b)) => b
  | None =>
    let b = fit(u, s.root, ~width, ~rows);
    s.fits = [((width, rows), b), ...List.take(s.fits, max_layouts - 1)];
    b;
  };

let layout =
    (
      u: ProjectorBase.utility,
      exp: Exp.t,
      ~width: int,
      ~rows: int,
      ~folds: folds,
    )
    : out => {
  let s = seen(u, exp);
  switch (List.find(s.layouts, ~f=((k, _)) => k == (width, rows, folds))) {
  | Some((_, o)) => o
  | None =>
    let base = base_for(u, s, ~width, ~rows);
    let opened = PMap.of_seq(Stdlib.List.to_seq(folds.opened));
    let shown = PMap.of_seq(Stdlib.List.to_seq(folds.shown));
    let line_w = key => width - 2 * (depth(key) + 1);
    let is_open = (k, _) =>
      switch (PMap.find_opt(k, opened)) {
      | Some(b) => b
      | None => PSet.mem(k, base.opened)
      };
    let limit = (k, n) => {
      let fit_limit =
        switch (PMap.find_opt(k, base.limits)) {
        | Some(l) => l
        | None =>
          /* what the fit opened whole reopens whole */
          PMap.find_opt(k, opened) == Some(true)
          && !PSet.mem(k, base.opened)
            ? chunk(u, n, ~line_w=line_w(k)) : Int.max_value
        };
      /* samples share `shown`, so a count clicked in one only ever raises
         what another shows */
      switch (PMap.find_opt(k, shown)) {
      | Some(s) => max(s, fit_limit)
      | None => fit_limit
      };
    };
    let step = (k, n) =>
      switch (PMap.find_opt(k, base.limits)) {
      | Some(l) => l
      | None =>
        let c = chunk(u, n, ~line_w=line_w(k));
        c == Int.max_value ? 10 : c;
      };
    let (o, _) = run(u, s.root, ~width, ~is_open, ~limit, ~step);
    s.layouts = [
      ((width, rows, folds), o),
      ...List.take(s.layouts, max_layouts - 1),
    ];
    o;
  };
};

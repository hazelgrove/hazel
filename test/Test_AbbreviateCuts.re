open Haz3lcore;
open Language;
open Test_Abbreviate;

/* What a probe or a cell of a table shows of a value that does not fit, as
   properties of all values and widths. The properties come first, each a
   definition with its statement above it; then the values they are tried on, and
   last the laws, which only put the two together. Two more properties,
   [fits_and_says_its_width] and [reads_back], are in Test_Abbreviate, where other
   tests use them too. What a cut number must show is in its [number_tests]. */

/* ===== How a value and what is shown of it are compared ===== */

/* A value, and what is shown of it in [width] columns. */
type cut = {
  width: int,
  reported: int,
  shown: Exp.t,
  whole: Exp.t,
};
let cut = (width: int, value: Exp.t): cut => {
  let (shown, reported) = ProbeUtil.abbreviate(utility, width, value);
  {
    width,
    reported,
    shown,
    whole: Abbreviate.full_value(value),
  };
};

/* The text of a mark that is a whole item: `…` or `…+3`. */
let mark = (e: Exp.t): option(string) =>
  switch (e.term) {
  | Var(s) when String.is_prefix(s, ~prefix=ellipsis) => Some(s)
  | _ => None
  };

/* The parts of a cut value beside those of the value. [put] is the cut value
   with another term for that part. */
type part = {
  shown: Exp.t,
  whole: Exp.t,
  put: Exp.t => Exp.t,
};
let parts = (shown: Exp.t, whole: Exp.t): list(part) => {
  let with_ = (term): Exp.t => {
    ...shown,
    term,
  };
  /* A mark that stands for several items is no part. */
  let items = (xs, ys, one) =>
    List.take(ys, List.length(xs))
    |> List.concat_mapi(~f=(i, y) => {
         let tail =
           i == List.length(xs) - 1 && List.length(xs) < List.length(ys);
         let replaced = x => List.mapi(xs, ~f=(j, z) => i == j ? x : z);
         tail ? [] : one(List.nth_exn(xs, i), y, replaced);
       });
  switch (shown.term, whole.term) {
  | (ListLit((xs, ty)), ListLit((ys, _))) =>
    items(xs, ys, (x, y, replaced) =>
      [
        {
          shown: x,
          whole: y,
          put: e => with_(ListLit((replaced(e), ty))),
        },
      ]
    )
  | (Tuple(xs), Tuple(ys)) =>
    items(xs, ys, (x, y, replaced) =>
      switch (x, y) {
      | (Grammar.Unlabeled(x), Grammar.Unlabeled(y)) => [
          {
            shown: x,
            whole: y,
            put: e => with_(Tuple(replaced(Grammar.Unlabeled(e)))),
          },
        ]
      | (Labeled(eq, l, x), Labeled(_, _, y)) => [
          {
            shown: x,
            whole: y,
            put: e => with_(Tuple(replaced(Grammar.Labeled(eq, l, e)))),
          },
        ]
      | _ => []
      }
    )
  | (Ap(d, f, x), Ap(_, g, y)) => [
      {
        shown: f,
        whole: g,
        put: e => with_(Ap(d, e, x)),
      },
      {
        shown: x,
        whole: y,
        put: e => with_(Ap(d, f, e)),
      },
    ]
  | (Parens(x), Parens(y)) => [
      {
        shown: x,
        whole: y,
        put: e => with_(Parens(e)),
      },
    ]
  | (Cons(x, xs, ty), Cons(y, ys, _)) => [
      {
        shown: x,
        whole: y,
        put: e => with_(Cons(e, xs, ty)),
      },
      {
        shown: xs,
        whole: ys,
        put: e => with_(Cons(x, e, ty)),
      },
    ]
  | (ListConcat(xs, ys, ty), ListConcat(us, vs, _)) => [
      {
        shown: xs,
        whole: us,
        put: e => with_(ListConcat(e, ys, ty)),
      },
      {
        shown: ys,
        whole: vs,
        put: e => with_(ListConcat(xs, e, ty)),
      },
    ]
  /* Other value forms have no compound expression parts to compare. */
  | _ => []
  };
};

/* All that the printer writes to cut a value: the pieces of every try. */
let pieces_printed = (width: int, value: Exp.t): int => {
  let pieces = ref(0);
  let counting = {
    ...utility,
    exp_to_seg: (~inline, e) => {
      let seg = utility.exp_to_seg(~inline, e);
      pieces := pieces^ + List.length(Segment.ids(seg));
      seg;
    },
  };
  ignore(ProbeUtil.abbreviated_seg_of(counting, width, value));
  pieces^;
};

/* The displays with one mark more replaced: by the whole part that it stands
   for. A mark for several items stands for no single part. */
let rec one_more_part = (shown: Exp.t, whole: Exp.t): list(Exp.t) => {
  let for_one = s =>
    String.equal(s, ellipsis) || String.equal(s, ellipsis ++ "+1");
  parts(shown, whole)
  |> List.concat_map(~f=part =>
       (
         Option.exists(mark(part.shown), ~f=for_one)
           ? [part.whole] : one_more_part(part.shown, part.whole)
       )
       |> List.map(~f=part.put)
     );
};

/* Texts are compared without what a cut may change: blanks (but not those in a
   string or a label), the backticks of labels, the `+` before a sum type of one
   item (`+ …`), and how the size of a number is written (`1.2…e19`), which the
   number tests of Test_Abbreviate have. The number's digits do count. */
let comparable = (text: string): string => {
  /* `1.2…e19` is two tokens and `4e-20` four: `…e19` and `e` are no names
     there. */
  let is_exponent = token =>
    Str.string_match(Str.regexp({|^\(…\)?e[0-9]*$|}), token, 0);
  let is_label = String.is_prefix(~prefix="`");
  let is_spelled_out = token =>
    String.is_prefix(token, ~prefix="\"")
    || is_label(token)
    || Token.is_ctr(token)
    || Token.is_var(token)
    && !is_exponent(token);
  let replace = (pattern, by) =>
    Str.global_replace(Str.regexp(pattern), by);
  /* Before removing spaces, so the dot in `1 .x` cannot become a
     decimal point. A dot can also follow a digit in a name, as in `t1.x`. */
  EditingPrelude.tokens_at(text)
  |> List.map(~f=((_, token)) =>
       Token.is_float(token)
         ? String.filter(token, ~f=c => !Char.equal(c, '.')) : token
     )
  /* A string or a name can have the text of a size in it: `"1e3"`. */
  |> List.group(~break=(a, b) => is_spelled_out(a) || is_spelled_out(b))
  |> List.map(~f=tokens => {
       let text = String.concat(tokens);
       switch (tokens) {
       | [token] when is_spelled_out(token) =>
         is_label(token)
           ? String.filter(token, ~f=c => !Char.equal(c, '`')) : token
       | _ =>
         text
         |> String.filter(~f=c => !Char.equal(c, ' '))
         |> replace({|\([0-9]+\)\(…\)?e-[0-9]+|}, "…\\1…")
         |> replace({|\([0-9]\)\(…\)?e[0-9]+|}, "\\1…")
       };
     })
  |> String.concat
  |> replace({|\(^\|[(,=>:;{[]\)\+…|}, "\\1…");
};

/* The first [n] characters, and the mark. Whole if they are all of them. */
let string_cut_to = (n: int, text: string): string => {
  let characters = Util.Unicode.to_list(text);
  n >= List.length(characters)
    ? "\"" ++ text ++ "\""
    : "\"" ++ String.concat(List.take(characters, n)) ++ ellipsis ++ "\"";
};

/* ===== The properties ===== */

/* Put the right text for each mark and you have the text of the whole value. */
let is_a_cut_of = (~shown: string, whole: string): bool => {
  let (shown, whole) = (comparable(shown), comparable(whole));
  let rec in_order = (~from, parts) =>
    switch (parts) {
    | [] => false
    | [last] =>
      from
      + String.length(last) <= String.length(whole)
      && String.is_suffix(whole, ~suffix=last)
    | [part, ...parts] =>
      switch (String.substr_index(whole, ~pos=from, ~pattern=part)) {
      | Some(at) => in_order(~from=at + String.length(part), parts)
      | None => false
      }
    };
  switch (Str.split_delim(Str.regexp({|…\(\+[0-9]+\)?|}), shown)) {
  | []
  | [_] => String.equal(shown, whole)
  | [first, ...rest] =>
    String.is_prefix(whole, ~prefix=first)
    && in_order(~from=String.length(first), rest)
  };
};

/* `…+3` stands for three items, at every depth; with no mark none is missing. */
let rec counts_are_right = (shown: Exp.t, whole: Exp.t): bool => {
  let here = (n, last, all) =>
    switch (Option.bind(last, ~f=mark)) {
    | Some(s) when String.equal(s, ellipsis) => true
    | Some(s) => String.equal(s, sprintf("%s+%d", ellipsis, all - n + 1))
    | None => n == all
    };
  (
    switch (shown.term, whole.term) {
    | (ListLit((xs, _)), ListLit((ys, _))) =>
      here(List.length(xs), List.last(xs), List.length(ys))
    | (Parens(x), Parens({ term: Tuple(ys), _ }))
    | (Ap(Forward, _, x), Ap(Forward, _, { term: Tuple(ys), _ }))
        when Option.is_some(mark(x)) =>
      here(1, Some(x), List.length(ys))
    | (Tuple(xs), Tuple(ys)) =>
      here(
        List.length(xs),
        Option.map(List.last(xs), ~f=TupleEntry.value),
        List.length(ys),
      )
    | _ => true
    }
  )
  && List.for_all(parts(shown, whole), ~f=p =>
       counts_are_right(p.shown, p.whole)
     );
};

/* No single part that is left out would fit whole in the place of its mark. */
let leaves_out_only_what_does_not_fit =
    ({ width, shown, whole, _ }: cut): bool =>
  !
    List.exists(one_more_part(shown, whole), ~f=e =>
      display_width(probe_render(e)) <= width
    );

/* Compare the items inside the same delimiters, including call arguments. */
let rec items = (x: Exp.t) =>
  switch (x.term) {
  | ListLit((xs, _)) => xs
  | Tuple(xs) => List.map(xs, ~f=TupleEntry.value)
  | Parens(e)
  | Ap(Forward, _, e) => items(e)
  | _ => []
  };

/* Show at least as many whole items as dev, unless the first string
   shows more. In the reference displays only that string is cut. */
let keeps_whole_items = (value, width, dev) => {
  let shown = cut(width, value).shown;
  let original = items(value);
  let whole = xs =>
    List.count(
      List.zip_exn(List.take(original, List.length(xs)), xs), ~f=((x, y)) =>
      Exp.fast_equal(x, y)
    );
  let first = (xs: list(Exp.t)) =>
    switch (xs) {
    | [{ term: Atom(String(text)), _ }, ..._] =>
      String.length(String.chop_suffix_if_exists(text, ~suffix=ellipsis))
    | _ => 0
    };
  let (now, before) = (items(shown), items(dev));
  whole(now) >= whole(before)
  || first(now) > first(before)
  || QCheck.Test.fail_reportf(
       "dev %s, now %s",
       probe_render(dev),
       probe_render(shown),
     );
};

/* If the first [n] items of a list fit, with the count of the others, they are
   shown whole. */
let shows_whole_items_first = (items: list(Exp.t), n: int): bool => {
  let first = List.take(items, n);
  let left = List.length(items) - n;
  let example = values(left == 0 ? first : first @ [count_mark(left)]);
  switch (
    cut(display_width(probe_render(example)), values(items)).shown.term
  ) {
  | ListLit((shown, _)) =>
    List.equal(Exp.fast_equal, first, List.take(shown, n))
  | _ => false
  };
};

/* Room for a quoted prefix and a bare tail mark shows the first string. */
let shows_first_string = ((text, n)) => {
  let sample = values([E.string(ellipsis), E.var(ellipsis)]);
  let items = List.init(n, ~f=_ => E.string(text));
  let shown =
    displayed(display_width(probe_render(sample)), values(items));
  String.is_prefix(shown, ~prefix={|["|})
  || QCheck.Test.fail_reportf("first string %S missing in %s", text, shown);
};

/* Room for one cut field, `[(a=…, …+2), …+3]` or with bare marks
   `[(a=…, …), …]`, shows the first record of a list by a field. */
let shows_a_field_of_the_first_record = (records: list(Exp.t)): bool =>
  switch (records) {
  | [{ term: Tuple(fields), _ }, ...others] =>
    let left_out = List.length(fields) - 1;
    let example = mark => {
      let field = E.labeled("a", E.var(ellipsis));
      let rest = left_out == 0 ? [] : [Grammar.Unlabeled(mark(left_out))];
      values([
        E.tuple_entries([field, ...rest]),
        mark(List.length(others)),
      ]);
    };
    List.for_all([count_mark, (_ => E.var(ellipsis))], ~f=mark =>
      String.contains(
        displayed(
          display_width(probe_render(example(mark))),
          values(records),
        ),
        '=',
      )
    );
  | _ => false
  };

/* A string shows as many of its characters as fit with the mark, and a bare mark
   where the quotes do not. */
let shows_all_characters_that_fit = (width: int, text: string): bool => {
  let longest =
    List.range(~stop=`inclusive, 0, List.length(Util.Unicode.to_list(text)))
    |> List.map(~f=string_cut_to(_, text))
    |> List.filter(~f=shown => display_width(shown) <= width)
    |> List.last
    |> Option.value(~default=ellipsis);
  String.equal(displayed(width, E.string(text)), longest);
};

/* Two fields that ask for the same room get the same, and an odd column goes to
   the left one. */
let shares_room_equally = (~label: int, ~kept: int): bool => {
  let record = (x, y) =>
    E.tuple_entries([
      E.labeled(String.make(label, 'a'), E.string(x)),
      E.labeled(String.make(label, 'b'), E.string(y)),
    ]);
  let expected =
    probe_render(
      record(
        String.make(kept + 1, 'x') ++ ellipsis,
        String.make(kept, 'y') ++ ellipsis,
      ),
    );
  let original =
    record(String.make(kept + 5, 'x'), String.make(kept + 5, 'y'));
  String.equal(expected, displayed(display_width(expected), original));
};

/* To cut a short list takes at most 100 pieces more than three times what the same
   items take four times over. */
let costs_no_more_than_a_longer_list = (width: int, items: list(Exp.t)): bool => {
  let cost = items => pieces_printed(width, values(items));
  cost(items) <= 3 * cost(List.concat(List.init(4, ~f=_ => items))) + 100;
};

/* The columns taken grow with the columns given, but for two widths of forty: a
   field that finds room can take that of a later one. */
let seldom_shows_less_in_more_columns = (value: Exp.t): bool => {
  let taken =
    List.map(List.range(1, 41), ~f=width => cut(width, value).reported);
  let (narrower, wider) = (List.drop_last_exn(taken), List.tl_exn(taken));
  List.count(List.zip_exn(narrower, wider), ~f=((n, w)) => w < n) <= 2;
};

/* A step wider shows more, until all is shown. */
let steps_wider = (budget: int, value: Exp.t): bool => {
  let taken = budget => cut(budget, value).reported;
  let next = ProbeUtil.wider_budget(utility, ~budget, value);
  taken(next) > taken(budget)
  || String.equal(
       displayed(budget, value),
       probe_render(Abbreviate.full_value(value)),
     );
};

/* Dragging a probe to [width] finds the last budget that fits it: with one more
   it is too wide, or all is shown. */
let resizes_to = (width: int, value: Exp.t): bool => {
  let taken = budget => cut(budget, value).reported;
  let budget = ProbeUtil.budget_for_width(utility, ~width, value);
  taken(budget) <= width
  && (
    display_width(probe_render(value)) <= width || taken(budget + 1) > width
  );
};

/* A wrapper that is not shown, such as a closure or an inserted type argument,
   changes nothing in the text at any width up to 24. */
let hides_the_wrapper = (~wrapped: Exp.t, plain: Exp.t): bool => {
  let hidden = ProjectorInfo.utility_hidden;
  let show = (width, e) =>
    fst(ProbeUtil.abbreviated_seg_of(hidden, width, e))
    |> hidden.seg_to_string;
  List.for_all(List.range(1, 25), ~f=width =>
    String.equal(show(width, wrapped), show(width, plain))
  );
};

/* The type of a list's items, which is not printed, is left out. (No text can
   show it.) */
let drops_the_type_of_items = (value: Exp.t): bool =>
  switch (value.term, cut(12, value).shown.term) {
  | (ListLit(_), ListLit((_, t)))
  | (Cons(_), Cons(_, _, t))
  | (ListConcat(_), ListConcat(_, _, t)) => Typ.is_unknown(t)
  | _ => false
  };

/* The short way that the printer takes for plain data gives the text and the
   sorts that the full printer gives. */
let prints_inline_as_in_full = (value: Exp.t): bool => {
  let inline = utility.exp_to_seg(~inline=true, value);
  let block = utility.exp_to_seg(~inline=false, value);
  String.equal(seg_to_str(inline), seg_to_str(block))
  && Poly.equal(token_sorts(inline), token_sorts(block));
};

/* Use the editor's rule for split tiles and folds, including hidden pieces. */
let distinct_ids = seg => {
  let distinct = ref(true);
  Test_EditSequence.iter_duplicate_ids(seg, ~f=(_, _) => distinct := false);
  distinct^;
};

/* Printing leaves distinct pieces alone and separates repeated ones. */
let separates_repeated_pieces =
    (~print=ExpToSegment.uniquify_repeated_pieces, seg: Segment.t): bool => {
  let printed = print(seg);
  distinct_ids(printed)
  && List.length(printed) == List.length(seg)
  && List.for_alli(List.zip_exn(seg, printed), ~f=(i, (piece, shown)) =>
       Poly.equal(piece, shown)
       || List.exists(List.take(seg, i), ~f=prior =>
            !distinct_ids([prior, piece])
          )
     );
};

/* ===== The values ===== */

/* A long string followed by items no wider than a count. Vary the
   surrounding punctuation as well as the values. */
let gen_uneven_sequence = {
  open QCheck.Gen;
  let small =
    oneof([
      map(E.int, int_range(0, 999)),
      map(E.string, oneof_list(["", "a"])),
      map(x => E.constructor(x, None), oneof_list(["A", "Ok", "Red"])),
      return(E.tuple([])),
      return(values([])),
    ]);
  map3(
    ((wrap, extra), n, rest) => {
      let make = s => wrap([E.string(s), ...rest]);
      /* Reference displays from dev (1914ec3d7c). For each further
         three-column slot add five columns. Written parens and calls
         were charged another two columns for the inner tuple. */
      let kept = n mod 9;
      let width = 5 + kept + 5 * List.length(rest) + extra;
      (
        make(String.make(n, 'x')),
        width,
        make(String.make(kept, 'x') ++ ellipsis),
      );
    },
    oneof_list([
      (values, 0),
      (xs => E.tuple(xs), 0),
      (xs => E.parens(E.tuple(xs)), 2),
      (xs => some(E.tuple(xs)), 6),
    ]),
    int_range(10, 35),
    list_size(int_range(1, 3), small),
  );
};
let gen_any_value =
  QCheck.Gen.oneof([
    gen_value,
    display_values(display_atom),
    QCheck.Gen.map(((v, _, _)) => v, gen_uneven_sequence),
  ]);

/* Lists whose second item is much longer than the others, too. */
let gen_uneven_items = {
  open QCheck.Gen;
  let list = item => list_size(int_range(2, 30), item);
  oneof([
    gen_items(display_atom),
    list(display_record),
    list(display_atom),
    map2(
      (n, long) =>
        [
          E.string("a"),
          E.string(String.make(long, 'b')),
          ...List.init(n, ~f=_ => E.string("c")),
        ],
      int_range(2, 28),
      int_range(10, 40),
    ),
  ]);
};

/* The three operations that hold a type of items. */
let gen_list_operation = {
  open QCheck.Gen;
  let ty = Typ.fresh(Atom(String));
  let list =
    map(
      xs => E.list_lit(~ty, xs),
      list_size(int_range(2, 6), display_atom),
    );
  oneof([
    list,
    map2(E.cons(~ty), display_atom, list),
    map2(E.list_concat(~ty), list, list),
  ]);
};

/* Quotes, breaks, wide letters, letters of several code points, blanks, and
   the mark itself. */
let gen_text =
  QCheck.Gen.(
    map(
      String.concat,
      list_size(
        int_range(0, 12),
        oneof_list([
          "a",
          "b",
          " ",
          "\"",
          "\n",
          "\\",
          "…",
          "界",
          "é",
          "e\204\129",
          "👨‍👩‍👧‍👦",
          "🇫🇷",
        ]),
      ),
    )
  );

/* Mix split cases with repeated copies of a hole and a folded function. */
let gen_pieces = {
  let ids = List.init(3, ~f=_ => Util.Id.mk());
  let whole =
    lazy(
      exp_to_seg(parse("case 1 end"))
      |> List.find_map_exn(
           ~f=
             fun
             | Piece.Tile(t) => Some(t)
             | Grout(_)
             | Secondary(_)
             | Projector(_) => None,
         )
    );
  let tile = (id, shards): Piece.t => {
    let whole = Lazy.force(whole);
    Tile({
      ...whole,
      id: List.nth_exn(ids, id),
      shards,
      children: List.length(shards) == 2 ? [[]] : [],
    });
  };
  let fold = lazy(List.hd_exn(exp_to_seg(parse("fun x -> ?"))));
  let hole = Piece.Grout(Grout.mk(Convex));
  let piece =
    QCheck.Gen.(
      oneof_weighted([
        (
          6,
          map2(tile, int_range(0, 2), oneof_list([[0], [1], [0, 1]])),
        ),
        (2, map(_ => Lazy.force(fold), return())),
        (1, return(hole)),
      ])
    );
  QCheck.Gen.(list_size(int_range(0, 8), piece));
};

/* ===== The laws ===== */

/* How often a law met what it is about, for the full run to say. The other cases
   are shown whole. */
type seen = {
  cut: QuickAndSlow.aim,
  bare: QuickAndSlow.aim,
};
let seen = (~minimum) => {
  cut: QuickAndSlow.aim(~minimum, "cut, with something left"),
  bare: QuickAndSlow.aim("a mark alone"),
};
let look = ({ cut, bare }: seen, ~shown, whole) =>
  if (String.equal(shown, ellipsis)) {
    QuickAndSlow.reach(bare);
  } else if (!String.equal(shown, whole)) {
    QuickAndSlow.reach(cut);
  };

let value_law = (~quick, ~count, name, property) => {
  let seen = seen(~minimum=count / 3);
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims=[seen.cut, seen.bare],
    name,
    QCheck.make(
      ~print=((v, width)) => sprintf("%s at %d", probe_render(v), width),
      QCheck.Gen.(pair(gen_any_value, int_range(1, 60))),
    ),
    ((value, width)) => {
      let c = cut(width, value);
      let (shown, whole) = (probe_render(c.shown), probe_render(c.whole));
      look(seen, ~shown, whole);
      property(c)
      || QCheck.Test.fail_reportf("%s is shown as %s", whole, shown);
    },
  );
};

/* Values, patterns and types, at a width where not all fits. */
let term_law = (~quick, ~atom=display_atom, name, property) => {
  let seen = seen(~minimum=150);
  QuickAndSlow.law(
    ~quick,
    ~count=500,
    ~aims=[seen.cut, seen.bare],
    name,
    QCheck.(
      pair(samples(atom), int_range(1, 32))
      |> set_print(((x, width)) => sprintf("%s at %d", show(x), width))
    ),
    ((term, width)) => {
      let whole = show(term);
      let width = max(1, min(width, display_width(whole) - 1));
      let (kept, reported) = shorten(width, term);
      let shown = show(kept);
      look(seen, ~shown, whole);
      property(~term, ~width, ~reported, ~kept)
      || QCheck.Test.fail_reportf("%s is shown as %s", whole, shown);
    },
  );
};

let items_law = (~quick, ~count, name, gen, property) =>
  QuickAndSlow.law(
    ~quick,
    ~count,
    name,
    QCheck.make(
      ~print=((xs, n)) => sprintf("%s, %d", render_exp(values(xs)), n),
      gen,
    ),
    ((items, n)) =>
    property(items, n)
  );

let single_law = (~quick, ~count, name, gen, property) =>
  QuickAndSlow.law(
    ~quick,
    ~count,
    name,
    QCheck.make(~print=probe_render, gen),
    property,
  );

let laws =
  value_law(
    ~quick=20,
    ~count=4000,
    "a value fits its width, and says how wide it is",
    ({ width, reported, shown, _ }) =>
    fits_and_says_its_width(~available=width, ~reported, probe_render(shown))
  )
  @ term_law(
      ~quick=8,
      "a term fits its width, and says how wide it is",
      (~term as _, ~width, ~reported, ~kept) =>
      fits_and_says_its_width(~available=width, ~reported, show(kept))
    )
  @ term_law(
      ~quick=8,
      "a term is whole at its own width",
      (~term, ~width as _, ~reported as _, ~kept as _) =>
      String.equal(
        show(term),
        show(fst(shorten(display_width(show(term)), term))),
      )
    )
  @ value_law(
      ~quick=20,
      ~count=2000,
      "what is shown is the value with marks for parts",
      ({ shown, whole, _ }) =>
      is_a_cut_of(~shown=probe_render(shown), probe_render(whole))
    )
  @ term_law(
      ~quick=8,
      "what is shown is the term with marks for parts",
      (~term, ~width as _, ~reported as _, ~kept) =>
      is_a_cut_of(~shown=show(kept), show(term))
    )
  @ term_law(
      ~quick=6,
      ~atom=source_atom,
      "what is shown reads back, with holes for marks",
      (~term as _, ~width as _, ~reported as _, ~kept) =>
      reads_back(kept)
    )
  @ value_law(
      ~quick=20,
      ~count=2000,
      "a count is the number of items left out",
      ({ shown, whole, _ }) =>
      counts_are_right(shown, whole)
    )
  @ value_law(
      ~quick=10,
      ~count=1000,
      "no part is left out that fits whole",
      leaves_out_only_what_does_not_fit,
    )
  @ QuickAndSlow.law(
      ~quick=15,
      ~count=500,
      "no fewer whole items than dev unless an earlier item shows more",
      QCheck.make(
        ~print=((v, w, _)) => sprintf("%s at %d", probe_render(v), w),
        gen_uneven_sequence,
      ),
      ((v, w, dev)) =>
      keeps_whole_items(v, w, dev)
    )
  @ items_law(
      ~quick=10,
      ~count=500,
      "a list shows whole items first, as many as fit",
      QCheck.Gen.(
        gen_uneven_items
        >>= (xs => map(n => (xs, n), int_range(1, List.length(xs))))
      ),
      shows_whole_items_first,
    )
  @ QuickAndSlow.law(
      ~quick=5,
      ~count=100,
      "a list with room for a quoted prefix shows its first string",
      QCheck.make(QCheck.Gen.(pair(gen_text, int_range(2, 30)))),
      shows_first_string,
    )
  @ single_law(
      ~quick=5,
      ~count=100,
      "a list with room for one field shows it",
      QCheck.Gen.(map(values, list_size(int_range(2, 30), display_record))),
      records =>
      switch (records.term) {
      | ListLit((xs, _)) => shows_a_field_of_the_first_record(xs)
      | _ => false
      }
    )
  @ QuickAndSlow.law(
      ~quick=200,
      ~count=2000,
      "a string shows as many characters as fit",
      QCheck.(
        make(
          ~print=((s, width)) => sprintf("%S at %d", s, width),
          Gen.(pair(gen_text, int_range(1, 24))),
        )
      ),
      ((text, width)) =>
      shows_all_characters_that_fit(width, text)
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=64,
      "equal fields share the room, left first",
      QCheck.(pair(int_range(1, 10), int_range(1, 16))),
      ((label, kept)) =>
      shares_room_equally(~label, ~kept)
    )
  @ single_law(
      ~quick=2,
      ~count=200,
      "more columns seldom show less",
      gen_any_value,
      seldom_shows_less_in_more_columns,
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=300,
      "a step wider shows more",
      QCheck.make(
        ~print=((v, width)) => sprintf("%s at %d", probe_render(v), width),
        QCheck.Gen.(
          pair(
            oneof([
              map(
                ((wrapped, _)) => values([wrapped, wrapped]),
                runtime_values,
              ),
              display_values(display_atom),
            ]),
            int_range(1, 40),
          )
        ),
      ),
      ((value, budget)) =>
      steps_wider(budget, value)
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=500,
      "a drag ends at the last budget that fits",
      QCheck.make(
        ~print=((v, width)) => sprintf("%s at %d", probe_render(v), width),
        QCheck.Gen.(pair(display_values(display_atom), int_range(1, 32))),
      ),
      ((value, width)) =>
      resizes_to(width, value)
    )
  @ items_law(
      ~quick=20,
      ~count=500,
      "a short list costs no more than a longer one",
      QCheck.Gen.(pair(gen_items(display_atom), int_range(8, 60))),
      (items, width) =>
      costs_no_more_than_a_longer_list(width, items)
    )
  @ QuickAndSlow.law(
      ~quick=10,
      ~count=300,
      "a hidden wrapper leaves the same text",
      QCheck.make(
        ~print=((x, _)) => QCheck_Util.show_core_exp(x),
        hidden_values,
      ),
      ((wrapped, plain)) =>
      hides_the_wrapper(~wrapped, plain)
    )
  @ single_law(
      ~quick=6,
      ~count=80,
      "the type of a list's items is left out",
      gen_list_operation,
      drops_the_type_of_items,
    )
  @ QuickAndSlow.law(
      ~quick=8,
      ~count=300,
      "plain data is printed as by the full printer",
      QCheck.make(
        ~print=((x, width)) => sprintf("%s at %d", probe_render(x), width),
        QCheck.Gen.(
          pair(
            oneof_weighted([
              (6, display_values(display_atom)),
              (3, gen_value),
              (1, return(E.constructor("+", None))),
            ]),
            int_range(1, 40),
          )
        ),
      ),
      ((value, width)) =>
      prints_inline_as_in_full(Abbreviate.full_value(value))
      && prints_inline_as_in_full(cut(width, value).shown)
    )
  @ QuickAndSlow.law(
      ~quick=100,
      ~count=1000,
      "printed pieces have distinct ids, including inside folds",
      QCheck.make(~print=Segment.show, gen_pieces),
      seg =>
      separates_repeated_pieces(seg)
    );

/* ===== Examples ===== */

/* The laws take the text of these from Abbreviate itself. */
let names_test =
  Alcotest.test_case("a function and an error show their names", `Quick, () =>
    List.iter(
      [
        (identity(Some("f")), "<f>"),
        (identity(None), "<function>"),
        (E.builtin_fun("string_of_int"), "<string_of_int>"),
        (E.dynamic_error_hole(E.int(1), DivideByZero), "<DivideByZero>"),
      ],
      ~f=((value, text)) =>
      Alcotest.check(Alcotest.string, text, text, displayed(40, value))
    )
  );

let room_test =
  Alcotest.test_case(
    "a cut leaves room for the next item, or a count",
    `Quick,
    () => {
      let record =
        E.tuple_entries([
          E.labeled("a", E.string("Alexandria")),
          E.labeled("b", E.int(2000)),
        ]);
      let a = E.constructor("A", None);
      List.iter(
        [
          (15, values([record, a]), {|[(a="…", …), A]|}),
          (
            13,
            values([E.string("Alexandria"), E.empty_hole()]),
            {|["Ale…", ?]|},
          ),
          (
            12,
            values([E.string("Alexandria"), E.string("")]),
            {|["Al…", ""]|},
          ),
          (16, parse({|("hello world", 42)|}), {|("hello w…", 42)|}),
          (7, parse({|(id=1, name="Alexandria the Great")|}), "(…+2)"),
          (7, record, ellipsis),
          (16, parse({|("hello world", (1))|}), {|("hello …", (1))|}),
          (20, parse({|Some("hello world", 42)|}), {|Some("hello w…", 42)|}),
          (11, parse("Node(111111111, 222222222, 333333333)"), "Node(…+3)"),
          (20, parse("(a=[1, 2, 3, 4], b=1)"), "(a=[1, 2, …+2], b=1)"),
        ],
        ~f=((width, value, text)) =>
        Alcotest.check(Alcotest.string, text, text, displayed(width, value))
      );
    },
  );

let projection_test =
  Alcotest.test_case(
    "a cut needs a mark to lose a dot, or another character", `Quick, () =>
    List.iter(
      [
        ("tabc", "t.abc"),
        ("t1abc", "t1.abc"),
        ("t.abcd", "t.abc.d"),
        ("1abc", "1 .abc"),
        ("1.23abc", "1.23.abc"),
        ("a + b", "a +. b"),
        ({|"123"|}, {|"1.23"|}),
        ({|"1e4"|}, {|"1e3"|}),
        ({|"thequick…"|}, {|"the quick brown fox"|}),
        ({|"the quic k…"|}, {|"the quick brown fox"|}),
        ("(`ab…`=1)", "(`a bc`=1)"),
        ("x1e4", "x1e3"),
        ("C1e4", "C1e3"),
      ],
      ~f=((shown, whole)) =>
      Alcotest.check(Alcotest.bool, whole, false, is_a_cut_of(~shown, whole))
    )
  );

/* What the laws on counts and on ids must not let pass. */
let counts_test =
  Alcotest.(
    test_case(
      "a wrong count after :: or @ is caught",
      `Quick,
      () => {
        let ty = Typ.unsettled;
        let numbers = xs => values(List.map(xs, ~f=E.int));
        let whole = numbers([1, 42, 400]);
        let cut = n => values([E.int(1), count_mark(n)]);
        List.iter(
          [
            (
              E.cons(~ty, E.int(1), cut(2)),
              E.cons(~ty, E.int(1), whole),
              true,
            ),
            (
              E.cons(~ty, E.int(1), cut(1)),
              E.cons(~ty, E.int(1), whole),
              false,
            ),
            (
              E.list_concat(~ty, numbers([1]), cut(1)),
              E.list_concat(~ty, numbers([1]), whole),
              false,
            ),
          ],
          ~f=((shown, whole, expected)) =>
          check(
            bool,
            probe_render(shown),
            expected,
            counts_are_right(shown, whole),
          )
        );
      },
    )
  );
let ids_test =
  Alcotest.(
    test_case(
      "a new id beside a repeated piece is caught",
      `Quick,
      () => {
        let piece = () => List.hd_exn(exp_to_seg(parse("1")));
        let (a, b) = (piece(), piece());
        let accepts = printed =>
          separates_repeated_pieces(~print=_ => printed, [a, a, b]);
        check(bool, "one new id", true, accepts([a, piece(), b]));
        check(bool, "two new ids", false, accepts([a, piece(), piece()]));
      },
    )
  );

let tests = (
  "AbbreviateCuts",
  laws @ [names_test, room_test, projection_test, counts_test, ids_test],
);

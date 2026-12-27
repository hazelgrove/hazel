open Haz3lcore;
open Language;
open Test_Abbreviate;

/* What a cut value in a probe or a table has to do with the value itself. The
   laws of Test_Abbreviate ask how wide it is, and that its text reads back as
   its own term. These hold it against the value, and count the work. */

/* ===== The properties ===== */

/* Put the right text for each `…` and you have the text of the whole value.
   Left out: blanks, the backticks of labels, the `+` that a sum type of one
   item starts with (`+ …`), and numbers written by their size (`1.2…e19`),
   which "a cut number shows its sign, its size and its first digits" has. */
let is_a_cut_of = (~shown: string, whole: string): bool => {
  let without = chars => String.filter(_, ~f=c => !String.mem(chars, c));
  let by_size = Str.regexp({|-?[0-9]\(\.[0-9]*\)?\(…\)?e-?[0-9]+|});
  let shown =
    without(" `", shown)
    |> Str.global_replace(by_size, ellipsis)
    |> String.substr_replace_all(~pattern="+" ++ ellipsis, ~with_=ellipsis);
  let whole = without(" `", whole);
  let parts = Str.split_delim(Str.regexp({|…\(\+[0-9]+\)?|}), shown);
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
  switch (parts) {
  | []
  | [_] => String.equal(shown, whole)
  | [first, ...rest] =>
    String.is_prefix(whole, ~prefix=first)
    && in_order(~from=String.length(first), rest)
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
  | _ => []
  };
};

/* The displays with one `…` more filled: with the whole part it stands for. */
let rec one_more_part = (shown: Exp.t, whole: Exp.t): list(Exp.t) =>
  parts(shown, whole)
  |> List.concat_map(~f=part =>
       (
         Option.exists(mark(part.shown), ~f=String.equal(ellipsis))
           ? [part.whole] : one_more_part(part.shown, part.whole)
       )
       |> List.map(~f=part.put)
     );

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

/* ===== The values ===== */

let some = x => E.ap(Forward, E.constructor("Some", None), x);
/* Each of these forms for all the items of a list: an option, a constructor, a
   list, a pair, a record, or something plain. */
let gen_items = {
  open QCheck.Gen;
  let option =
    oneof([map(some, display_atom), return(E.constructor("None", None))]);
  let constructor =
    map(s => E.constructor(s, None), oneof_list(["Red", "Green", "Blue"]));
  let list = map(values, list_size(int_range(0, 4), display_atom));
  let pair = map2((x, y) => E.tuple([x, y]), display_atom, display_atom);
  oneof_list([option, constructor, list, pair, display_record, display_atom])
  >>= (item => list_size(int_range(2, 12), item));
};
let gen_any_value =
  QCheck.Gen.oneof([
    gen_value,
    display_values(display_atom),
    QCheck.Gen.map(values, gen_items),
  ]);

let cut_law = (~quick, ~count, name, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count,
    name,
    QCheck.make(
      ~print=((v, width)) => sprintf("%s at %d", probe_render(v), width),
      QCheck.Gen.(pair(gen_any_value, int_range(1, 60))),
    ),
    ((value, width)) => {
      let shown = fst(ProbeUtil.abbreviate(utility, width, value));
      let whole = Abbreviate.full_value(value);
      holds(~width, ~shown, ~whole)
      || QCheck.Test.fail_reportf(
           "%s is shown as %s",
           probe_render(whole),
           probe_render(shown),
         );
    },
  );

/* ===== Strings, names and repeated pieces ===== */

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

/* The first [n] characters, and the mark. Whole if they are all of them. */
let string_cut_to = (n: int, text: string): string => {
  let characters = Util.Unicode.to_list(text);
  n >= List.length(characters)
    ? "\"" ++ text ++ "\""
    : "\"" ++ String.concat(List.take(characters, n)) ++ ellipsis ++ "\"";
};

/* The longest cut that fits; the bare mark if there is no room for quotes. */
let longest_string_cut = (~width: int, text: string): string =>
  List.range(~stop=`inclusive, 0, List.length(Util.Unicode.to_list(text)))
  |> List.map(~f=string_cut_to(_, text))
  |> List.filter(~f=shown => display_width(shown) <= width)
  |> List.last
  |> Option.value(~default=ellipsis);

let string_law =
  QuickAndSlow.law(
    ~quick=200,
    ~count=2000,
    "a string shows as many characters as fit",
    QCheck.(
      make(
        ~print=((s, width)) => sprintf("%S at %d", s, width),
        Gen.(pair(gen_text, int_range(1, 24))),
      )
    ),
    ((text, width)) => {
      let shown = displayed(width, E.string(text));
      String.equal(shown, longest_string_cut(~width, text))
      || QCheck.Test.fail_reportf(
           "shown as %S, wanted %S",
           shown,
           longest_string_cut(~width, text),
         );
    },
  );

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

/* With the setting on, a probe shows what the printer shows. */
let quantifiers_test =
  Alcotest.test_case(
    "implicit quantifiers are shown when the setting asks for them",
    `Quick,
    () => {
      let none = E.constructor("None", None);
      let implicit =
        E.typ_ap(
          {
            ...none,
            annotation: {
              ...none.annotation,
              ids: [Util.Id.mk_implicit()],
            },
          },
          IdTagged.FreshGrammar.Typ.int(),
        );
      let shown = probe_render(implicit);
      Alcotest.check(
        Alcotest.bool,
        "written by the printer: " ++ shown,
        true,
        String.is_substring(shown, ~substring="Int"),
      );
      Alcotest.check(
        Alcotest.string,
        "in a probe",
        shown,
        displayed(40, implicit),
      );
    },
  );

/* Segment.reassemble fails if two pieces are the same shard of one tile. */
let no_shard_twice = (seg: Segment.t): bool =>
  !
    List.contains_dup(
      ~compare=Poly.compare,
      List.concat_map(
        seg,
        ~f=
          fun
          | Tile(t) => List.map(t.shards, ~f=shard => (t.id, shard))
          | Grout(_)
          | Secondary(_)
          | Projector(_) => [],
      ),
    );
let repeated_pieces_law = {
  /* Pieces of three case expressions, some split, some there twice. */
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
  let piece =
    QCheck.Gen.(
      map2(tile, int_range(0, 2), oneof_list([[0], [1], [0, 1]]))
    );
  QuickAndSlow.law(
    ~quick=100,
    ~count=1000,
    "no shard of a tile is printed twice",
    QCheck.make(
      ~print=Segment.show,
      QCheck.Gen.(list_size(int_range(0, 8), piece)),
    ),
    seg => {
      let printed = ExpToSegment.uniquify_repeated_tiles(seg);
      no_shard_twice(printed)
      && (!no_shard_twice(seg) || Poly.equal(printed, seg));
    },
  );
};

/* ===== The laws ===== */

let tests = (
  "AbbreviateCuts",
  cut_law(
    ~quick=20,
    ~count=2000,
    "what is shown is the value with marks for parts",
    (~width as _, ~shown, ~whole) =>
    is_a_cut_of(~shown=probe_render(shown), probe_render(whole))
  )
  @ cut_law(
      ~quick=20,
      ~count=2000,
      "a count is the number of items left out",
      (~width as _, ~shown, ~whole) =>
      counts_are_right(shown, whole)
    )
  @ law(
      ~quick=10,
      "a cut pattern or type is itself with marks for parts",
      (x, whole, _, width) => {
        let shown = show(fst(shorten(width, x)));
        is_a_cut_of(~shown, whole)
        || QCheck.Test.fail_reportf("%s is shown as %s", whole, shown);
      },
    )
  @ cut_law(
      ~quick=10,
      ~count=1000,
      "no part is left out that fits whole",
      (~width, ~shown, ~whole) =>
      !
        List.exists(one_more_part(shown, whole), ~f=e =>
          display_width(probe_render(e)) <= width
        )
    )
  @ QuickAndSlow.law(
      ~quick=20,
      ~count=500,
      "a list has as many whole items as fit",
      QCheck.make(
        ~print=((xs, n)) => sprintf("%s, %d", render_exp(values(xs)), n),
        QCheck.Gen.(pair(gen_items, int_range(1, 11))),
      ),
      ((xs, n)) => {
        let n = min(n, List.length(xs) - 1);
        let first = List.take(xs, n);
        let example =
          values(first @ [count_mark(List.length(xs) - n)]) |> probe_render;
        let shown =
          fst(
            ProbeUtil.abbreviate(
              utility,
              display_width(example),
              values(xs),
            ),
          );
        switch (shown.term) {
        | ListLit((ys, _))
            when List.equal(Exp.fast_equal, first, List.take(ys, n)) =>
          true
        | _ =>
          QCheck.Test.fail_reportf(
            "%s fits, saw %s",
            example,
            probe_render(shown),
          )
        };
      },
    )
  @ QuickAndSlow.law(
      ~quick=20,
      ~count=500,
      "a list costs no more than a longer one",
      QCheck.make(
        ~print=
          ((xs, width)) =>
            sprintf("%s at %d", render_exp(values(xs)), width),
        QCheck.Gen.(pair(gen_items, int_range(8, 60))),
      ),
      ((xs, width)) => {
        let longer = List.concat(List.init(4, ~f=_ => xs));
        let short = pieces_printed(width, values(xs));
        let long = pieces_printed(width, values(longer));
        short <= 3
        * long
        + 100
        || QCheck.Test.fail_reportf(
             "%d pieces printed for %d items, %d for %d",
             short,
             List.length(xs),
             long,
             List.length(longer),
           );
      },
    )
  @ string_law
  @ repeated_pieces_law
  @ [names_test, quantifiers_test],
);

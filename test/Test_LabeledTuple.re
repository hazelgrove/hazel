open Alcotest;
open Language;

module F = IdTagged.FreshGrammar;

/* What an entry says about its label, as written: a name, `_`, a hole `?`, or
   nothing, which is `any` where it may have any label and "" where not */
let any = "any";
let claim = (~unwritten: TupleEntry.claim, label: string): TupleEntry.claim => {
  let written = l =>
    TupleEntry.claim(
      ~unwritten=_ => unwritten,
      F.Exp.labeled'(l, F.Exp.int(0)),
    );
  switch (label) {
  | "" => unwritten
  | "any" => Open
  | "_" => written(F.Label.explicit_non_label())
  | "?" => written(F.Label.empty_hole())
  | name => written(F.Label.label(name))
  };
};
let place = claim(~unwritten=Closed);
let entry = claim(~unwritten=Open);

let arrange =
    (places: list(string), entries: list((string, 'e))): list('e) =>
  TupleEntry.arrange(
    ~place,
    ~entry=((label, _)) => entry(label),
    places,
    entries,
  )
  |> List.map(~f=snd);

/* Entries are numbered as they are written. */
let test_arrange = (name, places, entries, expected) =>
  test_case(name, `Quick, () =>
    check(
      list(int),
      name,
      expected,
      arrange(places, List.mapi(entries, ~f=(i, l) => (l, i + 1))),
    )
  );

/* What line_up_all says, checked on all tuples of up to three entries against
   what the arrangements of them are */
let arrange_finds_what_fits = () => {
  let labels = ["", any, "a", "b", "_", "?"];
  let rec lists = n =>
    n == 0
      ? [[]]
      : List.concat_map(lists(n - 1), ~f=rest =>
          List.map(labels, ~f=l => [l, ...rest])
        );
  let rec insert = (x, xs) =>
    switch (xs) {
    | [] => [[x]]
    | [hd, ...tl] => [
        [x, ...xs],
        ...List.map(insert(x, tl), ~f=rest => [hd, ...rest]),
      ]
    };
  let orders =
    List.fold(~init=[[]], ~f=(acc, x) =>
      List.concat_map(acc, ~f=insert(x))
    );
  let distinct = xs =>
    List.filter(xs, ~f=l => List.mem(["a", "b"], l, ~equal=String.equal))
    |> List.contains_dup(~compare=String.compare)
    |> (!);
  let may_fit = (places, entries) =>
    switch (
      TupleEntry.line_up_all(
        List.map(places, ~f=place),
        List.map(entries, ~f=entry),
      )
    ) {
    | Fit(_)
    | MayFit(_) => true
    | Misfit => false
    };
  let sorted = List.sort(~compare=String.compare);
  List.iter(
    [1, 2, 3],
    ~f=n => {
      let tuples = List.filter(lists(n), ~f=distinct);
      List.iter(tuples, ~f=places =>
        List.iter(
          tuples,
          ~f=entries => {
            let arranged =
              arrange(places, List.map(entries, ~f=l => (l, l)));
            let written = String.concat(~sep=", ");
            let shown = () =>
              Printf.sprintf(
                "(%s) at (%s) goes to (%s)",
                written(entries),
                written(places),
                written(arranged),
              );
            if (!List.equal(String.equal, sorted(entries), sorted(arranged))) {
              failf("%s, which has other entries", shown());
            };
            if (may_fit(places, entries)
                && !List.equal(String.equal, entries, arranged)) {
              failf("%s, though it may fit as it is", shown());
            };
            if (!may_fit(places, arranged)
                && List.exists(orders(entries), ~f=may_fit(places))) {
              failf("%s, though it may fit in another order", shown());
            };
          },
        )
      );
    },
  );
};

let tests = (
  "LabeledTuple",
  [
    test_arrange("Singleton unlabeled", [""], [""], [1]),
    test_arrange("Singleton labeled", ["a"], ["a"], [1]),
    test_arrange(
      "unlabeled remains same order",
      ["", "", ""],
      ["", "", ""],
      [1, 2, 3],
    ),
    test_arrange(
      "fully labeled retains ordering",
      ["a", "b", "c"],
      ["a", "b", "c"],
      [1, 2, 3],
    ),
    test_arrange(
      "Missing labels get added",
      ["a", "b", "c"],
      ["", "", ""],
      [1, 2, 3],
    ),
    test_arrange(
      "Present labels get reordered",
      ["a", "b", "c"],
      ["b", "a", "c"],
      [2, 1, 3],
    ),
    test_arrange(
      "Partial labels get reordered",
      ["a", "b", "c"],
      ["b", "", ""],
      [2, 1, 3],
    ),
    test_arrange("pair labeled, unlabeled", ["a", ""], ["a", ""], [1, 2]),
    test_arrange(
      "Independent label sets with some overlap",
      ["a", "b", "", "c", ""],
      ["d", "c", "e", "b", ""],
      [5, 4, 1, 2, 3],
    ),
    test_arrange(
      "A label's place goes to an entry without a label, not another one's",
      ["a", ""],
      ["b", ""],
      [2, 1],
    ),
    test_arrange(
      "A place without a label leaves the entries the labels need",
      ["", "a"],
      ["", "b"],
      [2, 1],
    ),
    test_arrange(
      "Entries without labels keep their order around labels",
      ["", "a", ""],
      ["", "", "b"],
      [1, 2, 3],
    ),
    test_arrange(
      "Repeated label keeps every entry",
      ["a", "b"],
      ["a", "a"],
      [1, 2],
    ),
    /* 2782/F89 */
    test_arrange(
      "An entry with another label goes where any label may be",
      ["", any],
      ["b", ""],
      [2, 1],
    ),
    test_arrange(
      "An entry written with `_` leaves a label's place to one without a label",
      ["a", ""],
      ["_", ""],
      [2, 1],
    ),
    test_arrange(
      "An entry without a label leaves a place without one to a `_`",
      ["", "a"],
      ["", "_"],
      [2, 1],
    ),
    test_arrange(
      "Entries that fit in place stay there",
      [any, any],
      ["b", "a"],
      [1, 2],
    ),
    test_arrange(
      "A tuple of another size is left as it is",
      ["a"],
      ["", "a"],
      [1, 2],
    ),
    test_case(
      "Entries fit as arranged if they do in any order",
      `Quick,
      arrange_finds_what_fits,
    ),
    test_case(
      "extension: repeated label in e2, last binding wins",
      `Quick,
      () => {
        let actual =
          LabeledTuple.extension(
            [(Some("a"), 1), (Some("b"), 2)],
            [
              (Some("a"), 10),
              (Some("a"), 20),
              (Some("c"), 30),
              (None, 40),
            ],
          );
        check(
          list(pair(option(string), int)),
          "extension",
          [
            (Some("a"), 20),
            (Some("b"), 2),
            (Some("c"), 30),
            (None, 40),
          ],
          actual,
        );
      },
    ),
    test_case(
      "LabeledTuple get_duplicate_and_unique_labels",
      `Quick,
      () => {
        let duplicates =
          LabeledTuple.get_duplicate_labels_base(["a", "b", "a", "c", "b"]);

        check(list(string), "duplicates", ["a", "b"], duplicates);
      },
    ),
    test_case(
      "get_duplicate_labels_base: triple duplicate is reported once",
      `Quick,
      () =>
      check(
        list(string),
        "duplicates",
        ["a"],
        LabeledTuple.get_duplicate_labels_base(["a", "a", "a"]),
      )
    ),
    test_case(
      "get_duplicate_labels_base: order of second occurrences", `Quick, () =>
      check(
        list(string),
        "duplicates",
        ["b", "a"],
        LabeledTuple.get_duplicate_labels_base(["a", "b", "b", "a", "c"]),
      )
    ),
    test_case("get_duplicate_labels skips unlabeled elements", `Quick, () =>
      check(
        list(string),
        "duplicates",
        ["a", "b"],
        LabeledTuple.get_duplicate_labels(
          fst,
          [
            (Some(("a", ())), 0),
            (None, 1),
            (Some(("b", ())), 2),
            (Some(("a", ())), 3),
            (None, 4),
            (Some(("b", ())), 5),
            (Some(("a", ())), 6),
          ],
        ),
      )
    ),
  ],
);

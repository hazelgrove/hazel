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

/* All tuples of n labels, none with a label twice */
let tuples = (n: int): list(list(string)) => {
  let rec lists = n =>
    n == 0
      ? [[]]
      : List.concat_map(lists(n - 1), ~f=rest =>
          List.map(["", any, "a", "b", "_", "?"], ~f=l => [l, ...rest])
        );
  List.filter(lists(n), ~f=labels =>
    List.filter(labels, ~f=l => List.mem(["a", "b"], l, ~equal=String.equal))
    |> List.contains_dup(~compare=String.compare)
    |> (!)
  );
};
let written = String.concat(~sep=", ");

let line_up_all = (places: list(string), entries: list(string)) =>
  TupleEntry.line_up_all(
    List.map(places, ~f=place),
    List.map(entries, ~f=entry),
  );
let may_fit = (places, entries) =>
  switch (line_up_all(places, entries)) {
  | Fit(_)
  | MayFit(_) => true
  | Misfit => false
  };

let arrange_finds_what_fits = () => {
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
  let sorted = List.sort(~compare=String.compare);
  let check = (places, entries) => {
    let arranged = arrange(places, List.map(entries, ~f=l => (l, l)));
    let fails = why =>
      failf(
        "(%s) at (%s) goes to (%s), %s",
        written(entries),
        written(places),
        written(arranged),
        why,
      );
    if (!List.equal(String.equal, sorted(entries), sorted(arranged))) {
      fails("which has other entries");
    };
    if (may_fit(places, entries)
        && !List.equal(String.equal, entries, arranged)) {
      fails("though it may fit as it is");
    };
    if (!may_fit(places, arranged)
        && List.exists(orders(entries), ~f=may_fit(places))) {
      fails("though it may fit in another order");
    };
  };
  List.iter([1, 2, 3], ~f=n =>
    List.iter(tuples(n), ~f=places =>
      List.iter(tuples(n), ~f=check(places))
    )
  );
};

/* Filling the label holes changes no answer but "not known yet", and that one
   is given only where some fill fits. */
let fills_keep_the_answer = () => {
  let rec fills = (used, labels) =>
    switch (labels) {
    | [] => [[]]
    | ["?", ...rest] =>
      List.filter(["a", "b", "c", "_"], ~f=l =>
        !List.mem(used, l, ~equal=String.equal)
      )
      |> List.concat_map(~f=l =>
           fills(String.equal(l, "_") ? used : [l, ...used], rest)
           |> List.map(~f=rest => [l, ...rest])
         )
    | [l, ...rest] => fills(used, rest) |> List.map(~f=rest => [l, ...rest])
    };
  let fills = labels =>
    fills(labels |> List.filter(~f=l => !String.equal(l, "_")), labels);
  let check = (places, entries) => {
    let filled = List.cartesian_product(fills(places), fills(entries));
    let fails = (places', entries') =>
      failf(
        "(%s) at (%s) lines up otherwise as (%s) at (%s)",
        written(entries),
        written(places),
        written(entries'),
        written(places'),
      );
    let all_known = ((places, entries)) =>
      switch (line_up_all(places, entries)) {
      | Fit(_) => true
      | Misfit => false
      | MayFit(_) => failf("a hole is left")
      };
    switch (line_up_all(places, entries)) {
    | Fit(_) =>
      List.find(filled, ~f=fill => !all_known(fill))
      |> Option.iter(~f=((ps, es)) => fails(ps, es))
    | Misfit =>
      List.find(filled, ~f=all_known)
      |> Option.iter(~f=((ps, es)) => fails(ps, es))
    | MayFit(_) =>
      if (List.for_all(filled, ~f=all_known)
          || !List.exists(filled, ~f=all_known)) {
        failf(
          "(%s) at (%s) is known, whatever the holes are",
          written(entries),
          written(places),
        );
      }
    };
  };
  List.iter([1, 2, 3], ~f=n =>
    List.iter(tuples(n), ~f=places =>
      List.iter(tuples(n), ~f=check(places))
    )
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
    /* 2782/F88 */
    test_case(
      "Whether entries fit does not change as their label holes are filled",
      `Quick,
      fills_keep_the_answer,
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

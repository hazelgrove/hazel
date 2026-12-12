open Alcotest;
open Language;

let test_rearrange = (name, analyzed_types, actual_values, expected_values) =>
  test_case(
    name,
    `Quick,
    () => {
      let actual = LabeledTuple.rearrange_base(analyzed_types, actual_values);
      check(
        list(pair(option(string), int)),
        name,
        expected_values,
        actual,
      );
      ();
    },
  );

let tests = (
  "LabeledTuple",
  [
    test_rearrange(
      "Singleton unlabeled",
      [None],
      [(None, 1)],
      [(None, 1)],
    ),
    test_rearrange(
      "Singleton labeled",
      [Some("a")],
      [(Some("a"), 1)],
      [(Some("a"), 1)],
    ),
    test_rearrange(
      "unlabeled remains same order",
      [None, None, None],
      [(None, 1), (None, 2), (None, 3)],
      [(None, 1), (None, 2), (None, 3)],
    ),
    test_rearrange(
      "fully labeled retains ordering",
      [Some("a"), Some("b"), Some("c")],
      [(Some("a"), 1), (Some("b"), 2), (Some("c"), 3)],
      [(Some("a"), 1), (Some("b"), 2), (Some("c"), 3)],
    ),
    test_rearrange(
      "Missing labels get added",
      [Some("a"), Some("b"), Some("c")],
      [(None, 1), (None, 2), (None, 3)],
      [(Some("a"), 1), (Some("b"), 2), (Some("c"), 3)],
    ),
    test_rearrange(
      "Present labels get reordered",
      [Some("a"), Some("b"), Some("c")],
      [(Some("b"), 1), (Some("a"), 2), (Some("c"), 3)],
      [(Some("a"), 2), (Some("b"), 1), (Some("c"), 3)],
    ),
    test_rearrange(
      "Partial labels get reordered",
      [Some("a"), Some("b"), Some("c")],
      [(Some("b"), 1), (None, 2), (None, 3)],
      [(Some("a"), 2), (Some("b"), 1), (Some("c"), 3)],
    ),
    test_rearrange(
      "Extra labels get reordered",
      [Some("a"), Some("b"), Some("c")],
      [
        (Some("d"), 4),
        (Some("b"), 1),
        (Some("a"), 2),
        (Some("c"), 3),
      ],
      [
        (Some("a"), 2),
        (Some("b"), 1),
        (Some("c"), 3),
        (Some("d"), 4),
      ],
    ),
    test_rearrange(
      "pair labeled, unlabeled",
      [Some("a"), None],
      [(Some("a"), 1), (None, 2)],
      [(Some("a"), 1), (None, 2)],
    ),
    test_rearrange(
      "Independent label sets with some overlap",
      [Some("a"), Some("b"), None, Some("c"), None],
      [
        (Some("d"), 4),
        (Some("c"), 1),
        (Some("e"), 5),
        (Some("b"), 3),
        (None, 2),
      ],
      [
        (Some("a"), 4),
        (Some("b"), 3),
        (None, 5),
        (Some("c"), 1),
        (None, 2),
      ],
    ),
    test_rearrange(
      "Repeated label keeps every entry",
      [Some("a"), Some("b")],
      [(Some("a"), 1), (Some("a"), 2)],
      [(Some("a"), 1), (Some("b"), 2)],
    ),
    test_rearrange(
      "Label repeated in both lists stays matched by label",
      [Some("a"), None, Some("a")],
      [(Some("a"), 1), (Some("a"), 2), (None, 3)],
      [(Some("a"), 1), (None, 3), (Some("a"), 2)],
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
    test_case(
      "separate_and_keep_labels keeps order and alignment",
      `Quick,
      () => {
        let (labels, vals) =
          LabeledTuple.separate_and_keep_labels(
            fst,
            [
              (Some(("a", ())), 0),
              (None, 1),
              (Some(("b", ())), 2),
              (Some(("a", ())), 3),
            ],
          );
        check(
          list(option(string)),
          "labels",
          [Some("a"), None, Some("b"), Some("a")],
          labels,
        );
        check(list(int), "values", [0, 1, 2, 3], List.map(~f=snd, vals));
      },
    ),
    test_case(
      "rearrange_base scales to large tuples",
      `Quick,
      () => {
        // Reversed labels plus unlabeled fields; cubic time would not finish.
        let n = 2000;
        let names = List.init(n, ~f=i => "l" ++ string_of_int(i));
        let l1 = List.map(~f=x => Some(x), List.rev(names)) @ [None];
        let l2 =
          List.mapi(names, ~f=(i, x) => (Some(x), i)) @ [(None, n)];
        let start = Time_ns.now();
        let actual = LabeledTuple.rearrange_base(l1, l2);
        let elapsed = Time_ns.diff(Time_ns.now(), start);
        check(
          list(int),
          "values",
          List.init(n, ~f=i => n - 1 - i) @ [n],
          List.map(~f=snd, actual),
        );
        check(
          bool,
          "finishes in under 5 seconds",
          true,
          Time_ns.Span.(elapsed < of_sec(5.)),
        );
      },
    ),
  ],
);

open Alcotest;
open Language;

let test_rearrange = (name, analyzed_types, actual_values, expected_values) =>
  test_case(
    name,
    `Quick,
    () => {
      let actual =
        LabeledTuple.rearrange_base(
          ~show_b=[%derive.show: int],
          analyzed_types,
          actual_values,
        );
      check(
        list(pair(option(string), int)),
        name,
        expected_values,
        List.map(actual, ~f=((l, v)) =>
          (Option.map(l, ~f=LabelName.to_string), v)
        ),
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
      [Some(LabelName.of_literal("a"))],
      [(Some(LabelName.of_literal("a")), 1)],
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
      [
        Some(LabelName.of_literal("a")),
        Some(LabelName.of_literal("b")),
        Some(LabelName.of_literal("c")),
      ],
      [
        (Some(LabelName.of_literal("a")), 1),
        (Some(LabelName.of_literal("b")), 2),
        (Some(LabelName.of_literal("c")), 3),
      ],
      [(Some("a"), 1), (Some("b"), 2), (Some("c"), 3)],
    ),
    test_rearrange(
      "Missing labels get added",
      [
        Some(LabelName.of_literal("a")),
        Some(LabelName.of_literal("b")),
        Some(LabelName.of_literal("c")),
      ],
      [(None, 1), (None, 2), (None, 3)],
      [(Some("a"), 1), (Some("b"), 2), (Some("c"), 3)],
    ),
    test_rearrange(
      "Present labels get reordered",
      [
        Some(LabelName.of_literal("a")),
        Some(LabelName.of_literal("b")),
        Some(LabelName.of_literal("c")),
      ],
      [
        (Some(LabelName.of_literal("b")), 1),
        (Some(LabelName.of_literal("a")), 2),
        (Some(LabelName.of_literal("c")), 3),
      ],
      [(Some("a"), 2), (Some("b"), 1), (Some("c"), 3)],
    ),
    test_rearrange(
      "Partial labels get reordered",
      [
        Some(LabelName.of_literal("a")),
        Some(LabelName.of_literal("b")),
        Some(LabelName.of_literal("c")),
      ],
      [(Some(LabelName.of_literal("b")), 1), (None, 2), (None, 3)],
      [(Some("a"), 2), (Some("b"), 1), (Some("c"), 3)],
    ),
    test_rearrange(
      "Extra labels get reordered",
      [
        Some(LabelName.of_literal("a")),
        Some(LabelName.of_literal("b")),
        Some(LabelName.of_literal("c")),
      ],
      [
        (Some(LabelName.of_literal("d")), 4),
        (Some(LabelName.of_literal("b")), 1),
        (Some(LabelName.of_literal("a")), 2),
        (Some(LabelName.of_literal("c")), 3),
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
      [Some(LabelName.of_literal("a")), None],
      [(Some(LabelName.of_literal("a")), 1), (None, 2)],
      [(Some("a"), 1), (None, 2)],
    ),
    test_rearrange(
      "Independent label sets with some overlap",
      [
        Some(LabelName.of_literal("a")),
        Some(LabelName.of_literal("b")),
        None,
        Some(LabelName.of_literal("c")),
        None,
      ],
      [
        (Some(LabelName.of_literal("d")), 4),
        (Some(LabelName.of_literal("c")), 1),
        (Some(LabelName.of_literal("e")), 5),
        (Some(LabelName.of_literal("b")), 3),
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
      [Some(LabelName.of_literal("a")), Some(LabelName.of_literal("b"))],
      [
        (Some(LabelName.of_literal("a")), 1),
        (Some(LabelName.of_literal("a")), 2),
      ],
      [(Some("a"), 1), (Some("b"), 2)],
    ),
    test_case(
      "LabeledTuple get_duplicate_and_unique_labels",
      `Quick,
      () => {
        let duplicates =
          LabeledTuple.get_duplicate_labels_base([
            LabelName.of_literal("a"),
            LabelName.of_literal("b"),
            LabelName.of_literal("a"),
            LabelName.of_literal("c"),
            LabelName.of_literal("b"),
          ]);

        check(
          list(string),
          "duplicates",
          ["a", "b"],
          List.map(~f=LabelName.to_string, duplicates),
        );
      },
    ),
  ],
);

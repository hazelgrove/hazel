open Util;

exception Exception;

[@deriving (show({with_path: false}), sexp, yojson)]
type label = string;

let equal_label = String.equal;

let has_same_labels: (option((label, 'a)), option((label, 'b))) => bool =
  (left, right) => {
    switch (left, right) {
    | (Some((s1, _)), Some((s2, _))) => equal_label(s1, s2)
    | (_, _) => false
    };
  };

let label_of = (get_label, e) => Option.map(get_label(e), ~f=fst);

// returns a pair containing a list of option(label) and a list of 'a
// if 'a is a tuplabel, extracts the label but keeps the tuplabel together
let separate_and_keep_labels:
  'a 'b.
  ('a => option((label, 'b)), list('a)) =>
  (list(option(label)), list('a))
 =
  (get_label, es) => {
    // Cons onto the front and reverse once: appending to the end is quadratic.
    let (ls, ns) =
      List.fold_left(
        ~f=
          ((ls, ns), e) => ([label_of(get_label, e), ...ls], [e, ...ns]),
        ~init=([], []),
        es,
      );
    (List.rev(ls), List.rev(ns));
  };

// Takes a list of strings and returns a list of duplicates
// Can also be modified to get unique labels.
let get_duplicate_labels_base: list(label) => list(label) =
  labels => {
    // Duplicates are returned in the order each is first seen again;
    // sets track membership in O(n log n) while the list preserves order.
    let (duplicates, _dupe_set, _seen) =
      List.fold_left(
        ~f=
          ((dupes, dupe_set, seen), label) =>
            if (Set.mem(seen, label)) {
              Set.mem(dupe_set, label)
                ? (dupes, dupe_set, seen)
                : ([label, ...dupes], Set.add(dupe_set, label), seen);
            } else {
              (dupes, dupe_set, Set.add(seen, label));
            },
        ~init=([], String.Set.empty, String.Set.empty),
        labels,
      );
    List.rev(duplicates);
  };

let get_duplicate_labels:
  'a 'b.
  ('a => option((label, 'b)), list('a)) => list(label)
 =
  (get_label, es) => {
    es
    |> List.filter_map(~f=label_of(get_label))
    |> get_duplicate_labels_base;
  };

/**
 * Rearranges all the labels in `l2` to match the order of the labels in `l1`.
 * Labels are optional and should be reordered for all present labels first and then unlabeled fields matched up pairwise.
 * So labeled fields can be reordered and unlabeled ones can't. Also, add labels to the unlabeled.
 * Labels may repeat in either list: every entry of `l2` is kept, and each
 * expected label in `l1` takes the first remaining `l2` entry with that label.
 */
let rearrange_base:
  'b.
  (list(option(label)), list((option(label), 'b))) =>
  list((option(label), 'b))
 =
  (l1: list(option(label)), l2: list((option(label), 'b))) => {
    // A label is common while it occurs in both the remaining `l1` and the
    // remaining `l2`. We count each label's occurrences on both sides once up
    // front and keep the counts in sync (see `go`) instead of recomputing them.
    let count = labels =>
      List.fold_left(labels, ~init=String.Map.empty, ~f=(counts, label) =>
        Map.update(counts, label, ~f=n => Option.value(n, ~default=0) + 1)
      );
    let decrement = (counts, label) =>
      Map.change(counts, label, ~f=n =>
        switch (n) {
        | Some(n) when n > 1 => Some(n - 1)
        | Some(_)
        | None => None
        }
      );
    let is_common = ((l1_counts, l2_counts), label) =>
      Map.mem(l1_counts, label) && Map.mem(l2_counts, label);
    // Takes the first element that is unlabeled or whose label isn't common,
    // returning it (if any) and the remaining elements in their original order.
    let take_first_free = (counts, remaining) =>
      ListUtil.find_with_rest(
        ((label, b)) =>
          switch (label) {
          | Some(label) when is_common(counts, label) => None
          | Some(_)
          | None => Some((label, b))
          },
        remaining,
      );
    // `acc` holds the rearranged prefix in reverse, so each step is a cons.
    // Only a match can change which labels are common: an unmatched expected
    // label has no entries left in `l2`, and a free entry's label has none
    // left in `l1`, so consuming either leaves the common labels unchanged.
    let rec go = ((l1_counts, l2_counts) as counts, acc, l1, l2) =>
      switch (l1, l2) {
      | ([], _) => List.rev_append(acc, l2)
      | (_, []) => List.rev(acc)
      | ([Some(expected_label), ...remaining_expectations], remaining) =>
        let maybe_found =
          ListUtil.find_with_rest(
            ((label, b)) =>
              Option.some_if(
                Option.equal(String.equal, label, Some(expected_label)),
                b,
              ),
            remaining,
          );
        switch (maybe_found) {
        | Some((found, rest)) =>
          go(
            (
              decrement(l1_counts, expected_label),
              decrement(l2_counts, expected_label),
            ),
            [(Some(expected_label), found), ...acc],
            remaining_expectations,
            rest,
          )
        | None =>
          switch (take_first_free(counts, remaining)) {
          | Some(((_existing_label, b), rest)) =>
            go(
              counts,
              [(Some(expected_label), b), ...acc],
              remaining_expectations,
              rest,
            )
          | None => List.rev_append(acc, remaining)
          }
        };
      | ([None, ...remaining_expectations], remaining) =>
        // Pick the first one that's not in common labels and then keep the rest in remaining
        switch (take_first_free(counts, remaining)) {
        | Some(((_existing_label, b), rest)) =>
          go(counts, [(None, b), ...acc], remaining_expectations, rest)
        | None => List.rev_append(acc, remaining)
        }
      };
    go(
      (
        count(List.filter_map(~f=Fn.id, l1)),
        count(List.filter_map(~f=fst, l2)),
      ),
      [],
      l1,
      l2,
    );
  };

/**
 * Rearranges the elements of the list to match up the labels and adds missing labels.
 * This function is essentially another way to call `rearrange_base` using raw lists.
 * It utilizes functions to extract labels from `TupLabels` and a constructor for new `TupLabels`.
 * The function maintains the same ids if possible, ensuring that the rearranged list
 * preserves the original structure as closely as possible while accommodating any new labels.
 */
let rearrange:
  'a 'b.
  (
    'a => option((label, 'a)),
    'b => option((label, 'b)),
    list('a),
    list('b),
    (label, 'b) => 'b
  ) =>
  list('b)
 =
  (get_label1, get_label2, l1, l2, constructor) =>
    if (List.length(l1) != List.length(l2)) {
      l2;
    } else {
      // TODO: Error handling in case of bad arguments
      let l1' = fst(separate_and_keep_labels(get_label1, l1));
      let (l2_labels, l2_vals) = separate_and_keep_labels(get_label2, l2);
      let l2' = List.zip_exn(l2_labels, l2_vals);
      let l2_reordered = rearrange_base(l1', l2');
      List.map(
        ~f=
          ((optional_label, b)) =>
            switch (optional_label) {
            | Some(label) =>
              switch (get_label2(b)) {
              | Some(_) => b
              | None => constructor(label, b)
              }
            | None => b
            },
        l2_reordered,
      );
    };

let find_label: ('a => option((label, 'a)), list('a), label) => option('a) =
  (filt, es, label) => {
    List.find(
      ~f=
        e => {
          switch (filt(e)) {
          | Some((s, _)) => String.equal(s, label)
          | None => false
          }
        },
      es,
    );
  };

/**
 * Merges two lists of labeled entries (`e1_entries` and `e2_entries`) into a single list.
 *
 * - Maintains the order of labels from `e1_entries`.
 * - Uses the values from `e2_entries` if a matching label is found.
 * - Includes any new labels from `e2_entries` that are not present in `e1_entries`.
 * - Handles `None` labels by preserving their order and values.
 *
 * @param e1_entries A list of entries with optional labels and associated values.
 * @param e2_entries A list of entries with optional labels and associated values.
 * @return A merged list of entries, combining values from both input lists.
 */
let extension =
    (
      e1_entries: list((option(label), 'a)),
      e2_entries: list((option(label), 'a)),
    )
    : list((option(label), 'a)) => {
  /* Maintain the order of the labels from e1_entries, but use the values from e2_entries if present */
  let e2_map =
    List.fold_left(
      ~f=
        (acc, (lab, d)) =>
          switch (lab) {
          | Some(l) => Map.set(acc, ~key=l, ~data=d)
          | None => acc
          },
      ~init=String.Map.empty,
      e2_entries,
    );

  let merged_entries =
    List.map(
      ~f=
        ((lab, d1)) =>
          switch (lab) {
          | Some(l) =>
            switch (Map.find(e2_map, l)) {
            | Some(d2) => (Some(l), d2)
            | None => (Some(l), d1)
            }
          | None => (None, d1)
          },
      e1_entries,
    )
    /* Add any new labels from e2_entries that weren't in e1_entries */
    @ List.filter_map(
        ~f=
          ((lab, d2)) =>
            switch (lab) {
            | Some(l) =>
              if (List.exists(
                    ~f=
                      ((l1, _)) => Option.equal(String.equal, l1, Some(l)),
                    e1_entries,
                  )) {
                None;
              } else {
                Some((Some(l), d2));
              }
            | None => Some((None, d2))
            },
        e2_entries,
      );

  merged_entries;
};

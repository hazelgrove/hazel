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
 */
let rearrange_base:
  'b.
  (
    ~show_b: 'b => string=?,
    list(option(label)),
    list((option(label), 'b))
  ) =>
  list((option(label), 'b))
 =
  (
    ~show_b as _=?,
    l1: list(option(label)),
    l2: list((option(label), 'b)),
  ) => {
    /* Reserve labeled fields for their matches. The other fields are
       available in source order, including any duplicates left over
       after the last expectation for their label. */
    let last_expected =
      List.foldi(l1, ~init=String.Map.empty, ~f=(i, acc, label) =>
        switch (label) {
        | Some(key) => Map.set(acc, ~key, ~data=i)
        | None => acc
        }
      );
    let (reserved, available) =
      List.rev_mapi(l2, ~f=(i, entry) => (i, entry))
      |> List.fold_left(
           ~init=(String.Map.empty, Int.Map.empty),
           ~f=((reserved, available), (i, entry)) =>
           switch (fst(entry)) {
           | Some(key) when Map.mem(last_expected, key) => (
               Map.add_multi(reserved, ~key, ~data=(i, entry)),
               available,
             )
           | _ => (reserved, Map.set(available, ~key=i, ~data=entry))
           }
         );
    let release = (available, entries) =>
      List.fold_left(entries, ~init=available, ~f=(acc, (key, data)) =>
        Map.set(acc, ~key, ~data)
      );
    let rec go = (acc, i, expectations, reserved, available) =>
      switch (expectations) {
      | [] => List.rev_append(acc, Map.data(available))
      | [expected, ...rest] =>
        switch (expected, Option.bind(expected, ~f=Map.find(reserved))) {
        | (Some(key), Some([(_, (_, b)), ...extras])) =>
          let (reserved, available) =
            Map.find_exn(last_expected, key) == i
              ? (Map.remove(reserved, key), release(available, extras))
              : (Map.remove_multi(reserved, key), available);
          go([(expected, b), ...acc], i + 1, rest, reserved, available);
        | _ =>
          switch (Map.min_elt(available)) {
          | Some((key, (_, b))) =>
            go(
              [(expected, b), ...acc],
              i + 1,
              rest,
              reserved,
              Map.remove(available, key),
            )
          | None =>
            /* No positional match. Leave all remaining fields untouched. */
            let remaining =
              Map.fold(reserved, ~init=available, ~f=(~key as _, ~data, acc) =>
                release(acc, data)
              );
            List.rev_append(acc, Map.data(remaining));
          }
        }
      };
    go([], 0, l1, reserved, available);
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

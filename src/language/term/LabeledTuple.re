open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type label = string;

let equal_label = String.equal;

let label_of = (get_label, e) => Option.map(get_label(e), ~f=fst);

// Takes a list of strings and returns a list of duplicates
// Can also be modified to get unique labels.
let get_duplicate_labels_base: list(label) => list(label) = labels => {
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

let get_duplicate_labels
    : 'a 'b. ('a => option((label, 'b)), list('a)) => list(label) =
    (get_label, es) => {
  es |> List.filter_map(~f=label_of(get_label)) |> get_duplicate_labels_base;
};

let find_label: ('a => option((label, 'a)), list('a), label) => option('a) =
    (filt, es, label) => {
  List.find(
    ~f=
      e => {Option.exists(filt(e), ~f=((s, _)) => String.equal(s, label))},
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

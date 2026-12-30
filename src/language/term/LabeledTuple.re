open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type label = string;

let equal_label = String.equal;

/* In the order of the second occurrences. A type can ask this of
   all n labels at each of its n projections. */
let get_duplicate_labels_base: list(label) => list(label) =
  fun
  | []
  | [_] => []
  | [a, b] => String.equal(a, b) ? [b] : []
  | labels => {
      let seen = Hashtbl.create((module String));
      List.filter(
        labels,
        ~f=label => {
          let count = Hashtbl.find_or_add(seen, label, ~default=() => ref(0));
          incr(count);
          count^ == 2;
        },
      );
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
  let e1_labels =
    List.fold_left(
      ~f=
        (acc, (lab, _)) =>
          switch (lab) {
          | Some(l) => Set.add(acc, l)
          | None => acc
          },
      ~init=String.Set.empty,
      e1_entries,
    );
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

  let (_, extra_entries_rev) =
    List.fold_left(
      ~f=
        ((seen, acc), (lab, d2)) =>
          switch (lab) {
          | Some(l) =>
            if (Set.mem(seen, l)) {
              (seen, acc);
            } else {
              (
                Set.add(seen, l),
                [(Some(l), Map.find_exn(e2_map, l)), ...acc],
              );
            }
          | None => (seen, [(None, d2), ...acc])
          },
      ~init=(e1_labels, []),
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
    /* Add any new labels from e2_entries that weren't in e1_entries, deduplicated with last binding winning */
    @ List.rev(extra_entries_rev);

  merged_entries;
};

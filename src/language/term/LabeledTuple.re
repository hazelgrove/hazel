open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type label = string;

let equal_label = String.equal;

let label_of = (get_label, e) => Option.map(get_label(e), ~f=fst);

// The label of each element, or None for an unlabeled one.
let get_labels
    : 'a 'b. ('a => option((label, 'b)), list('a)) => list(option(label)) =
    (get_label, es) =>
  List.map(es, ~f=label_of(get_label));

// Keeps the labels in x that exist in y. Maintains the order from x.
let intersect = (xs: list(label), ys: list(label)) => {
  List.filter_map(~f=x => List.find(~f=equal_label(x), ys), xs);
};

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

/**
 * Assumes all labels are unique.
 * Rearranges all the labels in `l2` to match the order of the labels in `l1`.
 * Labels are optional and should be reordered for all present labels first and then unlabeled fields matched up pairwise.
 * So labeled fields can be reordered and unlabeled ones can't. Also, add labels to the unlabeled.
 */
let rec rearrange_base
        :
            'b.
            (
              ~show_b: 'b => string=?,
              list(option(label)),
              list((option(label), 'b))
            ) =>
            list((option(label), 'b))
           =
        (
          ~show_b=?,
          l1: list(option(label)),
          l2: list((option(label), 'b)),
        ) => {
  let l1_labels = List.filter_opt(l1);
  let l2_labels = List.filter_map(~f=fst, l2);
  let common_labels = intersect(l1_labels, l2_labels);

  switch (l1, l2) {
  | ([], _) => l2
  | (_, []) => []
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
      [(Some(expected_label), found)]
      @ rearrange_base(~show_b?, remaining_expectations, rest)
    | None =>
      /* An entry with another label can never fit here, so one without a label
         comes first; the other only fills the place, to be marked there. */
      let unlabeled = ((label, _)) => Option.is_none(label);
      let left_over = ((label, _)) =>
        Option.for_all(label, ~f=label =>
          !List.mem(common_labels, label, ~equal=String.equal)
        );
      let candidate =
        List.exists(remaining, ~f=unlabeled) ? unlabeled : left_over;
      let (
        pre: list((option(label), 'b)),
        current: option((option(label), 'b)),
        post: list((option(label), 'b)),
      ) =
        ListUtil.split(remaining, candidate);

      switch (current) {
      | Some((_existing_label, b)) =>
        [(Some(expected_label), b)]
        @ rearrange_base(~show_b?, remaining_expectations, pre @ post)
      | None => remaining
      };
    };
  | ([None, ...remaining_expectations], remaining) =>
    /* Pick the first one that's not in common labels and then keep the rest in
       remaining. If the places with a label need every entry without one,
       this place gets one of the others. */
    let labeled = ((label, _)) => Option.is_some(label);
    let left_over = ((label, _)) =>
      Option.for_all(label, ~f=label =>
        !List.mem(common_labels, label, ~equal=String.equal)
      );
    let missing_labels =
      List.count(List.filter_opt(remaining_expectations), ~f=label =>
        !List.mem(common_labels, label, ~equal=String.equal)
      );
    let unlabeled = List.count(remaining, ~f=entry => !labeled(entry));
    let other = entry => labeled(entry) && left_over(entry);
    let candidate =
      unlabeled <= missing_labels && List.exists(remaining, ~f=other)
        ? other : left_over;
    let (
      pre: list((option(label), 'b)),
      current: option((option(label), 'b)),
      post: list((option(label), 'b)),
    ) =
      ListUtil.split(remaining, candidate);
    switch (current) {
    | Some((_existing_label, b)) =>
      [(None, b)]
      @ rearrange_base(~show_b?, remaining_expectations, pre @ post)
    | None => remaining
    };
  };
};

/**
 * Rearranges the elements of the list to match up the labels and adds missing labels.
 * This function is essentially another way to call `rearrange_base` using raw lists.
 * It takes functions to extract an item's label and a constructor for a newly labeled item.
 * The function maintains the same ids if possible, ensuring that the rearranged list
 * preserves the original structure as closely as possible while accommodating any new labels.
 */
let rearrange
    :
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
    let l1' = get_labels(get_label1, l1);
    let l2' = List.zip_exn(get_labels(get_label2, l2), l2);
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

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

/* All tuples of n labels */
let labels = ["", any, "a", "b", "_", "?"];
let rec all_tuples = (n: int): list(list(string)) =>
  n == 0
    ? [[]]
    : List.concat_map(all_tuples(n - 1), ~f=rest =>
        List.map(labels, ~f=l => [l, ...rest])
      );
/* Those with no label twice */
let tuples = (n: int): list(list(string)) => {
  List.filter(all_tuples(n), ~f=labels =>
    List.filter(labels, ~f=l => List.mem(["a", "b"], l, ~equal=String.equal))
    |> List.contains_dup(~compare=String.compare)
    |> (!)
  );
};
/* Each of these with each of as many labels, up to three. Of the pairs of three,
   up to 46,656, only one in [every], but each tuple is in some. */
let each_pair = (~every, tuples: int => list(list(string)), check) =>
  List.iter(
    [1, 2, 3],
    ~f=n => {
      let every = n == 3 ? every : 1;
      let tuples = tuples(n);
      List.iteri(tuples, ~f=(i, places) =>
        List.iteri(tuples, ~f=(j, entries) =>
          if ((i + j) % every == 0) {
            check(places, entries);
          }
        )
      );
    },
  );
let written = String.concat(~sep=", ");

let line_up_all =
    (~shared_holes=?, places: list(string), entries: list(string)) =>
  TupleEntry.line_up_all(
    ~shared_holes?,
    List.map(places, ~f=place),
    List.map(entries, ~f=entry),
  );
let may_fit = (places, entries) =>
  switch (line_up_all(places, entries)) {
  | Fit(_)
  | MayFit(_) => true
  | Misfit => false
  };

let arrange_finds_what_fits = every => {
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
  each_pair(~every, tuples, check);
};

/* Where nothing fits as a whole, as many entries have a place that fits as in
   any order: what is wrong with one label is not said of the others too. */
let arrange_fits_as_many_as_can = every => {
  let fitting = (places, entries) =>
    List.count(List.zip_exn(places, entries), ~f=((p, e)) =>
      TupleEntry.may_line_up(place(p), entry(e))
    );
  let rec orders = xs =>
    switch (xs) {
    | [] => [[]]
    | _ =>
      List.concat_mapi(xs, ~f=(i, x) =>
        orders(List.filteri(xs, ~f=(j, _) => i != j))
        |> List.map(~f=rest => [x, ...rest])
      )
    };
  /* a name of the places that no entry has */
  let other_name = List.map(~f=l => String.equal(l, "a") ? "c" : l);
  each_pair(
    ~every,
    tuples,
    (places, entries) => {
      let check = places => {
        let arranged = arrange(places, List.map(entries, ~f=l => (l, l)));
        let most =
          List.map(orders(entries), ~f=fitting(places))
          |> List.fold(~init=0, ~f=Int.max);
        if (fitting(places, arranged) < most) {
          failf(
            "(%s) at (%s) goes to (%s), where %d fit, not %d",
            written(entries),
            written(places),
            written(arranged),
            fitting(places, arranged),
            most,
          );
        };
      };
      check(places);
      check(other_name(places));
    },
  );
};

/* A name that a tuple has twice says nothing of where its entries go, be they
   the places or what is put there: they are arranged as they are without it. */
let repeated_names_say_nothing = every => {
  let without_repeated = labels =>
    List.map(labels, ~f=l =>
      List.mem(["a", "b"], l, ~equal=String.equal)
      && List.count(labels, ~f=String.equal(l)) > 1
        ? any : l
    );
  let numbers = (places, entries) =>
    arrange(places, List.mapi(entries, ~f=(i, l) => (l, i + 1)));
  each_pair(
    ~every,
    all_tuples,
    (places, entries) => {
      let (places', entries') = (
        without_repeated(places),
        without_repeated(entries),
      );
      if (!
            List.equal(
              Int.equal,
              numbers(places, entries),
              numbers(places', entries'),
            )) {
        failf(
          "(%s) at (%s) goes elsewhere than (%s) at (%s)",
          written(entries),
          written(places),
          written(entries'),
          written(places'),
        );
      };
    },
  );
};

/* What is arranged stays as it is when it is arranged again, whatever is wrong
   with it: a label twice, more entries than places, a label with no place. So
   it does once the entries without a label have those of their places, as
   statics gives them (Typ.align_entries). And where a match or a cast puts
   entries in the order of the names, that is the same order. None if all of
   it holds. */
let arranged_again = (places, entries): option(string) => {
  let arrange = es =>
    TupleEntry.arrange(
      ~place,
      ~entry=((label, _)) => entry(label),
      places,
      es,
    );
  let shown = es =>
    written(
      List.map(es, ~f=((label, i)) => label ++ "#" ++ Int.to_string(i)),
    );
  let named = es =>
    switch (List.zip(places, es)) {
    | Ok(es) =>
      List.map(es, ~f=((place, (label, i))) =>
        (
          List.mem(["a", "b", "c"], place, ~equal=String.equal)
          && List.mem(["", any], label, ~equal=String.equal)
            ? place : label,
          i,
        )
      )
    | Unequal_lengths => es
    };
  let entries_shown = written(entries);
  let entries = List.mapi(entries, ~f=(i, label) => (label, i + 1));
  let once = arrange(entries);
  let by_name =
    TupleEntry.in_order_of_names(
      ~place,
      ~entry=((label, _)) => entry(label),
      places,
      entries,
    );
  switch (by_name) {
  | Some(es) when !List.equal(Poly.equal, es, once) =>
    Some(
      Printf.sprintf(
        "(%s) at (%s) goes to (%s), but by the names alone to (%s)",
        entries_shown,
        written(places),
        shown(once),
        shown(es),
      ),
    )
  | Some(_)
  | None =>
    List.find_map(
      [once, named(once)],
      ~f=es => {
        let again = arrange(es);
        List.equal(Poly.equal, es, again)
          ? None
          : Some(
              Printf.sprintf(
                "(%s) at (%s) goes to (%s), and that to (%s)",
                entries_shown,
                written(places),
                shown(es),
                shown(again),
              ),
            );
      },
    )
  };
};
let arrange_once_is_enough = every =>
  each_pair(~every, all_tuples, (places, entries) =>
    Option.iter(arranged_again(places, entries), ~f=why => failf("%s", why))
  );
let random_arrange_once_is_enough = {
  open QCheck;
  let tuple = n =>
    Gen.(list_size(n, oneof_list(["c", "a", "a", "b", ...labels])));
  let gen =
    Gen.(
      int_range(2, 9)
      >>= (
        n =>
          pair(
            tuple(return(n)),
            tuple(
              oneof_weighted([(9, return(n)), (1, int_range(0, 9))]),
            ),
          )
      )
    );
  Test.make(
    ~name="Entries arranged stay as they are",
    ~count=20_000,
    make(
      ~print=
        ((places, entries)) =>
          Printf.sprintf("(%s) at (%s)", written(entries), written(places)),
      gen,
    ),
    ((places, entries)) =>
    switch (arranged_again(places, entries)) {
    | None => true
    | Some(why) => Test.fail_report(why)
    }
  );
};

/* Filling the label holes changes no answer but "not known yet", and that one
   is given only where some fill fits. With `shared_holes`, two holes at one
   place are filled alike. */
let fills = (labels: list(string)): list(list(string)) => {
  let rec go = (used, labels) =>
    switch (labels) {
    | [] => [[]]
    | ["?", ...rest] =>
      List.filter(["a", "b", "c", "_"], ~f=l =>
        !List.mem(used, l, ~equal=String.equal)
      )
      |> List.concat_map(~f=l =>
           go(String.equal(l, "_") ? used : [l, ...used], rest)
           |> List.map(~f=rest => [l, ...rest])
         )
    | [l, ...rest] => go(used, rest) |> List.map(~f=rest => [l, ...rest])
    };
  go(labels |> List.filter(~f=l => !String.equal(l, "_")), labels);
};

let fills_keep_the_answer = (~shared_holes, every) => {
  let check = (places, entries) => {
    let filled =
      List.cartesian_product(fills(places), fills(entries))
      |> List.filter(~f=((places', entries')) =>
           !shared_holes
           || List.for_all2_exn(
                List.zip_exn(places, entries),
                List.zip_exn(places', entries'),
                ~f=((l1, l2), (l1', l2')) =>
                !(String.equal(l1, "?") && String.equal(l2, "?"))
                || String.equal(l1', l2')
              )
         );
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
    switch (line_up_all(~shared_holes, places, entries)) {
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
  each_pair(~every, tuples, check);
};

/* Explicit `_=` is dropped only when a tuple has two or more entries;
   singletons and every other label stay as written. */
let entry_of_label = (label: string, value: int): TupleEntry.t(int) =>
  switch (label) {
  | "" => Unlabeled(value)
  | "_" => Labeled(IdTagged.IdTag.temp(), F.Label.explicit_non_label(), value)
  | "?" => Labeled(IdTagged.IdTag.temp(), F.Label.empty_hole(), value)
  | name => Labeled(IdTagged.IdTag.temp(), F.Label.label(name), value)
  };

let drop_explicit_nonlabel_law = () => {
  let concrete_labels = ["", "a", "b", "_", "?"];
  let rec concrete_tuples = n =>
    n == 0
      ? [[]]
      : List.concat_map(concrete_tuples(n - 1), ~f=rest =>
          List.map(concrete_labels, ~f=l => [l, ...rest])
        );
  let label_of_entry = (e: TupleEntry.t(int)): string =>
    switch (e) {
    | Unlabeled(_) => ""
    | Labeled(_, { term: ExplicitNonlabel, _ }, _) => "_"
    | Labeled(_, { term: EmptyHole, _ }, _) => "?"
    | Labeled(_, { term: Label(name), _ }, _) => name
    | Labeled(_, { term: Invalid(_) | MultiHole(_), _ }, _) => "?"
    };
  List.iter([0, 1, 2, 3], ~f=n =>
    List.iter(
      concrete_tuples(n),
      ~f=ls => {
        let es = List.mapi(ls, ~f=(i, l) => entry_of_label(l, i + 1));
        let dropped = TupleEntry.drop_explicit_nonlabel(es);
        let expected =
          n < 2 ? ls : List.map(ls, ~f=l => String.equal(l, "_") ? "" : l);
        let actual = List.map(dropped, ~f=label_of_entry);
        if (!List.equal(String.equal, expected, actual)) {
          failf(
            "drop_explicit_nonlabel (%s) gave (%s), expected (%s)",
            written(ls),
            written(actual),
            written(expected),
          );
        };
        let vals = List.map(dropped, ~f=TupleEntry.value);
        if (!List.equal(Int.equal, List.init(n, ~f=i => i + 1), vals)) {
          failf(
            "drop_explicit_nonlabel changed values on (%s)",
            written(ls),
          );
        };
      },
    )
  );
};

/* Label inference marks a tuple reordered iff arranging moved an entry, and
   lists only the newly inferred labels in arranged order. */
let derive_label_inference_info_law = every => {
  let name_of =
    fun
    | "a" => Some("a")
    | "b" => Some("b")
    | _ => None;
  let plain_tuples = n =>
    List.filter(tuples(n), ~f=ls =>
      List.for_all(ls, ~f=l =>
        List.mem(["", "a", "b"], l, ~equal=String.equal)
      )
    );
  let check = (places, entries) => {
    let indexed =
      List.mapi(entries, ~f=(i, l) => (i, l, entry_of_label(l, i)));
    let arranged =
      TupleEntry.arrange(
        ~place,
        ~entry=((_, l, _)) => entry(l),
        places,
        indexed,
      );
    let original_labels = List.map(entries, ~f=name_of);
    let (new_labels, expected_introduced) =
      List.map2_exn(
        places,
        arranged,
        ~f=(p, (_, l, e)) => {
          let inferred =
            Option.bind(name_of(p), ~f=TupleEntry.inferred_label(_, e));
          let label = Option.first_some(name_of(l), inferred);
          (label, inferred);
        },
      )
      |> List.unzip;
    let expected_introduced = List.filter_opt(expected_introduced);
    let expected_reordered =
      !
        List.equal(
          Int.equal,
          List.map(arranged, ~f=((i, _, _)) => i),
          List.init(List.length(entries), ~f=Fn.id),
        );
    switch (
      LabeledTupleHelpers.derive_label_inference_info(
        ~matched=[],
        original_labels,
        new_labels,
      )
    ) {
    | Info.MultiLabelInference({ reordered, introduced_labels, matched: _ }) =>
      if (!Bool.equal(reordered, expected_reordered)
          || !List.equal(String.equal, introduced_labels, expected_introduced)) {
        failf(
          "(%s) at (%s): got reordered=%b introduced=[%s], expected reordered=%b introduced=[%s]",
          written(entries),
          written(places),
          reordered,
          written(introduced_labels),
          expected_reordered,
          written(expected_introduced),
        );
      }
    | Info.SingletonLabelInference(_) => fail("expected MultiLabelInference")
    };
  };
  each_pair(~every, plain_tuples, check);
};

/* Tuple extension waits for unknown labels iff filling them can create a new
   overlap between the two sides. */
let extension_may_collide_law = every => {
  let ext_tuples = n =>
    List.filter(tuples(n), ~f=ls => !List.mem(ls, any, ~equal=String.equal));
  let has_new_overlap = (left, right, left', right') => {
    let filled_names = (orig, filled) =>
      List.map2_exn(orig, filled, ~f=(o, f) => (String.equal(o, "?"), f))
      |> List.filter(~f=((_, f)) =>
           List.mem(["a", "b", "c"], f, ~equal=String.equal)
         );
    let ls = filled_names(left, left');
    let rs = filled_names(right, right');
    List.exists(ls, ~f=((was_hole_l, nl)) =>
      List.exists(rs, ~f=((was_hole_r, nr)) =>
        String.equal(nl, nr) && (was_hole_l || was_hole_r)
      )
    );
  };
  let check = (left, right) => {
    let left_es = List.mapi(left, ~f=(i, l) => entry_of_label(l, i));
    let right_es = List.mapi(right, ~f=(i, l) => entry_of_label(l, i + 10));
    let actual =
      TupleEntry.extension_may_collide(
        ~label_unknown=TupleEntry.label_unknown,
        left_es,
        right_es,
      );
    let expected =
      List.exists(
        List.cartesian_product(fills(left), fills(right)),
        ~f=((left', right')) =>
        has_new_overlap(left, right, left', right')
      );
    if (!Bool.equal(actual, expected)) {
      failf(
        "extension_may_collide (%s) ... (%s) gave %b, expected %b",
        written(left),
        written(right),
        actual,
        expected,
      );
    };
  };
  each_pair(~every, ext_tuples, check);
};

/* Tuple extension keeps all unlabeled entries from both sides in order,
   deduplicates repeated labels on the right with last-binding-wins, and
   overrides matching labels with the right side's last value. */
let extension_preserves_unlabeled_and_right_wins = every => {
  let ext_labels = ["", "a", "b"];
  let rec ext_all_tuples = n =>
    n == 0
      ? [[]]
      : List.concat_map(ext_all_tuples(n - 1), ~f=rest =>
          List.map(ext_labels, ~f=l => [l, ...rest])
        );
  let ext_unique_tuples = n =>
    List.filter(ext_all_tuples(n), ~f=ls =>
      List.filter(ls, ~f=l => !String.is_empty(l))
      |> List.contains_dup(~compare=String.compare)
      |> (!)
    );
  let to_keyed = (~offset, ls) =>
    List.mapi(ls, ~f=(i, l) =>
      (String.is_empty(l) ? None : Some(l), offset + i)
    );
  let check = (left, right) => {
    let e1 = to_keyed(~offset=0, left);
    let e2 = to_keyed(~offset=10, right);
    let out = LabeledTuple.extension(e1, e2);
    let unlabeled_vals = xs =>
      List.filter_map(xs, ~f=((l, v)) =>
        Option.is_none(l) ? Some(v) : None
      );
    let expected_unlabeled = unlabeled_vals(e1) @ unlabeled_vals(e2);
    if (!List.equal(Int.equal, unlabeled_vals(out), expected_unlabeled)) {
      failf(
        "extension (%s) ... (%s) dropped or reordered unlabeled entries",
        written(left),
        written(right),
      );
    };
    let find_last = (xs, name) =>
      List.rev(xs)
      |> List.find_map(~f=((l, v)) =>
           Option.equal(String.equal, l, Some(name)) ? Some(v) : None
         );
    List.iter(
      ["a", "b"],
      ~f=name => {
        let expected =
          Option.first_some(find_last(e2, name), find_last(e1, name));
        let matches =
          List.filter_map(out, ~f=((l, v)) =>
            Option.equal(String.equal, l, Some(name)) ? Some(v) : None
          );
        switch (expected, matches) {
        | (None, []) => ()
        | (Some(v), [v']) when v == v' => ()
        | _ =>
          failf(
            "extension (%s) ... (%s) label %s mismatched",
            written(left),
            written(right),
            name,
          )
        };
      },
    );
  };
  List.iter(
    [1, 2, 3],
    ~f=n => {
      let every = n == 3 ? every : 1;
      let lefts = ext_unique_tuples(n);
      let rights = ext_all_tuples(n);
      List.iteri(lefts, ~f=(i, left) =>
        List.iteri(rights, ~f=(j, right) =>
          if ((i + j) % every == 0) {
            check(left, right);
          }
        )
      );
    },
  );
};

/* Laws of all small tuples: a quick run tries one in so many of the largest */
let laws_of_small_tuples =
  [
    test_case(
      "drop_explicit_nonlabel keeps singletons and drops `_=` on 2+ entries",
      `Quick,
      drop_explicit_nonlabel_law,
    ),
  ]
  @ List.concat_map(
      [
        (
          "Entries fit as arranged if they do in any order",
          arrange_finds_what_fits,
          11,
        ),
        (
          "Arranging gives a place that fits to as many entries as any order",
          arrange_fits_as_many_as_can,
          23,
        ),
        (
          "Entries with a repeated name go as unlabeled ones",
          repeated_names_say_nothing,
          17,
        ),
        (
          "Entries arranged stay as they are: all small tuples",
          arrange_once_is_enough,
          43,
        ),
        /* 2782/F88 */
        (
          "Whether entries fit does not change as their label holes are filled",
          fills_keep_the_answer(~shared_holes=false),
          11,
        ),
        (
          "Nor where two holes at one place are one hole",
          fills_keep_the_answer(~shared_holes=true),
          23,
        ),
        (
          "Label inference info matches TupleEntry.arrange",
          derive_label_inference_info_law,
          5,
        ),
        (
          "extension_may_collide matches all valid fills of label holes",
          extension_may_collide_law,
          11,
        ),
        (
          "LabeledTuple.extension keeps unlabeled entries and right-wins",
          extension_preserves_unlabeled_and_right_wins,
          1,
        ),
      ],
      ~f=((name, law, quick)) =>
      [
        test_case(name, `Quick, () => law(quick)),
        test_case(name ++ ", every pair", `Slow, () => law(1)),
      ]
    );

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
      "a label twice, which no place has, moves no entry",
      ["", any, "", any],
      ["a", "a", any, any],
      [1, 2, 3, 4],
    ),
    /* Comment 5068607121 on #3687 */
    test_arrange(
      "nor beside two places without a label",
      ["", "", any],
      ["a", "a", any],
      [1, 2, 3],
    ),
    test_arrange(
      "nor one at whose place another entry is written",
      ["", "", "a"],
      ["a", "a", any],
      [1, 2, 3],
    ),
    test_arrange(
      "nor does one that is left over beside its place",
      ["a", "", any],
      ["a", "a", any],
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
      [1, 4, 3, 2, 5],
    ),
    test_arrange(
      "A label's place goes to an entry without a label, not another one's",
      ["a", any],
      ["b", ""],
      [2, 1],
    ),
    test_arrange(
      "A place without a label leaves the entries the labels need",
      [any, "a"],
      ["", "b"],
      [2, 1],
    ),
    /* 2782/F127: a mistyped label, which has no place of its own */
    test_arrange(
      "A label that fits nowhere moves no other entry",
      ["a", ""],
      ["b", ""],
      [1, 2],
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
    /* 2782/F114 */
    test_arrange(
      "Of a repeated label, the entry at its place stays there",
      ["", "a"],
      ["a", "a"],
      [1, 2],
    ),
    QCheck_alcotest.to_alcotest(random_arrange_once_is_enough),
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
  ]
  @ laws_of_small_tuples,
);

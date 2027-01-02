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
/* Arrangement needs equal lengths. Extension also takes unequal lengths
   and empty tuples. Sample only the pairs with a side of length three. */
let each_pair =
    (~every, ~same_length=true, tuples: int => list(list(string)), check) => {
  let sizes = same_length ? [1, 2, 3] : [0, 1, 2, 3];
  List.iter(sizes, ~f=n =>
    List.iter(
      same_length ? [n] : sizes,
      ~f=m => {
        let every = max(n, m) == 3 ? every : 1;
        let right = tuples(m);
        List.iteri(tuples(n), ~f=(i, places) =>
          List.iteri(right, ~f=(j, entries) =>
            if ((i + j) % every == 0) {
              check(places, entries);
            }
          )
        );
      },
    )
  );
};
let written = String.concat(~sep=", ");

let line_up_all =
    (~shared_holes=false, places: list(string), entries: list(string)) => {
  let ps = List.map(places, ~f=place);
  /* A shared hole is a copy of one site. The independent case
     draws two different sites, even at the same tuple position. */
  let es =
    List.map2_exn(List.zip_exn(places, entries), ps, ~f=((p, e), site) =>
      shared_holes && String.equal(p, "?") && String.equal(e, "?")
        ? site : entry(e)
    );
  TupleEntry.line_up_all(~shared_holes, ps, es);
};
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

/* Filling the label holes changes no answer but "not known yet", and that one
   is given only where some fill fits. With `shared_holes`, two holes at one
   place are filled alike. */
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

let entry_of_label = (label: string, value: int): TupleEntry.t(int) =>
  switch (label) {
  | "" => Unlabeled(value)
  | "_" => Labeled(IdTagged.IdTag.temp(), F.Label.explicit_non_label(), value)
  | "?" => Labeled(IdTagged.IdTag.temp(), F.Label.empty_hole(), value)
  | name => Labeled(IdTagged.IdTag.temp(), F.Label.label(name), value)
  };
let entries_of_labels = List.mapi(~f=(i, l) => entry_of_label(l, i));

/* PROPERTY. A tuple of several entries loses each `_=`. A single entry keeps it,
   as there would be no tuple without. Only a dropped label calls on_drop. */
let loses_nonlabels =
    (~on_drop, before: list(TupleEntry.t(int)), after): bool => {
  let several = List.length(before) > 1;
  let shown = e =>
    TupleEntry.(label_status(e), is_explicit_nonlabel(e), value(e));
  Poly.equal(
    List.map(after, ~f=shown),
    List.map(before, ~f=e =>
      several && TupleEntry.is_explicit_nonlabel(e)
        ? shown(Unlabeled(on_drop(TupleEntry.value(e)))) : shown(e)
    ),
  );
};
let drop_explicit_nonlabel_law = () =>
  List.concat_map([0, 1, 2, 3], ~f=all_tuples)
  /* Here only `_=` matters, so even "any" can stand for a written name. */
  |> List.iter(~f=ls => {
       let entries = entries_of_labels(ls);
       let check = on_drop =>
         loses_nonlabels(
           ~on_drop,
           entries,
           TupleEntry.drop_explicit_nonlabel(~on_drop, entries),
         );
       if (!check(Fn.id) || !check(i => i + 1)) {
         failf("(%s)", written(ls));
       };
     });

/* Distinct names and plain entries, as option(string) represents them. */
let named = n =>
  List.filter(
    tuples(n),
    ~f=
      List.for_all(~f=l => List.mem(["", "a", "b"], l, ~equal=String.equal)),
  );

/* PROPERTY. Label inference says that a tuple is reordered exactly if arranging it
   moved an entry, and lists the matched values and new labels in field order. */
let says_what_changed = (~order, ~ids, ~inferred, info): bool =>
  switch (info) {
  | Info.MultiLabelInference({ reordered, introduced_labels, matched }) =>
    Bool.equal(reordered, !List.is_sorted(order, ~compare=Int.compare))
    && List.equal(Id.equal, matched, ids)
    && List.equal(String.equal, introduced_labels, inferred)
  | SingletonLabelInference(_) => false
  };
let label_inference_law = every => {
  let name = l => String.is_empty(l) ? None : Some(l);
  let check = (places, entries) => {
    let arranged =
      arrange(places, List.mapi(entries, ~f=(i, l) => (l, (i, l))));
    /* What an entry gets at a place: the place's label, if it has none */
    let inferred =
      List.map2_exn(places, arranged, ~f=(place, (_, l)) =>
        String.is_empty(l) ? name(place) : None
      );
    let ids = List.map(arranged, ~f=_ => Id.mk());
    let info =
      LabeledTupleHelpers.derive_label_inference_info(
        ~matched=ids,
        List.map(entries, ~f=name),
        List.map2_exn(arranged, inferred, ~f=((_, l), inferred) =>
          Option.first_some(name(l), inferred)
        ),
      );
    if (!
          says_what_changed(
            ~order=List.map(arranged, ~f=fst),
            ~ids,
            ~inferred=List.filter_opt(inferred),
            info,
          )) {
      failf("(%s) at (%s)", written(entries), written(places));
    };
  };
  each_pair(~every, named, check);
};

/* PROPERTY. An extension waits exactly if its label holes can be filled so that the
   two tuples share a label that they do not share as they are. */
let may_come_to_share = (left: list(string), right: list(string)): bool => {
  let shared = (left, right) =>
    List.count(left, ~f=l =>
      List.mem(["a", "b", "c"], l, ~equal=String.equal)
      && List.mem(right, l, ~equal=String.equal)
    );
  List.cartesian_product(fills(left), fills(right))
  |> List.exists(~f=((left', right')) =>
       shared(left', right') > shared(left, right)
     );
};
let extension_may_collide_law = every =>
  each_pair(
    ~every,
    ~same_length=false,
    n =>
      List.filter(tuples(n), ~f=ls =>
        !List.mem(ls, any, ~equal=String.equal)
      ),
    (left, right) => {
      let waits =
        TupleEntry.extension_may_collide(
          ~label_unknown=TupleEntry.label_unknown,
          entries_of_labels(left),
          entries_of_labels(right),
        );
      if (!Bool.equal(waits, may_come_to_share(left, right))) {
        failf(
          "(%s) ... (%s) %s",
          written(left),
          written(right),
          waits ? "waits" : "does not wait",
        );
      };
    },
  );

/* PROPERTY. A tuple extended has its entries in their places and then the other's
   that are new. Under a label of both it has the other's value. */
let is_extension = (~left, ~right, out: list((option(string), int))) => {
  let has = (entries, label) =>
    List.Assoc.mem(entries, Some(label), ~equal=Poly.equal);
  let is_new = ((label, _)) => !Option.exists(label, ~f=has(left));
  let value_of = ((label, v)) =>
    Option.is_some(label)
      ? List.Assoc.find(right, label, ~equal=Poly.equal)
        |> Option.value(~default=v)
      : v;
  Poly.equal(
    out,
    List.map(left, ~f=((label, _) as entry) => (label, value_of(entry)))
    @ List.filter(right, ~f=is_new),
  );
};
let extension_law = every => {
  let numbered = (~from) =>
    List.mapi(~f=(i, l) =>
      (String.is_empty(l) ? None : Some(l), from + i)
    );
  each_pair(
    ~every,
    ~same_length=false,
    named,
    (left, right) => {
      let (l, r) = (numbered(~from=0, left), numbered(~from=10, right));
      if (!is_extension(~left=l, ~right=r, LabeledTuple.extension(l, r))) {
        failf("(%s) ... (%s)", written(left), written(right));
      };
    },
  );
};

/* Laws of all small tuples: a quick run tries one in so many of the largest */
let laws_of_small_tuples =
  [
    test_case(
      "A tuple of several entries loses each `_=`, a single one keeps it",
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
          "Label inference says what arranging a tuple changed",
          label_inference_law,
          5,
        ),
        (
          "An extension waits if filling label holes may join two entries",
          extension_may_collide_law,
          11,
        ),
        (
          "A tuple extended has its entries, then the new ones",
          extension_law,
          1,
        ),
      ],
      ~f=((name, law, quick)) =>
      [
        test_case(name, `Quick, () => law(quick)),
        test_case(name ++ ", every pair", `Slow, () => law(1)),
      ]
    );

/* Dropping _= in a value preserves the fit against every kind of slot,
   regardless of what expression fills the field. */
let same_fit_after_dropping = () => {
  let field =
    F.Exp.labeled'(F.Label.explicit_non_label(), F.Exp.empty_hole());
  let dropped =
    TupleEntry.drop_explicit_nonlabel([field, Unlabeled(F.Exp.int(2))])
    |> List.hd_exn;
  check(
    bool,
    "the marker was dropped",
    false,
    TupleEntry.is_explicit_nonlabel(dropped),
  );
  let fit = (against, e) =>
    switch (TupleEntry.line_up(against, TupleEntry.value_claim(e))) {
    | Agree(_) => "agrees"
    | Differ => "differs"
    | NotKnownYet(_) => "waits"
    };
  List.iter(labels, ~f=l =>
    check(string, l, fit(place(l), field), fit(place(l), dropped))
  );
};

let tests = (
  "LabeledTuple",
  [
    test_case(
      "A value has no open slot after dropping _=",
      `Quick,
      same_fit_after_dropping,
    ),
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

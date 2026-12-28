open Haz3lcore;

/* A probe sits on a whole term, whatever was edited around it, so what is saved
   says where it is. */

module Order = Test_TypingOrder;

/* --- The properties --- */

let term = Order.probe_term;
let probes = (z: Zipper.t) => z.refractors.manuals;

/* Each probe is on a piece by which its term is known: samples are kept so. */
let sits_on_whole_terms = (z: Zipper.t): bool => {
  let { terms, _ }: MakeTerm.t = MakeTerm.go(Zipper.unselect_and_zip(z));
  List.for_all(probes(z), ~f=((id, _)) =>
    switch (Id.Map.find(terms, id)) {
    | None => false
    | Some(term) =>
      Id.equal(Language.Any.rep_id(term), id)
      /* The editor puts these on the value next (move_probes_to_values). */
      || Option.is_some(Language.Any.value_at_eq(id, term))
    }
  );
};

/* Saving and loading gives the same program. */
let loads_the_same_term = (z, loaded): bool =>
  Test_MenhirFuzz.equal_terms(term(z), term(loaded));

/* It has as many probes, and they are saved at the same places again. */
let loads_the_same_probes = (z, loaded): bool =>
  List.length(probes(z)) == List.length(probes(loaded))
  && String.equal(MarkerParse.to_text(z), MarkerParse.to_text(loaded));

/* --- The programs and edits --- */

/* A place or a range in the text is in thousandths of its length. */
type edit =
  | Probe(int, int)
  | Statics(int, int)
  | Wrap(int, int, string)
  | Insert(int, string)
  | Delete(int, int);

let show_edit =
  fun
  | Probe(a, b) => Printf.sprintf("probe %d-%d", a, b)
  | Statics(a, b) => Printf.sprintf("statics %d-%d", a, b)
  | Wrap(a, b, s) => Printf.sprintf("wrap %d-%d in %s", a, b, s)
  | Insert(a, s) => Printf.sprintf("insert %S at %d", s, a)
  | Delete(a, b) => Printf.sprintf("delete %d-%d", a, b);

type case = {
  text: string,
  edits: list(edit),
};

let cases = {
  open QCheck.Gen;
  let at = int_bound(1000);
  /* Often the whole text, so that brackets go around all of a pair */
  let range = oneof_weighted([(2, return((0, 1000))), (3, pair(at, at))]);
  let edit =
    oneof_weighted([
      (4, range >|= (((a, b)) => Probe(a, b))),
      (1, range >|= (((a, b)) => Statics(a, b))),
      (
        4,
        map2(
          ((a, b), s) => Wrap(a, b, s),
          range,
          oneof_list(["[", "(", "{"]),
        ),
      ),
      (
        2,
        map2(
          (a, s) => Insert(a, s),
          at,
          oneof_list([
            " * 3",
            "-",
            ", 4",
            "; 5",
            "[",
            "]",
            " + 1",
            "::",
            "(_, 2)",
          ]),
        ),
      ),
      (1, range >|= (((a, b)) => Delete(a, b))),
    ]);
  let gen = {
    let* size = int_range(1, 5);
    let* tree = Order.gen_tree(E, size);
    let* pair_or_items =
      oneof_list(["%", "%, 2", "a, b, %", "1; %", "f(_, %)"]);
    let text =
      String.substr_replace_all(
        pair_or_items,
        ~pattern="%",
        ~with_=Order.text_of(tree),
      );
    let+ edits = list_size(int_range(1, 5), edit);
    {
      text,
      edits: [Probe(0, 1000), ...edits],
    };
  };
  QCheck.make(
    gen,
    ~print=
      ({ text, edits }) =>
        text
        ++ ": "
        ++ String.concat(~sep="; ", List.map(edits, ~f=show_edit)),
    ~shrink=
      ({ text, edits }) =>
        QCheck.Iter.map(
          edits =>
            {
              text,
              edits,
            },
          QCheck.Shrink.list(edits),
        ),
  );
};

let perform = (z, a) =>
  Test_Editing.perform_one(a, z) |> Result.ok |> Option.value(~default=z);

let select = (a, b, z) => {
  let length = String.length(Order.print(Zipper.zip(z)));
  let (a, b) = (min(a, b) * length / 1000, max(a, b) * length / 1000);
  Order.select_until(a, b, Order.move_to(a, z));
};

let edited = (z, edit) =>
  switch (edit) {
  | Probe(a, b) => perform(select(a, b, z), Probe(ToggleManual))
  | Statics(a, b) => perform(select(a, b, z), Probe(ToggleStatics))
  | Wrap(a, b, s) => perform(select(a, b, z), Insert(s))
  | Insert(a, s) => Order.enter(Typed, Zipper.unselect(select(a, a, z)), s)
  | Delete(a, b) =>
    perform(select(a, b, z), Destruct(Local(Left, ByChar)))
  };

/* --- The law --- */

let without_probes = z => perform(z, Probe(RemoveAll));
let reload = z => Order.load_probe(MarkerParse.to_text(z));

/* The `)` of an invocation closes a `(` that is left open in it, and a word where
   an operator should be, as in `a t b`, is read by what is beside it. */
let has_all_delimiters = z => {
  let seg = Zipper.zip(z);
  let rec has_word_between = (seg: Segment.t) =>
    List.exists(Segment.tiles(seg), ~f=(t: Tile.t) =>
      switch (t.form) {
      | TokInfix(_) => true
      | Tok(_)
      | Compound(_) => List.exists(t.children, ~f=has_word_between)
      }
    );
  Segment.deep_tile_complete(seg) && !has_word_between(seg);
};

/* Some programs with holes load otherwise without any probe: Test_TypingOrder has
   the laws of those. */
let loads_without_probes = z => {
  let plain = without_probes(z);
  loads_the_same_term(plain, reload(plain));
};

/* A deleted piece takes its probe along, but the zipper keeps the entry. */
let has_all_its_pieces = (z: Zipper.t) => {
  let { terms, _ }: MakeTerm.t = MakeTerm.go(Zipper.unselect_and_zip(z));
  List.for_all(probes(z), ~f=((id, _)) => Id.Map.mem(terms, id));
};

let saved = QuickAndSlow.aim(~minimum=1000, "states with probes saved");

let holds_after = z => {
  let z = Zipper.unselect(z);
  if (List.is_empty(probes(z))
      || !has_all_its_pieces(z)
      || !has_all_delimiters(z)
      || !loads_without_probes(z)) {
    true;
  } else {
    QuickAndSlow.reach(saved);
    let loaded = reload(z);
    let check = (property, holds) =>
      holds
      || QCheck.Test.fail_reportf(
           "%s: %s loads as %s",
           property,
           MarkerParse.to_text(z),
           MarkerParse.to_text(loaded),
         );
    check("sits_on_whole_terms", sits_on_whole_terms(z))
    && check("loads_the_same_term", loads_the_same_term(z, loaded))
    && check("loads_the_same_probes", loads_the_same_probes(z, loaded));
  };
};

let after_edits =
  QuickAndSlow.law(
    ~quick=3,
    ~count=600,
    ~aims=[saved],
    "probes are on whole terms, and saving and loading keeps them",
    cases,
    ({ text, edits }) =>
    List.fold(
      edits,
      ~init=(Zipper.unzip(Order.read_whole(text)), true),
      ~f=((z, holds), edit) => {
        let z = edited(z, edit);
        (z, holds && holds_after(z));
      },
    )
    |> snd
  );

/* --- Examples --- */

/* The first text is all selected and probed, and the brackets typed around it. */
let taken_over = [
  ("1, 2", "[", "^^probe([1, 2])"),
  ("1; 2", "{", "^^probe({1; 2})"),
  ("1, 2", "(", "(^^probe(1, 2))"),
  ("1 + 2", "[", "[^^probe(1 + 2)]"),
];

let examples =
  List.map(taken_over, ~f=((text, bracket, expected)) =>
    Alcotest.test_case(
      text ++ " in " ++ bracket,
      `Quick,
      () => {
        let z =
          List.fold(
            [Probe(0, 1000), Wrap(0, 1000, bracket)],
            ~init=Zipper.unzip(Order.read_whole(text)),
            ~f=edited,
          );
        Alcotest.(check(string))("saved", expected, MarkerParse.to_text(z));
        Alcotest.(check(bool))("loaded", true, holds_after(z));
      },
    )
  )
  @ [
    Alcotest.test_case(
      "on the comma of `f(_, 2)`",
      `Quick,
      () => {
        let z =
          Zipper.unzip(Order.read_whole("f(_, 2)"))
          |> Order.move_to(4)
          |> perform(_, Probe(ToggleManual));
        Alcotest.(check(string))(
          "saved",
          "^^probe(f(_, 2))",
          MarkerParse.to_text(z),
        );
        Alcotest.(check(bool))("loaded", true, holds_after(z));
      },
    ),
    Alcotest.test_case(
      "the probe on the list itself stays",
      `Quick,
      () => {
        /* One probe on the pair, and statics on the brackets to come */
        let z = Order.load_probe("^^statics([1, 2])");
        let comma =
          Segment.ids(Zipper.zip(z))
          |> List.find_exn(~f=id =>
               switch (Segment.find_ctx(Zipper.zip(z), id)) {
               | Some((_, _, Tile(t))) => Tile.has_label(t, [","])
               | Some((_, _, Grout(_) | Secondary(_) | Projector(_)))
               | None => false
               }
             );
        let z = ProbeTerms.settle(Zipper.add_manual(comma, Probe, z));
        Alcotest.(check(string))(
          "saved",
          "^^statics([1, 2])",
          MarkerParse.to_text(z),
        );
      },
    ),
  ];

let tests = [("Probe Terms", examples @ after_edits)];

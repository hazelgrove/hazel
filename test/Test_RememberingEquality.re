open Alcotest;
open Haz3lcore;
open Language;

let elab = text =>
  switch (PersistentZipper.parse_text(~source="t", ~root=Exp, text)) {
  | None => fail("did not parse")
  | Some(z) =>
    let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
    snd(Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term));
  };

/* A deep copy, as unmarshaling a request makes one: new objects, same
   structure, same ids. */
let copy = (e: Exp.t): Exp.t =>
  Marshal.from_string(Marshal.to_string(e, []), 0);

/* Each Atom(Int(from)) changed to to_, every id kept: an edit as the
   editor makes it. */
let relit = (~from: int, ~to_: int, e: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (continue, t: Exp.t) =>
        switch (t.term) {
        | Atom(Int(n)) when Bigint.equal(n, Bigint.of_int(from)) => {
            ...t,
            term: Atom(Int(Bigint.of_int(to_))),
          }
        | _ => continue(t)
        },
    e,
  );

let program = "let f = fun x -> x + 1 in\nlet g = fun (y : Int) -> f(y) * 2 in\n(g(3), [f(1), f(2)], \"text\")";

/* (^report(21), ^ticket(411)) Over the corpus. Every program in
   hazel-programs elaborated, and every subterm of it with a copy (new
   objects, same ids), a copy under new ids, and a copy with its first
   integer literal changed. */
let corpus =
  lazy(
    ParsedCorpus.concat_map_elaborated(~f=(name, _, exp) => [(name, exp)])
  );
let subterms = (e: Exp.t): list(Exp.t) => {
  let acc = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          acc := [e, ...acc^];
          continue(e);
        },
      e,
    );
  List.rev(acc^);
};
/* the first integer literal, plus one: an edit that leaves the rest */
let bump_first_int = (e: Exp.t): Exp.t => {
  let done_ = ref(false);
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | Atom(Int(n)) when ! done_^ =>
          done_ := true;
          {
            ...e,
            term: Atom(Int(Bigint.succ(n))),
          };
        | _ => continue(e)
        },
    e,
  );
};

/* One memo per program, shared across overlapping subterms and edits.
   A false positive can reuse a stale result. A false negative loses reuse. */
let compare_program = (name, e) => {
  let remembered = Equality.syntactic_with_annotations_remembering().exp;
  let original = subterms(e);
  let variants = [
    ("a copy", copy(e)),
    ("new ids", Exp.replace_all_ids(e)),
    ("a literal edited", bump_first_int(e)),
  ];
  List.sum((module Int), variants, ~f=((how, edited)) =>
    List.fold2_exn(
      original,
      subterms(edited),
      ~init=0,
      ~f=(i, a, b) => {
        let fresh = Exp.fast_equal_with_annotations(a, b);
        let cached = remembered(a, b);
        if (!Bool.equal(fresh, cached)) {
          check(
            bool,
            Printf.sprintf("%s, %s, subterm %d", name, how, i),
            fresh,
            cached,
          );
        };
        i + 1;
      },
    )
  );
};

let decisions = () => {
  let pairs =
    List.sum((module Int), Lazy.force(corpus), ~f=((name, e)) =>
      compare_program(name, e)
    );
  check(
    bool,
    Printf.sprintf("pairs compared: %d", pairs),
    true,
    pairs > 1000,
  );
};

let tests = (
  "RememberingEquality",
  [
    test_case(
      "the corpus: remembering and fresh checks agree on every pair",
      `Slow,
      decisions,
    ),
    test_case(
      "remembering and fresh checks agree on copied and edited subterms",
      `Quick,
      () =>
      ignore(compare_program("functions and lists", elab(program)))
    ),
    test_case(
      "the reuse check's comparison of a long list literal with 200,000 elements",
      `Quick,
      () => {
        let e =
          Exp.map_term(
            ~f_exp=
              (continue, t: Exp.t) =>
                switch (t.term) {
                | ListLit((_, element_type)) => {
                    ...t,
                    term:
                      ListLit((
                        List.init(200_000, ~f=i =>
                          Exp.fresh(Atom(Int(Bigint.of_int(i))))
                        ),
                        element_type,
                      )),
                  }
                | _ => continue(t)
                },
            elab("let xs = [0] in let y = 1 in y"),
          );
        let c = copy(e);
        check(bool, "separate objects", false, phys_equal(e, c));
        check(
          bool,
          "the reuse check's comparison",
          true,
          Equality.syntactic_with_annotations_remembering().exp(e, c),
        );
      },
    ),
    test_case(
      "the reuse check's memo: one left term, a different right term later",
      `Quick,
      () => {
        /* One left term may meet several different right terms. */
        let e = elab(program);
        let c = copy(e);
        let d = relit(~from=3, ~to_=4, copy(e));
        let same = Equality.syntactic_with_annotations_remembering().exp;
        check(bool, "a copy", true, same(e, c));
        check(bool, "then an edit, ids kept", false, same(e, d));
        check(bool, "then the copy again", true, same(e, c));
        check(bool, "then a new copy", true, same(e, copy(e)));
        check(bool, "then the edit again", false, same(e, d));
      },
    ),
  ],
);

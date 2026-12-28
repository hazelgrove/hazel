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
let rec hz_files = dir =>
  Stdlib.Sys.readdir(dir)
  |> Array.to_list
  |> List.sort(~compare=String.compare)
  |> List.concat_map(~f=f => {
       let path = Filename.concat(dir, f);
       Stdlib.Sys.is_directory(path)
         ? hz_files(path) : Filename.check_suffix(f, ".hz") ? [path] : [];
     });
let corpus =
  lazy(
    switch (
      List.find(
        ~f=Stdlib.Sys.file_exists,
        ["hazel-programs", "../../../hazel-programs"],
      )
    ) {
    | None => []
    | Some(root) =>
      hz_files(root)
      |> List.filter_map(~f=file => {
           let ic = Stdlib.open_in_bin(file);
           let text =
             Stdlib.really_input_string(ic, Stdlib.in_channel_length(ic));
           Stdlib.close_in(ic);
           switch (PersistentZipper.parse_text(~source="t", ~root=Exp, text)) {
           | None => None
           | Some(z) =>
             let MakeTerm.{ term, _ } =
               MakeTerm.from_zip_for_sem(z, ~root=Exp);
             Some((
               Filename.basename(file),
               snd(
                 Statics.mk(
                   CoreSettings.on,
                   Builtins.ctx_init(Some(Int)),
                   term,
                 ),
               ),
             ));
           };
         })
    }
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

let decisions = () => {
  let old_check = (a, b) => Exp.fast_equal_with_annotations(a, b);
  let new_check = (a, b) =>
    Equality.syntactic_with_annotations_remembering().exp(a, b);
  let laxer = ref([]);
  let stricter = ref(0);
  let pairs = ref(0);
  Lazy.force(corpus)
  |> List.iter(~f=((name, e)) =>
       [
         ("a copy", copy(e)),
         ("new ids", Exp.replace_all_ids(e)),
         ("a literal edited", bump_first_int(e)),
       ]
       |> List.iter(~f=((how, e')) =>
            List.iter2_exn(
              ~f=
                (a, b) => {
                  incr(pairs);
                  let o = old_check(a, b);
                  let n = new_check(a, b);
                  if (n && !o) {
                    laxer := [name ++ ", " ++ how, ...laxer^];
                  } else if (o && !n) {
                    incr(stricter);
                  };
                },
              subterms(e),
              subterms(e'),
            )
          )
     );
  check(
    bool,
    Printf.sprintf(
      "pairs compared: %d (the remembering check stricter at %d)",
      pairs^,
      stricter^,
    ),
    true,
    pairs^ > 1000,
  );
  check(
    list(string),
    "where the remembering check reuses and the old one would not",
    [],
    laxer^,
  );
};

let tests = (
  "RememberingEquality",
  [
    test_case(
      "the corpus: the remembering reuse check is never laxer",
      `Slow,
      decisions,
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

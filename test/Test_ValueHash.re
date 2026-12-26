/* Util.ValueHash: a Merkle hash of an immutable value by its structure,
   ids included, remembered per object, and answers remembered per pair.
   Equality's ~hash_shortcut uses both, to recognize identical subterms
   without walking them and to answer a repeated comparison from memory,
   which made the eval worker's reuse check cheap (IncrEval.reuse_check).
   So the hash must never call two different values the same, and the
   hashed comparison must agree with the plain one, asked once or again. */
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

/* Exp.fast_equal with Equality's hash shortcut but not annotations: the
   structural half of the reuse check's comparison, which a hash collision
   or a wrong memo answer would show up in. */
let fast_equal_hashed =
  Equality.(
    equality(
      ~hash_shortcut=true,
      {
        ...syntactic_settings,
        ignore_parens: true,
        ignore_projectors: true,
      },
    )
  ).
    exp;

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
let edited = "let f = fun x -> x + 1 in\nlet g = fun (y : Int) -> f(y) * 3 in\n(g(3), [f(1), f(2)], \"text\")";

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

/* No two different subterms share a hash: grouped by hash, every member of
   a group is the same value as the first, ids and all. */
let census = () => {
  let groups = Stdlib.Hashtbl.create(4096);
  let hashed = ref(0);
  let collisions = ref([]);
  Lazy.force(corpus)
  |> List.iter(~f=((name, e)) =>
       [e, copy(e)]
       |> List.concat_map(~f=subterms)
       |> List.iter(~f=s =>
            switch (Util.ValueHash.hash_of(s)) {
            | None => ()
            | Some(h) =>
              incr(hashed);
              switch (Stdlib.Hashtbl.find_opt(groups, h)) {
              | None => Stdlib.Hashtbl.add(groups, h, s)
              | Some(first) =>
                if (!Poly.equal(first, s)) {
                  collisions := [name, ...collisions^];
                }
              };
            }
          )
     );
  check(
    bool,
    Printf.sprintf(
      "the corpus hashed: %d programs, %d subterms, %d distinct",
      List.length(Lazy.force(corpus)),
      hashed^,
      Stdlib.Hashtbl.length(groups),
    ),
    true,
    hashed^ > 1000,
  );
  check(
    list(string),
    "programs with two different subterms of one hash",
    [],
    collisions^,
  );
};

/* The reuse check's two answers, at every node: the hashed one-walk check
   (IncrEval.reuse_check now) and the trace check it replaced. The hashed
   one may be stricter (a reuse lost) but never laxer: wherever it says
   reuse, the old check says so too. No corner is exempt. Since 2673/F6 a
   wrapper on one side only, (e) against e, is unequal under ~annotations
   in both checks, and a pair that fast_equal accepts but whose
   annotations differ must not be reused by either. */
let decisions = () => {
  let old_check = (a, b) => Exp.fast_equal_with_annotations(a, b);
  let new_check = (a, b) => Exp.fast_equal_hashed_with_annotations(a, b);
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
      "pairs compared: %d (the hashed check stricter at %d)",
      pairs^,
      stricter^,
    ),
    true,
    pairs^ > 1000,
  );
  check(
    list(string),
    "where the hashed check reuses and the old one would not",
    [],
    laxer^,
  );
};

let tests = (
  "ValueHash",
  [
    test_case(
      "the corpus: no two different subterms share a hash",
      `Slow,
      census,
    ),
    test_case(
      "the corpus: the hashed reuse check is never laxer",
      `Slow,
      decisions,
    ),
    test_case(
      "a copy hashes the same",
      `Quick,
      () => {
        let e = elab(program);
        let c = copy(e);
        check(bool, "separate objects", false, phys_equal(e, c));
        check(bool, "same", true, Util.ValueHash.same(e, c));
      },
    ),
    test_case(
      "a different value does not",
      `Quick,
      () => {
        check(
          bool,
          "1 vs 2",
          false,
          Util.ValueHash.same([1, 2, 3], [1, 2, 4]),
        );
        check(bool, "strings", false, Util.ValueHash.same("ab", "ba"));
        check(
          bool,
          "nested",
          false,
          Util.ValueHash.same([[1], [2]], [[2], [1]]),
        );
        /* the same text elaborated twice: fresh ids, so not the same build */
        check(
          bool,
          "fresh ids",
          false,
          Util.ValueHash.same(elab(program), elab(program)),
        );
      },
    ),
    test_case(
      "floats hash by their bits, as Equality compares them",
      `Quick,
      () => {
        /* 1.0 /. x tells 0.0 from -0.0, so a reuse check must not take
           one for the other */
        check(bool, "0.0 vs -0.0", false, Util.ValueHash.same(0.0, -0.0));
        check(
          bool,
          "[0.0] vs [-0.0]",
          false,
          Util.ValueHash.same([0.0], [(-0.0)]),
        );
        check(bool, "-0.0 vs -0.0", true, Util.ValueHash.same(-0.0, -0.0));
        check(
          bool,
          "every NaN alike",
          true,
          Util.ValueHash.same(Float.nan, Float.of_string("nan")),
        );
        check(bool, "1e-9 vs 2e-9", false, Util.ValueHash.same(1e-9, 2e-9));
      },
    ),
    test_case(
      "parts that differ only in the same bit do not cancel", `Quick, () => {
      /* Each step of the hash used to be an xor and a multiply, which
         carries a difference only toward the high bits: one in bit 30 or
         31 stayed in bits 30 and 31, and a second such difference undid
         it, so (1, 1, 1) and (1 lxor 1 lsl 30, 1 lxor 1 lsl 30, 1) hashed
         alike, as did any two of the three fields, at bit 30 or 31. Every
         bit, and every two of three fields. */
      for (k in 0 to 31) {
        let f = x => x lxor 1 lsl k;
        let name = what => Printf.sprintf("bit %d, %s", k, what);
        check(
          bool,
          name("fields 1, 2"),
          false,
          Util.ValueHash.same((1, 1, 1), (f(1), f(1), 1)),
        );
        check(
          bool,
          name("fields 1, 3"),
          false,
          Util.ValueHash.same((1, 1, 1), (f(1), 1, f(1))),
        );
        check(
          bool,
          name("fields 2, 3"),
          false,
          Util.ValueHash.same((1, 1, 1), (1, f(1), f(1))),
        );
        check(
          bool,
          name("nested"),
          false,
          Util.ValueHash.same(((1, 1), 1), ((f(1), 1), f(1))),
        );
      }
    }),
    test_case(
      "a function has no hash: never the same",
      `Quick,
      () => {
        let f = (x: int) => x + 1;
        check(
          bool,
          "two closures",
          false,
          Util.ValueHash.same((1, f), (1, f)),
        );
      },
    ),
    test_case(
      "an object that is not a block has no hash: never the same",
      `Quick,
      () => {
        /* Hashed by its printed form, as it once was, a date a
           millisecond later was the same: a Date's printed form drops the
           milliseconds (2673/F27). */
        let date: Js_of_ocaml.Js.Unsafe.any =
          Js_of_ocaml.Js.Unsafe.js_expr({js|new Date(1700000000000)|js});
        let later: Js_of_ocaml.Js.Unsafe.any =
          Js_of_ocaml.Js.Unsafe.js_expr({js|new Date(1700000000001)|js});
        check(
          bool,
          "a date: no hash",
          false,
          Option.is_some(Util.ValueHash.hash_of(date)),
        );
        check(
          bool,
          "a date and one a millisecond later",
          false,
          Util.ValueHash.same((1, date), (1, later)),
        );
      },
    ),
    test_case(
      "a part with no hash, deep down: every block around it has none",
      `Quick,
      () => {
        /* The walk keeps its own stack. A part with no hash, met several
           blocks down, must leave each block on that stack with none, and
           the stack empty for the next walk; a part finished before it
           keeps its hash. */
        let hash = Util.ValueHash.hash_of;
        let h = option(pair(int, int));
        let probe = () => List.init(3, ~f=i => i + 40);
        let before = hash(probe());
        check(bool, "the probe has a hash", true, Option.is_some(before));
        let f = (x: int) => x + 1;
        let sibling = List.init(3, ~f=Fn.id);
        let inner = (2, f);
        let mid = (sibling, inner);
        let v = (1, mid);
        check(bool, "the whole: no hash", false, Option.is_some(hash(v)));
        check(
          h,
          "the next walk starts from an empty stack",
          before,
          hash(probe()),
        );
        check(bool, "the middle block", false, Option.is_some(hash(mid)));
        check(bool, "the innermost", false, Option.is_some(hash(inner)));
        check(
          bool,
          "a part finished before it",
          true,
          Option.is_some(hash(sibling)),
        );
        check(
          bool,
          "the whole, asked again",
          false,
          Option.is_some(hash(v)),
        );
        check(h, "and the stack is empty again", before, hash(probe()));
      },
    ),
    test_case(
      "a cycle has no hash, nor has any block around it",
      `Quick,
      () => {
        /* A cyclic value meets itself while it is still being walked.
           That must end the walk (not loop), leave the cycle and each
           block around it with no hash, and the stack empty. */
        let hash = Util.ValueHash.hash_of;
        let h = option(pair(int, int));
        let probe = () => List.init(3, ~f=i => i + 50);
        let before = hash(probe());
        let rec ones = [1, ...ones];
        let sibling = List.init(3, ~f=Fn.id);
        let mid = (sibling, ones);
        let v = (1, mid);
        check(
          bool,
          "around a cycle: no hash",
          false,
          Option.is_some(hash(v)),
        );
        check(
          h,
          "the next walk starts from an empty stack",
          before,
          hash(probe()),
        );
        check(bool, "the middle block", false, Option.is_some(hash(mid)));
        check(bool, "the cycle itself", false, Option.is_some(hash(ones)));
        check(
          bool,
          "a part finished before it",
          true,
          Option.is_some(hash(sibling)),
        );
        /* a cycle met first, with nothing around it */
        let rec twos = [2, ...twos];
        check(bool, "a cycle alone", false, Option.is_some(hash(twos)));
        check(bool, "asked again", false, Option.is_some(hash(twos)));
        check(h, "and the stack is empty again", before, hash(probe()));
      },
    ),
    test_case(
      "a value of any depth has a hash: a long list",
      `Quick,
      () => {
        /* An OCaml list is one block per cell, so a walk that recursed
           per block overflowed the stack on a long one, and `same` then
           answered false, at every enclosing term, every time. */
        let n = 200_000;
        let xs = List.init(n, ~f=Fn.id);
        let ys = List.init(n, ~f=Fn.id);
        let zs = List.init(n, ~f=i => i == n - 1 ? (-1) : i);
        check(bool, "separate objects", false, phys_equal(xs, ys));
        check(
          bool,
          "has a hash",
          true,
          Option.is_some(Util.ValueHash.hash_of(xs)),
        );
        check(bool, "same", true, Util.ValueHash.same(xs, ys));
        check(
          bool,
          "the last cell differs",
          false,
          Util.ValueHash.same(xs, zs),
        );
      },
    ),
    test_case(
      "the reuse check's comparison of a long list literal is by hash",
      `Quick,
      () => {
        /* `let xs = [...] in let y = 1 in y` with 200,000 elements, and a
           copy: the hash answers, so the reuse check needs no walk. */
        let e =
          Exp.map_term(
            ~f_exp=
              (continue, t: Exp.t) =>
                switch (t.term) {
                | ListLit(_) => {
                    ...t,
                    term:
                      ListLit(
                        List.init(200_000, ~f=i =>
                          Exp.fresh(Atom(Int(Bigint.of_int(i))))
                        ),
                      ),
                  }
                | _ => continue(t)
                },
            elab("let xs = [0] in let y = 1 in y"),
          );
        let c = copy(e);
        check(bool, "separate objects", false, phys_equal(e, c));
        check(bool, "same by hash", true, Util.ValueHash.same(e, c));
        check(
          bool,
          "the reuse check's comparison",
          true,
          Exp.fast_equal_hashed_with_annotations(e, c),
        );
      },
    ),
    test_case(
      "the hashed comparison agrees with fast_equal",
      `Quick,
      () => {
        let e = elab(program);
        let c = copy(e);
        let d = elab(edited);
        check(bool, "copy: plain", true, Exp.fast_equal(e, c));
        check(bool, "copy: hashed", true, fast_equal_hashed(e, c));
        check(bool, "edited: plain", false, Exp.fast_equal(e, d));
        check(bool, "edited: hashed", false, fast_equal_hashed(e, d));
        check(
          bool,
          "re-elaborated: hashed agrees with plain",
          Exp.fast_equal(e, elab(program)),
          fast_equal_hashed(e, elab(program)),
        );
        /* asked again: answered from memory, the same */
        check(bool, "copy, again", true, fast_equal_hashed(e, c));
        check(bool, "edited, again", false, fast_equal_hashed(e, d));
      },
    ),
    test_case(
      "the reuse check's memo: one left term, a different right term later",
      `Quick,
      () => {
        /* The memo lives as long as the program, so a cached elaboration
           meets a different new one in each request; an answer remembered
           for one must not be given for the next. */
        let e = elab(program);
        let c = copy(e);
        let d = relit(~from=3, ~to_=4, copy(e));
        let same = Exp.fast_equal_hashed_with_annotations;
        check(bool, "a copy", true, same(e, c));
        check(bool, "then an edit, ids kept", false, same(e, d));
        check(bool, "then the copy again", true, same(e, c));
        check(bool, "then a new copy", true, same(e, copy(e)));
        check(bool, "then the edit again", false, same(e, d));
      },
    ),
    test_case(
      "a walk cut short by an exception leaves no part unhashable",
      `Quick,
      () => {
        /* A part that throws when it is read stops the walk partway
           down, and `same` then answers false. Here a block's field
           throws the first time it is read, as a JS getter can. The
           objects on the walk's path must not stay marked as being
           walked, or they would read as a cycle and never get a hash. */
        let flaky: Js_of_ocaml.Js.Unsafe.any =
          Js_of_ocaml.Js.Unsafe.js_expr(
            {js|(function () {
  let first = true;
  const block = [0];
  Object.defineProperty(block, 1, { get: () => {
    if (first) { first = false; throw new RangeError("too deep"); }
    return 1;
  } });
  return block;
})()|js},
          );
        let inner = (2, flaky);
        let v = (1, inner);
        check(
          bool,
          "cut short: no hash",
          false,
          Option.is_some(Util.ValueHash.hash_of(v)),
        );
        check(
          bool,
          "a part on the path, asked again, has a hash",
          true,
          Option.is_some(Util.ValueHash.hash_of(inner)),
        );
        check(
          bool,
          "and so does the whole",
          true,
          Option.is_some(Util.ValueHash.hash_of(v)),
        );
      },
    ),
    test_case(
      "pairs: an answer is remembered for exactly that pair",
      `Quick,
      () => {
        let m = Util.ValueHash.Pairs.create();
        let a = List.init(2, ~f=i => i + 1);
        let b = List.init(2, ~f=i => i + 1);
        let c = List.init(2, ~f=i => i + 1);
        check(
          option(bool),
          "unknown",
          None,
          Util.ValueHash.Pairs.find(m, a, b),
        );
        Util.ValueHash.Pairs.add(m, a, b, true);
        check(
          option(bool),
          "a, b",
          Some(true),
          Util.ValueHash.Pairs.find(m, a, b),
        );
        check(
          option(bool),
          "a, c",
          None,
          Util.ValueHash.Pairs.find(m, a, c),
        );
        check(
          option(bool),
          "b, a",
          None,
          Util.ValueHash.Pairs.find(m, b, a),
        );
        Util.ValueHash.Pairs.add(m, a, c, false);
        check(
          option(bool),
          "a, c now",
          Some(false),
          Util.ValueHash.Pairs.find(m, a, c),
        );
        check(
          option(bool),
          "not an object",
          None,
          {
            Util.ValueHash.Pairs.add(m, 3, 3, true);
            Util.ValueHash.Pairs.find(m, 3, 3);
          },
        );
      },
    ),
  ],
);

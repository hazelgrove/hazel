open Alcotest;
open Haz3lcore;

/* Typing and erasing keep every piece they do not change the same object, so
   that undo entries share it (#3372). */

let parse = (~root=Language.Sort.Exp, text: string): Segment.t =>
  switch (FastParse.of_text(~root, text)) {
  | Some(seg) => seg
  | None => fail("did not parse")
  };

let key = (z: Zipper.t, a: Action.t): Zipper.t =>
  switch (
    Perform.go(
      ~settings=Language.CoreSettings.on,
      ~statics=CachedStatics.empty,
      ~syntax=CachedSyntax.init(z),
      ~root=Exp,
      a,
      {
        zipper: z,
        col_target: None,
      },
    )
  ) {
  | Ok(z) => z
  | Error(_) => fail("the action failed")
  };

let insert = (s: string): Action.t => Insert(s);
let backspace: Action.t = Destruct(Local(Left, ByChar));
let typed = (s: string): list(Action.t) =>
  List.map(Token.to_list(s), ~f=insert);

let pieces = (z: Zipper.t): Id.Map.t(Piece.t) =>
  EditIdentity.index(Zipper.unselect_and_zip(z));

let finished = (p: Piece.t): bool =>
  Option.for_all(Piece.is_tile(p), ~f=Tile.is_complete);

/* The pieces of `after` that are as they were in `before`, but another
   object. Contents are compared, with the molds: a new `let` makes the names
   after it patterns, and those pieces do change. Unfinished forms are left
   out: each key press takes them apart and joins them again. */
let remade = (before: Zipper.t, after: Zipper.t): list(Piece.t) => {
  let old = pieces(before);
  Id.Map.to_alist(pieces(after))
  |> List.filter_map(~f=((id, p)) =>
       switch (Id.Map.find(old, id)) {
       | Some(q) when !phys_equal(p, q) && Poly.equal(p, q) && finished(p) =>
         Some(p)
       | Some(_)
       | None => None
       }
     );
};

let program = "let a = (1, 2) in\nlet f = fun x -> if x then [a] else [] in\nlet c = case a | (_, y) => y end in\nf(c)";

/* The caret after the first `after` in the program, by its characters. */
let at = (after: string): Zipper.t => {
  let n =
    String.substr_index_exn(program, ~pattern=after) + String.length(after);
  let row = String.count(String.prefix(program, n), ~f=Char.equal('\n'));
  let col =
    switch (String.rindex(String.prefix(program, n), '\n')) {
    | Some(i) => n - i - 1
    | None => n
    };
  key(
    Zipper.unzip(~direction=Left, parse(program)),
    Move(
      Point(
        {
          row,
          col,
        },
        None,
      ),
    ),
  );
};

let keeps = (name: string, after: string, actions: list(Action.t)) =>
  test_case(
    name,
    `Quick,
    () => {
      let _: Zipper.t =
        List.foldi(
          actions,
          ~init=at(after),
          ~f=(i, z, a) => {
            let z' = key(z, a);
            let n = List.length(remade(z, z'));
            if (n > 0) {
              failf(
                "key press %d (%s) made %d unchanged pieces anew: %s",
                i,
                Action.show(a),
                n,
                Segment.to_string(
                  ~refractor_seg_to_seg=(rs, seg) => (rs, seg),
                  ~projector_to_segment=_ => [],
                  remade(z, z'),
                ),
              );
            };
            z';
          },
        );
      ();
    },
  );

let definition = "let new = (3, [4]) in ";

let same_relatives = (name: string, z: Zipper.t, r: Relatives.t) => {
  check(
    bool,
    name ++ ": siblings",
    true,
    phys_equal(fst(z.relatives.siblings), fst(r.siblings))
    && phys_equal(snd(z.relatives.siblings), snd(r.siblings)),
  );
  check(
    bool,
    name ++ ": around them",
    true,
    List.for_all2_exn(
      z.relatives.ancestors, r.ancestors, ~f=((a, (l, r)), (a', (l', r'))) =>
      List.for_all2_exn(
        fst(a.children) @ snd(a.children),
        fst(a'.children) @ snd(a'.children),
        ~f=phys_equal,
      )
      && phys_equal(l, l')
      && phys_equal(r, r')
    ),
  );
};

let grout = (shape: Grout.shape): Piece.t =>
  Grout({
    id: Id.mk(),
    shape,
    spaces: 0,
  });
let reboxed = (p: Piece.t): Piece.t =>
  switch (p) {
  | Tile(t) => Tile(t)
  | Grout(g) => Grout(g)
  | Secondary(w) => Secondary(w)
  | Projector(pr) => Projector(pr)
  };

/* Sharing cannot change any field, including ids and spaces on a hole. */
let exact_edit = (edited, shared) => Poly.equal(edited, shared);

/* Pieces outside the edit retain their identity, as does the list after it. */
let untouched = (left, right, shared) => {
  let (prefix, suffix) = List.split_n(shared, List.length(left));
  List.equal(phys_equal, prefix, left)
  && phys_equal(List.drop(suffix, 1), right);
};

let hole_edits = (case: Test_MapPieceIdentity.Case.t) => {
  let z = Test_MapPieceIdentity.Case.zipper(case);
  let (pre, right) = z.relatives.siblings;
  let hole = Grout.mk(Convex);
  let left = pre @ [Piece.Grout(hole)];
  let old = left @ right;
  let edited = List.map(left @ [grout(Concave), ...right], ~f=reboxed);
  let shared = Segment.shared(old, edited);
  let spaced =
    pre
    @ [
      Piece.Grout({
        ...hole,
        spaces: 1,
      }),
      ...right,
    ];
  if (!exact_edit(spaced, Segment.shared(old, spaced))
      || !exact_edit(edited, shared)) {
    QCheck.Test.fail_report("exact_edit");
  };
  if (!untouched(left, right, shared)) {
    QCheck.Test.fail_report("untouched");
  };
  true;
};

let tests = (
  "EditSharing",
  [
    keeps(
      "typing a definition between two others",
      "in\n",
      typed(definition),
    ),
    keeps(
      "erasing it again",
      "in\n",
      typed(definition)
      @ List.init(String.length(definition), ~f=_ => backspace),
    ),
    keeps("typing inside nested forms", "then [a", typed(" + (a, 1)")),
    keeps("typing in a case rule", "=> y", typed(" + 1")),
    test_case(
      "the program after the caret stays the same list",
      `Quick,
      () => {
        let z = List.fold(typed("let b"), ~init=at("in\n"), ~f=key);
        let after = (z: Zipper.t) => snd(z.relatives.siblings);
        check(
          bool,
          "same list",
          true,
          phys_equal(after(z), after(key(z, insert("c")))),
        );
      },
    ),
    test_case(
      "a pass over a settled program changes no object",
      `Quick,
      () => {
        let settled = [
          ("nested", key(at("then [a"), insert("b"))),
          (
            "unfinished",
            List.fold(typed("let b = (3"), ~init=at("in\n"), ~f=key),
          ),
        ];
        List.iter(
          settled,
          ~f=((name, z)) => {
            let r = z.relatives;
            let same = pass => same_relatives(name ++ ", " ++ pass, z);
            same("remold", Relatives.remold(r, Exp));
            same("regrout", Relatives.regrout(Left, r));
            same("reassemble", Relatives.reassemble(r));
            check(
              bool,
              name ++ ", reassociate",
              true,
              phys_equal(
                Reassociate.go(
                  ~was=Zipper.unselect_and_zip(z),
                  ~join=true,
                  ~root=Exp,
                  z,
                ),
                z,
              ),
            );
          },
        );
      },
    ),
    test_case(
      "keep: what a pass changed is new, the rest is as it was",
      `Quick,
      () => {
        let old = parse("a + (b, c) + d");
        let n = List.length(old);
        check(
          bool,
          "new constructors around the same tiles",
          true,
          phys_equal(Segment.shared(old, List.map(old, ~f=reboxed)), old),
        );
        /* replace the parentheses by a changed copy with the same id */
        let changed =
          List.map(old, ~f=p =>
            switch (p) {
            | Tile(t) when !List.is_empty(t.children) =>
              Piece.Tile({
                ...t,
                children: [parse("e")],
              })
            | p => reboxed(p)
            }
          );
        let kept = Segment.shared(old, changed);
        check(bool, "the same program", true, Segment.equal(changed, kept));
        check(
          int,
          "one new piece",
          1,
          List.count(List.zip_exn(old, kept), ~f=((p, q)) =>
            !phys_equal(p, q)
          ),
        );
        check(
          bool,
          "the tail after it is the same list",
          true,
          phys_equal(List.last_exn(old), List.last_exn(kept))
          && phys_equal(List.drop(old, n - 1), List.drop(kept, n - 1)),
        );
      },
    ),
    test_case(
      "keep: a grout added, dropped or replaced",
      `Quick,
      () => {
        let (l, r) = List.split_n(parse("a + b"), 2);
        let g = grout(Convex);
        let g' = grout(Concave);
        let without = l @ r;
        let with_ = l @ [g, ...r];
        let check_keep = (name, ~old, seg: Segment.t) => {
          let kept = Segment.shared(old, List.map(seg, ~f=reboxed));
          check(
            bool,
            name ++ ": the same program",
            true,
            Segment.equal(seg, kept),
          );
          check(
            bool,
            name ++ ": the other pieces kept",
            true,
            List.for_all(without, ~f=List.mem(kept, ~equal=phys_equal)),
          );
        };
        check_keep("added", ~old=without, with_);
        check_keep("dropped", ~old=with_, without);
        check_keep("replaced", ~old=with_, l @ [g', ...r]);
      },
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=80,
      "sharing preserves edits and the objects around them",
      Test_MapPieceIdentity.Case.arb,
      hole_edits,
    ),
);

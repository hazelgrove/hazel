open Alcotest;
open Haz3lcore;
open OutlineHarness;
module E = EntryEdit;
open E;
open Outline;
let read = CorpusUtil.seg_of;
let text = CorpusUtil.text_of;
let rows = seg => Outline.build(Outline.create(), seg);
let id = (seg, n) => List.nth_exn(flatten(rows(seg)), n).id;
let edit = (~root=Sort.Exp, seg, ids, op) =>
  switch (E.apply(~root, seg, ids, op)) {
  | Ok(change) => change
  | Error(why) => failf("%s in %s", E.describe(why), text(seg))
  };
let expect = (src, ns, op, want) => {
  let seg = read(src);
  let { program, _ } = edit(seg, List.map(ns, ~f=id(seg)), op(id(seg)));
  check(string, src, want, text(program));
};
let examples = () => {
  expect(
    "module M = {\n  let a = 1;\n      let b = 2\n} in\nM.a",
    [1],
    at => E.Move(After(at(0))),
    "module M = {\n      let b = 2\n} in\nlet a = 1 in\nM.a",
  );
  expect(
    "case 1 | 1 => let a = 1 in let b = 2 in b | _ => 0 end",
    [1],
    _ => E.Delete,
    "case 1 | 1 => let b = 2 in b | _ => 0 end",
  );
  expect(
    "case 1 | 1 => 3 | _ => let a = 1 in let b = 2 in b end",
    [1],
    at => E.Move(After(at(2))),
    "case 1 | 1 => 3 | _ => let b = 2 in let a = 1 in b end",
  );
  expect(
    "let a = 1 in # a #\n\n# b #\nlet b = 2 in\nlet c = 3 in\na",
    [1],
    at => E.Move(After(at(2))),
    "let a = 1 in # a #\nlet c = 3 in\n\n# b #\nlet b = 2 in\na",
  );
  expect(
    "module M = {\n  let x = 1;\n  let y = 2\n} in\nM.y",
    [1],
    at => E.Move(After(at(0))),
    "module M = {\n  let y = 2\n} in\nlet x = 1 in\nM.y",
  );
  expect(
    "let a = 1 in\n# b #\nlet b =\n  a in\nmodule M = {} in\n0",
    [1, 0],
    at => E.Move(Into(at(2))),
    "module M = {\n  let a = 1;\n  # b #\n  let b =\n    a\n} in\n0",
  );
  expect(
    "module M = { module N = { type T = Int; let x = 1 } } in 0",
    [2],
    at => E.Move(After(at(0))),
    "module M = { module N = { let x = 1 } } in type T = Int in 0",
  );
  expect(
    "let f = fun x -> let a = x in let b = a in b in f(1)",
    [1],
    at => E.Move(After(at(2))),
    "let f = fun x -> let b = a in let a = x in b in f(1)",
  );
  expect(
    "let x = 1 in\ntheorem t = true in\ntest x end;\nx;\n0",
    [3, 1, 2],
    at => E.Move(Before(at(0))),
    "theorem t = true in\ntest x end;\nx;\nlet x = 1 in\n0",
  );
  expect(
    "module M = { let a = 1; test true end } in 0",
    [2],
    at => E.Move(After(at(0))),
    "module M = { let a = 1 } in test true end; 0",
  );
  expect(
    "module M = {let a = 1} in 0",
    [1],
    _ => E.Delete,
    "module M = {} in 0",
  );
  expect(
    "let x = 1 in\nlet y =  in\nx",
    [1],
    at => E.Move(Before(at(0))),
    {js|let y =¿  in
let x = 1 in
x|js},
  );
};
/* A comment before a `;` goes where its item goes */
let comment_before_end = () => {
  let src = "module M = { let x = 1 # c #; let y = 2 } in 0";
  expect(src, [2], _ => E.Delete, "module M = { let x = 1 # c # } in 0");
  expect(
    src,
    [1],
    at => E.Move(After(at(2))),
    "module M = { let y = 2; let x = 1 # c # } in 0",
  );
  expect(
    src,
    [1],
    at => E.Move(After(at(0))),
    "module M = { let y = 2 } in let x = 1 # c # in 0",
  );
  expect(
    "module M = { let y = 2 } in\ntest true end # c #;\n0",
    [2],
    at => E.Move(Into(at(0))),
    "module M = { let y = 2; test true end # c # } in\n0",
  );
};
/* An empty module keeps a comment that belongs to no member */
let comment_in_empty = () => {
  expect(
    "let x = 1 in\nmodule M = {\n  # todo #\n} in\n0",
    [0],
    at => E.Move(Into(at(1))),
    "module M = {\n  # todo #\n  let x = 1\n} in\n0",
  );
  let src = "module M = {\n  let x = 1\n  # todo #\n} in\n0";
  let empty = "module M = {¿\n  # todo #\n} in\n";
  expect(src, [1], _ => E.Delete, empty ++ "0");
  expect(
    src,
    [1],
    at => E.Move(After(at(0))),
    empty ++ "let x = 1 in\n0",
  );
};
let open_end = () => {
  let seg = read("let x = 1 in\nlet y =");
  let y = id(seg, 1);
  let out = edit(seg, [y], Move(Before(id(seg, 0)))).program;
  check(bool, text(out), true, Id.equal(y, id(out, 0)));
  check(
    bool,
    "the next binding survives",
    true,
    Id.equal(id(seg, 0), id(out, 1)),
  );
  /* On one line nothing but the `in` ends the open binding. */
  let seg = Option.value_exn(CorpusUtil.typed_seg("let x = 1 in let y = 2"));
  let (x, y) = (id(seg, 0), id(seg, 1));
  List.iter(
    [
      ([y], E.Duplicate, "let x, let y, let y"),
      ([x], Move(After(y)), "let y, let x"),
    ],
    ~f=((ids, op, want)) =>
    check(string, text(seg), want, show(rows(edit(seg, ids, op).program)))
  );
};
/* The hole after the last `in` is owed in a nested block as well: without
   it the parser rejects the program. */
let nested_end = () =>
  List.iter(
    [
      ("let f = (let a = 1 in let b = 2) in\n0", 2),
      ("let f = (let b = 2) in\n0", 1),
      ("let f = (fun x -> let b = 2) in\n0", 1),
    ],
    ~f=((src, n)) => {
      let seg = Option.value_exn(CorpusUtil.typed_seg(src));
      let at = id(seg);
      List.iter(
        [E.Delete, Move(After(at(0)))],
        ~f=op => {
          let out = edit(seg, [at(n)], op).program;
          check(
            string,
            text(out),
            show(rows(read(text(out)))),
            show(rows(out)),
          );
        },
      );
    },
  );
let open_middle = () => {
  let seg =
    Test_CompletionLaw.typed(
      ~root=Exp,
      "let c = 3 in\nlet a = 1\nlet b = 2 in\nb + c",
    );
  let at = id(seg);
  let verify = (k, op, want) => {
    let out = edit(seg, [at(k)], op).program;
    check(string, text(out), want, show(rows(out)));
    check(string, "reload", want, show(rows(read(text(out)))));
  };
  verify(1, Delete, "let c, let b, result");
  verify(2, Delete, "let c, let a, result");
  verify(1, Duplicate, "let c, let a, let a, let b, result");
  verify(2, Move(Before(at(1))), "let c, let b, let a, result");
  verify(0, Move(Before(at(3))), "let a, let b, let c, result");
  let seg =
    Test_CompletionLaw.typed(
      ~root=Exp,
      "module M = {\n  let a = (1\n  let b = 2;\n  let c = 3\n} in 0",
    );
  let at = id(seg);
  List.iter(
    [E.Delete, Move(After(at(3))), Move(After(at(0)))],
    ~f=op => {
      let out = edit(seg, [at(1)], op).program;
      check(
        string,
        text(out),
        show(rows(out)),
        show(rows(read(text(out)))),
      );
    },
  );
  let seg = read("module M = { let y = 2 } in let x = print(\"a\"); 2 in x");
  let out = edit(seg, [id(seg, 2)], Move(Into(id(seg, 0)))).program;
  check(
    string,
    "group sequence",
    "module M = { let y = 2; let x = (print(\"a\"); 2) } in x",
    text(out),
  );
  check(
    string,
    text(out),
    show(rows(out)),
    show(rows(read(text(out)))),
  );
};
let refusals = () => {
  let seg = read("module M = {let x = 1} in theorem t = true in 0");
  let at = id(seg);
  let rejected = (ids, op, reason) =>
    switch (E.apply(~root=Exp, seg, ids, op)) {
    | Ok(_) => fail("unexpected edit")
    | Error(r) =>
      check(string, "refusal", E.describe(reason), E.describe(r))
    };
  let no = (ns, op, reason) => rejected(List.map(ns, ~f=at), op, reason);
  let gone = Id.mk();
  List.iter([[at(0), gone], [gone, at(0)]], ~f=ids =>
    List.iter([E.Delete, Duplicate, Move(Before(at(2)))], ~f=op =>
      rejected(ids, op, Missing)
    )
  );
  no([0], Move(Before(at(2))), AlreadyThere);
  no([0], Move(After(at(1))), InsideSelection);
  no([0, 1], Delete, NotSiblings);
  no([3], Duplicate, Result);
  no([2], Move(Into(at(0))), NoMemberForm);
  /* A declaration can be a destination without being a separate
     item. A one-row selection cannot have incompatible parents. */
  let joined = read("0 let x = 1 in x");
  check(string, "nested declaration", "result [let x]", show(rows(joined)));
  List.iter([E.Duplicate, Delete, Move(Before(id(joined, 0)))], ~f=op =>
    switch (E.apply(~root=Exp, joined, [id(joined, 1)], op)) {
    | Error(why) =>
      check(
        string,
        "embedded item",
        E.describe(Incomplete),
        E.describe(why),
      )
    | Ok(_) => fail("moved only part of an expression")
    }
  );
};

let require = (why, seg, ok) =>
  if (!ok) {
    QCheck.Test.fail_reportf("%s\n%s", why, text(seg));
  };
/* Outline and the expression printer take expression roots. Put the
   same raw member pieces under braces only for those observers. */
let laws = (root: Sort.t) => {
  let mod_root = Sort.equal(root, Mod);
  let observe = seg =>
    mod_root
      ? [Piece.mk_tile((Form.Compound(ModBody), Exp), [seg])] : seg;
  let rows = seg => Outline.build(~root, Outline.create(), seg);
  let edit = edit(~root);
  let id = (seg, k) => List.nth_exn(flatten(rows(seg)), k).id;
  let read = src => read(~root, src);
  let name = s => (mod_root ? "Mod: " : "Exp: ") ++ s;
  let generated = (~uniform=false, seed) => {
    let (_, tokens, gone) =
      Test_CompletionLaw.unfinished_members(~uniform, ~root=Exp, seed);
    let src =
      Test_CompletionLaw.Broken.text(
        ~without=seed mod 2 == 0 ? gone : [],
        tokens,
      );
    /* Include a member without braces and members omitted from the
       signature. As in unfinished_members, each occupies one line. */
    let src =
      seed mod 10 == 3 || seed mod 10 == 4
        ? "module M : { type T"
          ++ (seed mod 2 == 0 ? "" : " = Int")
          ++ "; let x : T } = {\n  module N = A;\n  type T = Int;\n  let extra = 1;\n  let x = extra\n} in\nM.x"
        : src;
    mod_root
      ? String.substr_replace_all(src, ~pattern="} in", ~with_="};") : src;
  };
  let same = (want, got) =>
    require(
      "expected " ++ text(want),
      got,
      String.equal(text(want), text(got))
      && Test_RoundtripFuzz.roundtrips(observe(got)),
    );
  /* A provisional expression head after a gap can load as a member.
     Compare the terms the editor checks, preserving parentheses. */
  let term = ps => fst(MakeTerm.from_segment_for_sem(~root, ps)).term;
  let reload = seg => {
    let loaded = read(text(seg));
    require(
      "reload",
      seg,
      String.equal(show(rows(seg)), show(rows(loaded)))
      && Language.Equality.(
           equality({
             ...syntactic_settings,
             ignore_parens: false,
           }).
             exp
         )(
           term(seg),
           term(loaded),
         )
      && Test_RoundtripFuzz.roundtrips(observe(seg)),
    );
    same(seg, loaded);
  };

  /* Count actual source pieces, including comments. A separator can change
     sides, an unfinished head can gain shards and spacing can change. */
  let rec content = (ps: Segment.t) =>
    List.concat_map(ps, ~f=p =>
      switch (p) {
      | Grout(_) => []
      | Secondary(s) when Secondary.is_comment(s) => [
          (s.id, Secondary.get_string(s.content)),
        ]
      | Secondary(_) => []
      | Projector(_) => [(Piece.id(p), "projector")]
      | Tile(_) when Piece.is_semi(p) => []
      | Tile(t) =>
        let name = List.hd_exn(Tile.label(t));
        [(t.id, name), ...List.concat_map(t.children, ~f=content)];
      }
    );
  /* Exercise a final open head in a nested expression, an omitted
     middle in, and an insertion after an open head. The visible rows
     supply identities, the source order supplies the oracle. */
  let bindings =
    QuickAndSlow.law(
      ~quick=1,
      ~count=25,
      name("edits do not take the continuation of an unfinished binding"),
      QCheck.int_bound(9999),
      n => {
        let wrap = body => "let f = (" ++ body ++ (mod_root ? ")" : ") in f");
        let a = "let a = " ++ Int.to_string(n);
        let exercise = (body, k, op, want) => {
          let seg = Test_CompletionLaw.typed(~root, wrap(body));
          let f = List.hd_exn(rows(seg));
          let at = j => List.nth_exn(f.children, j).id;
          let out = edit(seg, [at(k)], op(at)).program;
          let after = List.hd_exn(rows(out));
          require(
            "child order in " ++ text(seg),
            out,
            List.equal(
              Id.equal,
              List.map(want, ~f=at),
              List.map(after.children, ~f=r => r.id),
            ),
          );
          reload(out);
        };
        exercise(a ++ "\nlet b = 2 in b", 0, _ => Delete, [1]);
        exercise(
          a ++ " in let b = 2",
          0,
          at => Move(After(at(1))),
          [1, 0],
        );
        exercise(a ++ " in let b = 2", 1, _ => Delete, [0]);
        true;
      },
    );
  let conservation =
    QuickAndSlow.law(
      ~quick=1,
      ~count=90,
      name(
        "an unfinished member edit conserves every content piece and comment",
      ),
      QCheck.int_bound(0xffffff),
      seed => {
        module C = Test_CompletionLaw;
        let (names, tokens, gone) =
          C.unfinished_members(~editing=true, ~root, seed);
        let src = C.Broken.text(~without=gone, tokens);
        let seg = C.typed(~root, src);
        let m = List.hd_exn(rows(seg));
        let before = content(seg);
        let verify = (id, op, expected, spelling) => {
          let out = edit(seg, [id], op).program;
          let old = Id.Set.of_list(List.map(before, ~f=fst));
          let got = content(out);
          let original =
            List.filter(got, ~f=((i, _)) => Id.Set.mem(old, i));
          let describe = ps =>
            String.concat(
              ~sep=" ",
              List.map(ps, ~f=((i, t)) =>
                String.prefix(Id.to_string(i), 5) ++ t
              ),
            );
          require(
            "lost, repeated or reordered content in "
            ++ src
            ++ "\nwant "
            ++ describe(spelling)
            ++ "\ngot "
            ++ describe(got),
            out,
            List.equal(
              (a, b) => Id.equal(fst(a), fst(b)),
              expected,
              original,
            )
            && List.equal(
                 String.equal,
                 List.map(spelling, ~f=snd),
                 List.map(got, ~f=snd),
               )
            && !List.contains_dup(List.map(got, ~f=fst), ~compare=Id.compare),
          );
          reload(out);
        };
        /* The generator labels both edges of the member list, independently
           of the parser's idea of where a definition ends. */
        let split = (xs, marker) =>
          List.split_while(xs, ~f=((_, s)) => !String.equal(s, marker));
        let (inside, after) = split(before, "# footer #");
        let after = List.tl_exn(after);
        let (module_, tail) =
          List.split_n(before, List.length(before) - List.length(after));
        switch (names, m.children) {
        | ([], []) =>
          let x = List.nth_exn(rows(seg), 1);
          verify(x.id, Move(Into(m.id)), before, before);
        | ([_, ..._], [a, ...others]) =>
          let (prefix, body) = split(inside, "# above #");
          let (taken, rest) =
            switch (others) {
            | [] => (body, [])
            | [b, ..._] =>
              List.split_while(body, ~f=((i, _)) => !Id.equal(i, b.id))
            };
          let keep = prefix @ rest @ List.drop(before, List.length(inside));
          let moved =
            prefix @ rest @ [List.last_exn(module_)] @ taken @ tail;
          verify(a.id, Delete, keep, keep);
          verify(
            a.id,
            Duplicate,
            before,
            prefix
            @ taken
            @ taken
            @ rest
            @ List.drop(before, List.length(inside)),
          );
          verify(a.id, Move(After(m.id)), moved, moved);
        | ([], [_, ..._])
        | ([_, ..._], []) => QCheck.Test.fail_report(src)
        };
        true;
      },
    );
  /* A missing closer may be supplied on the trip. Every original
     content piece and comment must still return in order, with its id. */
  let same_content = (seg, out) =>
    List.equal(
      ((i, s), (j, t)) => Id.equal(i, j) && String.equal(s, t),
      content(seg),
      content(out),
    );

  /* A crossing loses one separator. A definition moved to expression
     scope loses its own, and removing the last member removes the one
     before it. A new boundary gets a semicolon where one was missing. */
  let replace_gap = (lines, move, neighbour) => {
    let last = neighbour < move;
    let (left, right) = last ? (neighbour, move) : (move, neighbour);
    if ((last || !mod_root)
        && String.is_prefix(
             String.lstrip(lines[right]),
             ~prefix=Token.concave_hole_marker,
           )) {
      lines[right] =
        String.substr_replace_first(
          lines[right],
          ~pattern=Token.concave_hole_marker,
          ~with_="",
        );
      let previous = lines[left];
      lines[left] = (
        switch (String.lsplit2(previous, ~on='#')) {
        | Some((before, comment)) when last =>
          let code = String.rstrip(before);
          code
          ++ ";"
          ++ String.drop_prefix(before, String.length(code))
          ++ "#"
          ++ comment;
        | _ => previous ++ ";"
        }
      );
    };
  };

  /* The generated members each have one line. Read the indentation
     from its spaces, since an operator hole can precede the head. */
  let returned_text = (seg, completed, arrival) => {
    let lines = Array.of_list(String.split(text(completed), ~on='\n'));
    /* A member edit must leave even an unfinished signature alone. */
    lines[0] = List.hd_exn(String.split(text(seg), ~on='\n'));
    Option.iter(
      arrival,
      ~f=((uniform, moved, neighbour)) => {
        let measured =
          Measured.of_segment(completed, Id.Map.empty, Id.Map.empty);
        let row = id =>
          Option.value_exn(Measured.find_by_id(id, measured)).origin.row;
        let (move, other) = (row(moved), row(neighbour));
        if (!uniform) {
          let indent = String.take_while(lines[other], ~f=Char.equal(' '));
          lines[move] =
            indent ++ String.lstrip(lines[move], ~drop=Char.equal(' '));
        };
        replace_gap(lines, move, other);
      },
    );
    String.concat(~sep="\n", Array.to_list(lines));
  };

  /* The editor hides the operator hole marking an omitted semicolon.
     Its side of a comment or newline can change. It must remain a
     member boundary, and all written spaces and comments must agree. */
  let visible =
    String.substr_replace_all(
      ~pattern=Token.concave_hole_marker,
      ~with_="",
      _,
    );
  let back = (~arrival=?, unfinished, seg, out) => {
    require("content from " ++ text(seg), out, same_content(seg, out));
    let completed =
      if (List.is_empty(Segment.global_missing_shards(seg))) {
        seg;
      } else {
        QuickAndSlow.reach(unfinished);
        SpaceNormalize.go(fst(MakeTerm.semantic_segment(~root, seg)));
      };
    let expected = returned_text(seg, completed, arrival);
    let actual = text(out);
    require(
      "from " ++ text(seg) ++ "\nexpected " ++ expected,
      out,
      String.length(expected) == String.length(actual)
      && String.equal(visible(expected), visible(actual))
      && Test_RoundtripFuzz.roundtrips(observe(out)),
    );
    require(
      "round trip from " ++ text(seg),
      out,
      Language.Equality.syntactic.exp(term(seg), term(out))
      && String.equal(show(rows(seg)), show(rows(out))),
    );
  };
  let draw = (~uniform=false, seed) =>
    Test_CompletionLaw.typed(~root, generated(~uniform, seed));
  let unfinished = QuickAndSlow.aim(~minimum=1, "unfinished returns");
  let members =
    QuickAndSlow.law(
      ~aims=[unfinished],
      ~quick=1,
      ~count=120,
      name("reorder members, keep siblings and reload, then move back"),
      QCheck.int_bound(0xffffff),
      seed => {
        let src = generated(seed);
        let seg = draw(seed);
        let m = List.hd_exn(rows(seg));
        let rest = List.tl_exn(rows(seg));
        switch (m.children) {
        | [a, b, ...others] =>
          let out = edit(seg, [a.id], Move(After(b.id))).program;
          let expected = [
            {
              ...m,
              children: [b, a, ...others],
            },
            ...rest,
          ];
          require(
            "order " ++ show(expected),
            out,
            List.equal(
              Id.equal,
              List.map(flatten(expected), ~f=r => r.id),
              List.map(flatten(rows(out)), ~f=r => r.id),
            ),
          );
          let piece = (s, id) => {
            let (_, _, p) = Option.value_exn(Segment.find_ctx(s, id));
            p;
          };
          /* Completion can remold a head after an unclosed operand
             from Any to Mod. An unchanged piece must still be shared.
             A changed one must already have been read that way, ids included. */
          let completed = lazy(fst(MakeTerm.semantic_segment(~root, seg)));
          List.iter(
            [a, b, ...others @ rest],
            ~f=r => {
              let old = piece(seg, r.id);
              let moved = piece(out, r.id);
              require(
                "sharing",
                out,
                phys_equal(old, moved)
                || !Piece.identical(old, moved)
                && Piece.identical(
                     piece(Lazy.force(completed), r.id),
                     moved,
                   ),
              );
            },
          );
          reload(out);
          back(
            unfinished,
            seg,
            edit(out, [a.id], Move(Before(b.id))).program,
          );
          true;
        | []
        | [_] => QCheck.Test.fail_report(src)
        };
      },
    );

  /* Copy the entire drawing, including comments, holes and the syntax
     inside projectors. Only the ids may differ. */
  let rec same_drawing = (a: Piece.t, b: Piece.t) =>
    switch (a, b) {
    | (Tile(x), Tile(y)) =>
      Tile.same_shape(x, y)
      && List.equal(List.equal(same_drawing), x.children, y.children)
    | (Secondary(x), Secondary(y)) => Poly.equal(x.content, y.content)
    | (Projector(x), Projector(y)) =>
      ProjectorCore.equal(
        same_drawing,
        {
          ...x,
          id: y.id,
        },
        y,
      )
    | _ => Piece.equal(a, b)
    };

  /* The same old id must always give the same new one, and conversely.
     A projector can share its id with a piece of its syntax. */
  let fresh_copy = (~before, original, copy) => {
    let old = Segment.IDs.all(original);
    let fresh = Segment.IDs.all(copy);
    let domain = Id.Set.of_list(Segment.IDs.all(before));
    let distinct = ids =>
      List.length(List.dedup_and_sort(ids, ~compare=Id.compare));
    let pairs =
      List.dedup_and_sort(List.zip_exn(old, fresh), ~compare=Poly.compare);
    let unique = List.length(pairs);
    unique == distinct(old)
    && unique == distinct(fresh)
    && List.for_all(fresh, ~f=id => !Id.Set.mem(domain, id));
  };

  let copies =
    QuickAndSlow.law(
      ~quick=4,
      ~count=150,
      name("fresh copy of a drawn body, deleting it restores the source"),
      QCheck_Util.arb_program(),
      e => {
        open Language;
        let pat = Pat.fresh(Var("a"));
        let seg =
          if (mod_root) {
            switch (
              of_exp(Exp.fresh(Module([Mod.fresh(ModLet(pat, e))])))
            ) {
            | [Tile({ children: [members], _ })] => members
            | _ => fail("expected a literal module from the generator")
            };
          } else {
            of_exp(Exp.fresh(Let(pat, e, Exp.fresh(Var("a")))));
          };

        let a = id(seg, 0);
        let { program, focus } = edit(seg, [a], Duplicate);
        let copy = Option.value_exn(focus);
        /* A member's value is a sibling of its head. At expression
           root the head holds the value and the result follows it. */
        let (original, suffix) =
          if (mod_root) {
            /* The outer spaces are between the row and its braces. */
            let (_, inside) = Segment.split_space_run(seg);
            let (suffix, body) = Segment.split_space_run(List.rev(inside));
            (List.rev(body), List.rev(suffix));
          } else {
            List.split_n(seg, 1);
          };
        let at =
          List.drop_while(program, ~f=p => !Id.equal(Piece.id(p), copy));
        let (drawing, after) = List.split_n(at, List.length(original));
        require(
          "whole copy",
          program,
          List.equal(same_drawing, original, drawing)
          && Segment.same_pieces(after, suffix),
        );
        require(
          "fresh ids",
          program,
          fresh_copy(~before=seg, original, drawing),
        );
        let (x, y) = (
          List.hd_exn(rows(seg)),
          List.nth_exn(rows(program), 1),
        );
        require("copy", program, String.equal(show([x]), show([y])));
        let back = edit(program, [copy], Delete).program;
        require("delete copy", back, Segment.ptr_eq(seg, back));
        true;
      },
    );

  let history =
    QuickAndSlow.law(
      ~quick=1,
      ~count=20,
      name("one undo for a selection"),
      QCheck.int_bound(9999),
      n => {
        module H = Test_Undo;
        let act = (a: Action.t): Web.Page.Update.t =>
          Globals(ActiveEditor(a));
        let boundaries = Test_RoundtripFuzz.member_boundaries;
        let count = Array.length(boundaries);
        let sep = k => mod_root ? boundaries[k mod count] : " in ";
        let code =
          Test_CompletionLaw.typed(
            ~root,
            "let x = "
            ++ Int.to_string(n)
            ++ sep(n)
            ++ "let y = x"
            ++ sep(n / count)
            ++ "let z = y"
            ++ (mod_root ? "" : " in z"),
          );
        let editor =
          Web.CellEditor.Model.mk(
            Editor.Model.mk(~root, Zipper.unzip(code)),
          );
        let slide =
          Web.ScratchMode.Scratchpad.mk_code(~name="test", ~editor, ());
        let before =
          H.with_editors(
            H.mk_model(),
            Scratch({
              current: 0,
              scratchpads: [slide],
            }),
          );
        let source = (m: Web.History.Model.t) =>
          Zipper.unselect_and_zip(
            Web.Page.Update.get_editor(m.current).editor.state.zipper,
          );
        let seg = source(before);
        require(
          "completion",
          seg,
          List.is_empty(Test_CompletionLaw.completion(~root, seg)),
        );
        let at = id(seg);
        List.iter(
          [E.Move(After(at(2))), Duplicate, Delete],
          ~f=op => {
            let after =
              H.apply(before, act(EditEntries([at(0), at(1)], op)));
            require(
              "edited",
              seg,
              !String.equal(H.text_of(before), H.text_of(after))
              && H.undo_len(after) == H.undo_len(before)
              + 1,
            );
            switch (op) {
            | Move(_) =>
              /* The ids follow the definitions, including across an
                 omitted member separator, in both views of the edit. */
              let out = source(after);
              let want = [at(2), at(0), at(1)];
              let program =
                Program.divide(~root, Program.whole(Zipper.unzip(out)));
              let check_order = (view, got) =>
                require(
                  view,
                  out,
                  List.equal(Id.equal, want, List.take(got, 3)),
                );
              check_order(
                "outline order",
                List.map(rows(out), ~f=e => e.id),
              );
              check_order(
                "cell order",
                List.map(Program.cells(program), ~f=c => c.id),
              );
            | Duplicate
            | Delete => ()
            };
            require(
              "undo",
              seg,
              Segment.equiv_mod_grout(seg, source(H.apply(after, H.undo))),
            );
          },
        );
        true;
      },
    );

  /* Keep the entire state reached by the editor fuzzer after two movable
     definitions. Even a broken, unprintable suffix must stay untouched. */
  let locality = {
    module F = Test_RoundtripFuzz;
    let programs = F.item_programs(~root);
    let states = QuickAndSlow.aim("suffix edit attempts");
    let changed = QuickAndSlow.aim(~minimum=1, "suffix state changes");
    let histories =
      QuickAndSlow.aim(~minimum=1, "histories with a changed suffix");
    let check_tail = tail => {
      let head =
        List.drop_last_exn(
          read(
            mod_root
              ? "let x = 1;\nlet y = 2;\n0" : "let x = 1 in\nlet y = 2 in\n0",
          ),
        );
      let ids =
        List.filter_map(head, ~f=p =>
          (mod_root ? MemberLines.is_member_head(p) : Segment.is_in_tile(p))
            ? Some(Piece.id(p)) : None
        );
      let out =
        edit(
          head @ tail,
          [List.hd_exn(ids)],
          Move(After(List.last_exn(ids))),
        ).
          program;
      let leading = List.take(out, List.length(head));
      let actual =
        List.filter_map(leading, ~f=p =>
          List.find(ids, ~f=Id.equal(Piece.id(p)))
        );
      require(
        "first two rows did not exchange places",
        out,
        List.length(ids) == 2 && List.equal(Id.equal, List.rev(ids), actual),
      );
      require(
        "changed suffix",
        out,
        Segment.ptr_eq(tail, List.drop(out, List.length(head))),
      );
    };
    QuickAndSlow.law(
      ~quick=1,
      ~count=60,
      ~aims=[states, changed, histories],
      name("a reorder preserves an edited suffix by identity"),
      F.edits_of(programs),
      drawing => {
        let previous = ref(None);
        let differs = ref(false);
        let observe = (_, z) => {
          Option.iter(
            previous^,
            ~f=before => {
              QuickAndSlow.reach(states);
              if (!Poly.equal(before, z)) {
                QuickAndSlow.reach(changed);
                differs := true;
              };
            },
          );
          previous := Some(z);
        };
        let (_, z) =
          F.edited(~root, ~observe, programs, ~edit=F.wide_edit, drawing);
        if (differs^) {
          QuickAndSlow.reach(histories);
        };
        check_tail(MakeTerm.semantic_source(z));
        true;
      },
    )
    @ [
      test_case(
        name("a missing operator stays beside the same space"),
        `Quick,
        () => {
          let z = CorpusUtil.typed_zipper(~root, "type T = + A + B");
          let perform = (z, a) =>
            Test_Editing.perform_one(~root, ~settings=F.settings, a, z)
            |> Result.ok
            |> Option.value_exn;
          let at =
            perform(z, Move(Point(Util.Point.mk(~row=0, ~col=14), None)));
          let after = perform(at, Insert("7"));
          let seg = MakeTerm.semantic_source(after);
          check_tail(seg);
        },
      ),
      test_case(
        name("a stray closer must not wrap the moved rows"), `Quick, () =>
        check_tail(Test_CompletionLaw.typed(~root, "0}"))
      ),
    ];
  };
  /* Out past the module, then back to the original slot. Vary the
     member, including the last, where the semicolon changes sides. */
  let crossing_open = QuickAndSlow.aim(~minimum=1, "unfinished returns");
  let returns = QuickAndSlow.aim(~minimum=180, "returns compared");
  let crossing =
    QuickAndSlow.law(
      ~aims=[returns, crossing_open],
      ~quick=1,
      ~count=90,
      name("a member out and back keeps its row, spelling and parse"),
      QCheck.int_bound(0xffffff),
      seed => {
        /* Crossing into another block adopts the destination's column.
           The trip back can restore the exact spacing of a finished
           program only when the old slot and its neighbour align. */
        let trip = (~uniform) => {
          let seg = draw(~uniform, seed);
          let m = List.hd_exn(rows(seg));
          let k = seed mod List.length(m.children);
          let a = List.nth_exn(m.children, k);
          let out = edit(seg, [a.id], Move(After(m.id))).program;
          let expected = {
            ...m,
            children: List.filter(m.children, ~f=r => !Id.equal(a.id, r.id)),
          };
          require(
            "member out",
            out,
            String.equal(
              show([expected, a]),
              show(List.take(rows(out), 2)),
            )
            && Id.equal(a.id, List.nth_exn(rows(out), 1).id),
          );
          reload(out);
          let (place, neighbour) =
            switch (List.nth(m.children, k + 1)) {
            | Some(next) => (E.Before(next.id), next.id)
            | None => (Into(m.id), List.last_exn(expected.children).id)
            };
          let returned = edit(out, [a.id], Move(place)).program;
          back(
            ~arrival=(uniform, a.id, neighbour),
            crossing_open,
            seg,
            returned,
          );
          QuickAndSlow.reach(returns);
          /* A move can add a row under its new parent before the old
             parent loses it. The same id must lead to its new path. */
          let paths = EntryPath.update(EntryPath.empty, rows(seg));
          let follow = (paths, after) => {
            let r = rows(after);
            let next = EntryPath.update(paths, r);
            let fresh = EntryPath.update(EntryPath.empty, r);
            require(
              "path of moved member",
              after,
              Poly.equal(
                EntryPath.of_piece(next, a.id),
                EntryPath.of_piece(fresh, a.id),
              ),
            );
            next;
          };
          ignore(follow(follow(paths, out), returned));
        };
        trip(~uniform=true);
        trip(~uniform=false);
        true;
      },
    );
  bindings @ conservation @ members @ crossing @ copies @ locality @ history;
};
/* A preview and its dispatch share the very same answer, even for
   duplicate, which allocates fresh ids. A later edit must invalidate it. */
let preview = () => {
  let seg = read("let x = 1 in let y = 2 in 0");
  let ids = [id(seg, 0)];
  let op = Move(After(id(seg, 1)));
  let ask = op =>
    Result.ok(E.preview(~root=Exp, seg, ids, op)) |> Option.value_exn;
  let first = ask(op);
  ignore(ask(Duplicate));
  check(
    bool,
    "reuse the preview",
    true,
    phys_equal(first, edit(seg, ids, op)),
  );
  let (changed, _) =
    CorpusUtil.edit_token(~keep_id=true, ~needle="2", ~repl="3", seg);
  ignore(ask(op));
  check(
    string,
    "new content",
    "let y = 3 in let x = 1 in 0",
    text(edit(changed, ids, op).program),
  );
  let copy = ask(Duplicate);
  check(
    bool,
    "fresh copy reused",
    true,
    phys_equal(copy, edit(seg, ids, Duplicate)),
  );
  check(
    bool,
    "fresh copy after undo",
    false,
    Option.equal(Id.equal, copy.focus, edit(seg, ids, Duplicate).focus),
  );
};

/* The inferred case is the result. A statement in its rule is editable. */
let bare_rule = () => {
  let seg = without_case("case 0 | _ => 0 end¦");
  switch (E.apply(~root=Exp, seg, [id(seg, 0)], Delete)) {
  | Error(Result) => ()
  | Error(why) => fail(E.describe(why))
  | Ok(_) => fail("deleted the result")
  };
  let seg = without_case("case 0 | _ => 0; 1 end¦");
  check(
    string,
    "a statement in the rule",
    "result [statement]",
    show(rows(seg)),
  );
  let change = edit(seg, [id(seg, 1)], Delete);
  check(
    string,
    "the following result",
    "case 0 | _ => 1 end",
    String.strip(text(change.program)),
  );
};

/* Only the copy needs space. An empty gap after a semicolon or
   after a missing operator at the start of a line is already a choice. */
let gap_missing = () => {
  let duplicate = (root, src) => {
    let seg = Test_CompletionLaw.typed(~root, src);
    let target =
      List.nth_exn(
        flatten(Outline.build(~root, Outline.create(), seg)),
        Sort.equal(root, Mod) ? 1 : 2,
      );
    let out = edit(~root, seg, [target.id], Duplicate);
    let returned =
      edit(~root, out.program, [Option.value_exn(out.focus)], Delete);
    check(string, src, text(seg), text(returned.program));
  };
  List.iter(
    [
      "let x = 0;let y = 1",
      "let x = 0\nlet y = 1",
      "let x = 0 # c #\n  let y = 1",
    ],
    ~f=src => {
      duplicate(Mod, src);
      duplicate(Exp, "module M = {\n" ++ src ++ "\n} in 0");
    },
  );
};

/* At a missing separator the following member keeps its own line,
   even when the previous member moves into another block. */
let gap_move = () => {
  let seg =
    Test_CompletionLaw.typed(
      ~root=Exp,
      "module M = {\n  let b = 1\n      let c = 2\n} in 0",
    );
  check(
    string,
    "two sibling definitions",
    "module M [let b, let c], result",
    show(rows(seg)),
  );
  let (b, c) = (id(seg, 1), id(seg, 2));
  let out = edit(seg, [b], Move(After(id(seg, 0)))).program;
  let line = program =>
    String.split_lines(
      Printer.of_segment(~holes="", ~concave_holes="", program),
    )
    |> List.find_exn(~f=s => String.is_substring(s, ~substring="let c"));
  check(string, "the row below keeps its line", line(seg), line(out));
  let returned = edit(out, [b], Move(Before(c))).program;
  check(
    string,
    "b follows c's indentation",
    "module M = {\n      let b = 1;\n      let c = 2\n} in 0",
    text(returned),
  );
};

/* The semicolon of a place can be missing. An end-of-line comment
   follows the separator again when its member returns. */
let comment_position = () => {
  let seg =
    Test_CompletionLaw.typed(
      ~root=Mod,
      "let a = 1\nlet b = 2; # c #\nlet c = 3",
    );
  let rows = Outline.build(~root=Mod, Outline.create(), seg);
  check(string, "three members", "let a, let b, let c", show(rows));
  let a = List.hd_exn(rows).id;
  let b = List.nth_exn(rows, 1).id;
  let out = edit(~root=Mod, seg, [a], Move(After(b))).program;
  let returned = edit(~root=Mod, out, [a], Move(Before(b))).program;
  check(string, "trailing comment position", text(seg), text(returned));
};

/* A blank line belongs to the following member, even at a missing
   separator. It follows that member on the way out and on return. */
let leading_blank = () => {
  let swap = (semi, above) => {
    let seg =
      Test_CompletionLaw.typed(
        ~root=Mod,
        "let a = 1" ++ semi ++ "\n" ++ above ++ "let b = 2",
      );
    let rs = Outline.build(~root=Mod, Outline.create(), seg);
    let (a, b) = (List.hd_exn(rs).id, List.nth_exn(rs, 1).id);
    let out = edit(~root=Mod, seg, [a], Move(After(b))).program;
    let visible = s => Printer.of_segment(~holes="", ~concave_holes="", s);
    check(
      string,
      "move with heading",
      above ++ "let b = 2" ++ semi ++ "\nlet a = 1",
      visible(out),
    );
    let returned = edit(~root=Mod, out, [a], Move(Before(b))).program;
    check(string, "move back", visible(seg), visible(returned));
  };
  List.iter(
    ["", ";"],
    ~f=semi => {
      swap(semi, "\n");
      swap(semi, "# header #\n");
    },
  );
};

/* A space at the end of a line must survive when the line below
   moves out of the block. */
let trailing_space = () => {
  let seg =
    Test_CompletionLaw.typed(
      ~root=Exp,
      "module M = {\n  let a = 1; \n  let b = 2;\n  let c = 3\n} in\n0",
    );
  let (m, b, c) = (id(seg, 0), id(seg, 2), id(seg, 3));
  let out = edit(seg, [b], Move(After(m))).program;
  check(
    string,
    "untouched line",
    "  let a = 1; ",
    List.nth_exn(String.split_lines(text(out)), 1),
  );
  let returned = edit(out, [b], Move(Before(c))).program;
  check(string, "return between siblings", text(seg), text(returned));
};

/* When a separator disappears at the last slot, keep the original
   spacing on both sides of it. */
let separator_space = last => {
  let src = "module M = {\n  let a = 1 ; # c #\n  let b = 2\n} in\n0";
  let seg = Test_CompletionLaw.typed(~root=Exp, src);
  let (m, a, b) = (id(seg, 0), id(seg, 1), id(seg, 2));
  let moved = last ? b : a;
  let out = edit(seg, [moved], Move(After(m))).program;
  let returned =
    edit(out, [moved], Move(last ? Into(m) : Before(b))).program;
  check(string, "back via " ++ text(out), text(seg), text(returned));
};

/* No operation on an operand may remove or duplicate the whole item. */
let expect_operand = (~root, seg, row: Outline.entry) =>
  List.iter([E.Delete, Duplicate], ~f=op =>
    check(
      bool,
      text(seg) ++ " at " ++ row.label,
      true,
      Poly.equal(E.apply(~root, seg, [row.id], op), Error(Incomplete)),
    )
  );

/* Only the parent row names the entire statement. */
let test_as_operand = () =>
  List.iter([Sort.Exp, Mod], ~f=root =>
    List.iter(
      [
        "test true end + 1; 2",
        "hint \"a\" test true end + 1; 2",
        "1 + test true end; 2",
        "test true end + test false end; 2",
      ],
      ~f=src => {
        let seg = read(~root, src);
        let stmt = List.hd_exn(Outline.build(~root, Outline.create(), seg));
        check(
          bool,
          "a nested test in " ++ src,
          true,
          !List.is_empty(stmt.children),
        );
        List.iter(stmt.children, ~f=expect_operand(~root, seg));
        let { program, _ } = edit(~root, seg, [stmt.id], Delete);
        check(string, "delete statement " ++ src, "2", text(program));
        let { program, focus } = edit(~root, seg, [stmt.id], Duplicate);
        let copy =
          List.nth_exn(Outline.build(~root, Outline.create(), program), 1);
        check(
          bool,
          "focus the copy of " ++ src,
          true,
          Option.equal(Id.equal, focus, Some(copy.id)),
        );
      },
    )
  );

/* Without an operator there can be two named rows and no parent row. */
let adjacent_tests = () => {
  let seg =
    Test_CompletionLaw.typed(~root=Exp, "test true end test false end; 2");
  let tests = List.take(rows(seg), 2);
  check(
    list(string),
    "the two operands",
    ["true", "false"],
    List.map(tests, ~f=r => r.label),
  );
  List.iter(tests, ~f=expect_operand(~root=Exp, seg));
};
/* Duplicating a statement with a leading hole focuses the copy's row id,
   not the leading grout. */
let copy_leading_hole = () => {
  let seg = Test_CompletionLaw.typed(~root=Exp, "+ 1; 2");
  let stmt = id(seg, 0);
  let { program, focus } = edit(seg, [stmt], Duplicate);
  let copied = id(program, 1);
  check(
    option(string),
    "focus matches duplicated row",
    Some(Id.to_string(copied)),
    Option.map(focus, ~f=Id.to_string),
  );
};

let tests = (
  "EntryEdit",
  [
    test_case("one preview per program", `Quick, preview),
    test_case(
      "test operand does not own its statement",
      `Quick,
      test_as_operand,
    ),
    test_case("two tests with no operator", `Quick, adjacent_tests),
    test_case(
      "duplicating a leading-hole statement focuses its row",
      `Quick,
      copy_leading_hole,
    ),
    test_case("move and delete", `Quick, examples),
    test_case("comment before the end", `Quick, comment_before_end),
    test_case("comment in an empty module", `Quick, comment_in_empty),
    test_case("open end", `Quick, open_end),
    test_case("nested end", `Quick, nested_end),
    test_case("open middle", `Quick, open_middle),
    test_case("atomic refusals", `Quick, refusals),
  ]
  @ laws(Exp)
  @ laws(Mod)
  @ [
    test_case(
      "a missing separator before blank lines",
      `Quick,
      leading_blank,
    ),
    test_case("space after the preceding semicolon", `Quick, trailing_space),
    test_case("space before a removed separator", `Quick, () =>
      separator_space(true)
    ),
    test_case("space before a converted separator", `Quick, () =>
      separator_space(false)
    ),
    test_case("bare rule", `Quick, bare_rule),
    test_case(
      "copy and delete keep a written empty gap",
      `Quick,
      gap_missing,
    ),
    test_case(
      "missing separator keeps the following indentation",
      `Quick,
      gap_move,
    ),
    test_case(
      "return a comment to its side of the separator",
      `Quick,
      comment_position,
    ),
  ],
);

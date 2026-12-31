open Haz3lcore;
open OutlineHarness;
module F = Test_RoundtripFuzz;
module P = Program;

/* Every enclosing form whose one child holds module items is a zoom
   destination. Its cut and inverse keep the exact path and caret. */
let enclosing = (seen, z: Zipper.t) =>
  List.iter(
    z.relatives.ancestors,
    ~f=((a: Ancestor.t, _)) => {
      let tile = Ancestor.zip([], a);
      let members =
        Tile.is_complete(tile)
        && List.equal(Sort.equal, Tile.mold(tile).in_, [Sort.Mod]);
      switch (P.within(a.id, z)) {
      | Some((inner, put)) when members && Poly.equal(put(inner), z) =>
        Option.iter(seen, ~f=QuickAndSlow.reach)
      | None when !members => ()
      | _ =>
        QCheck.Test.fail_reportf(
          "wrong enclosing path at %s in %s",
          Id.str8(a.id),
          text(Zipper.zip(z)),
        )
      };
    },
  );

/* No extra piece is necessary to recover a whole zipper, including its
   selections, probes and partial tokens. Every piece is owned once. */
let roundtrip = (~paths=?, z: Zipper.t, p) => {
  enclosing(paths, z);
  let keep = (id, pieces) => {
    let c = P.active(p);
    if (Id.equal(c.id, id)
        && !Poly.equal(pieces, MakeTerm.semantic_source(c.zipper))) {
      QCheck.Test.fail_reportf(
        "different written pieces in %s",
        text(Zipper.zip(z)),
      );
    };
    true;
  };
  let cs = P.cells(~keep, p);
  List.iter(
    cs,
    ~f=c => {
      let (local, segment, put) = P.editor(p, c);
      if (!Poly.equal(segment, Zipper.unselect_and_zip(local))
          || !Poly.equal(put(local), c)) {
        QCheck.Test.fail_reportf(
          "different assembled pane or border in %s",
          text(Zipper.zip(z)),
        );
      };
    },
  );
  let pieces = List.concat_map(cs, ~f=c => Zipper.zip(c.zipper));
  let copies =
    List.for_all(cs, ~f=c => Poly.equal(c.zipper.refractors, z.refractors));
  if (!(
        Poly.equal(P.join(p), z)
        && Poly.equal(pieces, Zipper.zip(z))
        && copies
      )) {
    QCheck.Test.fail_reportf("join or probes in %s", text(Zipper.zip(z)));
  };
  if (List.contains_dup(List.map(cs, ~f=c => c.id), ~compare=Id.compare)) {
    QCheck.Test.fail_reportf("duplicate cell in %s", text(Zipper.zip(z)));
  };
  switch (z.caret) {
  | Inner(_)
      when
        !
          Option.equal(
            String.equal,
            Zipper.caret_token(z),
            Zipper.caret_token(P.active(p).zipper),
          ) =>
    QCheck.Test.fail_reportf(
      "caret in another token in %s",
      text(Zipper.zip(z)),
    )
  | _ => ()
  };
};

/* Automatic probes can move to fresh pieces during a check, just as a
   manual probe on a projected term follows the new projector.
   Compare fresh targets by their position and existing targets by id. */
let probes = (old, ids, z: Zipper.t) => {
  let target = id =>
    switch (List.findi(ids, ~f=(_, key) => Id.equal(id, key))) {
    | Some((i, _)) when !Id.Set.mem(old, id) => `Fresh(i)
    | _ => `Existing(id)
    };
  let r = z.refractors;
  let entries = List.map(~f=((id, entry)) => (target(id), entry));
  let by_id = map =>
    Id.Map.keys(map)
    |> List.map(~f=target)
    |> List.sort(~compare=Poly.compare);
  (
    entries(r.manuals),
    by_id(r.multis.ids),
    by_id(r.multis.suppressed),
    entries(Id.Map.to_alist(r.multis.ephemerals))
    |> List.sort(~compare=Poly.compare),
    r.sample_focus,
    List.map(r.autoprobe_target, ~f=target),
    Option.map(r.pending_probe_cursor, ~f=List.map(~f=target)),
  );
};

/* Both ends of a selection are addresses in one measured buffer. */
let endpoints = (measured, z: Zipper.t) => (
  Zipper.Caret.point(measured, z),
  Zipper.selection_anchor_point(measured, z),
  z.selection.focus,
  z.selection.mode,
  z.selection.anchor_caret,
  z.selection.smart_rounded,
  z.caret,
);

/* Compare both executions. A fresh id may change, an old one may not.
   The two ends and direction of a selection are observable. */
let observed = (~past=[], old, z: Zipper.t) => {
  /* Measure the caret before converting projectors to text for the comparison. */
  let syntax = CachedSyntax.init(z);
  let ids = Segment.IDs.all(Zipper.zip(z));
  (
    Printer.of_segment(
      ~holes="?",
      ~concave_holes="⋯",
      ~refractors=z.refractors.manuals,
      syntax.segment,
    ),
    endpoints(syntax.measured, z),
    List.filter(ids, ~f=Id.Set.mem(old)),
    /* A probe can still refer to a newly minted piece after it is
       deleted. Keep its last position in the earlier programs. */
    probes(old, ids @ past, z),
  );
};

let perform = (~root, a, z) =>
  switch (Test_Editing.perform_one(~root, ~settings=F.settings, a, z)) {
  | Ok(z) => z
  | Error(e) =>
    QCheck.Test.fail_reportf(
      "required %s refused with %s in %s",
      Action.show(a),
      Action.Failure.show(e),
      text(Zipper.zip(z)),
    )
  };

/* Independently aim at a column in the copy and the same line in the
   whole program. Every generated edit must succeed and change the text. */
let at_value = (row, anchor, focus, z) => {
  /* The fragment can end in an in. Position it, never parse it alone. */
  let measured =
    Measured.of_segment(
      Zipper.unselect_and_zip(z),
      Id.Map.empty,
      Id.Map.empty,
    );
  let goal = Util.Point.mk(~row, ~col=9 + anchor);
  let z = Option.value_exn(Move.to_point(~measured, ~goal, z));
  let dir = anchor < focus ? Util.Direction.Right : Left;
  Fn.apply_n_times(
    ~n=abs(focus - anchor),
    z => Option.value_exn(Select.local_by_char(dir, z)),
    z,
  );
};

let outside = (except, p) =>
  P.cells(p)
  |> List.filter_map(~f=(c: P.cell) =>
       Id.equal(c.id, except)
         ? None : Some((c.id, MakeTerm.semantic_source(c.zipper)))
     );

let other_cell = ((members, above, below, (anchor, focus, op))) => {
  let root = members ? Sort.Mod : Exp;
  let sep = members ? ";\n" : " in\n";
  let line = i => "let x" ++ Int.to_string(i) ++ " = 1234" ++ sep;
  let row = above + 1;
  let source =
    seg(~root, String.concat(List.init(row + 1 + below, ~f=line)) ++ "0");
  let original = Zipper.unzip(source);
  let offered = below mod 2 == 0;
  let start =
    offered ? perform(~root, Buffer(Set(LLM("7"))), original) : original;
  if (offered && !Selection.non_empty_parsed_buffer(start.selection)) {
    QCheck.Test.fail_report("setup failed to offer 7");
  };
  let p = P.divide(~root, start);
  roundtrip(start, p);
  let c = List.nth_exn(P.cells(p), row);
  /* The raw cell starts with the line break after its predecessor. */
  let zipper = at_value(1, anchor, focus, c.zipper);
  let here =
    Option.value_exn(
      P.place(
        p,
        {
          ...c,
          zipper,
        },
      ),
    );
  let control = at_value(row, anchor, focus, original);
  let action: Action.t =
    switch (op) {
    | 0 => Insert("8")
    | 1 => Paste("56")
    | 2 => Destruct(Local(focus == 0 ? Right : Left, ByChar))
    | _ => Destruct(Local(focus == 4 ? Left : Right, ByChar))
    };
  let observe = observed(Id.Set.of_list(Segment.IDs.all(source)));
  let edit = perform(~root, action);
  let expected = edit(control);
  let actual = edit(here);
  let next = P.divide(~root, ~prefer=c.id, actual);
  roundtrip(actual, next);
  if (!Poly.equal(outside(c.id, p), outside(c.id, next))) {
    QCheck.Test.fail_report("an edit in the value changed another cell");
  };
  Poly.equal(observe(here), observe(control))
  && Poly.equal(observe(P.join(next)), observe(expected))
  && !String.equal(text(source), text(Zipper.zip(actual)));
};

let elsewhere =
  QuickAndSlow.law(
    ~quick=2,
    ~count=100,
    "an edit in another cell has the whole editor's site and surviving ids",
    QCheck.(
      quad(
        bool,
        int_bound(8),
        int_bound(8),
        triple(int_bound(4), int_bound(4), int_bound(3)),
      )
    ),
    other_cell,
  );

/* The outside text is fixed before applying the key. Recutting afterwards
   can give the edited definition a different set of neighbours. A deletion
   past the edge and edits of an indicated term (projection, completion)
   can intentionally reach outside this selection. */
let neighbours = (p, cell: P.cell, a: Action.t, result, aim) => {
  let can_delete = d =>
    !Selection.is_empty(cell.zipper.selection)
    || Option.is_some(Move.by_char(d, cell.zipper));
  let local =
    switch (a) {
    | Insert(_)
    | Paste(_) => true
    /* Perform treats Cut without a selection as Backspace. */
    | Cut => can_delete(Left)
    | Destruct(Local(d, ByChar)) => can_delete(d)
    /* Only direct text edits with a local range have this property. */
    | _ => false
    };
  if (local) {
    let (before, rest) =
      List.split_while(P.cells(p), ~f=c => !Id.equal(c.id, cell.id));
    let text = Printer.of_segment(~holes="", ~concave_holes="");
    let print = cs =>
      text(List.concat_map(cs, ~f=(c: P.cell) => Zipper.zip(c.zipper)));
    let prefix = print(before);
    let suffix = print(List.tl_exn(rest));
    if (!String.is_empty(prefix) || !String.is_empty(suffix)) {
      QuickAndSlow.reach(aim);
    };
    let edited = text(Zipper.zip(result));
    if (String.length(edited) < String.length(prefix)
        + String.length(suffix)
        || !String.is_prefix(edited, ~prefix)
        || !String.is_suffix(edited, ~suffix)) {
      QCheck.Test.fail_reportf(
        "%s changed outside [%s] [%s] [%s] to [%s]",
        Action.show(a),
        prefix,
        text(Zipper.zip(cell.zipper)),
        suffix,
        edited,
      );
    };
  };
};

/* The two independent runs share the program before each key. Compare
   the edit site exactly and the outcome before taking the next step. */
let edits = (~root) => {
  let paths = QuickAndSlow.aim(~minimum=1, "enclosing module paths");
  let compared = QuickAndSlow.aim(~minimum=100, "accepted keys");
  let refusals = QuickAndSlow.aim("refused by the whole editor");
  let local = QuickAndSlow.aim(~minimum=5, "text edits with neighbours");
  QuickAndSlow.law(
    ~quick=2,
    ~count=100,
    ~slow_cases=EditorPrograms.edits(~root, `Slow),
    ~aims=[compared, refusals, local, paths],
    "dividing keeps the whole edit and selection at " ++ Sort.show(root),
    EditorPrograms.edits(~root, `Quick),
    ((source, left, actions)) => {
      let rec step = (z, p, actions) => {
        roundtrip(~paths, z, p);
        switch (actions) {
        | [] => true
        | [a, ...rest] =>
          let c = P.active(p);
          let here = Option.value_exn(P.place(p, c));
          if (!Poly.equal(here, z)) {
            QCheck.Test.fail_report("different edit site");
          };
          let run = Test_Editing.perform_one(~root, ~settings=F.settings, a);
          switch (run(z), run(here)) {
          | (Ok(expected), Ok(actual)) =>
            let observe =
              observed(Id.Set.of_list(Segment.IDs.all(Zipper.zip(z))));
            if (!Poly.equal(observe(expected), observe(actual))) {
              QCheck.Test.fail_reportf(
                "%s in %s, whole %s, cell %s",
                Action.show(a),
                text(Zipper.zip(z)),
                text(Zipper.zip(expected)),
                text(Zipper.zip(actual)),
              );
            };
            neighbours(p, c, a, actual, local);
            QuickAndSlow.reach(compared);
            step(actual, P.divide(~root, ~prefer=c.id, actual), rest);
          | (Error(e), Error(f)) when Poly.equal(e, f) =>
            QuickAndSlow.reach(refusals);
            step(z, p, rest);
          | _ =>
            QCheck.Test.fail_reportf(
              "different refusals of %s",
              Action.show(a),
            )
          };
        };
      };
      let z = EditorPrograms.start(source, left);
      step(z, P.divide(~root, z), actions);
    },
  );
};

/* A missing delimiter should leave a reversible cut whether the
   editor has just lost the shard or has read the damaged text afresh. */
let damaged = (~root, z, n, left) => {
  let see = Test_OutlinePaths.history(~root);
  let targets = Test_CompletionScoreboard.targets(see(z));
  if (List.is_empty(targets)) {
    QCheck.Test.fail_report("no delimiter to delete");
  };
  let (token, after) = List.nth_exn(targets, n mod List.length(targets));
  let at = perform(~root, Move(Point(after, None)), z);
  let gone = perform(~root, Destruct(Local(Left, ByToken)), at);
  let src = MakeTerm.semantic_source(see(gone));
  let print = Printer.of_segment(~holes="", ~concave_holes="");
  let count = s =>
    List.count(Test_CompletionScoreboard.tokens(s), ~f=String.equal(token));
  if (count(src) >= count(MakeTerm.semantic_source(z))) {
    QCheck.Test.fail_reportf(
      "deleting %s did not change %s",
      token,
      print(src),
    );
  };
  let check = z => roundtrip(z, P.divide(~root, z));
  check(gone);
  check(EditorPrograms.start(src, left));
  check(EditorPrograms.start(seg(~root, print(src)), left));
  true;
};

/* Short inputs that the complete grammar cannot spell, or rarely
   produces together. The full run also deletes from generated items. */
let fragments = (~root) => [
  "module M = {\n  module N = {\n    let x = 1;\n    let y = 2\n  };\n  3\n}"
  ++ (Sort.equal(root, Mod) ? ";\n" : " in\n")
  ++ "M.N.x",
  "case x\n| 1 => 2\n| y => ",
  "module M = {\n  let x = 1;\n  let y = (2",
  "hint \"a\" test 1 == 2 end; test true end; 0",
];

let partition = {
  let cases = expression =>
    QCheck.(quad(bool, expression, int_bound(9999), int_bound(18)));
  QuickAndSlow.law(
    ~quick=1,
    ~count=120,
    ~parts=8,
    ~slow_cases=
      cases(
        QCheck.option(
          ~ratio=0.8,
          EditorPrograms.expressions(~size=5, ~fuel=2),
        ),
      ),
    "a cut owns each piece once, even with missing delimiters",
    cases(QCheck.always(None)),
    ((members, e, n, left)) => {
      let root = members ? Sort.Mod : Exp;
      let (source, n) =
        switch (e) {
        | Some(e) => (EditorPrograms.surround(~root, 2, e), n)
        | None =>
          let texts = fragments(~root);
          let size = List.length(texts);
          (seg(~root, List.nth_exn(texts, n mod size)), n / size);
        };
      damaged(~root, Zipper.unzip(source), n, left);
    },
  );
};

let boundary = () => {
  let z = Test_Editing.parse_with_caret("let x = 1 in¦\nlet y = 2 in y");
  let first = Piece.id(List.hd_exn(Zipper.zip(z)));
  let z = Zipper.add_manual(first, Probe, z);
  Alcotest.(check(int))(
    "probe installed",
    1,
    List.length(z.refractors.manuals),
  );
  let p = P.divide(~root=Exp, z);
  roundtrip(z, p);
  let cs = P.cells(p);
  List.iter(cs, ~f=c =>
    Alcotest.(check(bool))(
      "placing a caret keeps the probe",
      true,
      Poly.equal(Option.value_exn(P.place(p, c)).refractors, z.refractors),
    )
  );
  Alcotest.(check(int))("three cells", 3, List.length(cs));
  let second = List.nth_exn(cs, 1).id;
  Alcotest.(check(bool))(
    "first by default",
    true,
    Id.equal(P.active(p).id, List.hd_exn(cs).id),
  );
  Alcotest.(check(bool))(
    "or the requested one",
    true,
    Id.equal(P.active(P.divide(~root=Exp, ~prefer=second, z)).id, second),
  );
  Alcotest.(check(bool))(
    "an old id is refused",
    true,
    Option.is_none(
      P.place(
        p,
        {
          ...P.active(p),
          id: Id.mk(),
        },
      ),
    ),
  );
};

let comment = () => {
  let z = Test_Editing.parse_with_caret("a + b¦");
  let p =
    List.fold(
      [";", "#", "l"],
      ~init=P.divide(~root=Exp, z),
      ~f=(p, k) => {
        let c = P.active(p);
        let z =
          perform(~root=Exp, Insert(k), Option.value_exn(P.place(p, c)));
        let next = P.divide(~root=Exp, ~prefer=c.id, z);
        roundtrip(z, next);
        next;
      },
    );
  Alcotest.(check(string))(
    "inside the comment",
    "a + b;#l¦#?",
    Test_Editing.printer(P.join(p)),
  );
};
let folded_probe = () => {
  let z = Test_Editing.parse_with_caret("2¦");
  let z = perform(~root=Exp, Probe(ToggleManual), z);
  Alcotest.(check(int))(
    "probe installed",
    1,
    List.length(z.refractors.manuals),
  );
  let p = P.divide(~root=Exp, z);
  let fold = perform(~root=Exp, Project(SetIndicated(Specific(Fold))));
  let whole = fold(z);
  let cell = fold(Option.value_exn(P.place(p, P.active(p))));
  let observe = observed(Id.Set.of_list(Segment.IDs.all(Zipper.zip(z))));
  Alcotest.(check(bool))(
    "probe at same site",
    true,
    Poly.equal(observe(whole), observe(cell)),
  );
  let id = fst(List.hd_exn(cell.refractors.manuals));
  Alcotest.(check(bool))(
    "probe follows fold",
    true,
    Id.Map.mem(CachedSyntax.init(cell).projectors, id),
  );
};
let cuts = () => {
  let count = (~root, source, want) => {
    let z = Zipper.unzip(seg(~root, source));
    let p = P.divide(~root, z);
    roundtrip(z, p);
    Alcotest.(check(int))(source, want, List.length(P.cells(p)));
  };
  count(~root=Exp, "let x = 1 in let y = x + 2 in y", 3);
  count(~root=Mod, "let x = let a = 1 in a; let y = x", 2);
  count(~root=Mod, "let x = 1\nlet y = x", 2);
  count(~root=Exp, "let x = 1\nlet y = 2 in y", 3);
  count(~root=Exp, "module M = {\n let x = 1\n let y = x", 1);
};
/* The current cell contains exactly the original cells touched by the
   selection. Read their ids before selecting, including nested pieces. */
let selected_cells = (~root, before, z: Zipper.t) => {
  let cut = P.divide(~root, z);
  roundtrip(z, cut);
  let selected = Id.Set.of_list(Segment.ids(z.selection.content));
  let reached =
    List.filter(before, ~f=(c: P.cell) =>
      List.exists(
        Segment.ids(Zipper.zip(c.zipper)),
        ~f=Id.Set.mem(selected),
      )
    );
  let pieces = cs =>
    List.concat_map(cs, ~f=(c: P.cell) =>
      MakeTerm.semantic_source(c.zipper)
    );
  if (List.is_empty(reached)
      || !Poly.equal(pieces(reached), pieces([P.active(cut)]))) {
    QCheck.Test.fail_reportf(
      "selection %s, expected %s, got %s",
      text(Zipper.zip(z)),
      text(pieces(reached)),
      text(pieces([P.active(cut)])),
    );
  };
  List.length(reached);
};

let selecting = (~root) => {
  let draws = speed =>
    QCheck.(pair(EditorPrograms.edits(~root, speed), int_range(1, 24)));
  let joined = QuickAndSlow.aim(~minimum=1, "crossing a boundary");
  QuickAndSlow.law(
    ~quick=4,
    ~count=120,
    ~slow_cases=draws(`Slow),
    ~aims=[joined],
    "the active cell covers exactly the items reached at " ++ Sort.show(root),
    draws(`Quick),
    (((source, left, _), n)) => {
      let initial = EditorPrograms.start(source, left);
      let before = P.cells(P.divide(~root, initial));
      let rec grow = (select, z, n) =>
        switch (n == 0 ? None : select(z)) {
        | None => z
        | Some(z) => grow(select, z, n - 1)
        };
      List.iter([Util.Direction.Left, Right], ~f=d =>
        List.iter(
          [Zipper.select(d), Select.local_by_char(d)],
          ~f=select => {
            let z = grow(select, initial, n);
            if (Selection.is_empty(z.selection)) {
              roundtrip(z, P.divide(~root, z));
            } else if (selected_cells(~root, before, z) > 1) {
              QuickAndSlow.reach(joined);
            };
          },
        )
      );
      true;
    },
  );
};

let offer = () => {
  let initial = Test_Editing.parse_with_caret("¦let x = 1 in 0");
  let keys = z => List.map(P.cells(P.divide(~root=Exp, z)), ~f=c => c.id);
  let offered =
    perform(~root=Exp, Buffer(Set(LLM("let y = 2 in "))), initial);
  Alcotest.(check(bool))(
    "offer present",
    true,
    Selection.non_empty_parsed_buffer(offered.selection),
  );
  Alcotest.(check(bool))(
    "cell ids unchanged",
    true,
    List.equal(Id.equal, keys(initial), keys(offered)),
  );
  roundtrip(offered, P.divide(~root=Exp, offered));
  let headings = z =>
    show(Outline.build(Outline.create(), MakeTerm.semantic_source(z)));
  Alcotest.(check(string))(
    "no draft in outline",
    "x, result",
    headings(offered),
  );
  let accepted = perform(~root=Exp, Buffer(Accept), offered);
  Alcotest.(check(string))(
    "committed row",
    "y, x, result",
    headings(accepted),
  );
  Alcotest.(check(int))("committed cell", 3, List.length(keys(accepted)));
};

/* The gap of {} is a real editor too. Replacing its contents must
   preserve the brace identity, the outside and the new caret. */
let empty_body = () => {
  let z = Test_Editing.parse_with_caret("module M = {¦} in M");
  let id =
    Piece.id(Option.value_exn(Zipper.generalized_neighbor(Right, z)));
  let (empty, put) = Option.value_exn(P.within(id, z));
  Alcotest.(check(bool))("unchanged gap", true, Poly.equal(put(empty), z));
  let members = Test_Editing.parse_with_caret("let x = 1¦2");
  let filled = put(members);
  Alcotest.(check(string))(
    "written",
    "module M = {let x = 12} in M",
    text(Zipper.zip(filled)),
  );
  let (local, _) = Option.value_exn(P.within(id, filled));
  Alcotest.(check(bool))("same site", true, Poly.equal(local, members));
};

/* A stray closer, a following comment and a blank line used to
   disagree about where the next item starts. */
let closer = () => {
  let root = Sort.Mod;
  let z = Zipper.unzip(~direction=Left, seg(~root, "#h#\n\n1"));
  let see = Test_OutlinePaths.history(~root);
  let after = perform(~root, Insert("}"), see(z));
  Alcotest.(check(list(string)))(
    "the brace, comment and next item",
    ["}", "#h#", "1"],
    Test_CompletionScoreboard.tokens_with_ids(
      ~include_comments_and_projectors=true,
      Zipper.zip(after),
    )
    |> List.map(~f=snd),
  );
  roundtrip(after, P.divide(~root, after));
  ignore(see(after));
};

let tests = (
  "Program cells",
  [
    Alcotest.test_case(
      "a probe stays on the folded term",
      `Quick,
      folded_probe,
    ),
    Alcotest.test_case("a pending definition is not a cell", `Quick, offer),
    Alcotest.test_case("item separators and local bindings", `Quick, cuts),
    Alcotest.test_case(
      "a shared edge follows the chosen pane",
      `Quick,
      boundary,
    ),
    Alcotest.test_case("closer before a comment", `Quick, closer),
    Alcotest.test_case("a comment after a separator", `Quick, comment),
    Alcotest.test_case("put members in an empty module", `Quick, empty_body),
  ]
  @ partition
  @ elsewhere
  @ selecting(~root=Exp)
  @ selecting(~root=Mod)
  @ edits(~root=Exp)
  @ edits(~root=Mod),
);

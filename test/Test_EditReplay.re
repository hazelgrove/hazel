open Alcotest;
open Haz3lcore;
open Test_RoundtripFuzz;

/* Physically separate inputs, including the ids, as in Andrew Blinn's
   derivation determinism test. */
let copy = (x: 'a): 'a => Marshal.from_bytes(Marshal.to_bytes(x, []), 0);

let seg_of = (s: string): Segment.t =>
  Zipper.zip(Option.value_exn(Parser.to_zipper(~root=Exp, s)));

let sample_programs = [|
  "let x = 1 in x + 2",
  "let f = fun x -> x + 1 in f(2)",
  "module M = {let a = 1; let b = 2} in M.a + M.b",
  "module M : {type T = Int; let x : T} = {type T = Int; let x = 1} in M.x",
  "case x | 1 => 2 | _ => 3 end",
  "if true then (a=1, b=2) else (a=3, b=4)",
  "let xs = [1, 2, 3] in xs",
  "type T = + A(Int) + B in A(1)",
|];

/* Use the actual result of Perform as the oracle. Apply the edit
   separately to both copies, carrying the results into the next step.
   Poly.equal checks every id, including those of whitespace and grout.
   Undo is the edit back, and redo the edit forward again. An edit from
   the first program stands for several keys sent as one. */
let law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=250,
    "edits, their undo and several as one give the same pieces and ids",
    QCheck.(
      triple(
        int_bound(Array.length(sample_programs) - 1),
        int_bound(24),
        list_size(Gen.int_range(1, 16), no_shrink(int_bound(1000000))),
      )
    ),
    ((idx, left, ns)) => {
      let text = sample_programs[idx];
      let send = (what, action, ~before, ~after, other) => {
        let edit = EditIdentity.between(~before, ~after);
        let first = EditIdentity.apply(edit, before);
        let second = EditIdentity.apply(copy(edit), other);
        if (!Poly.equal(after, first) || !Poly.equal(first, second)) {
          QCheck.Test.fail_reportf(
            "On %S, %s %s:\nexpected %s\nfirst %s\nsecond %s",
            text,
            what,
            Action.show(action),
            Segment.show(after),
            Segment.show(first),
            Segment.show(second),
          );
        };
        (first, second);
      };
      let z0 =
        List.fold(
          List.init(left, ~f=_ => Action.Move(Local(Left, ByToken))),
          ~init=Zipper.unzip(seg_of(text)),
          ~f=apply,
        );
      let start = MakeTerm.semantic_source(z0);
      let other_start = copy(start);
      let actions = List.map(ns, ~f=wide_action_of);
      ignore(
        List.fold(
          actions,
          ~init=(z0, start, other_start),
          ~f=((z, before, other), a) => {
            let z' = apply(z, a);
            let after = MakeTerm.semantic_source(z');
            let (first, second) = send("after", a, ~before, ~after, other);
            let (undone, other) =
              send("undoing", a, ~before=first, ~after=before, second);
            let (next, other) =
              send("redoing", a, ~before=undone, ~after, other);
            ignore(send("all up to", a, ~before=start, ~after, other_start));
            (z', next, other);
          },
        ),
      );
      true;
    },
  );

let replay = (before, after) => {
  let edit = EditIdentity.between(~before, ~after);
  let other = copy(before);
  let received = EditIdentity.apply(copy(edit), other);
  check(bool, "every piece and id", true, Poly.equal(received, after));
  (other, received);
};

let act = (z: Zipper.t, a: Action.t): Zipper.t => {
  let e = Editor.Model.mk(~root=Exp, z);
  switch (
    Perform.go(
      ~settings=Language.CoreSettings.on,
      ~statics=CachedStatics.empty,
      ~syntax=e.syntax,
      ~root=Exp,
      a,
      e.state,
    )
  ) {
  | Ok(z) => z
  | Error(err) => fail(Action.Failure.show(err))
  };
};

let caret_at = (s: string): Zipper.t => {
  let parts = String.split_on_chars(s, ~on=['|']);
  switch (parts) {
  | [before, after] =>
    let z = Option.value_exn(Parser.to_zipper(~root=Exp, before ++ after));
    let n = Token.length(after);
    List.fold(List.init(n, ~f=_ => ()), ~init=z, ~f=(z, ()) =>
      Option.value_exn(Move.by_char(Left, z))
    );
  | _ => Option.value_exn(Parser.to_zipper(~root=Exp, s))
  };
};

let in_module = () => {
  let z = caret_at("module M = {let a = 1|; let b = 2} in M.b");
  let before = MakeTerm.semantic_source(z);
  let after = MakeTerm.semantic_source(act(z, Insert("0")));
  let (other, received) = replay(before, after);
  check(
    string,
    "edited the first member",
    "module M = {let a = 10; let b = 2} in M.b",
    Printer.of_segment(received),
  );
  let two = s => List.hd_exn(Test_Editing.find_tiles_by_label(["2"], s));
  check(
    bool,
    "the second member is still the receiver's",
    true,
    phys_equal(two(other), two(received)),
  );
};

let paste = () => {
  let saved = Parser.segment_cache^;
  Fun.protect(
    ~finally=() => Parser.segment_cache := saved,
    () => {
      let text = "a + (b)";
      let source = seg_of(text);
      Parser.set_segment_cache(Some(source), text);
      let paste = seg =>
        act(act(Zipper.unzip(seg), Select(All)), Paste(text))
        |> MakeTerm.semantic_source;
      let once = paste(source);
      let twice = paste(once);
      Parser.segment_cache := None;
      let (_, first) = replay(source, once);
      let (_, next) = replay(first, twice);
      let ids = List.concat_map([source, first, next], ~f=Segment.ids);
      check(
        bool,
        "fresh ids on each paste",
        false,
        List.contains_dup(ids, ~compare=Id.compare),
      );
    },
  );
};

let rename = () => {
  let z =
    Option.value_exn(Parser.to_zipper(~root=Exp, "let x = 1 in x + x"));
  let before = MakeTerm.semantic_source(z);
  let after =
    act(z, Structural(Update(Pattern, "x", "y")))
    |> MakeTerm.semantic_source;
  let (_, received) = replay(before, after);
  check(
    string,
    "both uses followed",
    "let y = 1 in y + y",
    Printer.of_segment(received),
  );
};

let too_short = () => {
  let source = seg_of("1 + 2");
  let edit = EditIdentity.between(~before=source, ~after=[]);
  check(
    bool,
    "refused",
    true,
    switch (EditIdentity.apply(edit, List.take(source, 1))) {
    | exception (Invalid_argument(_)) => true
    | _ => false
    },
  );
};

let far_rename = () => {
  let text =
    "let x = 1 in\n"
    ++ String.concat(
         List.init(38, ~f=i => "let v" ++ Int.to_string(i) ++ " = 1 in\n"),
       )
    ++ "x";
  let z = Zipper.unzip(seg_of(text));
  let before = MakeTerm.semantic_source(z);
  let after =
    act(z, Structural(Update(Pattern, "x", "y")))
    |> MakeTerm.semantic_source;
  let (other, received) = replay(before, after);
  let bytes = x => Bytes.length(Marshal.to_bytes(x, []));
  let size = bytes(EditIdentity.between(~before, ~after));
  let kept =
    List.count(List.zip_exn(other, received), ~f=((a, b)) =>
      phys_equal(a, b)
    );
  check(
    int,
    "only the binder and use changed",
    List.length(before) - 2,
    kept,
  );
  check(bool, "a small edit", true, size < 1024);
};

let separated = () => {
  let before = seg_of("1 + 2");
  let after = seg_of("3 + ") @ before @ seg_of(" + 4");
  let (other, received) = replay(before, after);
  List.iter(other, ~f=p =>
    check(
      bool,
      "kept across insertions",
      true,
      List.mem(received, p, ~equal=phys_equal),
    )
  );
  let (other, received) = replay(after, before);
  List.iter(received, ~f=p =>
    check(
      bool,
      "kept across deletions",
      true,
      List.mem(other, p, ~equal=phys_equal),
    )
  );
};

/* A deletion by the assistant can give an id to its own replacement
   only. Restoring the previous editor must make that id unavailable. */
let assistant = () => {
  let z = caret_at("x y");
  let before = MakeTerm.semantic_source(z);
  let y = List.hd_exn(Test_Editing.find_tiles_by_label(["y"], before));
  let syntax = Editor.Model.mk(~root=Exp, z).syntax;
  let deleted =
    switch (
      CompositionGo.Local.PerformUtils.destruct(
        ~defs_exclude_bodies=false,
        z,
        y.id,
        syntax,
      )
    ) {
    | Ok(z) => MakeTerm.semantic_source(z)
    | Error(e) => fail(Action.Failure.show(e))
    };
  check(
    bool,
    "removed y",
    false,
    List.mem(Segment.ids(deleted), y.id, ~equal=Id.equal),
  );
  let branched = MakeTerm.semantic_source(act(z, Insert("+")));
  check(
    bool,
    "a fresh hole beside the restored y",
    false,
    List.contains_dup(Segment.ids(branched), ~compare=Id.compare),
  );
  ignore(replay(before, deleted));
  ignore(replay(deleted, before));
  ignore(replay(before, branched));
};

/* Every deletion direction and granularity occurs in the edit alphabet. */
let deletion_coverage = () => {
  let actions = List.map(List.range(0, 160), ~f=wide_action_of);
  List.iter(deletions(Left) @ deletions(Right), ~f=a =>
    check(
      bool,
      Action.show(a),
      true,
      List.mem(actions, a, ~equal=Poly.equal),
    )
  );
};

let tests = (
  "Edit replay",
  law
  @ [
    test_case(
      "the assistant's deletion id expires before a new branch",
      `Quick,
      assistant,
    ),
    test_case("all deletion keys are reachable", `Quick, deletion_coverage),
    test_case("a rename across 40 lines", `Slow, far_rename),
    test_case("separated insertions and deletions", `Quick, separated),
    test_case(
      "one key in a module keeps its other members",
      `Quick,
      in_module,
    ),
    test_case(
      "cached paste over identical text, replayed cold",
      `Quick,
      paste,
    ),
    test_case(
      "a copy without the replaced pieces is refused",
      `Quick,
      too_short,
    ),
    test_case("a rename can be applied without statics", `Quick, rename),
  ],
);

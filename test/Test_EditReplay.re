open Alcotest;
open Haz3lcore;
open Test_RoundtripFuzz;

/* Physically separate inputs, including the ids, as in Andrew Blinn's
   derivation determinism test. */
let copy = (x: 'a): 'a => Marshal.from_bytes(Marshal.to_bytes(x, []), 0);

/* Use the actual result of Perform as the oracle. Apply the edit
   separately to both copies, carrying the results into the next step.
   Poly.equal checks every id, including those of whitespace and grout. */
let law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=250,
    "the same edits give the same pieces and ids after every action",
    edits(~steps=16, QCheck.(pair(bool, no_shrink(int_bound(0xffffff))))),
    (((mod_root, seed), left, ns)) => {
      let root: Sort.t = mod_root ? Mod : Exp;
      let rng = Stdlib.Random.State.make([|seed|]);
      let text =
        Test_CompletionLaw.Broken.(
          text(program(~loads=mod_root, rng, ~root))
        );
      let copies = ref(None);
      let observe = (action, z) => {
        let after = MakeTerm.semantic_source(z);
        switch (copies^, action) {
        | (None, None) => copies := Some((after, copy(after)))
        | (Some((before, other)), Some(a)) =>
          let edit = EditIdentity.between(~before, ~after);
          let first = EditIdentity.apply(edit, before);
          let second = EditIdentity.apply(copy(edit), other);
          if (!Poly.equal(after, first) || !Poly.equal(first, second)) {
            QCheck.Test.fail_reportf(
              "On %S after %s:\nexpected %s\nfirst %s\nsecond %s",
              text,
              Action.show(a),
              Segment.show(after),
              Segment.show(first),
              Segment.show(second),
            );
          };
          copies := Some((first, second));
        /* Only the first observation has no action and no copies. */
        | _ => assert(false)
        };
      };
      let load = (~root, text) =>
        Zipper.unzip(CorpusUtil.seg_of(~root, text));
      ignore(
        edited(
          ~root,
          ~load,
          ~observe,
          [|text|],
          ~edit=n => [wide_action_of(n)],
          (0, left, ns),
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

let act = Test_Editing.act_exn(~root=Exp, ~statics=CachedStatics.empty);

let in_module = () => {
  let z =
    Test_Editing.caret_at(
      ~root=Exp,
      "module M = {let a = 1¦; let b = 2} in M.b",
    );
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
      let source = CorpusUtil.seg_of(text);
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
  let z = CorpusUtil.typed_zipper("let x = 1 in x + x");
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

let tests = (
  "Edit replay",
  law
  @ [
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
    test_case("a rename can be applied without statics", `Quick, rename),
  ],
);

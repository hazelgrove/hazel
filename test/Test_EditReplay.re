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

let tests = ("Edit replay", law);

/* A small suite in place of haz3ltest, for test_run_node.js to run
   SuiteRunner many times over. */
let cases = [
  (
    "Passes",
    [
      Alcotest.test_case("quick", `Quick, () => ()),
      Alcotest.test_case("slow", `Slow, () => ()),
    ],
  ),
  (
    "Fails",
    [Alcotest.test_case("always", `Quick, () => failwith("fails"))],
  ),
];

let law = (~maximum=?, mode) => {
  let minimum = Option.value(Int.of_string_opt(mode), ~default=0);
  let accepted = QuickAndSlow.aim("accepted");
  let even = QuickAndSlow.aim(~minimum, ~maximum?, "even");
  QuickAndSlow.law(
    ~quick=2,
    ~count=10,
    ~parts=3,
    ~aims=[accepted, even],
    "a law",
    QCheck.make(~print=Int.to_string, QCheck.Gen.int_bound(1000000)),
    n => {
      QCheck.assume(n mod 3 != 0);
      QuickAndSlow.reach(accepted);
      if (n mod 2 == 0) {
        QuickAndSlow.reach(even);
      };
      !String.equal(mode, "break");
    },
  );
};

/* Both registrations share the name and the counter. The totals belong
   to each law, even when parts of both run in the same shard. */
let two_laws = () => {
  let hit = QuickAndSlow.aim(~minimum=1, "hit");
  let law = (~count, ~parts) =>
    QuickAndSlow.law(
      ~count,
      ~parts,
      ~aims=[hit],
      "another law",
      QCheck.int,
      _ => {
        QuickAndSlow.reach(hit);
        true;
      },
    );
  law(~count=11, ~parts=3) @ law(~count=13, ~parts=4);
};

/* Counts what it draws, so that two runs tell whether they drew the same. */
let fixed_law = () => {
  let sum = QuickAndSlow.aim("in sum");
  QuickAndSlow.law(
    ~fixed=true,
    ~quick=2,
    ~count=10,
    ~parts=3,
    ~aims=[sum],
    "a fixed law",
    QCheck.make(QCheck.Gen.int_bound(1000)),
    n => {
      for (_ in 1 to n) {
        QuickAndSlow.reach(sum);
      };
      true;
    },
  );
};

let wrap_case = ((name, speed, run)) => (name, speed, () => run());

let suites =
  switch (Stdlib.Sys.getenv_opt("STANDIN_LAW")) {
  | None => cases
  | Some("pair") => [
      (
        "Passes",
        [
          QCheck_alcotest.to_alcotest(
            ~speed_level=`Quick,
            QCheck.Test.make(~name="quick", ~count=1, QCheck.unit, () => true),
          ),
          Alcotest.test_case("slow", `Slow, () => ()),
        ],
      ),
      (
        "Pair",
        QuickAndSlow.law(~quick=1, ~count=2, "both", QCheck.unit, () => true),
      ),
    ]
  | Some("wrapped") => [
      (
        "Wrapped",
        [
          wrap_case(
            QCheck_alcotest.to_alcotest(
              ~speed_level=`Quick,
              QCheck.Test.make(~name="standalone", ~count=1, QCheck.unit, () =>
                true
              ),
            ),
          ),
          Alcotest.test_case("unit", `Quick, () => ()),
          Alcotest.test_case("shared", `Quick, () => ()),
        ]
        @ List.map(
            QuickAndSlow.law(
              ~quick=1, ~count=4, ~parts=2, "split", QCheck.unit, () =>
              true
            ),
            ~f=wrap_case,
          )
        @ List.map(
            QuickAndSlow.law(
              ~quick=1, ~count=4, ~parts=2, "slow-only", QCheck.unit, () =>
              true
            ),
            ~f=((_, speed, _) as case) =>
            Poly.equal(speed, `Slow) ? wrap_case(case) : case
          ),
      ),
      (
        "Other",
        [
          QCheck_alcotest.to_alcotest(
            ~speed_level=`Quick,
            QCheck.Test.make(~name="shared", ~count=1, QCheck.unit, () =>
              true
            ),
          ),
        ],
      ),
    ]
  | Some("wrapped-collision") => [
      (
        "Wrapped",
        [
          wrap_case(
            QCheck_alcotest.to_alcotest(
              ~speed_level=`Quick,
              QCheck.Test.make(~name="dup", ~count=1, QCheck.unit, () => true),
            ),
          ),
        ],
      ),
      ("Other", [Alcotest.test_case("dup", `Quick, () => ())]),
    ]
  | Some("twice") => [("Laws", two_laws())]
  | Some("at most 4") => [("Laws", law(~maximum=4, "0"))]
  | Some("at most 5") => [("Laws", law(~maximum=5, "0"))]
  | Some("fixed") => [("Laws", fixed_law())]
  | Some(mode) => [("Laws", law(mode))]
  };

SuiteRunner.run(SuiteRunner.prepare(suites));

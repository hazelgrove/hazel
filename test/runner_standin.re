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

let law = mode => {
  let minimum = Option.value(Int.of_string_opt(mode), ~default=0);
  let accepted = QuickAndSlow.aim("accepted");
  let even = QuickAndSlow.aim(~minimum, "even");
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

let suites =
  switch (Stdlib.Sys.getenv_opt("STANDIN_LAW")) {
  | None => cases
  | Some(mode) => [("Laws", law(mode))]
  };

SuiteRunner.run(SuiteRunner.prepare(suites));

open Language;

/* The requested label is fresh for Programs.gen_typed. Look on expressions,
   never in a type (including the type on a stuck cast). */
let added =
  Programs.has(
    fun
    | Tuple(es) => Option.is_some(TupleEntry.find("added", es))
    | _ => false,
  );

let observe = src => {
  let (info, elab) =
    StandaloneProgram.statics_and_elab(Programs.parse(src));
  let result = Test_Evaluator_Prelude.evaluate(elab);
  (
    List.is_empty(Statics.Map.error_ids(info)),
    added(elab),
    added(result),
  );
};

/* Hiding a binding's type leaves the labels inserted by elaboration and
   those present after evaluation unchanged. */
let same_labels = (((_, a, b), (_, c, d))) =>
  if (!Bool.equal(a, c) || !Bool.equal(b, d)) {
    QCheck.Test.fail_report("same_labels: inserting : ? changed the labels");
  };

/* Neither the annotation on a reference nor the cast on its unknown
   counterpart supplies a missing label, even inside a larger value. */
let no_new_labels = (((known, a, b), (unknown, c, d))) =>
  if (known || !unknown || a || b || c || d) {
    QCheck.Test.fail_reportf(
      "no_new_labels: accepted, elaborated with label, returned with label = (%b,%b,%b) and (%b,%b,%b)",
      known,
      a,
      b,
      unknown,
      c,
      d,
    );
  };

let examples = {
  open QCheck.Gen;
  let* ({ types, typ, value, _ }: Programs.typed) =
    Programs.gen_typed({
      ...Programs.running,
      quantifiers: false,
      unknowns: false,
      quotations: false,
    });
  let* (body, target) =
    oneof_list([
      ("(1, payload)", "((added=Int), ?)"),
      ("[payload]", "[(added=?)]"),
      ("(other=payload)", "(added=?)"),
      ("(payload, 1)", "(added=?, Int)"),
    ]);
  return((
    Printf.sprintf(
      "%slet payload : %s = %s in let subject = %s in ",
      types,
      typ,
      value,
      body,
    ),
    target,
  ));
};

let labels_of_bindings =
  QuickAndSlow.law(
    ~quick=3,
    ~count=100,
    "A binding gains no labels, with its type known or hidden",
    QCheck.make(
      ~print=((prefix, target)) => prefix ++ "subject : " ++ target,
      examples,
    ),
    ((prefix, target)) => {
      let at = subject => observe(prefix ++ subject ++ " : " ++ target);
      let both = (at("subject"), at("(subject : ?)"));
      same_labels(both);
      no_new_labels(both);
      true;
    },
  );

let example = (src, expected) =>
  Alcotest.test_case(src, `Quick, () =>
    Alcotest.(
      check(
        triple(bool, bool, bool),
        "accepted, elaborated, evaluated",
        expected,
        observe(src),
      )
    )
  );

let tests = (
  "LabelsWhereWritten",
  [
    example("(1, 2) : ((added=Int), Int)", (true, true, true)),
    example("((1, 2) : ?) : ((added=Int), Int)", (true, false, false)),
    example("([1] : ?) : [(added=Int)]", (true, false, false)),
    example("let m : (added=?) = (y=1) in m", (false, false, false)),
    example("let m : (added=Int) = 1 in m", (true, true, true)),
    example("(y=1, 2) : (y=Int, added=Int)", (false, false, false)),
  ]
  @ labels_of_bindings,
);

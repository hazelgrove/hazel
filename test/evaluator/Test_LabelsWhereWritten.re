open Language;

/* The requested label is fresh for Programs.gen_typed. Look on expressions,
   never in a type (including the type on a stuck cast). */
let contains = name =>
  Programs.has(
    fun
    | Tuple(es) => Option.is_some(TupleEntry.find(name, es))
    | _ => false,
  );

type observation = {
  accepted: bool,
  inferences: list(string),
  inserted: bool,
  returned: bool,
  kept: bool,
  stopped: bool,
};

let observe = src => {
  let (info, elab) =
    StandaloneProgram.statics_and_elab(Programs.parse(src));
  let result = Test_Evaluator_Prelude.evaluate(elab);
  {
    accepted: List.is_empty(Statics.Map.error_ids(info)),
    inferences: Test_LabelSoundness.label_inferences(info),
    inserted: contains("added", elab),
    returned: contains("added", result),
    kept: contains("kept", elab) && contains("kept", result),
    stopped: Test_LabelSoundness.shows_why(result),
  };
};

/* Hiding one binding's type preserves the inferred labels, including
   the one on the surrounding literal, through evaluation. */
let same_labels = (a, b) =>
  if (!List.equal(String.equal, a.inferences, b.inferences)
      || !a.kept
      || !b.kept
      || !Bool.equal(a.inserted, b.inserted)
      || !Bool.equal(a.returned, b.returned)) {
    QCheck.Test.fail_reportf(
      "same_labels: inferred [%s] and [%s], surrounding label retained %b and %b",
      String.concat(~sep=", ", a.inferences),
      String.concat(~sep=", ", b.inferences),
      a.kept,
      b.kept,
    );
  };

/* A reference missing a field is rejected statically or blocked by
   a cast, and never acquires that field. */
let no_new_labels = (known, hidden) =>
  if (known.accepted
      || !hidden.accepted
      || !hidden.stopped
      || known.inserted
      || known.returned
      || hidden.inserted
      || hidden.returned) {
    QCheck.Test.fail_reportf(
      "no_new_labels: accepted, elaborated with label, returned with label = (%b,%b,%b) and (%b,%b,%b), blocked cast %b",
      known.accepted,
      known.inserted,
      known.returned,
      hidden.accepted,
      hidden.inserted,
      hidden.returned,
      hidden.stopped,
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
  let* (body, use, target) =
    oneof_list([
      ("1", "subject", "(added=Int)"),
      (
        "1",
        "{ let member : Int = subject; let data = payload }",
        "{ let member : (added=Int); let data : Any }",
      ),
      ("(1, payload)", "subject", "((added=Int), Any)"),
      ("[payload]", "subject", "[(added=Any)]"),
      ("(other=payload)", "subject", "(added=Any)"),
      ("(payload, 1)", "subject", "(added=Any, Int)"),
    ]);
  return((
    Printf.sprintf(
      "%slet payload : %s = %s in let subject = %s in ",
      types,
      typ,
      value,
      body,
    ),
    use,
    target,
  ));
};

let around = (~hidden=false, (prefix, use, target)) => {
  let part = hidden ? "(" ++ use ++ " : Any)" : use;
  prefix ++ "(0, " ++ part ++ ") : (kept=Int, " ++ target ++ ")";
};

let labels_of_bindings =
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    "A binding gains no labels, with its type known or hidden",
    QCheck.make(~print=example => around(example), examples),
    example => {
      let known = observe(around(example));
      let hidden = observe(around(~hidden=true, example));
      same_labels(known, hidden);
      no_new_labels(known, hidden);
      true;
    },
  );

let example = (src, expected) =>
  Alcotest.test_case(
    src,
    `Quick,
    () => {
      let o = observe(src);
      Alcotest.(
        check(
          triple(bool, bool, bool),
          "accepted, elaborated, evaluated",
          expected,
          (o.accepted, o.inserted, o.returned),
        )
      );
    },
  );

let tests = (
  "LabelsWhereWritten",
  [
    example("(1, 2) : ((added=Int), Int)", (true, true, true)),
    example("((1, 2) : ?) : ((added=Int), Int)", (false, false, false)),
    example("let x=(1,2) in x : ((added=Int), Int)", (false, false, false)),
    example("((1, 2) : Any) : ((added=Int), Int)", (true, false, false)),
    example("([1] : Any) : [(added=Int)]", (true, false, false)),
    example("let m : (added=Any) = (y=1) in m", (false, false, false)),
    example("let m : (added=Int) = 1 in m", (true, true, true)),
    example("(y=1, 2) : (y=Int, added=Int)", (false, false, false)),
  ]
  @ labels_of_bindings,
);

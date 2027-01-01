open Language;

/* The requested label is fresh for Programs.gen_typed. Look on expressions,
   never in a type (including the type on a stuck cast). */
let contains = name =>
  Programs.has(
    fun
    | Tuple(es) => Option.is_some(TupleEntry.find(name, es))
    /* Only Tuple introduces the field itself. Programs.has visits
       the children of every other expression separately. */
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
      || !b.kept) {
    QCheck.Test.fail_reportf(
      "same_labels: inferred [%s] and [%s], surrounding label retained %b and %b",
      String.concat(~sep=", ", a.inferences),
      String.concat(~sep=", ", b.inferences),
      a.kept,
      b.kept,
    );
  };

/* A typed expression missing a field is rejected statically or blocked by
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
      ("1", "(-subject)", "(added=Int)"),
      ("true", "(!subject)", "(added=Bool)"),
      (
        "1",
        "{ let member : Int = subject; let data = payload }",
        "{ let member : (added=Int); let data : ? }",
      ),
      ("(1, payload)", "subject", "((added=Int), ?)"),
      ("[payload]", "subject", "[(added=?)]"),
      ("(other=payload)", "subject", "(added=?)"),
      ("(payload, 1)", "subject", "(added=?, Int)"),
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
  let part = hidden ? "(" ++ use ++ " : ?)" : use;
  prefix ++ "(0, " ++ part ++ ") : (kept=Int, " ++ target ++ ")";
};

let check_binding = example => {
  let known = observe(around(example));
  let hidden = observe(around(~hidden=true, example));
  same_labels(known, hidden);
  no_new_labels(known, hidden);
};

let labels_of_bindings =
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    "A typed expression gains no labels, with its type known or hidden",
    QCheck.make(~print=example => around(example), examples),
    example => {
      check_binding(example);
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
    Alcotest.test_case(
      "A bare binding cannot supply a field even through ?", `Quick, () =>
      check_binding(("let subject = 1 in ", "subject", "(added=Int)"))
    ),
    example("(1, 2) : ((added=Int), Int)", (true, true, true)),
    example("((1, 2) : ?) : ((added=Int), Int)", (true, false, false)),
    example("([1] : ?) : [(added=Int)]", (true, false, false)),
    example("let m : (added=?) = (y=1) in m", (false, false, false)),
    example("let m : (added=Int) = 1 in m", (true, true, true)),
    example("let m : (added=Int) = -1 in m", (true, true, true)),
    example("(-1.5) : (added=Float)", (true, true, true)),
    example("let n = 1 in (-n : (added=Int))", (false, false, false)),
    example("(!true) : (added=Bool)", (false, false, false)),
    example("-(1+2) : (added=Int)", (false, false, false)),
    example("(y=1, 2) : (y=Int, added=Int)", (false, false, false)),
  ]
  @ labels_of_bindings,
);

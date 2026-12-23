open Alcotest;
open Web;

let round_trip = (pos: DerivationExercise.pos) =>
  test_case(
    "pos_of_key inverts key_for_statics: " ++ DerivationExercise.show_pos(pos),
    `Quick,
    () =>
    check(
      string,
      "pos",
      DerivationExercise.show_pos(pos),
      DerivationExercise.show_pos(
        DerivationExercise.pos_of_key(
          DerivationExercise.key_for_statics(pos),
        ),
      ),
    )
  );

let raises_on_key = (key: string, expected: exn) =>
  test_case("pos_of_key rejects malformed key: " ++ key, `Quick, () =>
    check_raises(key, expected, () =>
      ignore(DerivationExercise.pos_of_key(key))
    )
  );

/* The saved state restores the user's editors, while the score still counts
   out of the registered spec's points. */
let restore_keeps_registered_spec = () => {
  let settings = Language.CoreSettings.on;
  let registered =
    DerivationExercise.blank_spec(~title="t", ~module_name="M");
  let older =
    DerivationExerciseMode.Model.of_spec(
      ~settings,
      ~instructor_mode=false,
      {
        ...registered,
        module_name: "Saved",
        max_points: registered.max_points + 1,
      },
    );
  let restored =
    DerivationExerciseMode.Model.unpersist(
      ~settings,
      ~instructor_mode=false,
      DerivationExerciseMode.Model.persist(~instructor_mode=false, older),
      registered,
    );
  let (_, max) =
    GradeExercise.score_of_verified_tree(
      restored.spec,
      restored.verified_tree,
    );
  check(
    float(0.),
    "scored out of the registered points",
    float_of_int(registered.max_points),
    max,
  );
  check(
    string,
    "editors come from the saved state",
    "Saved",
    restored.editors.module_name,
  );
};

let tests = (
  "DerivationExercise",
  [
    round_trip(Prelude),
    round_trip(Setup),
    round_trip(Trees(3, Value)),
    round_trip(Trees(3, Children(1, Children(12, Value)))),
    raises_on_key("derivation_3_", Failure("int_of_string")),
    raises_on_key("derivation_x", Failure("int_of_string")),
    raises_on_key("derivation_", Failure("int_of_string")),
    raises_on_key("derivation_3_x", Failure("int_of_string")),
    raises_on_key("other", Failure("invalid key")),
    test_case(
      "a restored exercise keeps the registered spec",
      `Quick,
      restore_keeps_registered_spec,
    ),
  ],
);

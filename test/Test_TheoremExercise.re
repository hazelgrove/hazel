open Alcotest;
open Web;

module Mode = TheoremExerciseMode;

/* The theorem cell, where the student writes the proof, is saved; an
 * exercise saved without it starts from the spec's theorem. */
let theorem_cell_saved = () => {
  let spec = {
    ...TheoremExercise.blank_spec(~title="t", ~module_name="T"),
    theorem:
      Haz3lcore.Parser.to_zipper(~root=Exp, "theorem t = true proof ? in t")
      |> Option.value_exn,
  };
  let written = "theorem t = true || false proof ? in t";
  let model = Mode.Model.of_spec(spec);
  let model = {
    ...model,
    cells: {
      ...model.cells,
      theorem:
        CellEditor.Model.mk(
          Haz3lcore.Editor.Model.mk(
            ~root=Exp,
            Haz3lcore.Parser.to_zipper(~root=Exp, written) |> Option.value_exn,
          ),
        ),
    },
  };
  let theorem_text = (p: Mode.Model.persistent) =>
    Mode.Model.unpersist(~settings=Settings.Model.init.core, spec, p).cells.
      theorem
    |> CellEditor.Model.to_string;
  let saved = Mode.Model.persist(model);
  check(
    string,
    "from sexp",
    written,
    saved
    |> Mode.Model.sexp_of_persistent
    |> Mode.Model.persistent_of_sexp
    |> theorem_text,
  );
  check(
    string,
    "from JSON",
    written,
    saved
    |> Mode.Model.yojson_of_persistent
    |> Mode.Model.persistent_of_yojson
    |> theorem_text,
  );
  check(
    string,
    "saved without it",
    "theorem t = true proof ? in t",
    theorem_text({
      ...saved,
      theorem_editor: None,
    }),
  );
};

let tests = (
  "TheoremExercise",
  [
    test_case(
      "a theorem exercise saves its theorem cell",
      `Quick,
      theorem_cell_saved,
    ),
  ],
);

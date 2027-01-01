/* Load the exercise's two code cells into Scratch for editable proof steps. */
let proof = {
  let spec =
    List.find_exn(Test_TheoremExercise.theorem_exercises, ~f=spec =>
      String.equal(spec.module_name, "Ex_ReverseReverse")
    );
  let text = Haz3lcore.Printer.of_zipper(~holes="", ~concave_holes="");
  text(spec.prelude) ++ "\n" ++ text(spec.theorem) ++ " 0";
};

/* Draw each program independently, so a case keeps its source across shards. */
let draw = (seed, index) => {
  let state = Stdlib.Random.State.make([|seed, index|]);
  let size = QCheck.Gen.int_range(1, 4, state);
  let source =
    switch (QCheck.Gen.int_bound(2, state)) {
    | 0 =>
      Programs.gen(
        ~one_result=true,
        {
          ...Programs.running,
          size,
        },
        state,
      )
    | 1 =>
      QCheck_Util.arb_exp_full(~size, ~fuel=1, ()).gen(state)
      |> QCheck_Util.show_core_exp
    | _ =>
      QCheck_Util.arb_exp(~minimal_idents=false, size).gen(state)
      |> QCheck_Util.show_core_exp
    };
  /* One definition and one use. Their positions are unambiguous even when
     no hover decoration or jump is drawn. */
  let (name, item) = Test_Evaluator_ModuleLaws.gen_literal_item(state);
  print_endline(
    Yojson.Safe.to_string(
      `List([
        `String(source),
        `String(name),
        `String(item),
        `String(proof),
      ]),
    ),
  );
};

let () = {
  let seed = Int.of_string(Stdlib.Sys.argv[1]);
  for (i in 1 to Int.of_string(Stdlib.Sys.argv[2])) {
    draw(seed, i);
  };
};

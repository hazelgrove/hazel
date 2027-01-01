/* Draw each program independently, so a case keeps its source across shards. */
let draw = (seed, index) => {
  let state = Stdlib.Random.State.make([|seed, index|]);
  let size = QCheck.Gen.int_range(1, 4, state);
  let source =
    switch (QCheck.Gen.int_bound(2, state)) {
    | 0 =>
      Programs.gen(~one_result=true, {...Programs.running, size}, state)
    | 1 =>
      QCheck_Util.arb_exp_full(~size, ~fuel=1, ()).gen(state)
      |> QCheck_Util.show_core_exp
    | _ =>
      QCheck_Util.arb_exp(~minimal_idents=false, size).gen(state)
      |> QCheck_Util.show_core_exp
    };
  print_endline(Yojson.Safe.to_string(`String(source)));
};

let () = {
  let seed = Int.of_string(Stdlib.Sys.argv[1]);
  for (i in 1 to Int.of_string(Stdlib.Sys.argv[2])) {
    draw(seed, i);
  };
};

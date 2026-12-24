/* Temporary: label_try incr|eval|both PROGRAM... */
open Language;
let show = QCheck_Util.show_core_exp;
let args = List.tl_exn(Array.to_list(Sys.get_argv()));
let mode = List.hd_exn(args);
let mk = e => Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);
List.iter(
  List.tl_exn(args),
  ~f=src => {
    print_endline("## " ++ src);
    let e = AtOnce.exp(src);
    switch (mode) {
    | "incr" =>
      let n = List.length(Test_Evaluator_Properties.collect_int_lits(e));
      for (i in 0 to n - 1) {
        switch (
          Test_Evaluator_Properties.(
            check_incremental_against_fresh_after_edit(
              ~literal_index=i,
              ~testable=testable_core_exp,
              ~msg="agree",
              ~require_comparison=true,
              e,
            )
          )
        ) {
        | () => Printf.printf("  literal %d: same\n", i)
        | exception exn =>
          Printf.printf("  literal %d: %s\n", i, Exn.to_string(exn))
        };
      };
    | _ =>
      let (m, elab) = mk(e);
      Printf.printf(
        "  errors: %s\n",
        String.concat(
          ~sep="; ",
          List.concat_map(Test_Statics_Prelude.errors(m), ~f=((_, ms)) =>
            List.map(ms, ~f=Mark.Variants.to_name)
          ),
        ),
      );
      Printf.printf("  elab: %s\n", show(elab));
      switch (
        Evaluator.evaluate_and_limit(
          ~env=Builtins.env_init,
          ~step_limit=10000,
          elab,
        )
      ) {
      | LimitedCompleted((r, _)) => Printf.printf("  big:  %s\n", show(r))
      | StepLimitExceeded => print_endline("  big:  limit")
      | exception e => print_endline("  big raised " ++ Exn.to_string(e))
      };
      switch (
        Test_Evaluator_Prelude.full_small_step_reduction(
          ~step_limit=1000,
          elab,
        )
      ) {
      | LimitedCompleted((r, _)) => Printf.printf("  step: %s\n", show(r))
      | StepLimitExceeded => print_endline("  step: limit")
      | exception e => print_endline("  step raised " ++ Exn.to_string(e))
      };
    };
  },
);

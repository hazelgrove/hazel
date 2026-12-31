open Haz3lcore;
open Poly;

/* This is a place to add ad-hoc debugging print actions.
   It was originally directly in Keyboard, but that added a handler
   dependency on the model, which is technically against architecture */

let print =
    (~settings: Settings.t, editor: CodeWithStatics.Model.t, key: string)
    : unit => {
  let zipper = editor.editor.state.zipper;
  let (source, elaborated) = CodeWithStatics.Model.checked_input(editor);
  let map =
    switch (PageStatics.analysis(source)) {
    | Current(_, map) => map
    | NotAsked
    | Pending(_) => Language.Statics.Map.empty
    };
  let print = print_endline;
  switch (key) {
  | "F1" => zipper |> Zipper.show |> print
  | "F2" => zipper |> Zipper.unselect_and_zip |> Segment.show |> print
  | "F3" =>
    switch (PageStatics.term(source)) {
    | Current(_, term) => term |> Language.Exp.show |> print
    | NotAsked => print("Statics disabled")
    | Pending(_) => print("Waiting for statics")
    }
  | "F4" =>
    switch (PageStatics.debug_info_map(source)) {
    | Current(_, text) => print(text)
    | NotAsked => print("Statics disabled")
    | Pending(_) => print("Waiting for statics")
    }
  | "F5" when settings.core.dynamics =>
    let env_init = Language.Builtins.env_init;
    let (result, _) = Language.Evaluator.evaluate(~env=env_init, elaborated);
    result |> Language.DHExp.show |> print;
  | "F5" => print("Dynamics disabled, cannot show evaluation.")
  | "F6" =>
    let index = Indicated.index(zipper);
    switch (index) {
    | Some(index) =>
      print("id:" ++ Id.to_string(index));
      switch (PageStatics.optional(PageStatics.lookup(index, source))) {
      | Some(ci) => print(Language.Info.show(ci))
      | None => print("DEBUG: No CI found for index")
      };
    | None => print("DEBUG: No indicated index")
    };
  | "F7" => print(Haz3lcore.BuiltinsPrinter.builtin_value_signatures())
  | "F8" =>
    let collect_print_samples =
        ({ probes, _ }: Language.EvaluatorState.t): list(Language.Sample.t) =>
      Id.Map.fold(probes, ~init=[], ~f=(~key as _, ~data as samples, acc) =>
        List.fold_left(
          ~f=
            (acc, sample) =>
              sample.Language.Sample.origin == Language.Sample.Print
                ? [sample, ...acc] : acc,
          ~init=acc,
          samples,
        )
      );

    let collect_print_outputs =
        (state: Language.EvaluatorState.t): list(string) =>
      collect_print_samples(state)
      |> List.sort(~compare=(a, b) =>
           Int.compare(a.Language.Sample.seq, b.Language.Sample.seq)
         )
      |> List.map(~f=(sample: Language.Sample.t) =>
           sample.value
           |> ExpToSegment.exp_to_segment(
                ~ctx=ExpToSegment.context_at(sample.syntax_id, map),
                ~settings=
                  ExpToSegment.Settings.of_core(
                    ~inline=true,
                    Language.CoreSettings.off,
                  ),
              )
           |> Printer.of_segment(~holes="")
         );

    let print_summary = (state: Language.EvaluatorState.t): option(string) =>
      switch (collect_print_outputs(state)) {
      | [] => None
      | outputs => Some(String.concat(~sep="\n", outputs))
      };

    let env_init = Language.Builtins.env_init;
    let (_, state) = Language.Evaluator.evaluate(~env=env_init, elaborated);
    let res = print_summary(state);
    switch (res) {
    | Some(summary) => print(summary)
    | None => print("No print outputs")
    };
  | "F9" =>
    /* Print program with probes in text-only format */
    let env_init = Language.Builtins.env_init;
    let (_, state) = Language.Evaluator.evaluate(~env=env_init, elaborated);
    let probe_map = state.probes |> Language.Sample.Map.finalize;
    let text =
      ProbeText.of_zipper(
        ~info_map=map,
        ~window=ProbeProj.Settings.s^.window,
        ~probe_map,
        zipper,
      );
    print("=== Program with Probes ===");
    print(text);
    print("===========================");
  | _ => print("DEBUG: No action for key: " ++ key)
  };
};

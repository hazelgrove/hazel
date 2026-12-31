open Haz3lcore;
open Poly;

/* This is a place to add ad-hoc debugging print actions.
   It was originally directly in Keyboard, but that added a handler
   dependency on the model, which is technically against architecture */

/* What a function key prints; None for a key that is left to the browser.
   `has` and `print` both ask this, so that they agree on the keys. */
let printer =
    (key: string)
    : option((~settings: Settings.t, CodeWithStatics.Model.t) => unit) => {
  let print = print_endline;
  switch (key) {
  | "F1" =>
    Some(
      (~settings as _, { editor, _ }: CodeWithStatics.Model.t) =>
        editor.state.zipper |> Zipper.show |> print,
    )
  | "F2" =>
    Some(
      (~settings as _, { editor, _ }: CodeWithStatics.Model.t) =>
        editor.state.zipper |> Zipper.unselect_and_zip |> Segment.show |> print,
    )
  | "F3" =>
    Some(
      (~settings as _, { statics, _ }: CodeWithStatics.Model.t) =>
        statics.term |> Language.Exp.show |> print,
    )
  | "F4" =>
    Some(
      (~settings as _, { statics, _ }: CodeWithStatics.Model.t) =>
        statics.info_map |> Language.Statics.Map.show |> print,
    )
  | "F5" =>
    Some(
      (~settings, { statics, _ }: CodeWithStatics.Model.t) =>
        if (settings.core.dynamics) {
          let env_init = Language.Builtins.env_init;
          let (result, _) =
            Language.Evaluator.evaluate(~env=env_init, statics.elaborated);
          result |> Language.DHExp.show |> print;
        } else {
          print("Dynamics disabled, cannot show evaluation.");
        },
    )
  | "F6" =>
    Some(
      (~settings as _, { editor, statics, _ }: CodeWithStatics.Model.t) => {
        let index = Indicated.index(editor.state.zipper);
        switch (index) {
        | Some(index) =>
          print("id:" ++ Id.to_string(index));
          switch (Id.Map.find(statics.info_map, index)) {
          | Some(ci) => print(Language.Info.show(ci))
          | None => print("DEBUG: No CI found for index")
          };
        | None => print("DEBUG: No indicated index")
        };
      },
    )
  | "F7" =>
    Some(
      (~settings as _, _) =>
        print(Haz3lcore.BuiltinsPrinter.builtin_value_signatures()),
    )
  | "F8" =>
    Some(
      (~settings as _, { statics, _ }: CodeWithStatics.Model.t) => {
        let collect_print_samples =
            ({ probes, _ }: Language.EvaluatorState.t)
            : list(Language.Sample.t) =>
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
               sample.Language.Sample.value
               |> ExpToSegment.exp_to_segment(
                    ~ctx=
                      ExpToSegment.context_at(
                        sample.syntax_id,
                        statics.info_map,
                      ),
                    ~settings=
                      ExpToSegment.Settings.of_core(
                        ~inline=true,
                        Language.CoreSettings.off,
                      ),
                  )
               |> Printer.of_segment(~holes="")
             );

        let print_summary =
            (state: Language.EvaluatorState.t): option(string) =>
          switch (collect_print_outputs(state)) {
          | [] => None
          | outputs => Some(String.concat(~sep="\n", outputs))
          };

        let env_init = Language.Builtins.env_init;
        let (_, state) =
          Language.Evaluator.evaluate(~env=env_init, statics.elaborated);
        let res = print_summary(state);
        switch (res) {
        | Some(summary) => print(summary)
        | None => print("No print outputs")
        };
      },
    )
  | "F9" =>
    Some(
      (~settings as _, { editor, statics, _ }: CodeWithStatics.Model.t) => {
        /* Print program with probes in text-only format */
        let env_init = Language.Builtins.env_init;
        let (_, state) =
          Language.Evaluator.evaluate(~env=env_init, statics.elaborated);
        let probe_map = state.probes |> Language.Sample.Map.finalize;
        let text =
          ProbeText.of_zipper(
            ~info_map=statics.info_map,
            ~window=ProbeProj.Settings.s^.window,
            ~probe_map,
            editor.state.zipper,
          );
        print("=== Program with Probes ===");
        print(text);
        print("===========================");
      },
    )
  /* a key's name is a string, not a variant */
  | _ => None
  };
};

let has = (key: string): bool => Option.is_some(printer(key));

let print =
    (~settings: Settings.t, editor: CodeWithStatics.Model.t, key: string)
    : unit =>
  Option.iter(printer(key), ~f=print => print(~settings, editor));

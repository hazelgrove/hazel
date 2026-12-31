open Haz3lcore;

/* One CLI invocation covers a list of terms, each with its own gaps and
   a probe whose argument is explicitly grouped. */
let program = () => {
  let rand = Stdlib.Random.State.make([|QuickAndSlow.seed|]);
  let terms =
    QCheck.Gen.generate(~rand, ~n=10, Test_MenhirFuzz.arb_fuzzed.gen);
  let marked = ((text, choices)) =>
    "^^probe((" ++ QCheck_Util.fuzz_whitespace(choices, text) ++ "))";
  "[" ++ String.concat(~sep=", ", List.map(terms, ~f=marked)) ++ "]";
};

/* Type the source and invoke the editor's Format command. A refusal
   on this finished program is itself a failure. */
let page_format = text => {
  let typed = Option.value_exn(MarkerParse.of_text(~root=Exp, text));
  Test_FormatReading.command(Pretty, typed)
  |> Option.value_exn
  |> MarkerParse.to_text;
};

let () = {
  let text =
    switch (Stdlib.Sys.argv) {
    | [|_|] => program()
    | [|_, text|] => text
    | _ => failwith("expected at most one Hazel program")
    };
  Out_channel.write_all("program", ~data=text);
  Out_channel.write_all("page", ~data=page_format(text) ++ "\n");
};

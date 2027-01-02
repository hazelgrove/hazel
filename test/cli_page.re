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

/* Type the source, invoke the editor's Format command, and save it as the
   page does. A refusal on this finished program is itself a failure. */
let page_format = text => {
  let typed = Option.value_exn(MarkerParse.of_text(~root=Exp, text));
  (
    Test_FormatReading.command(Pretty, typed)
    |> Option.value_exn
    |> PersistentZipper.persist
  ).
    backup_text;
};

let () = {
  let text = program();
  Out_channel.write_all("program", ~data=text);
  Out_channel.write_all("page", ~data=page_format(text));
};

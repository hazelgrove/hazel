open Alcotest;
open Language;
open Haz3lcore;
open Test_ProbeDrawer;

/* Open the menu on the one sample of a probed application. */
let displayed_call = code => {
  let (map, samples) =
    Test_Evaluator_ProbeCallStack.samples_with_statics(code);
  let sample =
    switch (samples) {
    | [s] => s
    | _ => failf("expected one sample for %s", code)
    };
  let info: ProjectorBase.info = {
    ...probe([]),
    id: sample.syntax_id,
    statics: Some(Id.Map.find_exn(map, sample.syntax_id)),
    dynamics:
      Some({
        samples,
        sample_focus: Sample.Focus.init,
        pinned_interval: None,
      }),
  };
  with_menu(ProbeProj.sample_menu(info.id, sample), () =>
    view(info, plain).offside
    |> Option.value_exn
    |> H.unsafe_convert_exn
    |> H.select_first(~selector=".call-display")
    |> Option.value_exn
    |> H.inner_text
  );
};

/* Moving a labeled argument past positional ones leaves the displayed call unchanged. */
let check_order = args =>
  check(
    string,
    args,
    "f ( 1 , 2 , a = 3 )",
    displayed_call(
      "let x = 1 in let y = 2 in let f = fun (p, q, a=r) -> p * 100 + q * 10 + r in ^^probe(f("
      ++ args
      ++ "))",
    ),
  );

let tests = (
  "ProbeProj",
  [
    test_case("Only evaluated labels name argument rows", `Quick, () =>
      List.iter(["a=3, x, y", "x, a=3, y", "x, y, a=3"], ~f=check_order)
    ),
    test_case("A single argument shows its value", `Quick, () =>
      check(
        string,
        "call",
        "f ( 1 )",
        displayed_call("let x = 1 in let f = fun p -> p in ^^probe(f(x))"),
      )
    ),
  ],
);

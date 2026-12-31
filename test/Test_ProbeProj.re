open Alcotest;
open Language;
open Haz3lcore;
open Test_ProbeDrawer;

/* Open the menu on the one sample of a probed application. */
let menu_of = code => {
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
    view(info, plain).offside |> Option.value_exn |> H.unsafe_convert_exn
  );
};

let displayed_call = menu =>
  H.select_first_exn(menu, ~selector=".call-display") |> H.inner_text;

/* Here the parameter a fixes the order of the evaluated entries. */
let check_order = args =>
  check(
    string,
    args,
    "f ( 1 , 2 , a = 3 )",
    menu_of(
      "let x = 1 in let y = 2 in let f = fun (p, q, a=r) -> p * 100 + q * 10 + r in ^^probe(f("
      ++ args
      ++ "))",
    )
    |> displayed_call,
  );

let tests = (
  "ProbeProj",
  [
    test_case("Only evaluated labels name argument rows", `Quick, () =>
      List.iter(["a=3, x, y", "x, a=3, y", "x, y, a=3"], ~f=check_order)
    ),
    test_case(
      "A tuple passed to the identity function keeps its order",
      `Quick,
      () => {
        let call = args =>
          menu_of("let f = fun p -> p in ^^probe(f(" ++ args ++ "))")
          |> displayed_call;
        check(string, "label first", "f ( a = 3 , 1 )", call("a=3,1"));
        check(string, "label last", "f ( 1 , a = 3 )", call("1,a=3"));
      },
    ),
    test_case(
      "A variable names its binding in the environment only",
      `Quick,
      () => {
        let menu =
          menu_of("let x = 1 in let f = fun p -> p in ^^probe(f(x))");
        check(string, "call", "f ( 1 )", displayed_call(menu));
        check(
          list(string),
          "environment",
          ["x ≡ 1"],
          H.select(menu, ~selector=".live-env") |> List.map(~f=H.inner_text),
        );
      },
    ),
  ],
);

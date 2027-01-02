open Alcotest;
open Language;
open Haz3lcore;
open Test_ProbeDrawer;

/* Open the menu on the one sample of a probed application. */
let menu_of = code => {
  let (map, samples) =
    Test_Evaluator_ProbeCallStack.samples_with_statics(code);
  let sample =
    Test_Evaluator_ProbeCallStack.require_single_sample(code, samples);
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

/* Calls show the evaluated tuple in parameter order, or in its own
   order when passed as one value to an unconstrained function. */
let evaluated_arguments = ((source, y, pos, reorder)) => {
  let insert = (x, y, labeled, i) =>
    Util.ListUtil.insert(labeled, [x, y], i) |> String.concat(~sep=" , ");
  let fn = reorder ? "fun (p, q, a=r) -> p + q + r" : "fun p -> p";
  let code =
    "let x = ("
    ++ source
    ++ ") in let y = "
    ++ Int.to_string(y)
    ++ " in let f = "
    ++ fn
    ++ " in ^^probe(f("
    ++ insert("x", "y", "a = x + y", pos)
    ++ "))";
  let args =
    insert(
      "7",
      Int.to_string(y),
      "a = " ++ Int.to_string(7 + y),
      reorder ? 2 : pos,
    );
  check(
    string,
    code,
    "f ( " ++ args ++ " )",
    displayed_call(menu_of(code)),
  );
  true;
};

let argument_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=100,
    "the menu shows argument values in the order received",
    QCheck.(
      quad(
        make(~print=x => x, Programs.gen_member_read),
        int_bound(99),
        int_bound(2),
        bool,
      )
    ),
    evaluated_arguments,
  );

let tests = (
  "ProbeProj",
  argument_law
  @ [
    test_case(
      "A label moves past both positional arguments",
      `Quick,
      () => {
        let menu =
          menu_of(
            {|let x = 1 in let y = 2 in
let f = fun (p, q, a=r) -> p * 100 + q * 10 + r in
^^probe(f(a=3, x, y))|},
          );
        check(string, "call", "f ( 1 , 2 , a = 3 )", displayed_call(menu));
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

open Haz3lcore;
open Web;
open Test_EditSequence;

let edited = (m: History.Model.t) =>
  Page.Update.get_editor(m.current).editor.syntax.segment;

let steps = QuickAndSlow.aim("edited segments");

let after_every_key = keys => {
  run(~attempt=_ => (), ~observe=(_,_,_,after) => {
    MeasuredOnce.check(edited(after));
    QuickAndSlow.reach(steps);
  }, keys);
  true;
};

let repeated = segment => {
  Alcotest.(check(bool))("original", true, MeasuredOnce.measured_once(segment));
  Alcotest.(check(bool))("measured_once rejects a repeated id", false,
    MeasuredOnce.measured_once(segment @ segment));
};

let controls = [
  Alcotest.test_case("repeat an edited piece", `Quick, () =>
    run(~attempt=_ => (), ~observe=(_,_,_,after) => repeated(edited(after)), type_keys("1"))),
  Alcotest.test_case("repeat a printed piece", `Quick, () =>
    CodeWithStatics.Model.mk_from_exp(~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=Language.CoreSettings.on, ~root=Exp, Language.IdTagged.FreshGrammar.Exp.int(1)).editor.syntax.segment
    |> repeated),
];

let edits =
  QuickAndSlow.law(
    ~quick=2, ~count=100, ~aims=[steps],
    ~slow_cases=QCheck.make(~print=show, histories_of(~slide=slide_source, ())),
    "measured_once after every key",
    QCheck.make(~print=show, histories_of(~max_blocks=8, ~slide=slide_slice(~max_lines=4), ())),
    after_every_key,
  );

let tests = ("MeasuredOnce", controls @ edits);

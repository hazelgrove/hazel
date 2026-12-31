open Haz3lcore;
open Language;
module Q = PageStatics;
module Code = Web.CodeWithStatics;

let settings = { ...CoreSettings.on, assist: true };
let calculate = (~is_edited, ~statics_mode, model) =>
  Code.Update.calculate(
    ~settings,
    ~is_edited,
    ~statics_mode,
    ~stitch=Fn.id,
    ~dynamics=Dynamics.Map.empty,
    ~is_dynamic_term=false,
    model,
  );

let model = text =>
  Test_Editing.parse_zipper(text)
  |> Editor.Model.mk(~root=Exp)
  |> Code.Model.mk;

let revisions = () => {
  let missing = Id.mk();
  let answer = (st: CachedStatics.t) => Q.lookup(missing, Q.of_cache(st));
  let initial = model("1¦");
  let defer = calculate(~is_edited=true, ~statics_mode=Defer);
  let waiting = defer(initial);
  let other = defer(initial);
  let arrived = calculate(~is_edited=false, ~statics_mode=Force, waiting);
  let command = CachedStatics.up_to_date(waiting.editor.state.zipper, waiting.statics);
  switch (answer(initial.statics), answer(waiting.statics), answer(other.statics), answer(arrived.statics), answer(command)) {
  | (NotAsked, Pending(a), Pending(b), Current(c,None), Current(d,None)) =>
    Alcotest.(check(bool, "independent edits", true, !Int.equal(a, b)));
    Alcotest.(check(int, "timer", a, c));
    Alcotest.(check(int, "command", a, d));
  | _ => Alcotest.fail("unasked, waiting, or checked absence confused")
  };
};

let tests = (
  "PageStatics",
  [Alcotest.test_case("A missing id across a deferred edit", `Quick, revisions)],
);

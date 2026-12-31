open Alcotest;
open Haz3lcore;
open Test_Editing;
module Point = Util.Point;

let focus = d => Action.Select(SetFocus(d));

let delete_minus = () => {
  let z = perform(mk_zipper("¦-ab"), sel_r(2) @ [focus(Left)]);
  let start = perform(z, [Move(Local(Left, ByChar))]);
  let after = perform(start, [Destruct(Local(Right, ByChar))]);
  check(string, "selection", "-a", copied_text(z));
  check(string, "left", "¦-ab", printer(start));
  check(string, "delete", "¦ab", printer(after));
};

let replace_prefix = () => {
  let z = perform(mk_zipper("¦-abc"), sel_r(3) @ [focus(Left)]);
  let after = perform(z, [Insert("x")]);
  check(string, "selection", "-ab", copied_text(z));
  check(string, "type", "x¦c", printer(after));
};

let ranges = {
  open QCheck.Gen;
  let draws = {
    let* s = Test_EditSequence.source();
    let* a = Test_EditSequence.point(s);
    let* b = Test_EditSequence.point(s);
    let+ click = Test_EditSequence.point(s);
    (s, a, b, click);
  };
  QCheck.make(~print=((s,a,b,c)) => Printf.sprintf("%S %s %s click %s",s,Point.show(a),Point.show(b),Point.show(c)), draws);
};

let actions = click => {
  let keys = d => List.concat_map(Action.[ByChar, ByToken, BySmart], ~f=unit => {
    let move: Action.move = Local(d, unit);
    [Action.Move(move), Select(Resize(move))];
  });
  Action.[Insert("x"), Move(Point(click,None)), Select(Resize(Point(click,Some(ByChar)))), Unselect, ...keys(Left) @ keys(Right) @ Test_SelectionEdits.selection_deletions];
};

/* Refocusing preserves the clipboard, including any selected holes. */
let keeps_text = (before, after) => {
  let copy = z => Printer.copied(~holes="?", ~concave_holes="~", ~shown=false, z).text;
  String.equal(copy(before),copy(after)) || QCheck.Test.fail_reportf("keeps_text: %S became %S",copy(before),copy(after));
};

/* Setting the same end twice leaves the entire zipper unchanged. */
let idempotent = (d,z) =>
  Zipper.equal(z,perform(z,[focus(d)])) || QCheck.Test.fail_report("idempotent");

/* Compare the editor state independently of fresh ids allocated by edits. */
let observe = (z: Zipper.t) => {
  Test_EditSequence.check_caret(z);
  (printer(z), copied_text(z), z.caret, z.selection.focus, z.selection.anchor_caret, z.selection.smart_rounded, z.selection.mode);
};

/* Every next action succeeds or fails just as after a drag to this end. */
let same_actions = (click, manual, actual) => {
  let run = z => {
    let apply = perform_from(z);
    a => Result.map(apply(a), ~f=observe);
  };
  let expected = run(manual);
  let got = run(actual);
  List.for_all(actions(click), ~f=a =>
    Poly.equal(expected(a),got(a)) || QCheck.Test.fail_reportf("same_actions: %s from %s vs %s",Action.show(a),printer(manual),printer(actual))
  );
};

/* Both orientations come from independent drags on the same text. */
let refocus = ((s,a,b,click)) => {
  let z = Test_MultilineComments.parse(s);
  let measured = Test_MultilineComments.measure(z);
  let start = p => perform(z,[Move(Point(p,None))]);
  let point = p => Zipper.Caret.point(measured,start(p));
  let (a,b) = (point(a),point(b));
  let drag = (p,q) => perform(start(p),[Select(Resize(Point(q,Some(ByChar))))]);
  let (l,r) = Point.compare(a,b) <= 0 ? (a,b) : (b,a);
  let left = drag(r,l);
  let right = drag(l,r);
  let check = (d,before,manual) => {
    let after = perform(before,[focus(d)]);
    keeps_text(before,after)
    && idempotent(d,after)
    && (Poly.equal(observe(manual),observe(after)) || QCheck.Test.fail_reportf("manual: %s vs %s",printer(manual),printer(after)))
    && same_actions(click,manual,after);
  };
  check(Left,right,left) && check(Right,left,right);
};

let tests = ("Selection.Focus", [
  test_case("Left then Delete removes the minus",`Quick,delete_minus),
  test_case("typing replaces the prefix",`Quick,replace_prefix),
  ...QuickAndSlow.law(~quick=6,~count=120,"focus preserves text, is idempotent and acts like a drag",ranges,refocus)
]);

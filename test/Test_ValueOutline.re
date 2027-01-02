open Haz3lcore;
open Language;
open ValueOutline;
open Alcotest;

let value =
  OutlineValue.make(
    ~text=ProjectorInfo.utility_shown.seg_to_string,
    ~print=ProjectorInfo.utility_shown.term_to_seg,
    ~show_implicit_quantifiers=true,
  );

/* Compare what the drawer actually draws, including labels and counts.
   Independently printed tiles can have different fresh IDs. */
let rec lines = (o: out('source)) =>
  switch (o) {
  | Row(l, body, s) =>
    let text =
      switch (body) {
      | Text(t, _)
      | Reference(_, t, _)
      | Summary(_, t) => t
      | Pretty(_, seg, _)
      | Segment(seg) => Printer.of_segment(~holes="?", seg)
      | More(_, n, _, noun) => count_note(n, noun)
      };
    [l ++ text ++ s];
  | Block(b) =>
    [b.label ++ b.opener, ...List.concat_map(b.kids, ~f=lines)]
    @ [b.closer ++ b.suffix]
  };

/* Opening a folded module again restores every row, including its page. */
let reopening_restores_the_rows = ((v, width)) => {
  let root =
    IdTagged.FreshGrammar.Exp.module_(
      List.init(13, ~f=i => Mod.fresh(ModVal("x" ++ Int.to_string(i), v))),
    );
  let draw = folds => layout(~width, ~rows=7, ~folds, value(root)) |> lines;
  let opened = change(change(no_folds, "", Open(true)), "", Show(8));
  let folded = change(opened, "", Open(false));
  let before = draw(opened);
  List.length(before) == 11
  && List.length(draw(folded)) == 1
  && List.equal(String.equal, before, draw(change(folded, "", Open(true))));
};

let nested = () => {
  module E = IdTagged.FreshGrammar.Exp;
  let m =
    E.module_([
      Mod.fresh(
        ModVal("N", E.module_([Mod.fresh(ModVal("x", E.int(7)))])),
      ),
    ]);
  let open_ = change(no_folds, "", Open(true));
  let draw = b =>
    layout(
      ~width=42,
      ~rows=8,
      ~folds=change(open_, "0", Open(b)),
      value(m),
    )
    |> lines;
  check(list(string), "fold N", ["{", "module N = {…}", "}"], draw(false));
  check(
    list(string),
    "open N",
    ["{", "module N = {", "let x = 7", "}", "}"],
    draw(true),
  );
};

let tests = (
  "ValueOutline",
  [test_case("module members open in place", `Quick, nested)]
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=120,
      "reopening_restores_the_rows",
      QCheck.make(
        ~print=
          ((v, w)) =>
            Test_Abbreviate.probe_render(v) ++ " / " ++ Int.to_string(w),
        QCheck.Gen.(pair(Test_Abbreviate.gen_value, int_range(10, 45))),
      ),
      reopening_restores_the_rows,
    ),
);

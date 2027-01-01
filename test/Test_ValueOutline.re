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
let rec lines = (o: out) =>
  switch (o) {
  | Row(l, body, s) =>
    let text =
      switch (body) {
      | Text(t)
      | Summary(_, t) => t
      | Pretty(_, seg, _) => Printer.of_segment(~holes="?", seg)
      | More(_, n, _) => count_note(n)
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

let closure_keeps_captured_bindings = () => {
  module E = IdTagged.FreshGrammar.Exp;
  let env = Environment.extend(Environment.empty, ("k", E.int(10)));
  let body = E.bin_op(Int(Plus), E.var("x"), E.var("k"));
  let fn =
    E.closure(
      env,
      E.fn(IdTagged.FreshGrammar.Pat.var("x"), body, None, None),
    );
  let m = E.module_([Mod.fresh(ModVal("f", fn))]);
  check(
    list(string),
    "root closure",
    ["fun x -> x + 10"],
    layout(~width=42, ~rows=8, ~folds=no_folds, value(fn)) |> lines,
  );
  check(
    list(string),
    "module inline",
    ["{let f = fun x -> x + 10}"],
    layout(~width=42, ~rows=8, ~folds=no_folds, value(m)) |> lines,
  );
  check(
    list(string),
    "module expanded",
    ["{", "let f = fun x -> x + 10", "}"],
    layout(
      ~width=42,
      ~rows=8,
      ~folds=change(no_folds, "", Open(true)),
      value(m),
    )
    |> lines,
  );
};

let singleton_unlabeled_tuple = () => {
  module E = IdTagged.FreshGrammar.Exp;
  let t = E.tuple([E.int(7)]);
  let c = E.ap(Forward, E.constructor("Wrap", None), t);
  let open_root = change(no_folds, "", Open(true));
  check(
    list(string),
    "standalone 1-tuple inline",
    ["(_ = 7)"],
    layout(~width=42, ~rows=8, ~folds=no_folds, value(t)) |> lines,
  );
  check(
    list(string),
    "standalone 1-tuple expanded",
    ["(", "_ = 7", ")"],
    layout(~width=42, ~rows=8, ~folds=open_root, value(t)) |> lines,
  );
  check(
    list(string),
    "constructor 1-tuple arg expanded",
    ["Wrap(", "_ = 7", ")"],
    layout(~width=42, ~rows=8, ~folds=open_root, value(c)) |> lines,
  );
};

let non_val_module_items_bounded_and_stripped = () => {
  module E = IdTagged.FreshGrammar.Exp;
  module P = IdTagged.FreshGrammar.Pat;
  module T = IdTagged.FreshGrammar.Typ;
  let ascribed_let =
    Mod.fresh(ModLet(P.var("x"), E.asc(E.int(1), T.int())));
  let m = E.module_([ascribed_let]);
  check(
    list(string),
    "expanded ModLet strips ascription",
    ["{", "let x = 1", "}"],
    layout(
      ~width=42,
      ~rows=8,
      ~folds=change(no_folds, "", Open(true)),
      value(m),
    )
    |> lines,
  );
  let huge_type =
    Mod.fresh(
      ModType(
        IdTagged.FreshGrammar.TPat.var("Big"),
        T.prod(List.init(200, ~f=_ => T.int())),
      ),
    );
  let prints = ref(0);
  let counting_value =
    OutlineValue.make(
      ~text=ProjectorInfo.utility_shown.seg_to_string,
      ~print=
        (~inline, any) => {
          incr(prints);
          ProjectorInfo.utility_shown.term_to_seg(~inline, any);
        },
      ~show_implicit_quantifiers=true,
    );
  let huge_m = E.module_([huge_type]);
  let out =
    layout(
      ~width=20,
      ~rows=8,
      ~folds=change(no_folds, "", Open(true)),
      counting_value(huge_m),
    );
  check(
    list(string),
    "huge ModType collapses to ellipsis",
    ["{", "…", "}"],
    lines(out),
  );
  check(int, "huge ModType declined before printing", 0, prints^);
};

let tests = (
  "ValueOutline",
  [
    test_case("module members open in place", `Quick, nested),
    test_case(
      "closures keep captured bindings when expanded",
      `Quick,
      closure_keeps_captured_bindings,
    ),
    test_case(
      "expanded one-element unlabeled tuples keep explicit non-label",
      `Quick,
      singleton_unlabeled_tuple,
    ),
    test_case(
      "non-value module items are bounded and strip ascriptions",
      `Quick,
      non_val_module_items_bounded_and_stripped,
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=6,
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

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
  | Row(l, _, body, s) =>
    let text =
      switch (body) {
      | Text(t, _)
      | Reference(_, t, _, _)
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

let lists_tuples_and_applications = () => {
  module E = IdTagged.FreshGrammar.Exp;
  module T = IdTagged.FreshGrammar.Typ;
  let open_root = change(no_folds, "", Open(true));
  let draw = e =>
    layout(~width=42, ~rows=10, ~folds=open_root, value(e)) |> lines;
  check(
    list(string),
    "list rows",
    ["[", "1,", "2", "]"],
    draw(E.list_lit(~ty=T.unknown(Internal), [E.int(1), E.int(2)])),
  );
  check(
    list(string),
    "labeled and unlabeled tuple rows",
    ["(", "a = 1,", "2", ")"],
    draw(
      E.tuple_entries([
        E.labeled("a", E.int(1)),
        Grammar.Unlabeled(E.int(2)),
      ]),
    ),
  );
  check(
    list(string),
    "constructor single arg",
    ["Some(", "1", ")"],
    draw(E.ap(Forward, E.constructor("Some", None), E.int(1))),
  );
  check(
    list(string),
    "constructor tuple args",
    ["Node(", "left = 1,", "right = 2", ")"],
    draw(
      E.ap(
        Forward,
        E.constructor("Node", None),
        E.tuple_entries([
          E.labeled("left", E.int(1)),
          E.labeled("right", E.int(2)),
        ]),
      ),
    ),
  );
  check(
    list(string),
    "deferred builtin application",
    ["string_sub(", "_,", "1", ")"],
    draw(
      E.deferred_ap(
        E.builtin_fun("string_sub"),
        [E.deferral(InAp), E.int(1)],
      ),
    ),
  );
  check(
    list(string),
    "non-ModVal type item",
    ["{", "type T = Int;", "let x = 1", "}"],
    draw(
      E.module_([
        Mod.fresh(ModType(IdTagged.FreshGrammar.TPat.var("T"), T.int())),
        Mod.fresh(ModVal("x", E.int(1))),
      ]),
    ),
  );
};

let pretty_leaf_and_nested_overflow = () => {
  module E = IdTagged.FreshGrammar.Exp;
  let long_fn =
    E.fn(
      IdTagged.FreshGrammar.Pat.var("x"),
      E.if_(E.var("x"), E.int(1), E.int(2)),
      None,
      None,
    );
  let root_open =
    layout(~width=20, ~rows=8, ~folds=no_folds, value(long_fn));
  check(bool, "root multi-line leaf uses Pretty", true, rows(root_open) > 1);
  let root_folded =
    layout(
      ~width=20,
      ~rows=8,
      ~folds=change(no_folds, "", Open(false)),
      value(long_fn),
    );
  check(list(string), "folded root leaf", ["…"], lines(root_folded));
  /* A multi-line leaf inside a module starts collapsed and opens on demand. */
  let m = E.module_([Mod.fresh(ModVal("f", long_fn))]);
  let m_open = change(no_folds, "", Open(true));
  check(
    list(string),
    "child leaf starts collapsed",
    ["{", "let f = …", "}"],
    layout(~width=20, ~rows=8, ~folds=m_open, value(m)) |> lines,
  );
  let child_opened =
    layout(
      ~width=20,
      ~rows=8,
      ~folds=change(m_open, "0", Open(true)),
      value(m),
    );
  check(
    bool,
    "opened child leaf spans multiple rows",
    true,
    rows(child_opened) > 3,
  );
  /* A nested group too tall for remaining rows stays folded automatically. */
  let big_inner =
    E.module_(
      List.init(6, ~f=i =>
        Mod.fresh(ModVal("y" ++ Int.to_string(i), E.int(i)))
      ),
    );
  let outer =
    E.module_([
      Mod.fresh(ModVal("N", big_inner)),
      Mod.fresh(ModVal("z", E.int(0))),
    ]);
  check(
    list(string),
    "oversized nested module stays folded",
    ["{", "module N = {…};", "let z = 0", "}"],
    layout(~width=25, ~rows=6, ~folds=no_folds, value(outer)) |> lines,
  );
};

/* Auto-layout of any group stays within the row budget, and every non-brief
   one-line row fits within the column width. */
let auto_layout_respects_budget = ((v, width, max_rows)) => {
  let out = layout(~width, ~rows=max_rows, ~folds=no_folds, value(v));
  let cols = Util.Unicode.Width.columns_of_string;
  let rec fits_width = (indent, o) =>
    switch (o) {
    | Row(label, _, Text(s, _) | Reference(_, s, _, _), suffix) =>
      indent + cols(label) + cols(s) + cols(suffix) <= width
    | Row(label, _, Summary(_, s), suffix) =>
      String.is_substring(s, ~substring="…")
      || indent
      + cols(label)
      + cols(s)
      + cols(suffix) <= width
    | Row(_, _, Segment(_) | Pretty(_, _, _) | More(_, _, _, _), _) => true
    | Block(b) => List.for_all(b.kids, ~f=fits_width(indent + 2))
    };
  let root_pretty =
    switch (out) {
    | Row(_, _, Pretty(_, _, _), _) => true
    | Row(_, _, Text(_) | Segment(_) | Summary(_) | Reference(_) | More(_), _)
    | Block(_) => false
    };
  (root_pretty || rows(out) <= max_rows) && fits_width(0, out);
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
    test_case(
      "lists, tuples, applications and type items expand into rows",
      `Quick,
      lists_tuples_and_applications,
    ),
    test_case(
      "pretty leaves and oversized nested groups fold cleanly",
      `Quick,
      pretty_leaf_and_nested_overflow,
    ),
  ]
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
    )
  @ QuickAndSlow.law(
      ~quick=10,
      ~count=120,
      "auto_layout_respects_budget",
      QCheck.make(
        ~print=
          ((v, w, r)) =>
            Test_Abbreviate.probe_render(v)
            ++ " / "
            ++ Int.to_string(w)
            ++ "x"
            ++ Int.to_string(r),
        QCheck.Gen.(
          triple(
            Test_Abbreviate.gen_value,
            int_range(10, 45),
            int_range(3, 15),
          )
        ),
      ),
      auto_layout_respects_budget,
    ),
);

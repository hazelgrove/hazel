open Language;
module H = Virtual_dom_test_helpers.Node_helpers;

/* Place a single known edit among equal siblings at arbitrary positions.
   The two signatures list their members in opposite orders. */
let examples =
  QCheck.make(
    ~print=QCheck.Print.(triple(int, int, bool)),
    QCheck.Gen.(triple(int_range(1, 5), int_range(1, 12), bool)),
  );

let signature = (depth, slot, argument, actual) => {
  let int = Typ.fresh(Atom(Int));
  let changed = actual ? Typ.fresh(Atom(Bool)) : int;
  let arrow: Typ.term = argument ? Arrow(changed, int) : Arrow(int, changed);
  let rec nest = n => {
    let here =
      n == 1
        ? Sig.val_item("read", Typ.fresh(arrow))
        : Sig.module_item("IO", nest(n - 1));
    let items =
      List.init(slot + 1, ~f=i =>
        i == slot ? here : Sig.val_item("x" ++ string_of_int(i), int)
      );
    Typ.fresh(Sig(Open(actual ? List.rev(items) : items)));
  };
  nest(depth) |> TypeDecl.close(Ctx.empty);
};
let render = ((depth, slot, argument)) => {
  let ty = signature(depth, slot, argument);
  Web.TypeComparisonView.draw(
    ~place=Panel("test", 72, 5),
    ~globals=Test_ContextInspector.globals,
    ~ctx=Ctx.empty,
    ~expected=ty(false),
    ~actual=ty(true),
    () =>
    []
  )
  |> List.hd_exn
  |> H.unsafe_convert_exn;
};
let texts = (view, selector) =>
  H.select(view, ~selector) |> List.map(~f=Test_ContextInspector.text);

/* Only the two tokens substituted for one another are marked, in order. */
let marks_the_edit = view => {
  let marked = texts(view, ".mismatch-part");
  List.equal(String.equal, marked, ["Int", "Bool"])
  || QCheck.Test.fail_reportf(
       "marks_the_edit: [%s]",
       String.concat(marked, ~sep=", "),
     );
};

/* The location names the edited path, including which side of the arrow. */
let names_the_edit = ((depth, _, argument), view) => {
  let path = String.concat(List.init(depth - 1, ~f=_ => "IO."));
  let location =
    "Type mismatch at "
    ++ path
    ++ "read · "
    ++ (argument ? "argument" : "result");
  let printed = List.hd_exn(texts(view, ".comparison-message"));
  String.equal(location, printed)
  || QCheck.Test.fail_reportf(
       "names_the_edit: %s versus %s",
       location,
       printed,
     );
};

/* No identical sibling is printed, and the single count covers them all. */
let folds_the_rest = ((depth, slot, _), view) => {
  let n = depth * slot;
  let count =
    string_of_int(n) ++ (n == 1 ? " member agrees" : " members agree");
  List.equal(String.equal, texts(view, ".agreeing"), [count])
  && !
       String.is_substring(
         Test_ContextInspector.text(view),
         ~substring="let x",
       )
  || QCheck.Test.fail_reportf(
       "folds_the_rest: expected %s in %s",
       count,
       Test_ContextInspector.text(view),
     );
};
let mismatch = edit => {
  let view = render(edit);
  marks_the_edit(view)
  && names_the_edit(edit, view)
  && folds_the_rest(edit, view);
};

let whole_node_mismatch_location = () => {
  open Alcotest;
  let int = Typ.fresh(Atom(Int));
  let bool = Typ.fresh(Atom(Bool));
  let arrow = Typ.fresh(Arrow(int, bool));
  let loc = (~expected, ~actual) =>
    Haz3lcore.OutlineDifference.compare(~ctx=Ctx.empty, ~expected, ~actual)
    |> Haz3lcore.OutlineDifference.location;
  check(string, "arrow vs atom", "", loc(~expected=arrow, ~actual=int));
  check(
    string,
    "sig vs atom",
    "",
    loc(
      ~expected=Typ.fresh(Sig(Open([Sig.val_item("a", int)]))),
      ~actual=int,
    ),
  );
  check(
    string,
    "member with arrow vs atom",
    "f",
    loc(
      ~expected=
        Typ.fresh(
          Sig(Open([Sig.val_item("f", arrow), Sig.val_item("x", int)])),
        ),
      ~actual=
        Typ.fresh(
          Sig(Open([Sig.val_item("f", int), Sig.val_item("x", int)])),
        ),
    ),
  );
  check(
    string,
    "missing arrow member",
    "a",
    loc(
      ~expected=
        Typ.fresh(
          Sig(Open([Sig.val_item("a", arrow), Sig.val_item("b", int)])),
        ),
      ~actual=Typ.fresh(Sig(Open([Sig.val_item("b", int)]))),
    ),
  );
  let variant = name =>
    ConstructorMap.Variant(
      name,
      ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
      None,
    );
  check(
    string,
    "sum with extra variant on actual",
    "B",
    loc(
      ~expected=Typ.fresh(Sum([variant("A")])),
      ~actual=Typ.fresh(Sum([variant("A"), variant("B")])),
    ),
  );
};

let renamed_tuple_label_keeps_body = () => {
  open Alcotest;
  let int_ty = Typ.fresh(Atom(Int));
  let bool_ty = Typ.fresh(Atom(Bool));
  let body =
    Typ.fresh(
      Sig(Open([Sig.val_item("x", int_ty), Sig.val_item("y", bool_ty)])),
    );
  let expected =
    Typ.fresh(
      Prod([
        TupleEntry.labeled("a", body),
        TupleEntry.labeled("c", int_ty),
      ]),
    );
  let actual =
    Typ.fresh(
      Prod([
        TupleEntry.labeled("b", body),
        TupleEntry.labeled("c", int_ty),
      ]),
    );
  let pair =
    Haz3lcore.OutlineDifference.compare(~ctx=Ctx.empty, ~expected, ~actual);
  check(
    string,
    "location names renamed label",
    "a",
    Haz3lcore.OutlineDifference.location(pair),
  );
  check(int, "only agreeing entry c counts", 1, pair.agree);
  let rendered =
    Web.TypeComparisonView.draw(
      ~place=Panel("label-test", 72, 10),
      ~globals=Test_ContextInspector.globals,
      ~ctx=Ctx.empty,
      ~expected,
      ~actual,
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn
    |> Test_ContextInspector.text;
  check(
    bool,
    "keeps inner signature member x",
    true,
    String.is_substring(rendered, ~substring="let x"),
  );
};

let type_hole_is_not_a_mismatch = () => {
  open Alcotest;
  let int_ty = Typ.fresh(Atom(Int));
  let bool_ty = Typ.fresh(Atom(Bool));
  let str_ty = Typ.fresh(Atom(String));
  let hole_ty = Typ.fresh(Unknown(Internal));
  let expected =
    Typ.fresh(
      Sig(Open([Sig.val_item("a", bool_ty), Sig.val_item("b", str_ty)])),
    );
  let actual =
    Typ.fresh(
      Sig(Open([Sig.val_item("a", hole_ty), Sig.val_item("b", int_ty)])),
    );
  let pair =
    Haz3lcore.OutlineDifference.compare(~ctx=Ctx.empty, ~expected, ~actual);
  check(
    string,
    "location points at b, not hole-consistent a",
    "b",
    Haz3lcore.OutlineDifference.location(pair),
  );
  check(int, "hole-consistent a agrees", 1, pair.agree);
  let view =
    Web.TypeComparisonView.draw(
      ~place=Panel("hole-test", 72, 8),
      ~globals=Test_ContextInspector.globals,
      ~ctx=Ctx.empty,
      ~expected,
      ~actual,
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  check(
    list(string),
    "only String and Int are marked",
    ["String", "Int"],
    texts(view, ".mismatch-part"),
  );
  let tup_expected =
    Typ.fresh(Prod([Unlabeled(bool_ty), Unlabeled(str_ty)]));
  let tup_actual =
    Typ.fresh(Prod([Unlabeled(hole_ty), Unlabeled(int_ty)]));
  let tup_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=tup_expected,
      ~actual=tup_actual,
    );
  check(
    string,
    "tuple hole points at entry 2",
    "entry 2",
    Haz3lcore.OutlineDifference.location(tup_pair),
  );
  check(int, "tuple hole entry agrees", 1, tup_pair.agree);
};

let asymmetric_agree_shows_toggle = () => {
  open Alcotest;
  let variant = name =>
    ConstructorMap.Variant(
      name,
      ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
      None,
    );
  let expected = Typ.fresh(Sum([variant("A")]));
  let actual = Typ.fresh(Sum([variant("A"), variant("B")]));
  let pair =
    Haz3lcore.OutlineDifference.compare(~ctx=Ctx.empty, ~expected, ~actual);
  check(int, "extra variant side folded A", 1, pair.agree);
  let view =
    Web.TypeComparisonView.draw(
      ~place=Panel("asym-sum", 72, 8),
      ~globals=Test_ContextInspector.globals,
      ~ctx=Ctx.empty,
      ~expected,
      ~actual,
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  check(
    list(string),
    "reveal button shown for one-sided fold",
    ["1 entry agrees"],
    texts(view, ".agreeing"),
  );
  let pair_entry =
    Test_ContextInspector.alias_entry("type Pair = (Int, Bool) in 1", "Pair");
  let ctx = Ctx.of_entries([TVarEntry(pair_entry)]);
  let alias_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx,
      ~expected=Typ.fresh(Var(pair_entry.name)),
      ~actual=
        Typ.fresh(
          Prod([
            Unlabeled(Typ.fresh(Atom(Int))),
            Unlabeled(Typ.fresh(Atom(String))),
          ]),
        ),
    );
  check(
    int,
    "tuple alias vs inline tuple counts hidden entry",
    1,
    alias_pair.agree,
  );
};

let multiline_abstract_and_sum_highlights = () => {
  open Alcotest;
  let int_ty = Typ.fresh(Atom(Int));
  let bool_ty = Typ.fresh(Atom(Bool));
  let str_ty = Typ.fresh(Atom(String));
  let expected_sig =
    Typ.fresh(
      Sig(
        Open([
          Sig.fresh(SigType(IdTagged.FreshGrammar.TPat.var("T"), None)),
          Sig.val_item("x", int_ty),
        ]),
      ),
    );
  let actual_sig =
    Typ.fresh(
      Sig(
        Open([
          Sig.type_item(~id=Id.mk(), "T", bool_ty),
          Sig.val_item("x", int_ty),
        ]),
      ),
    );
  let sig_view =
    Web.TypeComparisonView.draw(
      ~place=Panel("abstract-test", 72, 8),
      ~globals=Test_ContextInspector.globals,
      ~ctx=Ctx.empty,
      ~expected=expected_sig,
      ~actual=actual_sig,
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  let cols = H.select(sig_view, ~selector=".compared-type");
  check(int, "two comparison columns", 2, List.length(cols));
  check(
    bool,
    "abstract type member on expected side is marked",
    true,
    !List.is_empty(texts(List.nth_exn(cols, 0), ".mismatch-part")),
  );
  let variant = (~payload=?, name) =>
    ConstructorMap.Variant(
      name,
      ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
      payload,
    );
  let sum_expected =
    Typ.fresh(
      Sum([
        variant("A"),
        variant(~payload=int_ty, "B"),
        variant(~payload=int_ty, "C"),
        variant("D"),
      ]),
    );
  let sum_actual =
    Typ.fresh(
      Sum([
        variant("A"),
        variant(~payload=bool_ty, "B"),
        variant(~payload=str_ty, "C"),
        variant("D"),
        variant("Extra"),
      ]),
    );
  /* Narrow width forces the sum into a multiline block so each variant
     renders through OutlineType's variant branch. */
  let sum_view =
    Web.TypeComparisonView.draw(
      ~place=Panel("sum-multi", 24, 12),
      ~globals=Test_ContextInspector.globals,
      ~ctx=Ctx.empty,
      ~expected=sum_expected,
      ~actual=sum_actual,
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  let sum_cols = H.select(sum_view, ~selector=".compared-type");
  let actual_marks = texts(List.nth_exn(sum_cols, 1), ".mismatch-part");
  check(
    bool,
    "second differing payload variant is marked",
    true,
    List.mem(actual_marks, "String", ~equal=String.equal),
  );
  check(
    bool,
    "nullary extra variant is marked",
    true,
    List.mem(actual_marks, "Extra", ~equal=String.equal),
  );
};

let poly_wrapper_descends_to_differing_member = () => {
  open Alcotest;
  let int_ty = Typ.fresh(Atom(Int));
  let bool_ty = Typ.fresh(Atom(Bool));
  let a_var = Typ.fresh(Var(TyVar.of_written("a")));
  let poly_sig = res =>
    Typ.fresh(
      Poly(
        IdTagged.FreshGrammar.TPat.var("a"),
        Typ.fresh(
          Sig(
            Open([
              Sig.val_item("same", a_var),
              Sig.val_item("f", Typ.fresh(Arrow(a_var, res))),
            ]),
          ),
        ),
      ),
    );
  let pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=poly_sig(int_ty),
      ~actual=poly_sig(bool_ty),
    );
  check(
    string,
    "location descends through Poly into differing member",
    "f · result",
    Haz3lcore.OutlineDifference.location(pair),
  );
  check(int, "agreeing member inside Poly is folded", 1, pair.agree);
};

let tests = (
  "OutlineDifference",
  Alcotest.[
    test_case(
      "whole-node mismatch location",
      `Quick,
      whole_node_mismatch_location,
    ),
    test_case(
      "renamed tuple label keeps body",
      `Quick,
      renamed_tuple_label_keeps_body,
    ),
    test_case(
      "type hole is not a mismatch",
      `Quick,
      type_hole_is_not_a_mismatch,
    ),
    test_case(
      "asymmetric agree shows toggle",
      `Quick,
      asymmetric_agree_shows_toggle,
    ),
    test_case(
      "multiline abstract and sum highlights",
      `Quick,
      multiline_abstract_and_sum_highlights,
    ),
    test_case(
      "Poly wrapper descends to differing member",
      `Quick,
      poly_wrapper_descends_to_differing_member,
    ),
  ]
  @ QuickAndSlow.law(~quick=2, ~count=40, "mismatch", examples, mismatch),
);

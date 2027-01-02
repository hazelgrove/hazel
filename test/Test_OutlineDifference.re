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

let core_type_forms_coverage = () => {
  open Alcotest;
  let int_ty = Typ.fresh(Atom(Int));
  let bool_ty = Typ.fresh(Atom(Bool));
  let str_ty = Typ.fresh(Atom(String));

  /* Signature alias expanded via Typ.head_sig, plus type member and empty hole item. */
  let api_sig =
    Typ.fresh(
      Sig(
        Open([
          Sig.type_item(~id=Id.mk(), "T", int_ty),
          Sig.val_item("x", int_ty),
          Sig.fresh(EmptyHole),
        ]),
      ),
    )
    |> TypeDecl.close(Ctx.empty);
  let ctx =
    Ctx.extend_alias(Ctx.empty, TyVar.of_written("API"), Id.mk(), api_sig);
  let actual_api =
    Typ.fresh(
      Sig(
        Open([
          Sig.type_item(~id=Id.mk(), "T", bool_ty),
          Sig.val_item("x", int_ty),
        ]),
      ),
    )
    |> TypeDecl.close(Ctx.empty);
  let alias_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx,
      ~expected=Typ.fresh(Var(TyVar.of_written("API"))),
      ~actual=actual_api,
    );
  check(
    string,
    "alias signature locates differing type member",
    "T",
    Haz3lcore.OutlineDifference.location(alias_pair),
  );
  check(int, "alias signature folds agreeing member", 1, alias_pair.agree);
  check(
    bool,
    "signature comparison uses Member noun",
    true,
    switch (alias_pair.noun) {
    | Member => true
    | Entry => false
    },
  );

  /* Unlabeled and labeled tuples. */
  let unlabeled_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=Typ.fresh(Prod([Unlabeled(int_ty), Unlabeled(bool_ty)])),
      ~actual=Typ.fresh(Prod([Unlabeled(int_ty), Unlabeled(str_ty)])),
    );
  check(
    string,
    "unlabeled tuple locates by 1-based entry index",
    "entry 2",
    Haz3lcore.OutlineDifference.location(unlabeled_pair),
  );
  check(int, "unlabeled tuple folds agreeing entry", 1, unlabeled_pair.agree);
  check(
    bool,
    "tuple comparison uses Entry noun",
    true,
    switch (unlabeled_pair.noun) {
    | Entry => true
    | Member => false
    },
  );

  let labeled_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=
        Typ.fresh(
          Prod([
            TupleEntry.labeled("a", int_ty),
            TupleEntry.labeled("b", bool_ty),
          ]),
        ),
      ~actual=
        Typ.fresh(
          Prod([
            TupleEntry.labeled("a", int_ty),
            TupleEntry.labeled("b", str_ty),
          ]),
        ),
    );
  check(
    string,
    "labeled tuple locates by label name",
    "b",
    Haz3lcore.OutlineDifference.location(labeled_pair),
  );
  check(int, "labeled tuple folds agreeing entry", 1, labeled_pair.agree);

  /* Sum with BadEntry and payload variants. */
  let mk_var = (~payload=?, name) =>
    ConstructorMap.Variant(
      name,
      ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
      payload,
    );
  let sum_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=
        Typ.fresh(
          Sum([
            mk_var(~payload=bool_ty, "Ok"),
            mk_var(~payload=int_ty, "Err"),
          ]),
        ),
      ~actual=
        Typ.fresh(
          Sum([
            mk_var(~payload=bool_ty, "Ok"),
            mk_var(~payload=str_ty, "Err"),
            BadEntry(int_ty),
          ]),
        ),
    );
  check(
    string,
    "sum locates differing payload variant",
    "Err",
    Haz3lcore.OutlineDifference.location(sum_pair),
  );
  check(int, "sum folds agreeing variant beside BadEntry", 1, sum_pair.agree);
  check(
    bool,
    "sum comparison uses Entry noun",
    true,
    switch (sum_pair.noun) {
    | Entry => true
    | Member => false
    },
  );

  /* Parens and List, plus OutlineType compare mode with parenthesized tuple. */
  let list_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=Typ.fresh(Parens(Typ.fresh(List(int_ty)))),
      ~actual=Typ.fresh(Parens(Typ.fresh(List(bool_ty)))),
    );
  check(
    string,
    "parens around list locates element",
    "element",
    Haz3lcore.OutlineDifference.location(list_pair),
  );

  let paren_tuple_view =
    Web.TypeComparisonView.draw(
      ~place=Panel("paren-tuple", 72, 6),
      ~globals=Test_ContextInspector.globals,
      ~ctx=Ctx.empty,
      ~expected=
        Typ.fresh(
          Parens(
            Typ.fresh(Prod([Unlabeled(int_ty), Unlabeled(bool_ty)])),
          ),
        ),
      ~actual=
        Typ.fresh(
          Parens(Typ.fresh(Prod([Unlabeled(int_ty), Unlabeled(str_ty)]))),
        ),
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  check(
    list(string),
    "parenthesized tuple comparison highlights differing entries",
    ["Bool", "String"],
    texts(paren_tuple_view, ".mismatch-part"),
  );

  /* Fallback to actual.location when expected has no differing members. */
  let subset_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=Typ.fresh(Sig(Open([Sig.val_item("a", int_ty)]))),
      ~actual=
        Typ.fresh(
          Sig(
            Open([Sig.val_item("a", int_ty), Sig.val_item("b", bool_ty)]),
          ),
        ),
    );
  check(
    string,
    "expected location is empty",
    "",
    subset_pair.expected.location,
  );
  check(
    string,
    "location falls back to actual.location",
    "b",
    Haz3lcore.OutlineDifference.location(subset_pair),
  );
};

type container =
  | SigVal
  | SigType
  | LabeledProd
  | UnlabeledProd
  | SumPayload
  | PolySig;

type edit_kind =
  | ArrowArg
  | ArrowRes
  | ListElem
  | ParenAtom
  | WholeForm;

let form_examples = {
  let gen_container =
    QCheck.Gen.oneof_list([
      SigVal,
      SigType,
      LabeledProd,
      UnlabeledProd,
      SumPayload,
      PolySig,
    ]);
  let gen_edit =
    QCheck.Gen.oneof_list([
      ArrowArg,
      ArrowRes,
      ListElem,
      ParenAtom,
      WholeForm,
    ]);
  let show_container =
    fun
    | SigVal => "SigVal"
    | SigType => "SigType"
    | LabeledProd => "LabeledProd"
    | UnlabeledProd => "UnlabeledProd"
    | SumPayload => "SumPayload"
    | PolySig => "PolySig";
  let show_edit =
    fun
    | ArrowArg => "ArrowArg"
    | ArrowRes => "ArrowRes"
    | ListElem => "ListElem"
    | ParenAtom => "ParenAtom"
    | WholeForm => "WholeForm";
  QCheck.make(
    ~print=
      ((c, e, n, s, h)) =>
        Printf.sprintf(
          "(%s, %s, n=%d, slot=%d, hole=%b)",
          show_container(c),
          show_edit(e),
          n,
          s,
          h,
        ),
    QCheck.Gen.(
      gen_container
      >>= (
        c =>
          gen_edit
          >>= (
            e =>
              int_range(1, 5)
              >>= (
                n =>
                  int_range(0, n)
                  >>= (
                    slot =>
                      bool
                      >>= (with_hole => return((c, e, n, slot, with_hole)))
                  )
              )
          )
      )
    ),
  );
};

let form_mismatch = ((container, edit, siblings, slot, with_hole)) => {
  let int_ty = Typ.fresh(Atom(Int));
  let bool_ty = Typ.fresh(Atom(Bool));
  let str_ty = Typ.fresh(Atom(String));
  let hole_ty = Typ.fresh(Unknown(Internal));
  let leaf = actual =>
    switch (edit) {
    | ArrowArg => Typ.fresh(Arrow(actual ? bool_ty : int_ty, int_ty))
    | ArrowRes => Typ.fresh(Arrow(int_ty, actual ? bool_ty : int_ty))
    | ListElem => Typ.fresh(List(actual ? bool_ty : int_ty))
    | ParenAtom => Typ.fresh(Parens(actual ? bool_ty : int_ty))
    | WholeForm => actual ? bool_ty : Typ.fresh(Arrow(int_ty, int_ty))
    };
  let suffix =
    switch (edit) {
    | ArrowArg => " · argument"
    | ArrowRes => " · result"
    | ListElem => " · element"
    | ParenAtom
    | WholeForm => ""
    };
  let mk_var = (~payload=?, name) =>
    ConstructorMap.Variant(
      name,
      ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
      payload,
    );
  let has_hole =
    switch (container) {
    | SigVal
    | LabeledProd
    | PolySig => with_hole
    | SigType
    | UnlabeledProd
    | SumPayload => false
    };
  let build = actual => {
    let target = leaf(actual);
    switch (container) {
    | SigVal =>
      let items =
        List.init(siblings + 1, ~f=i =>
          i == slot
            ? Sig.val_item("target", target)
            : Sig.val_item("x" ++ string_of_int(i), int_ty)
        )
        @ (has_hole ? [Sig.val_item("h", actual ? hole_ty : str_ty)] : []);
      Typ.fresh(Sig(Open(actual ? List.rev(items) : items)))
      |> TypeDecl.close(Ctx.empty);
    | SigType =>
      let items =
        List.init(siblings + 1, ~f=i =>
          i == slot
            ? Sig.type_item(~id=Id.mk(), "Target", target)
            : Sig.val_item("x" ++ string_of_int(i), int_ty)
        );
      Typ.fresh(Sig(Open(actual ? List.rev(items) : items)))
      |> TypeDecl.close(Ctx.empty);
    | LabeledProd =>
      let entries =
        List.init(siblings + 1, ~f=i =>
          i == slot
            ? TupleEntry.labeled("target", target)
            : TupleEntry.labeled("x" ++ string_of_int(i), int_ty)
        )
        @ (
          has_hole
            ? [TupleEntry.labeled("h", actual ? hole_ty : str_ty)] : []
        );
      Typ.fresh(Prod(actual ? List.rev(entries) : entries));
    | UnlabeledProd =>
      Typ.fresh(
        Prod(
          List.init(siblings + 1, ~f=i =>
            Grammar.Unlabeled(i == slot ? target : int_ty)
          ),
        ),
      )
    | SumPayload =>
      let variants =
        List.init(siblings + 1, ~f=i =>
          i == slot
            ? mk_var(~payload=target, "Hit")
            : mk_var(~payload=int_ty, "V" ++ string_of_int(i))
        );
      Typ.fresh(Sum(actual ? List.rev(variants) : variants));
    | PolySig =>
      let items =
        List.init(siblings + 1, ~f=i =>
          i == slot
            ? Sig.val_item("target", target)
            : Sig.val_item("x" ++ string_of_int(i), int_ty)
        )
        @ (has_hole ? [Sig.val_item("h", actual ? hole_ty : str_ty)] : []);
      let body =
        Typ.fresh(Sig(Open(actual ? List.rev(items) : items)))
        |> TypeDecl.close(Ctx.empty);
      Typ.fresh(Poly(IdTagged.FreshGrammar.TPat.var("a"), body));
    };
  };
  let expected_path =
    (
      switch (container) {
      | SigVal
      | LabeledProd
      | PolySig => "target"
      | SigType => "Target"
      | UnlabeledProd => "entry " ++ string_of_int(slot + 1)
      | SumPayload => "Hit"
      }
    )
    ++ suffix;
  let expected_agree = siblings + (has_hole ? 1 : 0);
  let expected_noun =
    switch (container) {
    | SigVal
    | SigType
    | PolySig => Haz3lcore.OutlineDifference.Member
    | LabeledProd
    | UnlabeledProd
    | SumPayload => Entry
    };
  let expected_ty = build(false);
  let actual_ty = build(true);
  let pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=expected_ty,
      ~actual=actual_ty,
    );
  let loc = Haz3lcore.OutlineDifference.location(pair);
  let view =
    Web.TypeComparisonView.draw(
      ~place=Panel("forms", 72, 8),
      ~globals=Test_ContextInspector.globals,
      ~ctx=Ctx.empty,
      ~expected=expected_ty,
      ~actual=actual_ty,
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  let cols = H.select(view, ~selector=".compared-type");
  let left_marks = texts(List.nth_exn(cols, 0), ".mismatch-part");
  let right_marks = texts(List.nth_exn(cols, 1), ".mismatch-part");
  (
    String.equal(loc, expected_path)
    || QCheck.Test.fail_reportf("location: %s vs %s", expected_path, loc)
  )
  && (
    pair.agree == expected_agree
    || QCheck.Test.fail_reportf("agree: %d vs %d", expected_agree, pair.agree)
  )
  && (
    (
      switch (pair.noun, expected_noun) {
      | (Member, Member)
      | (Entry, Entry) => true
      | (Member, Entry)
      | (Entry, Member) => false
      }
    )
    || QCheck.Test.fail_reportf("noun mismatch")
  )
  && (
    !List.is_empty(left_marks)
    && !List.is_empty(right_marks)
    || QCheck.Test.fail_reportf(
         "missing marks: left=[%s], right=[%s]",
         String.concat(left_marks, ~sep=", "),
         String.concat(right_marks, ~sep=", "),
       )
  );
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
    test_case("core type forms coverage", `Quick, core_type_forms_coverage),
  ]
  @ QuickAndSlow.law(~quick=2, ~count=40, "mismatch", examples, mismatch)
  @ QuickAndSlow.law(
      ~quick=12,
      ~count=60,
      "type forms mismatch",
      form_examples,
      form_mismatch,
    ),
);

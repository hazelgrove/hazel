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
  let narrow_view =
    Web.TypeComparisonView.draw(
      ~place=Panel("label-test-narrow", 24, 10),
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
    "multiline renamed tuple label keeps mismatch highlights",
    ["a", "b"],
    texts(narrow_view, ".mismatch-part"),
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

  /* Tuple payload in a multiline sum variant keeps marks without double parens. */
  let tuple_sum_view =
    Web.TypeComparisonView.draw(
      ~place=Panel("sum-tuple-payload", 24, 12),
      ~globals=Test_ContextInspector.globals,
      ~ctx=Ctx.empty,
      ~expected=
        Typ.fresh(
          Sum([
            variant(
              ~payload=
                Typ.fresh(Prod([Unlabeled(int_ty), Unlabeled(bool_ty)])),
              "Pair",
            ),
            variant(~payload=int_ty, "SecondVariant"),
          ]),
        ),
      ~actual=
        Typ.fresh(
          Sum([
            variant(
              ~payload=
                Typ.fresh(
                  Prod([
                    Unlabeled(str_ty),
                    Unlabeled(Typ.fresh(Atom(Float))),
                  ]),
                ),
              "Pair",
            ),
            variant(~payload=bool_ty, "SecondVariant"),
          ]),
        ),
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  let tuple_sum_text = Test_ContextInspector.text(tuple_sum_view);
  check(
    bool,
    "multiline sum tuple payload does not double-parenthesize",
    false,
    String.is_substring(tuple_sum_text, ~substring="Pair(("),
  );
  check(
    list(string),
    "multiline sum tuple payload still marks differing parts",
    ["Int", "Bool", "Int", "String", "Float", "Bool"],
    texts(tuple_sum_view, ".mismatch-part"),
  );

  /* Type aliases inside compound types keep mismatch marks on their reference row. */
  let alias_entry =
    Test_ContextInspector.alias_entry("type UserId = Int in 1", "UserId");
  let alias_ctx = Ctx.of_entries([TVarEntry(alias_entry)]);
  let alias_view =
    Web.TypeComparisonView.draw(
      ~place=Panel("alias-member", 72, 10),
      ~globals=Test_ContextInspector.globals,
      ~ctx=alias_ctx,
      ~expected=
        Typ.fresh(
          Sig(
            Open([
              Sig.val_item("id", Typ.fresh(Var(alias_entry.name))),
              Sig.val_item("name", str_ty),
            ]),
          ),
        ),
      ~actual=
        Typ.fresh(
          Sig(
            Open([
              Sig.val_item("id", bool_ty),
              Sig.val_item("name", str_ty),
            ]),
          ),
        ),
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  let alias_cols = H.select(alias_view, ~selector=".compared-type");
  check(
    list(string),
    "type alias member on expected side is marked",
    ["UserId"],
    texts(List.nth_exn(alias_cols, 0), ".mismatch-part"),
  );
  check(
    list(string),
    "concrete member on actual side is marked",
    ["Bool"],
    texts(List.nth_exn(alias_cols, 1), ".mismatch-part"),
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

let scoped_binders_and_sig_aliases = () => {
  open Alcotest;
  let int_ty = Typ.fresh(Atom(Int));
  let bool_ty = Typ.fresh(Atom(Bool));
  let str_ty = Typ.fresh(Atom(String));
  let a_var = Typ.fresh(Var(TyVar.of_written("a")));
  let b_var = Typ.fresh(Var(TyVar.of_written("b")));
  let draw_marks = (~ctx=Ctx.empty, key, expected, actual) => {
    let view =
      Web.TypeComparisonView.draw(
        ~place=Panel(key, 72, 10),
        ~globals=Test_ContextInspector.globals,
        ~ctx,
        ~expected,
        ~actual,
        () =>
        []
      )
      |> List.hd_exn
      |> H.unsafe_convert_exn;
    texts(view, ".mismatch-part");
  };

  /* Alpha-renamed binders: `poly a -> {let x:a; let y:Int}` vs
     `poly b -> {let x:b; let y:String}` aligns `a` with `b` and locates `y`. */
  let poly_alpha_expected =
    Typ.fresh(
      Poly(
        IdTagged.FreshGrammar.TPat.var("a"),
        Typ.fresh(
          Sig(Open([Sig.val_item("x", a_var), Sig.val_item("y", int_ty)])),
        ),
      ),
    );
  let poly_alpha_actual =
    Typ.fresh(
      Poly(
        IdTagged.FreshGrammar.TPat.var("b"),
        Typ.fresh(
          Sig(Open([Sig.val_item("x", b_var), Sig.val_item("y", str_ty)])),
        ),
      ),
    );
  let poly_alpha_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=poly_alpha_expected,
      ~actual=poly_alpha_actual,
    );
  check(
    string,
    "alpha-renamed poly locates differing member y",
    "y",
    Haz3lcore.OutlineDifference.location(poly_alpha_pair),
  );
  check(
    int,
    "alpha-renamed poly folds agreeing member x",
    1,
    poly_alpha_pair.agree,
  );
  check(
    list(string),
    "alpha-renamed poly marks only Int and String",
    ["Int", "String"],
    draw_marks("poly-alpha", poly_alpha_expected, poly_alpha_actual),
  );

  /* A bound variable compared against a concrete type must be marked, not
     treated as Unknown via Ctx.lookup_alias. */
  let poly_var_vs_bool =
    Typ.fresh(
      Poly(
        IdTagged.FreshGrammar.TPat.var("a"),
        Typ.fresh(
          Sig(
            Open([Sig.val_item("x", bool_ty), Sig.val_item("y", int_ty)]),
          ),
        ),
      ),
    );
  let bound_vs_concrete_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=poly_alpha_expected,
      ~actual=poly_var_vs_bool,
    );
  check(
    string,
    "bound type variable vs Bool locates x",
    "x",
    Haz3lcore.OutlineDifference.location(bound_vs_concrete_pair),
  );
  check(
    int,
    "bound type variable vs Bool folds agreeing y",
    1,
    bound_vs_concrete_pair.agree,
  );
  check(
    list(string),
    "bound type variable vs Bool marks a and Bool",
    ["a", "Bool"],
    draw_marks("poly-bound-vs-bool", poly_alpha_expected, poly_var_vs_bool),
  );

  /* Capture avoidance: `poly a -> (a, b)` vs `poly b -> (b, b)` agrees on
     entry 1 (`a` ~ `b`) and disagrees on entry 2 (free `b` != bound `b`). */
  let capture_expected =
    Typ.fresh(
      Poly(
        IdTagged.FreshGrammar.TPat.var("a"),
        Typ.fresh(Prod([Unlabeled(a_var), Unlabeled(b_var)])),
      ),
    );
  let capture_actual =
    Typ.fresh(
      Poly(
        IdTagged.FreshGrammar.TPat.var("b"),
        Typ.fresh(Prod([Unlabeled(b_var), Unlabeled(b_var)])),
      ),
    );
  let capture_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=capture_expected,
      ~actual=capture_actual,
    );
  check(
    string,
    "alpha alignment avoids capturing free outer variable",
    "entry 2",
    Haz3lcore.OutlineDifference.location(capture_pair),
  );
  check(
    int,
    "capture-avoiding alignment folds agreeing entry 1",
    1,
    capture_pair.agree,
  );

  /* Signature-local manifest type: `{type T=Int; let f:T; let g:Int}` vs
     `{type T=Int; let f:Int; let g:Bool}` resolves T=Int in scope so f agrees
     and location is g. */
  let t_member =
    Typ.fresh(
      TypeMember({
        up: 0,
        root: TypeRoot("T"),
      }),
    );
  let mk_closed_sig = items =>
    Typ.fresh(Sig(Closed(ClosedSig.of_items(items))));
  let sig_local_expected =
    mk_closed_sig([
      Sig.type_item(~id=Id.mk(), "T", int_ty),
      Sig.val_item("f", t_member),
      Sig.val_item("g", int_ty),
    ]);
  let sig_local_actual_agree_f =
    mk_closed_sig([
      Sig.type_item(~id=Id.mk(), "T", int_ty),
      Sig.val_item("f", int_ty),
      Sig.val_item("g", bool_ty),
    ]);
  let sig_local_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=sig_local_expected,
      ~actual=sig_local_actual_agree_f,
    );
  check(
    string,
    "local sig alias resolves so agreeing f is skipped for g",
    "g",
    Haz3lcore.OutlineDifference.location(sig_local_pair),
  );
  check(int, "local sig alias folds both T and f", 2, sig_local_pair.agree);
  check(
    list(string),
    "local sig alias marks only g's Int and Bool",
    ["Int", "Bool"],
    draw_marks(
      "sig-local-agree",
      sig_local_expected,
      sig_local_actual_agree_f,
    ),
  );

  /* Local manifest type T=Int compared against Bool must mark f, not vanish. */
  let sig_local_actual_diff_f =
    mk_closed_sig([
      Sig.type_item(~id=Id.mk(), "T", int_ty),
      Sig.val_item("f", bool_ty),
      Sig.val_item("g", int_ty),
    ]);
  let sig_local_diff_pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=sig_local_expected,
      ~actual=sig_local_actual_diff_f,
    );
  check(
    string,
    "local sig alias T=Int vs Bool locates f",
    "f",
    Haz3lcore.OutlineDifference.location(sig_local_diff_pair),
  );
  check(
    int,
    "local sig alias T=Int vs Bool folds T and g",
    2,
    sig_local_diff_pair.agree,
  );
  check(
    list(string),
    "local sig alias T=Int vs Bool marks T and Bool",
    ["T", "Bool"],
    draw_marks("sig-local-diff", sig_local_expected, sig_local_actual_diff_f),
  );

  /* Local abstract type: `{type T; let f:T; let g:Int}` vs
     `{type T; let f:T; let g:Bool}` pairs local abstract T across sides so f
     agrees, while `{type T; let f:T; let g:Int}` vs `{type T; let f:Bool; let g:Int}`
     shadows any outer `type T = Bool` and marks f. */
  let mk_abstract_sig = (f_ty, g_ty) =>
    mk_closed_sig([
      Sig.fresh(SigType(IdTagged.FreshGrammar.TPat.var("T"), None)),
      Sig.val_item("f", f_ty),
      Sig.val_item("g", g_ty),
    ]);
  let abs_expected = mk_abstract_sig(t_member, int_ty);
  let abs_actual_g = mk_abstract_sig(t_member, bool_ty);
  let abs_pair_g =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=Ctx.empty,
      ~expected=abs_expected,
      ~actual=abs_actual_g,
    );
  check(
    string,
    "local abstract type pairs across signatures and locates g",
    "g",
    Haz3lcore.OutlineDifference.location(abs_pair_g),
  );
  check(int, "local abstract type folds T and f", 2, abs_pair_g.agree);
  let outer_t_bool =
    Ctx.extend_alias(Ctx.empty, TyVar.of_written("T"), Id.mk(), bool_ty);
  let abs_actual_f = mk_abstract_sig(bool_ty, int_ty);
  let abs_pair_f =
    Haz3lcore.OutlineDifference.compare(
      ~ctx=outer_t_bool,
      ~expected=abs_expected,
      ~actual=abs_actual_f,
    );
  check(
    string,
    "local abstract T shadows outer T=Bool and locates f",
    "f",
    Haz3lcore.OutlineDifference.location(abs_pair_f),
  );
  check(
    list(string),
    "local abstract T vs Bool marks T and Bool",
    ["T", "Bool"],
    draw_marks(
      ~ctx=outer_t_bool,
      "sig-abs-shadow",
      abs_expected,
      abs_actual_f,
    ),
  );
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
  | RenamedLabel
  | UnlabeledProd
  | SumPayload
  | PolySig;

type edit_kind =
  | ArrowArg
  | ArrowRes
  | ListElem
  | ParenAtom
  | TuplePayload
  | AliasAtom
  | WholeForm;

let form_examples = {
  let gen_container =
    QCheck.Gen.oneof_list([
      SigVal,
      SigType,
      LabeledProd,
      RenamedLabel,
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
      TuplePayload,
      AliasAtom,
      WholeForm,
    ]);
  let gen_width = QCheck.Gen.oneof_list([24, 72]);
  let show_container =
    fun
    | SigVal => "SigVal"
    | SigType => "SigType"
    | LabeledProd => "LabeledProd"
    | RenamedLabel => "RenamedLabel"
    | UnlabeledProd => "UnlabeledProd"
    | SumPayload => "SumPayload"
    | PolySig => "PolySig";
  let show_edit =
    fun
    | ArrowArg => "ArrowArg"
    | ArrowRes => "ArrowRes"
    | ListElem => "ListElem"
    | ParenAtom => "ParenAtom"
    | TuplePayload => "TuplePayload"
    | AliasAtom => "AliasAtom"
    | WholeForm => "WholeForm";
  QCheck.make(
    ~print=
      ((c, e, n, s, h, w)) =>
        Printf.sprintf(
          "(%s, %s, n=%d, slot=%d, hole=%b, width=%d)",
          show_container(c),
          show_edit(e),
          n,
          s,
          h,
          w,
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
                      >>= (
                        with_hole =>
                          gen_width
                          >>= (
                            width => return((c, e, n, slot, with_hole, width))
                          )
                      )
                  )
              )
          )
      )
    ),
  );
};

/* One edit in any kind of container, at any place, is the one named and marked,
   and everything beside it, a `?` too, counts as agreeing. Members and variants
   may be in any order, but the order of a tuple's entries is part of its type. */
let form_mismatch = ((container, edit, siblings, slot, with_hole, width)) => {
  let int_ty = Typ.fresh(Atom(Int));
  let bool_ty = Typ.fresh(Atom(Bool));
  let str_ty = Typ.fresh(Atom(String));
  let float_ty = Typ.fresh(Atom(Float));
  let hole_ty = Typ.fresh(Unknown(Internal));
  let alias_entry =
    Test_ContextInspector.alias_entry("type UserId = Int in 1", "UserId");
  let ctx = Ctx.of_entries([TVarEntry(alias_entry)]);
  let alias_ty = Typ.fresh(Var(alias_entry.name));
  let leaf = actual =>
    switch (edit) {
    | ArrowArg => Typ.fresh(Arrow(actual ? bool_ty : int_ty, int_ty))
    | ArrowRes => Typ.fresh(Arrow(int_ty, actual ? bool_ty : int_ty))
    | ListElem => Typ.fresh(List(actual ? bool_ty : int_ty))
    | ParenAtom => Typ.fresh(Parens(actual ? bool_ty : int_ty))
    | TuplePayload =>
      Typ.fresh(
        Prod([
          Unlabeled(actual ? str_ty : int_ty),
          Unlabeled(actual ? float_ty : bool_ty),
        ]),
      )
    | AliasAtom => actual ? bool_ty : alias_ty
    | WholeForm => actual ? bool_ty : Typ.fresh(Arrow(int_ty, int_ty))
    };
  let suffix =
    switch (container, edit) {
    | (RenamedLabel, _) => ""
    | (_, ArrowArg) => " · argument"
    | (_, ArrowRes) => " · result"
    | (_, ListElem) => " · element"
    | (_, TuplePayload) => " · entry 1"
    | (_, ParenAtom | AliasAtom | WholeForm) => ""
    };
  /* `F((Int))` prints with both pairs: one is part of the type. */
  let own_parens =
    switch (edit) {
    | ParenAtom => true
    | ArrowArg
    | ArrowRes
    | ListElem
    | TuplePayload
    | AliasAtom
    | WholeForm => false
    };
  let mk_var = (~payload=?, name) =>
    ConstructorMap.Variant(
      name,
      ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
      payload,
    );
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
        @ (with_hole ? [Sig.val_item("h", actual ? hole_ty : str_ty)] : []);
      Typ.fresh(Sig(Open(actual ? List.rev(items) : items)))
      |> TypeDecl.close(ctx);
    | SigType =>
      let items =
        List.init(siblings + 1, ~f=i =>
          i == slot
            ? Sig.type_item(~id=Id.mk(), "Target", target)
            : Sig.val_item("x" ++ string_of_int(i), int_ty)
        )
        @ (with_hole ? [Sig.val_item("h", actual ? hole_ty : str_ty)] : []);
      Typ.fresh(Sig(Open(actual ? List.rev(items) : items)))
      |> TypeDecl.close(ctx);
    | LabeledProd =>
      let entries =
        List.init(siblings + 1, ~f=i =>
          i == slot
            ? TupleEntry.labeled("target", target)
            : TupleEntry.labeled("x" ++ string_of_int(i), int_ty)
        )
        @ (
          with_hole
            ? [TupleEntry.labeled("h", actual ? hole_ty : str_ty)] : []
        );
      Typ.fresh(Prod(entries));
    | RenamedLabel =>
      let body =
        Typ.fresh(
          Sig(
            Open([Sig.val_item("x", int_ty), Sig.val_item("y", bool_ty)]),
          ),
        );
      let entries =
        List.init(siblings + 1, ~f=i =>
          i == slot
            ? TupleEntry.labeled(
                actual ? "actual_label" : "expected_label",
                body,
              )
            : TupleEntry.labeled("x" ++ string_of_int(i), int_ty)
        )
        @ (
          with_hole
            ? [TupleEntry.labeled("h", actual ? hole_ty : str_ty)] : []
        );
      Typ.fresh(Prod(entries));
    | UnlabeledProd =>
      let entries =
        List.init(siblings + 1, ~f=i =>
          Grammar.Unlabeled(i == slot ? target : int_ty)
        )
        @ (with_hole ? [Grammar.Unlabeled(actual ? hole_ty : str_ty)] : []);
      Typ.fresh(Prod(entries));
    | SumPayload =>
      let variants =
        List.init(siblings + 1, ~f=i =>
          i == slot
            ? mk_var(~payload=target, "DifferingVariant")
            : mk_var(~payload=int_ty, "V" ++ string_of_int(i))
        )
        @ (
          with_hole
            ? [mk_var(~payload=actual ? hole_ty : str_ty, "HoleVar")] : []
        );
      Typ.fresh(Sum(actual ? List.rev(variants) : variants));
    | PolySig =>
      let items =
        List.init(siblings + 1, ~f=i =>
          i == slot
            ? Sig.val_item("target", target)
            : Sig.val_item("x" ++ string_of_int(i), int_ty)
        )
        @ (with_hole ? [Sig.val_item("h", actual ? hole_ty : str_ty)] : []);
      let body =
        Typ.fresh(Sig(Open(actual ? List.rev(items) : items)))
        |> TypeDecl.close(ctx);
      Typ.fresh(Poly(IdTagged.FreshGrammar.TPat.var("a"), body));
    };
  };
  let expected_path =
    (
      switch (container) {
      | SigVal
      | LabeledProd
      | PolySig => "target"
      | RenamedLabel => "expected_label"
      | SigType => "Target"
      | UnlabeledProd => "entry " ++ string_of_int(slot + 1)
      | SumPayload => "DifferingVariant"
      }
    )
    ++ suffix;
  let expected_agree = siblings + (with_hole ? 1 : 0);
  let expected_noun =
    switch (container) {
    | SigVal
    | SigType
    | PolySig => Haz3lcore.OutlineDifference.Member
    | LabeledProd
    | RenamedLabel
    | UnlabeledProd
    | SumPayload => Entry
    };
  let expected_ty = build(false);
  let actual_ty = build(true);
  let pair =
    Haz3lcore.OutlineDifference.compare(
      ~ctx,
      ~expected=expected_ty,
      ~actual=actual_ty,
    );
  let loc = Haz3lcore.OutlineDifference.location(pair);
  let view =
    Web.TypeComparisonView.draw(
      ~place=Panel("forms", width, 12),
      ~globals=Test_ContextInspector.globals,
      ~ctx,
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
  let rendered = Test_ContextInspector.text(view);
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
    own_parens
    || !String.is_substring(rendered, ~substring="DifferingVariant((")
    || QCheck.Test.fail_reportf("doubled parens in %s", rendered)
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

let attr_value = (node: H.t, name: string): option(string) =>
  switch (node) {
  | Element({ attributes, _ }) =>
    List.Assoc.find(attributes, name, ~equal=String.equal)
  | Text(_)
  | Widget => None
  };

let comparison_toggle_and_edge_views = () => {
  open Alcotest;
  module Js = Js_of_ocaml.Js;
  let int_ty = Typ.fresh(Atom(Int));
  let bool_ty = Typ.fresh(Atom(Bool));
  let str_ty = Typ.fresh(Atom(String));
  let redraws = ref(0);
  let globals =
    Web.Globals.Model.{
      ...Test_ContextInspector.globals,
      inject_global: action => {
        switch (action) {
        | Redraw => incr(redraws)
        | _ => ()
        };
        Ui_effect.Ignore;
      },
    };
  let expected =
    Typ.fresh(
      Sig(
        Open([Sig.val_item("keep", int_ty), Sig.val_item("diff", int_ty)]),
      ),
    );
  let actual =
    Typ.fresh(
      Sig(
        Open([Sig.val_item("keep", int_ty), Sig.val_item("diff", bool_ty)]),
      ),
    );
  let draw = () =>
    Web.TypeComparisonView.draw(
      ~place=Panel("toggle-test", 72, 8),
      ~globals,
      ~ctx=Ctx.empty,
      ~expected,
      ~actual,
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  let before = draw();
  let btn = H.select_first_exn(before, ~selector=".agreeing");
  check(
    option(string),
    "agreeing toggle starts collapsed",
    Some("false"),
    attr_value(btn, "aria-expanded"),
  );
  check(
    bool,
    "agreeing member hidden before toggle",
    false,
    String.is_substring(
      Test_ContextInspector.text(before),
      ~substring="keep",
    ),
  );
  let stopped = ref(false);
  H.trigger(
    btn,
    ~event_name="onclick",
    ~extra_fields=[
      (
        "stopPropagation",
        Js.Unsafe.inject(Js.wrap_callback(() => stopped := true)),
      ),
    ],
  );
  check(bool, "clicking agreeing toggle stops propagation", true, stopped^);
  check(int, "clicking agreeing toggle triggers redraw", 1, redraws^);
  let after = draw();
  check(
    option(string),
    "agreeing toggle is expanded after click",
    Some("true"),
    attr_value(
      H.select_first_exn(after, ~selector=".agreeing"),
      "aria-expanded",
    ),
  );
  check(
    bool,
    "agreeing member revealed after toggle",
    true,
    String.is_substring(
      Test_ContextInspector.text(after),
      ~substring="keep",
    ),
  );

  /* Entry singular/plural wording and narrow width (< 74). */
  let tuple_view = (~width, n) => {
    let agreeing = List.init(n, ~f=_ => Grammar.Unlabeled(int_ty));
    Web.TypeComparisonView.draw(
      ~place=Panel("tuple-toggle-" ++ string_of_int(n), width, 8),
      ~globals,
      ~ctx=Ctx.empty,
      ~expected=Typ.fresh(Prod(agreeing @ [Unlabeled(bool_ty)])),
      ~actual=Typ.fresh(Prod(agreeing @ [Unlabeled(str_ty)])),
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  };
  check(
    list(string),
    "singular entry wording",
    ["1 entry agrees"],
    texts(tuple_view(~width=50, 1), ".agreeing"),
  );
  check(
    list(string),
    "plural entries wording",
    ["2 entries agree"],
    texts(tuple_view(~width=80, 2), ".agreeing"),
  );

  /* Empty location falls back to plain "Type mismatch". */
  let plain_view =
    Web.TypeComparisonView.draw(
      ~place=Panel("plain-mismatch", 72, 6),
      ~globals,
      ~ctx=Ctx.empty,
      ~expected=int_ty,
      ~actual=bool_ty,
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn;
  check(
    list(string),
    "empty location heading",
    ["Type mismatch"],
    texts(plain_view, ".comparison-message"),
  );

  /* Non-Panel places delegate to ordinary(). */
  let fallback =
    Web.TypeComparisonView.draw(
      ~place=Bar,
      ~globals,
      ~ctx=Ctx.empty,
      ~expected=int_ty,
      ~actual=bool_ty,
      () =>
      [Virtual_dom.Vdom.Node.text("ordinary-bar")]
    );
  check(
    string,
    "Bar place uses ordinary callback",
    "ordinary-bar",
    Virtual_dom.Vdom.Node.div(fallback)
    |> H.unsafe_convert_exn
    |> Test_ContextInspector.text,
  );
};

let key_fields = (~prevented, ~stopped, key) => {
  module Js = Js_of_ocaml.Js;
  [
    ("key", Js.Unsafe.inject(Js.string(key))),
    ("code", Js.Unsafe.inject(Js.string(key))),
    ("shiftKey", Js.Unsafe.inject(Js._false)),
    ("metaKey", Js.Unsafe.inject(Js._false)),
    ("ctrlKey", Js.Unsafe.inject(Js._false)),
    ("altKey", Js.Unsafe.inject(Js._false)),
    (
      "preventDefault",
      Js.Unsafe.inject(Js.wrap_callback(() => prevented := true)),
    ),
    (
      "stopPropagation",
      Js.Unsafe.inject(Js.wrap_callback(() => stopped := true)),
    ),
  ];
};

let inspector_panel_interactions = () => {
  open Alcotest;
  module Js = Js_of_ocaml.Js;
  let raf = Js.Unsafe.inject(Js.wrap_callback(_ => 0));
  FakePage.with_props(
    FakePage.window,
    [
      ("requestAnimationFrame", raf),
      ("innerHeight", Js.Unsafe.inject(800)),
      ("innerWidth", Js.Unsafe.inject(1024)),
    ],
    () => {
      let actions = ref([]);
      let ctx_open = ref(false);
      let statics_on = ref(true);
      let mk_globals = () => {
        let settings = Web.Settings.Model.init;
        let settings = {
          ...settings,
          context_inspector: ctx_open^,
          core: {
            ...settings.core,
            statics: statics_on^,
          },
        };
        Web.Globals.Model.{
          ...init(~settings, ()),
          inject_global: action => {
            actions := [action, ...actions^];
            switch (action) {
            | Set(ContextInspector) => ctx_open := ! ctx_open^
            | _ => ()
            };
            Ui_effect.Ignore;
          },
        };
      };
      let last_dims = ref(None);
      let render_panel = () =>
        Virtual_dom.Vdom.Node.div([
          Web.InspectorPanel.view(
            ~globals=mk_globals(),
            ~details=
              (~width, ~rows) => {
                last_dims := Some((width, rows));
                [Virtual_dom.Vdom.Node.text("details-body")];
              },
            ~context=
              (~width) => {
                last_dims := Some((width, 0));
                Virtual_dom.Vdom.Node.text("context-body");
              },
          ),
        ])
        |> H.unsafe_convert_exn;
      let click = node =>
        H.trigger(
          node,
          ~event_name="onclick",
          ~extra_fields=[
            (
              "stopPropagation",
              Js.Unsafe.inject(Js.wrap_callback(() => ())),
            ),
          ],
        );
      let ensure_closed = () => {
        let toggle =
          Web.InspectorPanel.details_toggle(~globals=mk_globals())
          |> H.unsafe_convert_exn;
        if (Option.equal(
              String.equal,
              attr_value(toggle, "aria-expanded"),
              Some("true"),
            )) {
          click(toggle);
        };
        ctx_open := false;
      };
      Exn.protect(
        ~finally=ensure_closed,
        ~f=() => {
          /* Closed by default. */
          check(
            int,
            "panel closed initially",
            0,
            List.length(H.select(render_panel(), ~selector="#ci-expanded")),
          );

          /* Open Cursor details via toggle button. */
          let toggle =
            Web.InspectorPanel.details_toggle(~globals=mk_globals())
            |> H.unsafe_convert_exn;
          click(toggle);
          let open_view = render_panel();
          let panel = H.select_first_exn(open_view, ~selector="#ci-expanded");
          check(
            option(string),
            "details panel aria-label",
            Some("Cursor details"),
            attr_value(panel, "aria-label"),
          );
          check(
            bool,
            "details body rendered",
            true,
            String.is_substring(
              Test_ContextInspector.text(panel),
              ~substring="details-body",
            ),
          );
          check(
            bool,
            "panel passes positive dimensions",
            true,
            switch (last_dims^) {
            | Some((w, r)) => w >= 15 && r >= 4
            | None => false
            },
          );

          /* Keyboard resize on grip changes aria-valuenow and style. */
          let grip = H.select_first_exn(panel, ~selector=".ci-expanded-grip");
          let initial_h =
            attr_value(grip, "aria-valuenow")
            |> Option.value_exn
            |> Int.of_string;
          let prevented = ref(false);
          let stopped = ref(false);
          H.trigger(
            grip,
            ~event_name="onkeydown",
            ~extra_fields=key_fields(~prevented, ~stopped, "ArrowUp"),
          );
          check(bool, "ArrowUp prevents default", true, prevented^);
          check(bool, "ArrowUp stops propagation", true, stopped^);
          let resized_panel =
            H.select_first_exn(render_panel(), ~selector="#ci-expanded");
          let resized_h =
            H.select_first_exn(resized_panel, ~selector=".ci-expanded-grip")
            |> (g => attr_value(g, "aria-valuenow"))
            |> Option.value_exn
            |> Int.of_string;
          check(
            int,
            "ArrowUp grows panel by 24px",
            initial_h + 24,
            resized_h,
          );
          check(
            bool,
            "resized panel uses explicit height style",
            true,
            Option.exists(
              attr_value(resized_panel, "style"),
              ~f=String.is_prefix(~prefix="height:"),
            ),
          );

          /* Non-left mousedown on grip is ignored. */
          let right_prevented = ref(false);
          let right_stopped = ref(false);
          H.trigger(
            grip,
            ~event_name="onmousedown",
            ~extra_fields=[
              ("button", Js.Unsafe.inject(2)),
              (
                "preventDefault",
                Js.Unsafe.inject(
                  Js.wrap_callback(() => right_prevented := true),
                ),
              ),
              (
                "stopPropagation",
                Js.Unsafe.inject(
                  Js.wrap_callback(() => right_stopped := true),
                ),
              ),
            ],
          );
          check(
            bool,
            "right-click on grip does not start drag",
            false,
            right_prevented^ || right_stopped^,
          );

          /* Escape on toggle button stops propagation and closes panel. */
          let open_toggle =
            Web.InspectorPanel.details_toggle(~globals=mk_globals())
            |> H.unsafe_convert_exn;
          let esc_prevented = ref(false);
          let esc_stopped = ref(false);
          H.trigger(
            open_toggle,
            ~event_name="onkeydown",
            ~extra_fields=
              key_fields(
                ~prevented=esc_prevented,
                ~stopped=esc_stopped,
                "Escape",
              ),
          );
          check(
            bool,
            "Escape on open toggle prevents default",
            true,
            esc_prevented^,
          );
          check(
            bool,
            "Escape on open toggle stops propagation",
            true,
            esc_stopped^,
          );
          check(
            int,
            "Escape on open toggle closes panel",
            0,
            List.length(H.select(render_panel(), ~selector="#ci-expanded")),
          );

          /* Open Context panel, then close with Escape on #ci-expanded. */
          let ctx_btn =
            Web.InspectorPanel.context_toggle(~globals=mk_globals())
            |> H.unsafe_convert_exn;
          click(ctx_btn);
          let ctx_panel =
            H.select_first_exn(render_panel(), ~selector="#ci-expanded");
          check(
            option(string),
            "context panel aria-label",
            Some("Context"),
            attr_value(ctx_panel, "aria-label"),
          );
          check(
            bool,
            "context body rendered",
            true,
            String.is_substring(
              Test_ContextInspector.text(ctx_panel),
              ~substring="context-body",
            ),
          );
          let panel_esc_p = ref(false);
          let panel_esc_s = ref(false);
          H.trigger(
            ctx_panel,
            ~event_name="onkeydown",
            ~extra_fields=
              key_fields(
                ~prevented=panel_esc_p,
                ~stopped=panel_esc_s,
                "Escape",
              ),
          );
          check(bool, "Escape on panel closes context", false, ctx_open^);
          check(bool, "Escape on panel prevents default", true, panel_esc_p^);

          /* Statics off hides panel even if context_inspector is true. */
          ctx_open := true;
          statics_on := false;
          check(
            int,
            "statics off hides panel",
            0,
            List.length(H.select(render_panel(), ~selector="#ci-expanded")),
          );
        },
      );
    },
  );
};

let cursor_inspector_expanded_view = () => {
  open Alcotest;
  module Js = Js_of_ocaml.Js;
  let raf = Js.Unsafe.inject(Js.wrap_callback(_ => 0));
  FakePage.with_props(
    FakePage.window,
    [
      ("requestAnimationFrame", raf),
      ("innerHeight", Js.Unsafe.inject(800)),
      ("innerWidth", Js.Unsafe.inject(1024)),
    ],
    () => {
      let globals =
        Web.Globals.Model.{
          ...Test_ContextInspector.globals,
          inject_global: _ => Ui_effect.Ignore,
        };
      let click = node =>
        H.trigger(
          node,
          ~event_name="onclick",
          ~extra_fields=[
            (
              "stopPropagation",
              Js.Unsafe.inject(Js.wrap_callback(() => ())),
            ),
          ],
        );
      let toggle_details = () =>
        Web.InspectorPanel.details_toggle(~globals)
        |> H.unsafe_convert_exn
        |> click;
      toggle_details();
      Exn.protect(
        ~finally=toggle_details,
        ~f=() => {
          let empty_view =
            Web.CursorInspector.expanded_view(~globals, Web.Cursor.empty)
            |> H.unsafe_convert_exn;
          check(
            bool,
            "empty cursor matches bar wording",
            true,
            String.is_substring(
              Test_ContextInspector.text(empty_view),
              ~substring="Whitespace or Comment",
            ),
          );
          let code = "let m = { let a = 1; let b = \"hi\" } in let c : { let a : Int; let b : Bool } = m in c";
          let info =
            Test_CursorInspector.find(
              Test_CursorInspector.infos(code),
              ~f=
                fun
                | Info.InfoExp({ user_term: { term: Var("m"), _ }, _ }) =>
                  true
                | _ => false,
            );
          let cursor = {
            ...Web.Cursor.empty,
            inspected: Some(info),
          };
          let mismatch_view =
            Web.CursorInspector.expanded_view(~globals, cursor)
            |> H.unsafe_convert_exn;
          check(
            int,
            "expanded view renders side-by-side comparison on mismatch",
            1,
            List.length(
              H.select(mismatch_view, ~selector=".type-comparison"),
            ),
          );
          check(
            list(string),
            "expanded view reports mismatch location",
            ["Type mismatch at b"],
            texts(mismatch_view, ".comparison-message"),
          );
        },
      );
    },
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
    test_case(
      "scoped binders and signature local aliases",
      `Quick,
      scoped_binders_and_sig_aliases,
    ),
    test_case("core type forms coverage", `Quick, core_type_forms_coverage),
    test_case(
      "comparison toggle and edge views",
      `Quick,
      comparison_toggle_and_edge_views,
    ),
    test_case(
      "inspector panel interactions",
      `Quick,
      inspector_panel_interactions,
    ),
    test_case(
      "cursor inspector expanded view",
      `Quick,
      cursor_inspector_expanded_view,
    ),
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

open Alcotest;
open Haz3lcore;
open Language;
open ValueOutline;

let settings = Web.CodeViewable.code_view_settings;
let named = ty =>
  Naming.called_applied(Ctx.empty, ty) |> Typ.members_as_written;
let source = ty => OutlineType.make(~settings, ~ctx=Ctx.empty, named(ty));

/* Click every disclosure and count on the current page, then its children.
   Aliases name definitions and are tested separately, with bindings in scope. */
let opened = ty => {
  let root = source(ty);
  let rec open_next = folds => {
    let drawn = layout(~width=1, ~rows=12, ~folds, root);
    let rec next = (acc, o) =>
      switch (o) {
      | Block(b) => List.fold(b.kids, ~init=acc, ~f=next)
      | Row(_, Summary(key, _), _) => change(acc, key, Open(true))
      | Row(_, More(key, _, n, _), _) => change(acc, key, Show(n))
      | _ => acc
      };
    let clicked = next(folds, drawn);
    phys_equal(clicked, folds)
      ? Test_ValueOutline.lines(drawn)
        |> String.concat(~sep=" ")
        |> String.strip
      : open_next(clicked);
  };
  open_next(no_folds);
};
let read = src => Test_TypToSegment.typ(src);
let print = ty =>
  TypToSegment.typ_to_segment(~settings, ~ctx=Ctx.empty, ty)
  |> Printer.of_segment(~holes="?");

/* The full outline and the type printed in one piece read as the same type. */
let outline_reads_back = ty => {
  let expected = print(ty);
  let actual = opened(ty);
  let inline = read(expected);
  let outline = read(actual);
  let spelling = String.filter(~f=Fn.non(Char.is_whitespace));
  Typ.fast_equal(inline, outline)
  && String.equal(spelling(expected), spelling(actual))
  || QCheck.Test.fail_reportf(
       "outline_reads_back: [%s] versus [%s]",
       expected,
       actual,
     );
};

let shared = depth =>
  QCheck_Util.shared_typ(
    List.init(depth, ~f=_ =>
      {
        QCheck_Util.form: 0,
        fst: 0,
        snd: 0,
      }
    ),
  );
let signature = n =>
  Typ.fresh(
    Sig(
      Open(
        List.init(n, ~f=i =>
          Sig.val_item("x" ++ string_of_int(i), Typ.fresh(Atom(Int)))
        ),
      ),
    ),
  );
let work = ty => {
  let before = IdTagged.built^;
  let root = source(ty);
  let naming = IdTagged.built^ - before;
  let drawn = layout(~width=32, ~rows=8, ~folds=no_folds, root);
  check(bool, "bounded rows", true, rows(drawn) <= 8);
  (naming, IdTagged.built^ - before - naming);
};

/* A screen of rows spends a bounded number of fresh terms on either family. */
let one_screen = () => {
  List.iter(
    [("shared", shared, 12, 32), ("signature", signature, 100, 1000)],
    ~f=((label, build, a, b)) => {
      let (na, small) = work(build(a));
      let (nb, large) = work(build(b));
      Printf.printf(
        "%s: naming %d, %d; layout %d, %d\n%!",
        label,
        na,
        nb,
        small,
        large,
      );
      check(
        bool,
        "name at most linear in input",
        true,
        nb <= na + 32 * (b - a),
      );
      check(bool, label, true, large <= small + 100);
    },
  );
};
let printed_forms = () =>
  List.iter(
    [
      "{ let x : (Int, String); module N : {type A; let y : A} }",
      "{ let (x : Int) }",
      "(_ = String)",
      "(Int -> Bool) -> String",
      "Int -> Bool -> Int",
      "A(Int, String) + B + C(Int -> Bool)",
      "[(Int, a = Bool)]",
      "(x = Int, y = (Bool, String))",
      "{let f : Int -> Bool; let g : Bool -> Int}",
      "poly a -> a -> a",
    ],
    ~f=s =>
    check(bool, s, true, outline_reads_back(read(s)))
  );

/* The declaration's own binder can go. A use inside the definition must
   still be a name, even when there is space for another expansion. */
let one_definition = () => {
  let entry =
    Test_ContextInspector.alias_entry(Test_ContextInspector.tree, "Tree");
  let ctx = Ctx.of_entries([TVarEntry(entry)]);
  let ty =
    ImplicitQuantification.resolve_written(ctx, read("Tree(Int, Bool)"));
  let body = Naming.definition(ctx, ty) |> Option.value_exn |> Lazy.force;
  let message =
    TypToSegment.typ_to_segment(~settings, ~ctx, body)
    |> Printer.of_segment(~holes="?");
  check(
    string,
    "arguments applied, recursive name retained",
    "+ Leaf(Int) + Node(Bool, Tree(Int, Bool))",
    message,
  );
  let abstract =
    Ctx.of_entries([
      TVarEntry({
        ...entry,
        kind: Abstract,
      }),
    ]);
  check(
    bool,
    "abstract has no body",
    true,
    Option.is_none(Naming.definition(abstract, ty)),
  );
};

/* Only its own declaration is evidence for recovering a recursive name. */
let declaration_name = () => {
  let entry =
    Test_ContextInspector.alias_entry("type T = + Leaf + Node(T) in 1", "T");
  let ctx = Ctx.of_entries([TVarEntry(entry)]);
  let ty =
    switch (entry.kind) {
    | Singleton(ty) => ty
    | _ => fail("missing T")
    };
  let printed = ctx =>
    TypToSegment.typ_to_segment(~settings, ~ctx, ty)
    |> Printer.of_segment(~holes="?");
  check(string, "recursive alias", "T", printed(ctx));
  check(
    bool,
    "no alias out of scope",
    false,
    String.equal("T", printed(Ctx.empty)),
  );
  let body =
    Naming.definition(ctx, Typ.temp(Var(entry.name)))
    |> Option.value_exn
    |> Lazy.force;
  let root = OutlineType.make(~ctx, ~settings, Typ.temp(Var(entry.name)));
  let draw = folds =>
    layout(~width=60, ~rows=8, ~folds, root)
    |> Test_ValueOutline.lines
    |> List.filter(~f=Fn.non(String.is_empty));
  check(list(string), "starts at the name", ["T"], draw(no_folds));
  check(
    list(string),
    "open just one level",
    ["T =", print(body)],
    draw(change(no_folds, "", Open(true))),
  );
};

/* A complete function has no disclosure. Activate its name in context.
   A different binding and a replacement type begin closed. */
let name_in_a_row = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  module Js = Js_of_ocaml.Js;
  let entry = Test_ContextInspector.alias_entry("type Age = Int in 1", "Age");
  let ctx = Ctx.of_entries([TVarEntry(entry)]);
  let ty =
    Typ.fresh(Arrow(Typ.fresh(Var(entry.name)), Typ.fresh(Atom(Bool))));
  let redraws = ref(0);
  let globals = {
    ...Test_ContextInspector.globals,
    inject_global: action =>
      switch (action) {
      | Redraw =>
        incr(redraws);
        Ui_effect.Ignore;
      | _ => fail("a definition opens without jumping away")
      },
  };
  let draw = (id, t) =>
    Web.CodeViewable.view_typ(
      ~globals,
      ~ctx,
      ~settings,
      ~outline=Context(id),
      ~link=_ => [Virtual_dom.Vdom.Attr.class_("binding-link")],
      t,
    )
    |> H.unsafe_convert_exn;
  let present = (view, selector) =>
    !List.is_empty(H.select(view, ~selector));
  let start = draw(entry.id, ty);
  check(bool, "nothing hidden", false, present(start, ".disclosure"));
  let name = H.select_first_exn(start, ~selector=".definition-name");
  check(
    bool,
    "the jump link has its own place",
    true,
    present(start, ".definition-jump"),
  );
  check(
    bool,
    "no link nested in the definition button",
    false,
    present(name, ".definition-jump"),
  );
  let nothing = Js.Unsafe.inject(Js.wrap_callback(() => ()));
  H.User_actions.click_on(
    name,
    ~extra_event_fields=[
      ("stopPropagation", nothing),
      ("preventDefault", nothing),
    ],
  );
  check(int, "one view update", 1, redraws^);
  check(
    bool,
    "definition shown",
    true,
    present(draw(entry.id, ty), ".with-definition"),
  );
  Test_ProbeDrawer.click_fold(draw(entry.id, ty), "");
  check(
    bool,
    "collapsing definition closes it",
    false,
    present(draw(entry.id, ty), ".with-definition"),
  );
  H.User_actions.click_on(
    H.select_first_exn(draw(entry.id, ty), ~selector=".definition-name"),
    ~extra_event_fields=[
      ("stopPropagation", nothing),
      ("preventDefault", nothing),
    ],
  );
  check(
    bool,
    "definition reopened",
    true,
    present(draw(entry.id, ty), ".with-definition"),
  );
  check(
    bool,
    "another binding",
    false,
    present(draw(Id.mk(), ty), ".with-definition"),
  );
  check(
    bool,
    "a replacement",
    false,
    present(draw(entry.id, Typ.fresh(ty.term)), ".with-definition"),
  );
  Web.TypeOutlineView.in_editor("next");
  check(
    bool,
    "a new slide",
    false,
    present(draw(entry.id, ty), ".with-definition"),
  );
};

/* Names in a member row belong to this signature. A hidden member of
   identical spelling offers no definition at either width. */
let sibling_definition = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let member = annotation =>
    Test_ContextInspector.value_entry(
      "module M "
      ++ annotation
      ++ " = {type T = Int; let size(x : T) = x + 1} in M",
      "M",
    ).
      typ;
  let known = member("");
  let hidden = member(": {type T; let size : T -> Int}");
  let nested_hidden =
    Test_ContextInspector.value_entry(
      "module M : {type T = Int; module N : {type T; let size : T -> Int}} = {type T = Int; module N = {type T = String; let size(x : T) = 1}} in M",
      "M",
    ).
      typ;
  let count = (width, typ) => {
    let globals = Test_ContextInspector.globals;
    Web.CodeViewable.view_typ(
      ~globals,
      ~ctx=Ctx.empty,
      ~settings,
      ~outline=Panel("test", width, 12),
      typ,
    )
    |> H.unsafe_convert_exn
    |> H.select(~selector=".definition-name")
    |> List.length;
  };
  List.iter(
    [26, 120],
    ~f=width => {
      check(
        bool,
        "size can open its argument type",
        true,
        count(width, known) > 0,
      );
      check(int, "a hidden type has no body", 0, count(width, hidden));
      check(
        int,
        "a nested hidden type shadows an outer manifest member",
        0,
        count(width, nested_hidden),
      );
    },
  );
};

/* A wide type starts on one line in a projector. Opening it gives a
   page of members, with the same rows after closing and opening again. */
let projector_page = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let ty = signature(160);
  let id = Id.mk();
  let globals = {
    ...Test_ContextInspector.globals,
    inject_global:
      fun
      | Redraw => Ui_effect.Ignore
      | _ => fail("a fold only requests a redraw"),
  };
  let at = outline =>
    Web.CodeViewable.view_typ(
      ~globals,
      ~ctx=Ctx.empty,
      ~settings,
      ~outline,
      ty,
    )
    |> H.unsafe_convert_exn;
  let draw = () => at(Probe(id));
  let read = () =>
    H.select(draw(), ~selector=".fold-row")
    |> List.map(~f=Test_ContextInspector.text);
  let click = () => Test_ProbeDrawer.click_fold(draw(), "");
  let first = read();
  check(list(string), "starts closed", ["{…}"], first);
  let bar = at(Bar);
  check(
    list(string),
    "same summary",
    first,
    [Test_ContextInspector.text(bar)],
  );
  check(
    int,
    "no fold inside the one-line bar",
    0,
    Test_ProbeDrawer.count(bar, ".disclosure"),
  );
  click();
  let page = read();
  check(
    bool,
    "first member",
    true,
    List.exists(page, ~f=String.is_prefix(~prefix="let x0")),
  );
  check(int, "one count", 1, Test_ProbeDrawer.count(draw(), ".more"));
  click();
  check(list(string), "one row", first, read());
  click();
  check(list(string), "same page", page, read());
};

/* A single-line closed signature with sibling references still keeps
   ~against dynamic highlights and ~together disambiguation. */
let single_line_signature_keeps_diff = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let sig_of = src => Test_ContextInspector.value_entry(src, "M").typ;
  let typ = sig_of("module M = { type T = Int; let x : T = 1 } in M");
  let against = sig_of("module M = { type T = Int; let x : ? = 1 } in M");
  let view =
    Web.CodeViewable.view_typ(
      ~globals=Test_ContextInspector.globals,
      ~ctx=Ctx.empty,
      ~settings,
      ~outline=Probe(Id.mk()),
      ~against,
      typ,
    )
    |> H.unsafe_convert_exn;
  check(
    bool,
    "dynamic highlight kept on single-line signature",
    true,
    !List.is_empty(H.select(view, ~selector=".dynamic")),
  );
};

let parenthesized_sig_item = () =>
  check(
    bool,
    "{ let (x : Int) }",
    true,
    outline_reads_back(read("{ let (x : Int) }")),
  );

let sum_bad_entry_and_large_operands = () => {
  let int_ = Typ.fresh(Atom(Int));
  let bool_ = Typ.fresh(Atom(Bool));
  let bad_sum =
    Typ.fresh(
      Sum([
        ConstructorMap.BadEntry(Typ.fresh(Arrow(int_, bool_))),
        ConstructorMap.Variant("A", ConstructorMap.empty_variant_ann, None),
      ]),
    );
  check(bool, "BadEntry arrow in sum", true, outline_reads_back(bad_sum));
  let big = signature(20);
  let big_arrow = Typ.fresh(Arrow(big, int_));
  let big_sum =
    Typ.fresh(
      Sum([
        ConstructorMap.Variant(
          "A",
          ConstructorMap.empty_variant_ann,
          Some(big),
        ),
      ]),
    );
  let big_poly =
    Typ.fresh(Poly(TPat.fresh(Var(TyVar.of_written("a"))), big));
  List.iter(
    [
      ("large arrow arg", Typ.fresh(Arrow(big_arrow, bool_))),
      ("large sum arg", Typ.fresh(Arrow(big_sum, bool_))),
      (
        "large poly entry",
        Typ.fresh(Prod([Unlabeled(big_poly), Unlabeled(int_)])),
      ),
    ],
    ~f=((label, ty)) =>
    check(bool, label, true, outline_reads_back(ty))
  );
};

let tests = (
  "OutlineType",
  [
    test_case(
      "sum_bad_entry_and_large_operands",
      `Quick,
      sum_bad_entry_and_large_operands,
    ),
    test_case("parenthesized_sig_item", `Quick, parenthesized_sig_item),
    test_case(
      "single_line_signature_keeps_diff",
      `Quick,
      single_line_signature_keeps_diff,
    ),
    test_case("projector_page", `Quick, projector_page),
    test_case("sibling_definition", `Quick, sibling_definition),
    test_case("name_in_a_row", `Quick, name_in_a_row),
    test_case("declaration_name", `Quick, declaration_name),
    test_case("one_definition", `Quick, one_definition),
    test_case("printed_forms", `Slow, printed_forms),
    test_case("one_screen", `Quick, one_screen),
  ]
  @ QuickAndSlow.law(
      ~quick=10,
      ~count=200,
      "outline_reads_back",
      QCheck_Util.arb_typ_full(~size=5, ~fuel=2, ()),
      outline_reads_back,
    ),
);

open Alcotest;
open Haz3lcore;
open Language;
open ValueOutline;

let settings = Web.CodeViewable.code_view_settings;
let named = ty =>
  Naming.called_applied(Ctx.empty, ty) |> Typ.members_as_written;
let source = ty => OutlineType.make(~settings, ~ctx=Ctx.empty, named(ty));

/* Click every disclosure and count on the current page, then its children.
   Aliases name definitions and are tested separately, with bindings in scope.
   Each row shows something, or a button on it would have no height. */
let opened = ty => {
  let root = source(ty);
  let rec open_next = folds => {
    let drawn = layout(~width=1, ~rows=12, ~folds, root);
    let rec next = (acc, o) =>
      switch (o) {
      | Block(b) => List.fold(b.kids, ~init=acc, ~f=next)
      | Row(_, _, Summary(key, _), _) => change(acc, key, Open(true))
      | Row(_, _, More(key, _, n, _), _) => change(acc, key, Show(n))
      | _ => acc
      };
    let clicked = next(folds, drawn);
    if (phys_equal(clicked, folds)) {
      let lines = Test_ValueOutline.lines(drawn);
      check(
        bool,
        "no empty row",
        false,
        List.exists(lines, ~f=Fn.compose(String.is_empty, String.strip)),
      );
      String.concat(~sep=" ", lines) |> String.strip;
    } else {
      open_next(clicked);
    };
  };
  open_next(no_folds);
};
let read = src => Test_TypToSegment.typ(src);
let print = ty =>
  TypToSegment.typ_to_segment(~settings, ~ctx=Ctx.empty, ty)
  |> Printer.of_segment(~holes="?");

/* The full outline and the type printed in one piece read as the same type.
   Their spelling differs by the parentheses around a function type on rows. */
let outline_reads_back = ty => {
  let expected = print(ty);
  let actual = opened(ty);
  let inline = read(expected);
  let outline = read(actual);
  let spelling =
    String.filter(~f=c =>
      !(Char.is_whitespace(c) || Char.equal(c, '(') || Char.equal(c, ')'))
    );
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

/* Places where the outline prints a part of a type apart from the rest:
   operands, those too large to print in one piece too, payloads, and the
   patterns and holes of a signature. */
let places: list(Typ.t => Typ.t) = {
  let int_ = () => Typ.fresh(Atom(Int));
  let arrow = (a, b) => Typ.fresh(Arrow(a, b));
  let sum = vs => Typ.fresh(Sum(vs));
  let variant = (name, t) =>
    ConstructorMap.Variant(name, ConstructorMap.empty_variant_ann, Some(t));
  let large = t =>
    Typ.fresh(
      Prod(List.init(17, ~f=i => Grammar.Unlabeled(i == 0 ? t : int_()))),
    );
  let poly = t =>
    Typ.fresh(Poly(TPat.fresh(Var(TyVar.of_written("a"))), t));
  let signature = t =>
    Typ.map_term(
      ~f_sig=(_, item) => Sig.map_typ(_ => t, item),
      read("{ let (x : Int); let y : Int; ? }"),
    );
  let operands = t => [
    arrow(arrow(t, int_()), t),
    arrow(sum([variant("A", t)]), t),
    sum([BadEntry(arrow(t, int_())), variant("A", t)]),
    sum([
      variant("A", arrow(t, int_())),
      BadEntry(sum([variant("B", t)])),
    ]),
    Typ.fresh(Prod([Unlabeled(poly(t)), Unlabeled(t)])),
  ];
  let count = List.length(operands(int_()));
  let nth = (i, t) => List.nth_exn(operands(t), i);
  [Fn.id, signature, t => signature(arrow(t, t))]
  @ List.init(count, ~f=nth)
  @ List.init(count, ~f=(i, t) => nth(i, large(t)));
};
let in_some_place =
  QCheck.map(
    ~rev=t => (0, t),
    ((i, t)) => List.nth_exn(places, i, t),
    QCheck.pair(
      QCheck.int_bound(List.length(places) - 1),
      QCheck_Util.arb_typ_full(~size=5, ~fuel=2, ()),
    ),
  );
let in_every_place = () =>
  List.iter(places, ~f=place =>
    check(
      bool,
      "a function",
      true,
      outline_reads_back(place(read("Int -> Bool"))),
    )
  );

let uncovered_outline_paths = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  module Js = Js_of_ocaml.Js;
  /* Singular vs plural count_note */
  check(
    string,
    "singular count_note",
    "1 more member",
    count_note(1, "member"),
  );
  check(
    string,
    "plural count_note",
    "2 more members",
    count_note(2, "member"),
  );

  /* Naming.in_signature with non-alias type pattern (`type ? = Int`) */
  check(
    bool,
    "signature with hole type binder",
    true,
    outline_reads_back(read("{ type ? = Int }")),
  );

  /* ErrorPrint.definition_context leaves ctx unchanged when Rec binder does not match */
  let non_matching_mark: Mark.t =
    ModuleTypeMemberMismatch({
      name: "Other",
      expected: Typ.fresh(Atom(Int)),
      actual: Typ.fresh(Rec(TPat.fresh(EmptyHole), Typ.fresh(Atom(Int)))),
    });
  check(
    bool,
    "definition_context ignores non-matching Rec binder",
    true,
    phys_equal(
      ErrorPrint.definition_context(Ctx.empty, non_matching_mark),
      Ctx.empty,
    ),
  );

  /* Module path M.T: Naming.definition, names_in_row, keyboard & pointer events */
  let src = "module M = { type T = Int } in let x : M.T = 1 in x";
  let statics_map =
    Test_Statics_Prelude.statics(Test_ContextInspector.parse_exp(src));
  let info =
    Id.Map.fold(statics_map, ~init=None, ~f=(~key as _, ~data, found) =>
      switch (data) {
      | InfoExp({ user_term: { term: Var("x"), _ }, _ }) => Some(data)
      | _ => found
      }
    )
    |> Option.value_exn;
  let ctx = Info.ctx_of(info);
  let ty = (Ctx.lookup_var(ctx, "x") |> Option.value_exn).typ;
  let named_ty = Naming.called_applied(ctx, ty);
  let def_text =
    Naming.definition(ctx, named_ty)
    |> Option.value_exn
    |> Lazy.force
    |> print;
  check(string, "module path definition resolves", "Int", def_text);

  let jumped = ref(0);
  let redraws = ref(0);
  let globals = {
    ...Test_ContextInspector.globals,
    inject_global: action =>
      switch (action) {
      | Redraw =>
        incr(redraws);
        Ui_effect.Ignore;
      | JumpToTileInActiveEditor(_) =>
        incr(jumped);
        Ui_effect.Ignore;
      | _ => fail("unexpected global action")
      },
  };
  let ctx_id = Id.mk();
  let draw_path = () =>
    Web.CodeViewable.view_linked_typ(
      ~globals,
      ~ctx,
      ~outline=Context(ctx_id),
      ty,
    )
    |> H.unsafe_convert_exn;
  let view = draw_path();
  let def_btn = H.select_first_exn(view, ~selector=".definition-name");
  let jump_btn = H.select_first_exn(view, ~selector=".binding-link");

  /* Pointer button filtering and dblclick stop on .definition-name */
  let check_stop = (node, event_name, button, expected) => {
    let stopped = ref(false);
    H.trigger(
      node,
      ~event_name,
      ~extra_fields=[
        ("button", Js.Unsafe.inject(button)),
        (
          "stopPropagation",
          Js.Unsafe.inject(Js.wrap_callback(() => stopped := true)),
        ),
      ],
    );
    check(
      bool,
      Printf.sprintf("%s button %d stopPropagation", event_name, button),
      expected,
      stopped^,
    );
  };
  check_stop(def_btn, "onpointerdown", 0, true);
  check_stop(def_btn, "onpointerdown", 2, false);
  check_stop(def_btn, "ondblclick", 0, true);

  /* Keyboard Enter/Space toggles definition; other keys ignored */
  let key_event = (node, key_name) => {
    let prevented = ref(false);
    let stopped = ref(false);
    H.trigger(
      node,
      ~event_name="onkeydown",
      ~extra_fields=[
        ("key", Js.Unsafe.inject(Js.string(key_name))),
        ("code", Js.Unsafe.inject(Js.string(""))),
        ("shiftKey", Js.Unsafe.inject(Js._false)),
        ("ctrlKey", Js.Unsafe.inject(Js._false)),
        ("metaKey", Js.Unsafe.inject(Js._false)),
        ("altKey", Js.Unsafe.inject(Js._false)),
        (
          "preventDefault",
          Js.Unsafe.inject(Js.wrap_callback(() => prevented := true)),
        ),
        (
          "stopPropagation",
          Js.Unsafe.inject(Js.wrap_callback(() => stopped := true)),
        ),
      ],
    );
    (prevented^, stopped^);
  };
  let (p_ignored, _) = key_event(def_btn, "a");
  check(bool, "non-activation key ignored", false, p_ignored);
  let (p_open, _) = key_event(def_btn, "Enter");
  check(bool, "Enter opens definition", true, p_open);
  check(
    bool,
    "definition shown after Enter",
    true,
    !List.is_empty(H.select(draw_path(), ~selector=".with-definition")),
  );
  let def_btn_open =
    H.select_first_exn(draw_path(), ~selector=".definition-name");
  let (p_close, _) = key_event(def_btn_open, " ");
  check(bool, "Space closes definition", true, p_close);
  check(
    bool,
    "definition hidden after Space",
    false,
    !List.is_empty(H.select(draw_path(), ~selector=".with-definition")),
  );

  /* Keyboard Enter on .definition-jump jumps to binding; other key ignored */
  let (p_j_ignored, _) = key_event(jump_btn, "Escape");
  check(bool, "non-Enter jump key ignored", false, p_j_ignored);
  check(int, "no jump on Escape", 0, jumped^);
  let (p_j_enter, _) = key_event(jump_btn, "Enter");
  check(bool, "Enter on jump link prevents default", true, p_j_enter);
  check(int, "Enter on jump link dispatches jump", 1, jumped^);

  /* ValueOutlineView More row and Pretty row (view_seg) */
  let age_entry =
    Test_ContextInspector.alias_entry("type Age = Int in 1", "Age");
  let age_ctx = Ctx.of_entries([TVarEntry(age_entry)]);
  let age_ref = Typ.fresh(Var(age_entry.name));
  let sig_ty =
    Typ.fresh(
      Sig(
        Open([
          Sig.val_item("a", age_ref),
          Sig.val_item("b", age_ref),
          Sig.val_item("c", age_ref),
          Sig.val_item("d", age_ref),
        ]),
      ),
    );
  let sig_view =
    Web.CodeViewable.view_typ(
      ~globals,
      ~ctx=age_ctx,
      ~settings,
      ~outline=Panel("cov-ref", 16, 4),
      sig_ty,
    )
    |> H.unsafe_convert_exn;
  check(
    bool,
    "More row rendered when signature exceeds page",
    true,
    !List.is_empty(H.select(sig_view, ~selector=".more")),
  );

  /* Long atomic type triggers Pretty row and CodeViewable's view_seg */
  let long_atom =
    Typ.fresh(Var(TyVar.of_written("VeryLongUnboundTypeIdentifierName")));
  let pretty_view =
    Web.CodeViewable.view_typ(
      ~globals,
      ~ctx=Ctx.empty,
      ~settings,
      ~outline=Panel("cov-pretty", 8, 4),
      long_atom,
    )
    |> H.unsafe_convert_exn;
  check(
    bool,
    "Pretty row renders via view_seg",
    true,
    !List.is_empty(H.select(pretty_view, ~selector=".fold-pretty")),
  );
};

/* A name on a row of its own is the same as in the middle of a type: each
   name in it is coloured, opens its definition and links to its binding. */
let names_on_rows = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let entry = Test_ContextInspector.alias_entry;
  let ctx =
    Ctx.of_entries([
      TVarEntry(entry(Test_ContextInspector.tree, "Tree")),
      TVarEntry(entry("type Age = Int in 1", "Age")),
    ]);
  let type_of = src =>
    ImplicitQuantification.resolve_written(ctx, read(src));
  let view = src =>
    Web.CodeViewable.view_typ(
      ~globals=Test_ContextInspector.globals,
      ~ctx,
      ~settings,
      ~outline=Panel("names", 28, 12),
      ~link=_ => [Virtual_dom.Vdom.Attr.class_("binding-link")],
      type_of(src),
    )
    |> H.unsafe_convert_exn;
  List.iter(
    [
      (
        "signature",
        "{let t : Tree(Age, Bool); let u : Age -> Tree(Age, Int)}",
      ),
      ("sum", "+ Here(Tree(Age, Bool)) + There(Age, Tree(Age, Int))"),
      ("function", "Tree(Age, Bool) -> Age -> Tree(Age, Int)"),
    ],
    ~f=((label, src)) => {
      let outline = view(src);
      let count = selector => List.length(H.select(outline, ~selector));
      check(bool, label ++ ": on rows", true, count(".fold-row") > 2);
      check(int, label ++ ": names", 5, count(".definition-name"));
      check(int, label ++ ": links", 5, count(".definition-jump"));
      /* What is drawn in colour is the text the row was measured by, up to
         the zero-width spaces that carry the links. */
      check(
        list(string),
        label ++ ": text",
        Naming.called_applied(ctx, type_of(src))
        |> OutlineType.make(~settings, ~ctx)
        |> layout(~width=28, ~rows=12, ~folds=no_folds)
        |> Test_ValueOutline.lines,
        H.select(outline, ~selector=".fold-row")
        |> List.map(~f=row =>
             Test_ContextInspector.text(row)
             |> String.substr_replace_all(~pattern="\u{200b}", ~with_="")
           ),
      );
    },
  );
};

/* A folded function type still shows that it is one. */
let folded_function = () => {
  let folded = src =>
    layout(~width=10, ~rows=1, ~folds=no_folds, source(read(src)))
    |> Test_ValueOutline.lines;
  check(
    list(string),
    "a function",
    ["… -> …"],
    folded("(Int, String) -> Bool"),
  );
  check(
    list(string),
    "opened, with a function as argument",
    ["(", "(… -> …) ->", "Bool", ")"],
    layout(
      ~width=14,
      ~rows=4,
      ~folds=no_folds,
      source(read("((Int, String) -> Bool) -> Bool")),
    )
    |> Test_ValueOutline.lines,
  );
  check(
    list(string),
    "a payload",
    ["+", "F(… -> …) +", "G"],
    layout(
      ~width=14,
      ~rows=4,
      ~folds=no_folds,
      source(read("+ F(Int -> (Bool, String)) + G")),
    )
    |> Test_ValueOutline.lines,
  );
};

let tests = (
  "OutlineType",
  [
    test_case("in_every_place", `Quick, in_every_place),
    test_case("names_on_rows", `Quick, names_on_rows),
    test_case("folded_function", `Quick, folded_function),
    test_case("uncovered_outline_paths", `Quick, uncovered_outline_paths),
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
    test_case("printed_forms", `Quick, printed_forms),
    test_case("one_screen", `Quick, one_screen),
  ]
  @ QuickAndSlow.law(
      ~quick=10,
      ~count=200,
      "outline_reads_back",
      in_some_place,
      outline_reads_back,
    ),
);

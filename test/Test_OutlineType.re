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
    let drawn = layout(~width=32, ~rows=12, ~folds, root);
    let rec next = o =>
      switch (o) {
      | Block(b) => List.find_map(b.kids, ~f=next)
      | Row(_, Summary(key, _), _) => Some(change(folds, key, Open(true)))
      | Row(_, More(key, _, n), _) => Some(change(folds, key, Show(n)))
      | _ => None
      };
    switch (next(drawn)) {
    | None =>
      Test_ValueOutline.lines(drawn)
      |> String.concat(~sep=" ")
      |> String.strip
    | Some(folds) => open_next(folds)
    };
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
  Typ.fast_equal(read(expected), read(actual))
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
  let body = Naming.definition(ctx, ty) |> Option.value_exn;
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
    Naming.definition(ctx, Typ.temp(Var(entry.name))) |> Option.value_exn;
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

let tests = (
  "OutlineType",
  [
    test_case("declaration_name", `Quick, declaration_name),
    test_case("one_definition", `Quick, one_definition),
    test_case("printed_forms", `Quick, printed_forms),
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

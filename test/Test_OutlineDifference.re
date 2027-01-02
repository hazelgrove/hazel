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
let type_member_heading = () => {
  let int = Typ.fresh(Atom(Int));
  let bool_ = Typ.fresh(Atom(Bool));
  let heading = (expected, actual) =>
    Web.TypeComparisonView.draw(
      ~member="T",
      ~place=Panel("test", 72, 5),
      ~globals=Test_ContextInspector.globals,
      ~ctx=Ctx.empty,
      ~expected,
      ~actual,
      () =>
      []
    )
    |> List.hd_exn
    |> H.unsafe_convert_exn
    |> texts(_, ".comparison-message");
  Alcotest.check(
    Alcotest.(list(string)),
    "plain type member mismatch names the member",
    ["Type mismatch at type T"],
    heading(int, bool_),
  );
  let mk = t =>
    Typ.fresh(Sig(Open([Sig.val_item("x", t)])))
    |> TypeDecl.close(Ctx.empty);
  Alcotest.check(
    Alcotest.(list(string)),
    "nested type member mismatch includes inner location",
    ["Type mismatch at type T · x"],
    heading(mk(int), mk(bool_)),
  );
};

let tests = (
  "OutlineDifference",
  [Alcotest.test_case("type_member_heading", `Quick, type_member_heading)]
  @ QuickAndSlow.law(~quick=2, ~count=40, "mismatch", examples, mismatch),
);

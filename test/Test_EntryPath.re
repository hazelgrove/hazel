open Alcotest;
open Haz3lcore;
open Language;
open OutlineHarness;
module Tree = Web.OutlineTree;
module Eval = Web.EvalResult;

let statics = (~root=Sort.Exp, source) =>
  CachedStatics.init(
    ~settings=CoreSettings.on,
    ~root,
    ~is_dynamic_term=false,
    ~stitch=Fn.id,
    Zipper.unzip(source),
  );

let request = (~syntax, ~paths, ~statics, ~evaluation, old) => {
  let problems =
    ProblemCollection.make(
      ~display_warnings=false,
      [
        {
          label: None,
          sources: [
            {
              statics,
              syntax,
            },
          ],
        },
      ],
    );
  Tree.request(
    ~source=syntax.segment,
    ~paths,
    ~problems,
    ~statics,
    ~evaluation,
    old,
  );
};

let structural = () => {
  let check_source = text => {
    let source = seg(text);
    let syntax = CachedSyntax.init(Zipper.unzip(source));
    let rows = Outline.build(Outline.create(), source);
    let paths = EntryPath.update(EntryPath.empty, rows);
    let draw = (statics, old) =>
      request(~syntax, ~paths, ~statics, ~evaluation=Eval.Model.init, old);
    let pending = draw(CachedStatics.empty, Tree.empty);
    let fresh = draw(statics(source), pending);
    List.iter([pending, fresh, draw(CachedStatics.empty, fresh)], ~f=marks =>
      check(
        list(int),
        text,
        [1, 0],
        List.map(rows, ~f=Tree.errors(marks, ~folded=true)),
      )
    );
  };
  check_source("type T *");
  check_source("let x = 2 3 in x");
};

/* Give the editor a changed spelling with all ids intact. A lookup
   by id alone would show the previous result beside the new text. */
let change = (source, needle, replacement) => {
  let found = ref(false);
  let edit = (p: Piece.t) =>
    switch (p) {
    | Tile({ form: Tok(t), _ } as tile) when String.equal(t, needle) =>
      found := true;
      Piece.Tile({
        ...tile,
        form: Tok(replacement),
      });
    | _ => p
    };
  let after = Segment.map_deep(List.map(~f=edit), source);
  check(bool, needle, true, found^);
  after;
};
module H = Virtual_dom_test_helpers.Node_helpers;

let keyboard = () => {
  open Web.OutlineFollow;
  let command = (~closed=false, ~inside=false, marked) =>
    shortcut(~closed, ~inside, ~marked, ~fallback=() => "M");
  check(
    bool,
    "open even if the button has focus",
    true,
    Poly.equal(command(~closed=true, ~inside=true, None), `Open),
  );
  check(
    bool,
    "enter on marked member",
    true,
    Poly.equal(command(Some("b")), `Focus("b")),
  );
  check(
    bool,
    "first row if nothing is marked",
    true,
    Poly.equal(command(None), `Focus("M")),
  );
  check(
    bool,
    "back to the editor",
    true,
    Poly.equal(command(~inside=true, Some("b")), `Editor),
  );
  /* Walk M [a, b], z, then fold M. Only visible rows have indices. */
  let press = (index, key, expected) => {
    let expanded = index == 0 ? Some(true) : None;
    let actual = navigate(~expanded, ~position=() => (index, 4), key);
    check(
      bool,
      key ++ " at " ++ Int.to_string(index),
      true,
      Poly.equal(actual, expected),
    );
  };
  press(0, "ArrowUp", Stay);
  press(0, "ArrowRight", Row(1));
  press(1, "ArrowRight", Stay);
  press(1, "ArrowDown", Row(2));
  press(2, "Enter", Jump);
  press(2, " ", Jump);
  press(2, "Escape", Editor);
  press(2, "ArrowLeft", Parent);
  press(2, "End", Row(3));
  press(3, "ArrowDown", Stay);
  press(3, "ArrowUp", Row(2));
  press(3, "Home", Row(0));
  press(0, "ArrowLeft", Toggle);
  let folded = key =>
    navigate(~expanded=Some(false), ~position=() => (0, 2), key);
  check(bool, "skip hidden rows", true, Poly.equal(folded("End"), Row(1)));
  check(bool, "expand", true, Poly.equal(folded("ArrowRight"), Toggle));
  check(
    bool,
    "other keys reach the page",
    true,
    Poly.equal(folded("o"), Unhandled),
  );
};
let folding = () => {
  let slide = Web.OutlineSidebar.create();
  let source =
    seg("module M = { let a = bad; let b = missing } in let x = 4 in x");
  let cache = Outline.create();
  let rows = Outline.build(cache, source);
  let a = List.nth_exn(flatten(rows), 1);
  let actions = ref([]);
  let jump = id => {
    actions := [id, ...actions^];
    Ui_effect.Ignore;
  };
  let view = (slide, source) => {
    let rows = Outline.build(cache, source);
    let paths = EntryPath.update(EntryPath.empty, rows);
    let marks =
      request(
        ~syntax=CachedSyntax.init(Zipper.unzip(source)),
        ~paths,
        ~statics=statics(source),
        ~evaluation=Eval.Model.init,
        Tree.empty,
      );
    Web.OutlineSidebar.view(
      ~jump,
      ~toggle=
        id => {
          Web.OutlineSidebar.toggle(slide, id);
          Ui_effect.Ignore;
        },
      ~marks,
      ~path=EntryPath.of_piece(paths, a.id),
      slide,
      rows,
    )
    |> H.unsafe_convert_exn;
  };
  let verify = (node, label, counts) => {
    let text = selector =>
      H.select(node, ~selector)
      |> List.map(~f=n => String.strip(H.inner_text(n)));
    check(
      list(string),
      "marked",
      [label],
      text(".outline-row[aria-current] .outline-name"),
    );
    check(
      list(string),
      "one badge per visible owner",
      counts,
      text(".outline-errors"),
    );
  };
  let fold = node => {
    Js_of_ocaml.(
      H.User_actions.click_on(
        H.select_first_exn(node, ~selector=".outline-arrow"),
        ~extra_event_fields=[
          ("stopPropagation", Js.Unsafe.inject(Js.wrap_callback(() => ()))),
        ],
      )
    );
  };
  let open_ = view(slide, source);
  verify(open_, "a", ["1", "1"]);
  H.User_actions.click_on(
    H.select_first_exn(open_, ~selector=".outline-row[aria-current]"),
  );
  check(
    bool,
    "the marked row jumps to a",
    true,
    Poly.equal(actions^, [a.id]),
  );
  let before = Web.OutlineSidebar.built(slide);
  let edited = change(source, "x", "z");
  let open_ = view(slide, edited);
  verify(open_, "a", ["1", "1"]);
  check(
    int,
    "only x got a new row view",
    1,
    Web.OutlineSidebar.built(slide) - before,
  );
  fold(open_);
  let closed = view(slide, edited);
  verify(closed, "M", ["2"]);
  let saved = Web.OutlineSidebar.folded(slide);
  verify(
    view(Web.OutlineSidebar.create(~folded=saved, ()), edited),
    "M",
    ["2"],
  );
  verify(view(Web.OutlineSidebar.create(), edited), "a", ["1", "1"]);
  fold(closed);
  verify(view(slide, edited), "a", ["1", "1"]);
};
/* A caret touching the separator still points to the finished item. */
let sequence_caret = () =>
  List.iter(
    ["let x = (1¦; 2) in x", "let x = (1;¦ 2) in x"],
    ~f=src => {
      let z = Test_Editing.parse_with_caret(src);
      let rows =
        Outline.build(Outline.create(), MakeTerm.semantic_source(z));
      let marked =
        EntryPath.at_caret(EntryPath.update(EntryPath.empty, rows), z);
      check(
        list(string),
        src,
        ["x", "statement"],
        List.map(marked, ~f=row => row.label),
      );
    },
  );

/* The two operands of a sequence are part of the same surrounding
   definition. Only the expression before the semicolon is a statement. */
let owners = () => {
  let counts = (s, expected) => {
    let source = seg(s);
    let syntax = CachedSyntax.init(Zipper.unzip(source));
    let rows = Outline.build(Outline.create(), source);
    let paths = EntryPath.update(EntryPath.empty, rows);
    let marks =
      request(
        ~syntax,
        ~paths,
        ~statics=statics(source),
        ~evaluation=Eval.Model.init,
        Tree.empty,
      );
    check(
      list(int),
      s ++ " in " ++ show(rows),
      expected,
      List.map(flatten(rows), ~f=Tree.errors(marks, ~folded=false)),
    );
  };
  counts("(1; 2, bad)", [1, 0]);
  counts("(bad; 2, 3)", [0, 1]);
  counts("(1; 2) @< Int >", [2, 0]);
  counts("{ (1; 2) @< Int > }", [0, 2, 0]);
};
let parameters = () => {
  List.iter(
    ["let f(1) = 2 in f", "let f(1)(2) = 3 in f", "{ let f(1) = 2 }"],
    ~f=s => {
      let source = seg(s);
      let syntax = CachedSyntax.init(Zipper.unzip(source));
      let rows = Outline.build(Outline.create(), source);
      let paths = EntryPath.update(EntryPath.empty, rows);
      let marks =
        request(
          ~syntax,
          ~paths,
          ~statics=statics(source),
          ~evaluation=Eval.Model.init,
          Tree.empty,
        );
      let f =
        List.find_exn(flatten(rows), ~f=r => String.equal(r.label, "f"));
      check(bool, s, true, Tree.errors(marks, ~folded=false, f) > 0);
    },
  );
};
let tests = (
  "EntryPath",
  [
    test_case("errors round a semicolon", `Quick, owners),
    test_case("non-exhaustive function parameters", `Quick, parameters),
    test_case(
      "mark the finished statement beside its separator",
      `Quick,
      sequence_caret,
    ),
    test_case("structural errors while checking", `Quick, structural),
    test_case("focus and navigate the visible rows", `Quick, keyboard),
    test_case("fold and unfold a module in one slide", `Quick, folding),
  ],
);

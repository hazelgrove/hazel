/* The cursor inspector's full view: types laid out over lines, with what
   their aliases stand for, and the wording of the bar beside it. */

open Alcotest;
open Language;
open Test_CursorInspector;
module H = Virtual_dom_test_helpers.Node_helpers;

/* The globals the bar and the panel are drawn with: the panel open or
   closed, statics on or off. */
let panel_globals = (~expanded: bool, ~statics=true, ()): Web.Globals.t => {
  let settings = Web.Settings.Model.init;
  Web.Globals.Model.init(
    ~settings={
      ...settings,
      inspector_expanded: expanded,
      core: {
        ...settings.core,
        statics,
      },
    },
    (),
  );
};

/* A caret on [info], or on nothing (whitespace) */
let caret_on =
    (info: option(Info.t)): Web.Cursor.cursor(Web.Editors.Update.t) => {
  ...Web.Cursor.empty,
  inspected: info,
  info,
};

/* The elements of [view] with class [cls], outermost first */
let with_class = (cls: string, view: Virtual_dom.Vdom.Node.t): list(H.t) => {
  let rec go = (node: H.t): list(H.t) =>
    switch (node) {
    | Text(_)
    | Widget => []
    | Element({ children, _ }) =>
      (H.has_class(node, ~cls) ? [node] : [])
      @ List.concat_map(children, ~f=go)
    };
  go(H.unsafe_convert_exn(view));
};

/* All of [node]'s text, as drawn: unlike H.inner_text, its line breaks
   and indentation kept */
let rec raw_text = (node: H.t): string =>
  switch (node) {
  | Text(s) => s
  | Widget => ""
  | Element({ children, _ }) =>
    String.concat(List.map(children, ~f=raw_text))
  };

/* The panel's view of the alias named [name] where the program uses it */
let alias_use = (code: string, name: string): Info.t =>
  find(infos(code), ~f=info =>
    switch (info) {
    | InfoTyp({ message: Some(TypOk(TypeAlias(n, _))), _ }) =>
      String.equal(TyVar.written(n), name)
    | _ => false
    }
  );

/* [f]'s result with the window [px] pixels wide, as the panel measures
   it. Node has no window width of its own; the test runtime's window is
   its global object (idb_stub.js). */
let at_window_width = (px: int, f: unit => 'a): 'a => {
  open Js_of_ocaml;
  let key = Js.string("innerWidth");
  let before = Js.Unsafe.get(Dom_html.window, key);
  Js.Unsafe.set(Dom_html.window, key, px);
  Exn.protect(~f, ~finally=() => Js.Unsafe.set(Dom_html.window, key, before));
};

/* An alias whose 62-column expansion fits a wide panel but not a narrow
   one */
let long_shape = "type Shape = Circle(Float) + Rect(Float, Float) + Tri(Float, Float, Float) in type P = [Shape] in let p : P = [] in p";

let panel = (~inject_global, info: Info.t): H.t =>
  Web.CursorInspector.expanded_view(
    ~globals={
      ...panel_globals(~expanded=true, ()),
      inject_global,
    },
    caret_on(Some(info)),
  )
  |> H.unsafe_convert_exn;

let shows =
    (name: string, program: string, at: Info.t => bool, expected: string) =>
  test_case(
    name,
    `Quick,
    () => {
      let globals =
        Web.Globals.Model.{
          ...init(~settings=Web.Settings.Model.init, ()),
          inject_global: _ => Ui_effect.Ignore,
        };
      let view =
        switch (find(infos(program), ~f=at)) {
        | InfoExp(info) => Web.CursorInspector.exp_view(~globals, info)
        | InfoPat(info) => Web.CursorInspector.pat_view(~globals, info)
        | _ => fail("expected an expression or a pattern")
        };
      let squash =
        String.filter(~f=c =>
          Char.is_print(c) && !Char.is_whitespace(c) && !Char.equal(c, '?')
        );
      check(
        string,
        "inspector text",
        squash(expected),
        squash(H.inner_text(H.unsafe_convert_exn(view))),
      );
    },
  );

let exp_at = (f: Exp.term => bool, info: Info.t): bool =>
  switch (info) {
  | InfoExp({ user_term, _ }) => f(user_term.term)
  | _ => false
  };

let is_fun =
  exp_at(
    fun
    | Fun(_) => true
    | _ => false,
  );
let is_tuple =
  exp_at(
    fun
    | Tuple(_) => true
    | _ => false,
  );
let is_list =
  exp_at(
    fun
    | ListLit(_) => true
    | _ => false,
  );
let is_if =
  exp_at(
    fun
    | If(_) => true
    | _ => false,
  );
let is_true =
  exp_at(
    fun
    | Atom(Bool(true)) => true
    | _ => false,
  );
let is_int =
  exp_at(
    fun
    | Atom(Int(_)) => true
    | _ => false,
  );
let is_hole =
  exp_at(
    fun
    | EmptyHole => true
    | _ => false,
  );
let is_int_first_tuple =
  exp_at(
    fun
    | Tuple([Unlabeled({ term: Atom(Int(_)), _ }), ..._]) => true
    | _ => false,
  );

let tests = (
  "InspectorPanel",
  [
    shows(
      "a term with no expectation shows only the type it has",
      "true",
      is_true,
      ": Bool",
    ),
    shows(
      "a term that fits shows both types, equal or not",
      "true : Bool",
      is_true,
      ": Bool equals expected type",
    ),
    shows(
      "a term that does not fit shows both types",
      "true : Int",
      is_true,
      ": Bool inconsistent with expected type Int",
    ),
    shows(
      "a tuple around an error shows both types",
      "(true, 1) : (Int, Int)",
      is_tuple,
      ": (Bool, Int) inconsistent with expected type (Int, Int)",
    ),
    shows(
      "a parameter typed by the expectation",
      "(fun x -> x) : (Int -> ?)",
      is_fun,
      ": Int -> Int consistent with expected type (Int -> ?)",
    ),
    shows(
      "a parameter annotated against the expectation",
      "(fun (x : Bool) -> 1) : (Int -> Int)",
      is_fun,
      ": Int -> Int equals expected type",
    ),
    shows(
      "a list whose elements disagree, with no expectation",
      "[true, 1]",
      is_list,
      "Elements have inconsistent types: Bool, Int",
    ),
    shows(
      "a list whose elements disagree, against an expectation",
      "[true, 1] : [Int]",
      is_list,
      ": [Int] equals expected type",
    ),
    shows(
      "branches that disagree, against an expectation",
      "(if false then true else 1) : Int",
      is_if,
      ": Int equals expected type",
    ),
    shows(
      "a hole with an expectation",
      "? : Int",
      is_hole,
      "Fillable by any expression of type Int",
    ),
    shows(
      "a hole with no expectation",
      "?",
      is_hole,
      "Fillable by any expression",
    ),
    shows(
      "an integer literal read as a float",
      "1 : Float",
      is_int,
      ": Float equals expected type",
    ),
    shows(
      "a list element beside a consistent one",
      "[(1, ?), (?, true)]",
      is_int_first_tuple,
      ": (Int, ?) expected to be consistent with (?, Bool)",
    ),
    shows(
      "a branch beside a hole",
      "if true then 1 else ?",
      is_int,
      ": Int expected to be consistent with ?",
    ),
    shows(
      "a list element beside an inconsistent one",
      "[1, true]",
      is_int,
      ": Int",
    ),
    shows(
      "a list element beside disagreeing ones",
      "[1, true, \"a\"]",
      is_int,
      ": Int",
    ),
    shows("a list element alone", "[1]", is_int, ": Int"),
    shows(
      "a list element under an annotation",
      "[1] : [Int]",
      is_int,
      ": Int equals expected type",
    ),
    test_case(
      "the panel shows what the bar says of the item, not its header",
      `Quick,
      () => {
        let alias =
          find(infos("type T = Int in 1"), ~f=info =>
            switch (info) {
            | InfoTPat({
                message: Some(TPatOk(TypeAlias({ name: "T", _ }))),
                _,
              }) =>
              true
            | _ => false
            }
          );
        let panel =
          Web.CursorInspector.expanded_view(
            ~globals=panel_globals(~expanded=true, ()),
            caret_on(Some(alias)),
          );
        check(
          int,
          "the bar's header",
          1,
          List.length(
            with_class(
              "ci-header",
              Web.CursorInspector.view(
                ~globals=panel_globals(~expanded=true, ()),
                caret_on(Some(alias)),
              ),
            ),
          ),
        );
        check(
          int,
          "no header",
          0,
          List.length(with_class("ci-header", panel)),
        );
        check(
          bool,
          "the alias and its definition",
          true,
          String.is_prefix(
            String.filter(raw_text(H.unsafe_convert_exn(panel)), ~f=c =>
              !Char.is_whitespace(c)
            ),
            ~prefix="ThaskindType=Int",
          ),
        );
      },
    ),
    test_case("an alias's expansion shows once in the panel", `Quick, ()
      /* `P is equal to [Shape]`: P and [Shape] both expand to the same
         list of the sum, which the panel prints once */
      =>
        check(
          int,
          "expansions",
          1,
          List.length(
            with_class(
              "ci-alias-expansion",
              Web.CursorInspector.expanded_view(
                ~globals=panel_globals(~expanded=true, ()),
                caret_on(Some(alias_use(long_shape, "P"))),
              ),
            ),
          ),
        )
      ),
    test_case(
      "a long expansion is laid out over several lines in the panel",
      `Quick,
      () => {
        /* at the default 10px columns, 480px is 37 columns and 1100px is
           99, both above the panel's 30-column floor */
        let broken = px =>
          at_window_width(px, () =>
            Web.CursorInspector.expanded_view(
              ~globals=panel_globals(~expanded=true, ()),
              caret_on(Some(alias_use(long_shape, "P"))),
            )
          )
          |> with_class("ci-alias-expansion")
          |> List.hd_exn
          |> raw_text
          |> String.strip
          |> String.mem(_, '\n');
        check(
          bool,
          "a narrow panel breaks it over lines",
          true,
          broken(480),
        );
        check(
          bool,
          "a wide panel leaves it on one line",
          false,
          broken(1100),
        );
        check(
          bool,
          "closed, the panel is not drawn",
          true,
          List.is_empty(
            with_class(
              "ci-expanded",
              Web.CursorInspector.expanded_view(
                ~globals=panel_globals(~expanded=false, ()),
                caret_on(Some(alias_use(long_shape, "P"))),
              ),
            ),
          ),
        );
      },
    ),
    test_case(
      "a long type is laid out over lines in the panel, its links kept",
      `Quick,
      () => {
        let infos =
          infos(
            "type T = Int in type U = A(T) + B(T, T) + C(T, T, T) + D(T, T, T, T) in 1",
          );
        let u =
          find(infos, ~f=info =>
            switch (info) {
            | InfoTPat({
                message: Some(TPatOk(TypeAlias({ name: "U", _ }))),
                _,
              }) =>
              true
            | _ => false
            }
          );
        /* the definition's own box, the first to print D: the expansion
           of T to Int follows it, in a box of its own */
        let broken = px =>
          at_window_width(px, () =>
            Web.CursorInspector.expanded_view(
              ~globals=panel_globals(~expanded=true, ()),
              caret_on(Some(u)),
            )
          )
          |> with_class("code-box-container")
          |> List.map(~f=raw_text)
          |> List.find_exn(~f=String.is_substring(~substring="D("))
          |> String.strip
          |> String.mem(_, '\n');
        check(
          bool,
          "a narrow panel breaks it over lines",
          true,
          broken(480),
        );
        check(
          bool,
          "a wide panel leaves it on one line",
          false,
          broken(1100),
        );
        let ts =
          at_window_width(480, () => inspect(~render=panel, u))
          |> List.filter(~f=t => String.equal(t.text, "T"));
        check(int, "every T is shown", 10, List.length(ts));
        check(
          bool,
          "every T jumps to T's binder",
          true,
          List.for_all(ts, ~f=t =>
            Option.equal(
              Id.equal,
              t.jumps_to,
              Some(binder(infos, "T", ~shadows=false)),
            )
          ),
        );
      },
    ),
    test_case(
      "the bar's toggle is drawn in the bar and nowhere else",
      `Quick,
      () => {
        let toggles = view => List.length(with_class("ci-expand", view));
        check(
          int,
          "at the end of a bar that prints no type",
          1,
          toggles(
            Web.CursorInspector.view(
              ~globals=panel_globals(~expanded=false, ()),
              caret_on(None),
            ),
          ),
        );
        /* with statics off the bar is not drawn, so nothing takes the
           toggle; a type drawn next, elsewhere, must not */
        let _: Virtual_dom.Vdom.Node.t =
          Web.CursorInspector.view(
            ~globals=panel_globals(~expanded=false, ~statics=false, ()),
            caret_on(None),
          );
        switch (alias_use(long_shape, "P")) {
        | InfoTyp(info) =>
          check(
            int,
            "in a type drawn after",
            0,
            toggles(
              Web.CursorInspector.typ_view(
                ~globals=panel_globals(~expanded=false, ()),
                info,
              ),
            ),
          )
        | _ => fail("expected a type")
        };
      },
    ),
    test_case(
      "an alias's definition names the types in scope where it is bound",
      `Quick,
      () => {
        /* U's `T` is the second alias, Bool: not the first, which it
           shadows */
        let infos =
          infos("type T = Int in type T = Bool in type U = [T] in 1");
        let tokens =
          find(infos, ~f=info =>
            switch (info) {
            | InfoTPat({
                message: Some(TPatOk(TypeAlias({ name: "U", _ }))),
                _,
              }) =>
              true
            | _ => false
            }
          )
          |> inspect(~render=panel);
        check(
          token,
          "T",
          {
            text: "T",
            jumps_to: Some(binder(infos, "T", ~shadows=true)),
            tag: None,
          },
          List.find_exn(tokens, ~f=t => String.equal(t.text, "T")),
        );
        check(
          list(string),
          "expanded to the second T",
          ["Bool"],
          List.filter_map(tokens, ~f=t =>
            List.mem(["Int", "Bool"], t.text, ~equal=String.equal)
              ? Some(t.text) : None
          ),
        );
      },
    ),
    test_case(
      "a recursive alias's definition names the alias, unexpanded",
      `Quick,
      () => {
        let chain_infos = infos("type Chain = End + Link(Chain) in 1");
        let chain =
          find(chain_infos, ~f=info =>
            switch (info) {
            | InfoTPat({
                message: Some(TPatOk(TypeAlias({ name: "Chain", _ }))),
                _,
              }) =>
              true
            | _ => false
            }
          );
        check(
          option(token),
          "Chain in its definition",
          Some({
            text: "Chain",
            jumps_to: Some(binder(chain_infos, "Chain", ~shadows=false)),
            tag: None,
          }),
          inspect(~render=panel, chain)
          |> List.filter(~f=t => String.equal(t.text, "Chain"))
          |> List.last,
        );
        let expansions = info =>
          with_class(
            "ci-alias-expansion",
            Web.CursorInspector.expanded_view(
              ~globals=panel_globals(~expanded=true, ()),
              caret_on(Some(info)),
            ),
          )
          |> List.length;
        check(int, "nothing to expand", 0, expansions(chain));
        check(
          int,
          "an unbound name is not expanded",
          0,
          expansions(
            find(infos("type U = [Missing] in 1"), ~f=info =>
              switch (info) {
              | InfoTPat({
                  message: Some(TPatOk(TypeAlias({ name: "U", _ }))),
                  _,
                }) =>
                true
              | _ => false
              }
            ),
          ),
        );
      },
    ),
    test_case(
      "a type variable in an expansion links to its binding",
      `Quick,
      () => {
        let infos = infos("typfun A -> type P = [A] in fun (x : P) -> x");
        let p =
          find(infos, ~f=info =>
            switch (info) {
            | InfoTyp({ message: Some(TypOk(TypeAlias(n, _))), _ }) =>
              String.equal(TyVar.written(n), "P")
            | _ => false
            }
          );
        /* `P = [A] is equal to [A]`: the expansion's A, and the
           definition's */
        let a = {
          text: "A",
          jumps_to: Some(binder(infos, "A", ~shadows=false)),
          tag: None,
        };
        check(
          list(token),
          "each A",
          [a, a],
          inspect(~render=panel, p)
          |> List.filter(~f=t => String.equal(t.text, "A")),
        );
      },
    ),
    test_case(
      "the problems sidebar prints a type on one line with the panel open",
      `Quick,
      () => {
        let one =
          find(
            infos(
              "let x : Circle(Float) + Rect(Float, Float) + Tri(Float, Float, Float) = 1 in x",
            ),
            ~f=info =>
            switch (info) {
            | InfoExp(_) => !List.is_empty(Info.marks_of(info))
            | _ => false
            }
          );
        check(
          bool,
          "on one line",
          false,
          at_window_width(480, () =>
            Web.ProblemSidebar.problem_status_view(
              ~globals=panel_globals(~expanded=true, ()),
              one,
            )
          )
          |> H.unsafe_convert_exn
          |> raw_text
          |> String.mem(_, '\n'),
        );
      },
    ),
  ],
);

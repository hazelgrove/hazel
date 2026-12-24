open Alcotest;
open Haz3lcore;
open Poly;

/* The fast path's contract: on success, the zipped segment IS the source —
   same tokens, same whitespace, same comments — with molds from
   ExpToSegment. Printing it back must reproduce the input verbatim, and
   the editor's own reader (MakeTerm) must see the same term it would have
   seen through the typing parser. */

let print_seg = seg => Printer.of_segment(~holes="?", ~refractors=[], seg);

let graph_module =
  List.find(
    ~f=Stdlib.Sys.file_exists,
    [
      "hazel-programs/docs/livelits/graph-editor.hz",
      "../hazel-programs/docs/livelits/graph-editor.hz",
    ],
  )
  |> Option.map(~f=In_channel.read_all);

let verbatim = (name, txt) =>
  test_case(name, `Quick, () => {
    switch (FastParse.of_text(~root=Exp, txt)) {
    | None =>
      fail(
        "fast path rejected: "
        ++ name
        ++ " — "
        ++ Option.value(FastParse.bail_note^, ~default="no note"),
      )
    | Some(seg) =>
      check(
        testable(Fmt.string, String.equal),
        "verbatim roundtrip: " ++ name,
        txt,
        print_seg(seg),
      )
    }
  });

let semantic = (name, txt) =>
  test_case(
    name ++ " (term parity)",
    `Quick,
    () => {
      let fast_term =
        FastParse.of_text(~root=Exp, txt)
        |> Option.map(~f=seg => MakeTerm.go(seg).term);
      let slow_term =
        Parser.to_segment(txt, ~root=Exp)
        |> Option.map(~f=seg => MakeTerm.go(seg).term);
      switch (fast_term, slow_term) {
      | (Some(f), Some(s)) =>
        check(
          bool,
          "MakeTerm reads both segments identically: " ++ name,
          true,
          Language.Equality.(
            equality({
              ...syntactic_settings,
              ignore_parens: false,
            }).
              exp
          )(
            f,
            s,
          ),
        )
      | _ => fail("a parser rejected: " ++ name)
      };
    },
  );

/* typed key by key at the caret (¦) of a loaded program: each `(`, `[`
   or `{` typed opens its delimited form */
let delims_typed_in = (name, marked, typed) =>
  test_case(
    name ++ " (typed in place)",
    `Quick,
    () => {
      let z =
        Test_Editing.perform(
          Test_TabDispatch.padding_zipper(marked),
          List.map(Token.to_list(typed), ~f=c => Action.Insert(c)),
        );
      let rec lone = seg =>
        List.exists(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Tile(t) =>
            List.mem([["("], ["["], ["{"]], Tile.label(t), ~equal=(==))
            || List.exists(t.children, ~f=lone)
          | _ => false
          }
        );
      check(
        bool,
        "an opening delimiter without its form",
        false,
        lone(Zipper.unselect_and_zip(z)),
      );
    },
  );

let rejected = (name, txt) =>
  test_case(name ++ " (falls back)", `Quick, () => {
    check(
      bool,
      "fast path bails: " ++ name,
      true,
      FastParse.of_text(~root=Exp, txt) == None,
    )
  });

/* the action syntax: what MakeTerm reads a program as (Language.ActSugar.view of
   its term), and the term printed back (ExpToSegment) read again as the same term */
let read_fast = txt =>
  switch (FastParse.of_text(~root=Exp, txt)) {
  | Some(seg) => MakeTerm.go(seg).term
  | None =>
    fail(
      "fast path rejected: "
      ++ txt
      ++ " — "
      ++ Option.value(FastParse.bail_note^, ~default="no note"),
    )
  };
let act_view = (name, txt, expected) =>
  test_case(
    "action syntax: " ++ name,
    `Quick,
    () => {
      let kind =
        switch (Language.ActSugar.view(read_fast(txt))) {
        | Some(Language.ActSugar.LetBind(_)) => "LetBind"
        | Some(Language.ActSugar.SeqBind(_)) => "SeqBind"
        | Some(Language.ActSugar.Index(_)) => "Index"
        | Some(Language.ActSugar.AssignIndex(_)) => "AssignIndex"
        | Some(Language.ActSugar.Assign(_)) => "Assign"
        | None => "none"
        };
      check(string, name, expected, kind);
    },
  );
let act_reprint = (name, txt) =>
  test_case(
    "action syntax printed back: " ++ name,
    `Quick,
    () => {
      let term = read_fast(txt);
      let printed =
        print_seg(
          ExpToSegment.exp_to_segment(
            ~settings=ExpToSegment.Settings.editable(~inline=true),
            term,
          ),
        );
      check(
        bool,
        "read back as the same term: " ++ printed,
        true,
        Language.Equality.(
          equality({
            ...syntactic_settings,
            ignore_parens: false,
          }).
            exp
        )(
          term,
          read_fast(printed),
        ),
      );
    },
  );

let tests = (
  "FastParse",
  [
    verbatim(
      "action syntax: let <- in, a[i], :=, ;",
      "let x <- a[0] in a[1] := x +. 1.; pure(())",
    ),
    verbatim("action syntax: an index in an index", "a[b[i] + 1] := f(c[j])"),
    verbatim(
      "action syntax: a pattern at <-",
      "let (p, q) <- pure((1, 2)) in\n  pure(p + q)",
    ),
    act_view("let <- in is bind", "let x <- m in e", "LetBind"),
    act_view("a[i] is get(cell(a, i))", "a[i]", "Index"),
    act_view(
      "a[i] := v is set(cell(a, i), v)",
      "a[i] := v + 1",
      "AssignIndex",
    ),
    act_view("c := v is set(c, v)", "c := v", "Assign"),
    act_view("a := before ; is a bind", "a[i] := v; e", "SeqBind"),
    act_view("a set call before ; is a bind", "set(c, 1); e", "SeqBind"),
    act_view(
      "a call of the program's own before ; is Seq",
      "f(1); e",
      "none",
    ),
    act_view(
      "bind written out is not the syntax",
      "bind(m, fun x -> e)",
      "none",
    ),
    act_view("a list then an index", "[1, 2][0]", "Index"),
    act_reprint(
      "let <- in, a[i], :=, ;",
      "let x <- a[0] in a[1] := x +. 1.; pure(())",
    ),
    act_reprint("an index in an index", "a[b[i] + 1] := f(c[j])"),
    act_reprint(
      "a pattern at <-",
      "let (p, q) <- pure((1, 2)) in pure(p + q)",
    ),
    act_reprint("an assignment's parts", "(x || y)[i] := u || v"),
    /* the action syntax with the types Cell(T) and Act(T) */
    verbatim(
      "action syntax, typed",
      "let f : (Cell(Float), Float) -> Act(()) = fun (c, v) -> c := v in\nlet a = floats32(1) in\nrun_act(let _ <- f(cell(a, 0), 1.5) in a[0])",
    ),
    verbatim(
      "a module member typed Act(()), with the action syntax",
      "let m = {\n  let w : Floats32 -> Act(()) = fun a ->\n    (let x <- a[0] in a[1] := x +. 1.; pure(()))\n} in m",
    ),
    semantic(
      "parameterized builtin types",
      "let f : Cell(Float) -> Act(()) = fun c -> set(c, 1.) in f",
    ),
    verbatim("simple binding", "let x = 1 in x + 1"),
    verbatim(
      "multiline with comment",
      "let x = 1 in # a comment #\nlet y = 2 in\n\nx + y",
    ),
    verbatim(
      "module with members",
      "let m = {\n  let a = 1;\n\n  let b = fun x, y -> x + y\n} in m",
    ),
    verbatim(
      "livelit module",
      "let ^p = { let init = 50; let update = fun (m, a) : (Int, Int) -> a } in ^p.update((^p.init, 3))",
    ),
    verbatim("hole", "let x = ? in x"),
    test_case(
      "? lands as explicit tile, \xc2\xbf as Grout",
      `Quick,
      () => {
        let has = (pred, seg) => {
          let rec go = s =>
            List.exists(
              ~f=
                (p: Piece.t) =>
                  pred(p)
                  || (
                    switch (p) {
                    | Tile({ children, _ }) => List.exists(~f=go, children)
                    | _ => false
                    }
                  ),
              s,
            );
          go(seg);
        };
        let is_grout = (p: Piece.t) =>
          switch (p) {
          | Grout(_) => true
          | _ => false
          };
        let is_hole_tile = (p: Piece.t) =>
          switch (p) {
          | Tile(t) => Tile.is_explicit_hole(t)
          | _ => false
          };
        let explicit =
          FastParse.of_text(~root=Exp, "let x = ? in x") |> Option.value_exn;
        check(bool, "? gives a tile", true, has(is_hole_tile, explicit));
        check(bool, "? gives no Grout", false, has(is_grout, explicit));
        let implicit =
          FastParse.of_text(~root=Exp, "let x = \xc2\xbf in x")
          |> Option.value_exn;
        check(bool, "\xc2\xbf gives Grout", true, has(is_grout, implicit));
        check(
          bool,
          "\xc2\xbf gives no hole tile",
          false,
          has(is_hole_tile, implicit),
        );
      },
    ),
    verbatim("binding-chain fragment", "let helper = fun x -> x * 2 in"),
    verbatim(
      "multiline fragment",
      "let a = 1 in\nlet b = fun x, y ->\n  x + y\nin",
    ),
    verbatim("string with tricky content", {|let s = "a # b { c" in s|}),
    verbatim("paren tuple in exp position", "let x = (1, 2) in x"),
    verbatim(
      "funlet named-function form",
      "let f(x: Int, y: Int): Int = x + y in f(1, 2)",
    ),
    verbatim(
      "funlet module member",
      "let m = {\n  let g(x: Int): Int = x + 1\n} in m.g(2)",
    ),
    semantic("funlet named-function form", "let f(x, y) = x + y in f(1, 2)"),
    verbatim(
      "float literals keep their source spelling",
      "let x = 400.0 in let y = 250. in x +. y *. 2.",
    ),
    test_case("html app trigger materializes (MVU slide shape)", `Quick, () => {
      switch (
        FastParse.of_text(
          ~materialize=Triggers.invoked_projector,
          ~root=Exp,
          "let init = 0 in\nlet update(m, a) = m + a in\nlet view(m) = Text(\"x\") in\nlet subs(m) = SubNone in\n^^html_sidebar((init, noCmd(update), view, subs))",
        )
      ) {
      | Some(_) => ()
      | None =>
        fail(
          "html app bailed: "
          ++ Option.value(FastParse.bail_note^, ~default="no note"),
        )
      }
    }),
    test_case("sidebar-placed trigger materializes", `Quick, () => {
      switch (
        FastParse.of_text(
          ~materialize=Triggers.invoked_projector,
          ~root=Exp,
          "let s = ^^slider_sidebar(50) in s",
        )
      ) {
      | Some(_) => ()
      | None =>
        fail(
          "sidebar trigger bailed: "
          ++ Option.value(FastParse.bail_note^, ~default="no note"),
        )
      }
    }),
    verbatim(
      "type alias keeps aliased-type parens",
      "type Model = ([Int], [(Int, Int)]) in 1",
    ),
    semantic("simple binding", "let x = 1 in x + 1"),
    semantic(
      "type alias with paren tuple type",
      "type T = (Int, Bool) in let x : T = (1, true) in x",
    ),
    semantic("module with members", "let m = { let a = 1; let b = 2 } in m"),
    semantic(
      "a module's last member a hole",
      "let m = {\n  let a = 1;\n  ?\n} in m",
    ),
    semantic(
      "bare tuples at a member",
      "let m = {\n  let a, b = 1, 2;\n  let c = a, b\n} in m",
    ),
    semantic("a labeled bare tuple at a let", "let a = x=1, y=2 in a.y"),
    semantic(
      "a labeled bare tuple at a member",
      "let m = {\n  let a = x=1, y=2;\n  let b, c = 1, z=3\n} in m",
    ),
    semantic(
      "a member destructuring a labeled tuple",
      "let m = {\n  let (a, b=c) = (1, b=2)\n} in m",
    ),
    test_case(
      "the typing parser's pieces end at a member's `;`",
      `Quick,
      () => {
        let name = "a_name_long_enough_that_the_typing_parser_splits_its_text_after_it";
        let src =
          "let f = fun x ->\n  let "
          ++ name
          ++ " = x + 1 in\n  let b = "
          ++ name
          ++ " + 2 in\n  b;\nf(1)";
        let members =
          List.filter(
            Option.value_exn(Parser.to_segment(src, ~root=Mod)),
            ~f=(p: Piece.t) =>
            switch (p) {
            | Tile(t) => Tile.label(t) == ["let", "="]
            | _ => false
            }
          );
        check(int, "members", 1, List.length(members));
      },
    ),
    test_case(
      "at a Mod root the typing parser still splits after a member's `;`",
      `Quick,
      () => {
        let split_after = txt =>
          Parser.is_split_point(
            ~root=Mod,
            " ",
            Option.value_exn(Parser.to_zipper(~root=Mod, txt)),
          );
        check(bool, "after `;`", true, split_after("let a = 1; "));
        check(bool, "in a definition", false, split_after("let a = 1 + "));
      },
    ),
    delims_typed_in(
      "a case's scrutinee in parens, among members",
      "let m = {\n  let a = 1;\n  ¦\n} in m",
      "case (a)",
    ),
    delims_typed_in(
      "a case's scrutinee a list, among members",
      "let m = {\n  let a = 1;\n  ¦\n} in m",
      "case [a]",
    ),
    delims_typed_in(
      "a case's scrutinee a module, among members",
      "let m = {\n  let a = 1;\n  ¦\n} in m",
      "case {let b = a}",
    ),
    semantic("case with ctor pats", "case a | Down(x, y) => x | Up => 0 end"),
    rejected("unbalanced brace", "let m = { let a = 1 in m"),
    test_case("projector trigger materializes", `Quick, () => {
      switch (
        FastParse.of_text(
          ~materialize=Triggers.invoked_projector,
          ~root=Exp,
          "let x = ^^slider(50) in x",
        )
      ) {
      | None =>
        fail(
          "trigger should fast-path: "
          ++ Option.value(FastParse.bail_note^, ~default=""),
        )
      | Some(seg) =>
        let has_projector =
          List.exists(
            ~f=
              (p: Piece.t) =>
                switch (p) {
                | Tile({ children, _ }) =>
                  List.exists(
                    ~f=
                      List.exists(~f=q =>
                        switch ((q: Piece.t)) {
                        | Projector(_) => true
                        | _ => false
                        }
                      ),
                    children,
                  )
                | Projector(_) => true
                | _ => false
                },
            seg,
          );
        check(bool, "projector piece present", true, has_projector);
      }
    }),
    test_case(
      "fragment load regrouts: pins reprint, save is a fixed point (#2450)",
      `Quick,
      () => {
        let text = "let f = fun x -> x + 1 in\n^^probe(f(1));\n^^probe(f(2));";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(int, "two manual pins", 2, List.length(z.refractors.manuals));
        let out = String.strip(MarkerParse.to_text(z));
        check(
          bool,
          "reprint ends with the materialized hole marker",
          true,
          String.is_suffix(out, ~suffix="\xc2\xbf"),
        );
        let z2 = PersistentZipper.from_backup_text(out, ~root=Exp);
        check(
          int,
          "pins survive reload",
          2,
          List.length(z2.refractors.manuals),
        );
        check(
          string,
          "fixed point",
          out,
          String.strip(MarkerParse.to_text(z2)),
        );
      },
    ),
    test_case(
      "refractor pins collected and reprinted",
      `Quick,
      () => {
        let text = "let a = 1 in\n^^probe(a + 1)";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(int, "one manual pin", 1, List.length(z.refractors.manuals));
        let (_, entry: ZipperBase.Refractor.entry) =
          List.hd_exn(z.refractors.manuals);
        check(
          bool,
          "pin is a Probe",
          true,
          entry.kind == Language.ProjectorKind.Probe,
        );
        check(
          string,
          "pin reprints as its trigger",
          text,
          String.strip(MarkerParse.to_text(z)),
        );
      },
    ),
    test_case(
      "nested triggers: refractor pinned on a projector",
      `Quick,
      () => {
        let text = "let a = ^^probe(^^slider(50)) in a";
        /* the fast path itself must handle the nest, not the fallback */
        let parsed: FastParse.parsed =
          switch (
            FastParse.parsed_of_text(
              ~materialize=Triggers.invoked_projector,
              ~collect_refractors=true,
              ~root=Exp,
              text,
            )
          ) {
          | Ok(p) => p
          | Error(why) => failwith("nested trigger bailed fast path: " ++ why)
          };
        check(
          int,
          "one refractor collected",
          1,
          List.length(parsed.refractors),
        );
        check(
          bool,
          "wrapped projector materialized",
          true,
          List.exists(parsed.segment, ~f=(p: Piece.t) =>
            switch (p) {
            | Tile({ children, _ }) =>
              List.exists(children, ~f=child =>
                List.exists(child, ~f=(p: Piece.t) =>
                  switch (p) {
                  | Projector({ kind: Slider, _ }) => true
                  | _ => false
                  }
                )
              )
            | _ => false
            }
          ),
        );
        /* end-to-end: the load path pins the probe and reprints verbatim */
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(int, "one manual pin", 1, List.length(z.refractors.manuals));
        check(
          string,
          "nest reprints as written",
          text,
          String.strip(MarkerParse.to_text(z)),
        );
      },
    ),
    test_case(
      "probe_table renderer option round-trips",
      `Quick,
      () => {
        let text = "let a = 1 in\n^^probe_table(a + 1)";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        let (_, entry: ZipperBase.Refractor.entry) =
          List.hd_exn(z.refractors.manuals);
        check(
          bool,
          "model selects the table renderer",
          true,
          Util.StringUtil.plain_search("table", entry.model, 0) >= 0,
        );
        check(
          string,
          "_table reprints",
          text,
          String.strip(MarkerParse.to_text(z)),
        );
      },
    ),
    test_case(
      "edge whitespace: writer's final newline stripped, blank lines kept",
      `Quick,
      () => {
        /* one final newline = the writer's artifact; the second trailing
           newline and the leading blank line + indent are content */
        let text = "\n  1 + 2\n\n";
        let z = PersistentZipper.from_backup_text(text, ~root=Exp);
        check(
          string,
          "persist round-trips edge whitespace",
          text,
          PersistentZipper.persist(z).backup_text,
        );
        /* the doc-slide unchanged-check compares this print against the
           stored text minus its final newline (ScratchMode.persist) */
        let seg = Zipper.unselect_and_zip(z);
        check(
          string,
          "print equals stored text minus final newline",
          Util.StringUtil.strip_final_newline(text),
          MarkerParse.seg_to_text(~refractors=z.refractors.manuals, seg),
        );
      },
    ),
    test_case("refractor trigger still bails", `Quick, () => {
      check(
        bool,
        "probe trigger bails",
        true,
        FastParse.of_text(
          ~materialize=Triggers.invoked_projector,
          ~root=Exp,
          "let x = ^^probe(1 + 2) in x",
        )
        == None,
      )
    }),
    test_case(
      "text slide loads with caret at the top",
      `Quick,
      () => {
        let z =
          PersistentZipper.unpersist(
            PersistentZipper.of_text("let x = 1 in\nlet y = 2 in\nx + y"),
            ~root=Exp,
          );
        let (before_caret, _) = z.relatives.siblings;
        check(bool, "nothing precedes the caret", true, before_caret == []);
      },
    ),
    test_case("mod root wraps and unwraps", `Quick, () => {
      check(
        bool,
        "member chunk fast-paths at Mod root",
        true,
        FastParse.of_text(~root=Mod, "let x = 1") != None,
      )
    }),
    test_case("graph module chunk: verbatim + fast", `Quick, () => {
      switch (graph_module) {
      | None => () /* corpus unreachable (sandboxed) */
      | Some(src) =>
        /* the module chunk (the realistic agent insert), without the
           ^^livelit uses that trail it */
        let start =
          Str.search_forward(Str.regexp_string("let ^graph"), src, 0);
        let stop =
          Str.search_forward(Str.regexp_string("} in"), src, start) + 4;
        let src = String.sub(src, ~pos=start, ~len=stop - start) ++ " ?";
        let t0 = Stdlib.Sys.time();
        switch (FastParse.of_text(~root=Exp, src)) {
        | None => fail("fast path rejected the graph program")
        | Some(seg) =>
          let ms = (Stdlib.Sys.time() -. t0) *. 1000.;
          printf("FASTPARSE-PERF: graph program in %.1fms\n", ms);
          check(
            testable(Fmt.string, String.equal),
            "graph module chunk verbatim",
            src,
            print_seg(seg),
          );
          check(bool, "under 250ms", true, ms < 250.);
        };
      }
    }),
  ],
);

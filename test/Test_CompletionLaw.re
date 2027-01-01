/* Compare acceptance with what the view offers, before dispatch. A
   single Tab inserts at the focus even if the range runs backwards.
   Accept-all and a missing opener use the completion plan. */
open Haz3lcore;
open Test_EditSequence;
open Test_TextField;
open Poly;

let segment = z => Zipper.clear_buffer(z) |> Zipper.unselect_and_zip;

let unindent = Util.StringUtil.(replace(regexp("\n *"), _, "\n"));

/* A comment's continuation rows move with its opening #. Ignore only
   their indentation. Strings and quoted labels keep every space.
   Empty brackets can become one token when the second bracket arrives. */
let source_words = seg =>
  Test_CompletionScoreboard.tokens_with_ids(
    ~include_comments_and_projectors=true,
    seg,
  )
  |> List.concat_map(~f=((id, t) as source) =>
       if (Token.is_comment(t)) {
         [(id, unindent(t))];
       } else if (Token.is_empty_tuple(t)
                  || Token.is_empty_list(t)
                  || Token.is_empty_module(t)) {
         List.map(Token.to_list(t), ~f=c => (id, c));
       } else {
         [source];
       }
     );

let words = seg => List.map(source_words(seg), ~f=snd);

/* A word that extends a typed prefix must lead the offer at that token. */
let leads_offer = (id, ins: CanonicalCompletion.insertion, matches) =>
  Util.Id.equal(ins.adjacent_id, id)
  && ins.side == Right
  && Option.exists(List.hd(ins.delimiters), ~f=matches);

/* Several delimiters can share an insertion point. Each typed prefix
   names its own source token, even if another word has the same text. */
let keeps = (plan: CanonicalCompletion.completion_result, before, after) => {
  let names = (id, (tile, shard)) =>
    List.exists(plan.shard_records, ~f=(r: CanonicalCompletion.shard_record) =>
      Util.Id.equal(r.tile_id, tile)
      && List.exists(r.prefixes, ~f=(p: Language.IdTagged.IdTag.shard_prefix) =>
           p.shard == shard && Util.Id.equal(p.token_id, id)
         )
    );
  let extends = (id, x, y) =>
    String.is_prefix(y, ~prefix=x)
    && List.exists(plan.insertions, ~f=(ins: CanonicalCompletion.insertion) =>
         leads_offer(id, ins, (d: CanonicalCompletion.delimiter_info) =>
           d.text == y
           && d.typed_len == Some(String.length(x))
           && Option.exists(d.of_shard, ~f=names(id))
           || Token.is_comment_close(d.text)
           && Util.Id.equal(ins.adjacent_id, id)
           && ins.side == Right
           && y == x
           ++ d.text
         )
       );
  let rec go = (before, after) =>
    switch (before, after) {
    | ([], _) => true
    | ([_, ..._], []) => false
    | ([(id, x), ...xs], [y, ...ys]) =>
      go(x == y || extends(id, x, y) ? xs : before, ys)
    };
  go(before, after);
};

/* Completing a form can reindent its body, even on an earlier line.
   Compare the two sides at the same source offset after removing
   indentation. Keep the separate token check for spaces in literals. */
let insert_at = (key, before: Field.t, offered, after) => {
  let i = String.length(unindent(String.prefix(before.text, before.focus)));
  let old = unindent(before.text);
  let actual = unindent(after);
  let n = String.length(actual) - String.length(old);
  let unpad = String.strip(~drop=Char.equal(' '));
  if (n < 0
      || !String.is_prefix(actual, ~prefix=String.prefix(old, i))
      || !String.is_suffix(actual, ~suffix=String.drop_prefix(old, i))
      || unpad(String.sub(actual, ~pos=i, ~len=n))
      != unpad(unindent(offered))) {
    wrong(
      "offer",
      key,
      Printf.sprintf(
        "%s, insert %S\n     got %S",
        display(before),
        offered,
        after,
      ),
    );
  };
};

let invocations = seg =>
  List.count(Test_CompletionScoreboard.tokens(seg), ~f=t =>
    Token.is_projector_invoke(t) || Triggers.is_refractor_trigger(t)
  );

let describe_call = z =>
  Printf.sprintf(
    "%s (%d written calls, %d manual probes)",
    display(read(z)),
    invocations(segment(z)),
    List.length(z.refractors.manuals),
  );

/* Finishing an invocation can replace the call with a projector or pin
   a probe to its argument. Ask what typing the offer at the focus does.
   Count only written invocations, never the source of an open projector. */
let typed_call = (~put_down, model, seg, offered) => {
  let pending = String.contains(offered, ')') ? invocations(seg) : 0;
  if (pending == 0) {
    None;
  } else {
    let press = step(ref(""));
    let from =
      Selection.is_empty(zipper(model).selection)
        ? model : press(model, Edit(Unselect));
    /* Without a chip, putting down a missing delimiter leaves the
       caret before any separator required by the next token. */
    let rec separates = rs =>
      switch (Relatives.pop(Right, rs)) {
      | Some((p, rest)) when Piece.is_gap(p) => separates(rest)
      | Some((Tile(t), _)) =>
        SpaceNormalize.needs_space(
          ~sort_next=t.sort,
          offered,
          Tile.token(t, Tile.l_shard(t)),
        )
      | _ => false
      };
    let keys = type_keys(offered);
    let keys =
      put_down && separates(zipper(from).relatives)
        ? keys @ [Edit(Insert(" ")), left] : keys;
    let typed = List.fold(keys, ~init=from, ~f=press) |> zipper;
    invocations(segment(typed)) < pending ? Some(typed) : None;
  };
};

/* Compare the actual syntax, including holes inside projectors. The two
   edits allocate fresh ids, so identify probe targets by position. */
let call_result = z => {
  let seg = segment(z);
  let ids = Segment.IDs.all(seg);
  let pins =
    List.map(z.refractors.manuals, ~f=((id, entry)) =>
      (
        List.findi(ids, ~f=(_, target) => Util.Id.equal(id, target))
        |> Option.map(~f=fst),
        entry,
      )
    );
  (Test_TypingOrder.canonical_ids(seg), pins, read(z));
};

let check_accept = (model, key, after) => {
  let z = zipper(model);
  let seg = segment(z);
  let plan = CanonicalCompletion.for_editor(seg);
  let actual = segment(after);
  let observed = words(actual);
  let fail = (what, expected) =>
    wrong(
      "tokens",
      what,
      Printf.sprintf(
        "%S, expected [%s]\n     got %S [%s]",
        code(seg),
        String.concat(~sep=";", expected),
        code(actual),
        String.concat(~sep=";", observed),
      ),
    );
  let preserve = name => {
    let original = source_words(seg);
    if (!keeps(plan, original, observed)) {
      fail(name, List.map(original, ~f=snd));
    };
  };
  switch (key) {
  | Edit(ApplyCompletion(All)) =>
    preserve(show_key(key));
    let expected = words(plan.completed_seg);
    if (expected != observed) {
      fail("accept-all plan", expected);
    };
  | Tab =>
    let before = read(z);
    let insert = (~put_down=false, name, offered) =>
      switch (typed_call(~put_down, model, seg, offered)) {
      | Some(typed) =>
        if (call_result(typed) != call_result(after)) {
          wrong(
            "offer",
            name,
            Printf.sprintf(
              "%s, typing %S gives %s\n     got %s",
              display(before),
              offered,
              describe_call(typed),
              describe_call(after),
            ),
          );
        }
      | None =>
        if (z.selection.mode == Normal) {
          preserve(name);
        };
        insert_at(name, before, offered, code(actual));
      };
    switch (z.selection.mode) {
    | Buffer(Unparsed) =>
      Option.iter(TyDi.get_unparsed_buffer(z), ~f=insert("suggestion"))
    | Buffer(Parsed) => insert("suggestion", code(z.selection.content))
    | Normal =>
      switch (
        CompletionQuery.tab_action(~seg, z),
        CompletionQuery.chip_at_caret(~seg, z),
      ) {
      | (
          Some(ApplyCompletion(One(id))),
          Some({
            delimiters: [{ of_shard: Some((shown, _)), _ }, ..._],
            _,
          }),
        )
          when Util.Id.equal(id, shown) =>
        preserve("single-tile plan");
        /* The opener or wrapper may bring other shards of its form with it. */
        switch (CanonicalCompletion.materialize_one(~sort=Exp, seg, id)) {
        | None => wrong("offer", "no single-tile plan", code(seg))
        | Some(one) =>
          if (words(one.completed_seg) != observed) {
            fail("single-tile plan", words(one.completed_seg));
          }
        };
      | (Some(ApplyCompletion(Next)), Some({ delimiters: [d, ..._], _ })) =>
        /* Type the preview's trailing space too. A leading hole is a
           placeholder, never a character to type into the call. */
        let offered =
          switch (d.typed_len) {
          | Some(n) => String.drop_prefix(d.text, n)
          | None =>
            let (before, after) = CompletionQuery.padding(z, d);
            /* The preview can put a generated delimiter on a fresh row.
               The hole glyph still represents no typed character. */
            String.substr_replace_all(
              before,
              ~pattern=Token.implicit_hole_marker,
              ~with_="",
            )
            ++ d.text
            ++ after;
          };
        insert("chip", offered);
      /* A chip promises either local typing or its own tile. Any other
         action, or dispatch without that chip, violates the promise. */
      | (Some(action), _) =>
        wrong("offer", Action.show(action), code(seg))
      | (None, _) =>
        if (Zipper.can_put_down(z)) {
          let t = Option.value_exn(Zipper.missing_shards_hd(z));
          let prefix =
            Option.is_some(Zipper.in_comment(Move.unselect_at_focus(z)))
              ? "\n" : "";
          insert(
            ~put_down=true,
            "put down",
            prefix ++ Tile.token(t, Tile.l_shard(t)),
          );
        } else {
          /* Moving to the next problem is not an edit. */
          insert("move", "");
        }
      }
    };
  | _ => ()
  };
};

let start = ((), before, key, _clipboard, after) =>
  switch (key) {
  | Tab
  | Edit(ApplyCompletion(All)) => check_accept(before, key, zipper(after))
  | _ => ()
  };

let scenarios = {
  open QCheck.Gen;
  let* word = oneof_list(["abc", "x", "1", "true", "a + 2"]);
  let* s =
    oneof_list([
      "if " ++ word,
      "let x = " ++ word,
      "if " ++ word ++ " then 1",
      "case " ++ word,
      "fun x",
      "if a th",
      "let x = 1 i",
      "let x = ((" ++ word ++ ")i",
      "if ((" ++ word ++ ")th",
      "case x | 1 =",
      "if a + b",
      "(" ++ word,
      "[" ++ word,
      "{",
      "x :? #( a )#)",
      "1 # " ++ word,
      "(" ++ word ++ " #",
      "# a #123 + # " ++ word ++ "\n1",
      "^^fold(1 + 2",
    ]);
  let* keys = oneof_list([type_keys(s), [Edit(Paste(s))]]);
  let* open_ = oneof_list(["(", "[", "{"]);
  let* selection =
    oneof_list([
      [],
      [select],
      [select, Edit(Insert(open_))],
      [shift(Local(Left, ByToken))],
      [Edit(Move(Start)), shift(Local(Right, ByToken))],
      [select, Edit(Insert(open_)), Undo, Redo],
    ]);
  let+ first = bool;
  let all = Edit(ApplyCompletion(All));
  keys
  @ selection
  @ (first ? [Tab, Undo, all, Undo, Redo] : [all, Undo, Tab, Undo, Redo]);
};

let call_before = (~paste, prefix, call, suffix) => {
  let left = prefix ++ call;
  let text = left ++ suffix;
  let enter = paste ? [Edit(Paste(text))] : type_keys(text);
  enter @ [click(at(String.length(left)))];
};

let calls = {
  open QCheck.Gen;
  let* name = oneof_list(["^^fold(", "^^probe(", "^^probe_table("]);
  let* arg = oneof_list(["1", "x", "1 + 2", "(1)"]);
  let* (prefix, suffix) =
    oneof_list([
      ("if ", " then 2 else 3"),
      ("case ", "| _ => 3 end"),
      ("case x | ", "=> 1 end"),
      ("", "+ 2"),
      ("[", "]"),
    ]);
  let* space = oneof_list(["", " "]);
  let+ paste = bool;
  call_before(~paste, prefix, name ++ arg, space ++ suffix)
  @ [Tab, Undo, Redo];
};

let cases =
  QCheck.Gen.oneof_weighted([(4, scenarios), (2, histories), (1, calls)]);

let close_call = (keys, check) =>
  run(
    ~attempt=_ => (),
    ~observe=
      (before, key, clipboard, after) => {
        start((), before, key, clipboard, after);
        if (key == Tab) {
          check(zipper(before), zipper(after));
        };
      },
    keys @ [Tab],
  );

let exposed_bracket =
  Alcotest.test_case(
    "Tab keeps the missing opener out of the note before the selected newline",
    `Quick,
    () =>
    close_call(
      [
        Edit(Paste("1#\n")),
        shift(Local(Left, ByChar)),
        Edit(Insert("[")),
        left,
      ],
      (_, z) =>
      Alcotest.(check(list(string)))(
        "the new opener is code",
        ["1", "#[", "[", "]"],
        words(segment(z)),
      )
    )
  );

let projector =
  Alcotest.test_case(
    "A fold opened by Tab has the same code and holes as a typed close",
    `Quick,
    () => {
      let close = (~folded=true, keys) =>
        close_call(keys, (_, z) =>
          Alcotest.(check(bool))(
            "folded",
            folded,
            Option.is_some(Test_TypingOrder.fold_of(z)),
          )
        );
      close(type_keys("^^fold(1 + 2"));
      close(type_keys("^^fold(+"));
      close([Edit(Paste("^^fold(1 +"))]);
      close(type_keys("^^fold(¿+"));
      close(call_before(~paste=true, "case ", "^^fold(1", "| _ => 3 end"));
      /* An existing space stays on its own side of the close. As when
         typing, a fold declines an argument with trailing whitespace. */
      close(call_before(~paste=false, "if ", "^^fold(1", " then 2 else 3"));
      close(
        ~folded=false,
        call_before(~paste=true, "if ", "^^fold(1 ", "then 2 else 3"),
      );
    },
  );

let witness_after_closer =
  Alcotest.test_case(
    "A witness flush against a closer leads its own token's offer",
    `Quick,
    () => {
      let check_witness = (~code, ~prefix, ~delimiter) => {
        let seg = segment(Test_CompletionScoreboard.build(code));
        let plan = CanonicalCompletion.for_editor(seg);
        let src = source_words(seg);
        let (wid, _) =
          List.find_exn(src, ~f=((_, tok)) => String.equal(tok, prefix));
        let offer =
          List.find(plan.insertions, ~f=(ins: CanonicalCompletion.insertion) =>
            Util.Id.equal(ins.adjacent_id, wid)
          );
        switch (offer) {
        | None => Alcotest.fail("no offer anchored at witness " ++ prefix)
        | Some(ins) =>
          Alcotest.(check(bool))("side is Right", true, ins.side == Right);
          switch (ins.delimiters) {
          | [d, ..._] =>
            Alcotest.(check(string))("leading delimiter", delimiter, d.text);
            Alcotest.(check(option(int)))(
              "typed prefix length",
              Some(String.length(prefix)),
              d.typed_len,
            );
          | [] => Alcotest.fail("empty delimiters for witness " ++ prefix)
          };
        };
        Alcotest.(check(bool))(
          "keeps completed words for " ++ code,
          true,
          keeps(plan, src, words(plan.completed_seg)),
        );
      };
      check_witness(~code="let x = ((1)i", ~prefix="i", ~delimiter="in");
      check_witness(~code="if ((true)th", ~prefix="th", ~delimiter="then");
    },
  );

let repeated_prefix =
  Alcotest.test_case(
    "Only the i named by the offer may become in",
    `Quick,
    () => {
      let seg = segment(Test_CompletionScoreboard.build("let i = 1 i 2"));
      let plan = CanonicalCompletion.for_editor(seg);
      let check = (binder, delimiter, expected) =>
        Alcotest.(check(bool))(
          "let " ++ binder ++ " = 1 " ++ delimiter ++ " 2",
          expected,
          keeps(
            plan,
            source_words(seg),
            ["let", binder, "=", "1", delimiter, "2"],
          ),
        );
      check("i", "in", true);
      check("in", "i", false);
      check("in", "in", false);
    },
  );

let probe =
  Alcotest.test_case(
    "Tab finishes a probe on the same operand as typing",
    `Quick,
    () => {
      let close = keys =>
        close_call(keys, (before, after) =>
          Alcotest.(check(int))(
            "one more manual probe",
            List.length(before.refractors.manuals) + 1,
            List.length(after.refractors.manuals),
          )
        );
      close(type_keys("^^probe(1 + 2"));
      close(call_before(~paste=false, "case x | ", "^^probe(1", "=> 1 end"));
      close(call_before(~paste=true, "", "^^probe(1", "=> 2"));
      close(call_before(~paste=true, "if ", "^^probe(1 ", "then 2 else 3"));
      close([Edit(Paste("^^probe_table(dx"))]);
      /* An invocation without its end, pasted where a part of a probed word
         was cut out. The probe of that word is still on the list. */
      let select = (a, b) => Edit(Select(PointToPoint((at(a), at(b)))));
      close([
        Edit(Paste("^^fold")),
        Edit(Insert("x")),
        select(5, 4),
        Edit(Paste("=>")),
        Edit(Probe(ToggleManual)),
        select(7, 3),
        Edit(Cut),
        Edit(Move(Vertical(Down, ByChar))),
        Edit(Paste("o=>^^probe(dx")),
      ]);
    },
  );

let comment_indent =
  Alcotest.test_case(
    "Tab indents a multiline comment with its opening hash",
    `Quick,
    () => {
      let delete = Edit(Destruct(Local(Right, ByChar)));
      run(
        ~attempt=_ => (),
        ~observe=start(),
        [
          Edit(Paste("[\n\"#\ncase")),
          click(Util.Point.mk(~row=2, ~col=3)),
          delete,
          delete,
          shift(Local(Left, ByToken)),
          Tab,
        ],
      );
      let tokens = text =>
        words(segment(Test_CompletionScoreboard.build(text)));
      Alcotest.(check(list(string)))(
        "keep the first row, internal and trailing spaces, and string indentation",
        ["#( a\nb  c \nd)#", "\"x\n  y\""],
        tokens("#( a\n  b  c \n d)# \"x\n  y\""),
      );
    },
  );

let open_comment =
  Alcotest.test_case(
    "Only the end of the unfinished block offers )#, accepted once",
    `Quick,
    () => {
      let check = (left, right) => {
        let text = left ++ right;
        let expected = left ++ ")#" ++ right;
        let keys = [Edit(Paste(text)), click(at(String.length(left)))];
        close_call(
          keys,
          (before, after) => {
            let plan = CanonicalCompletion.for_editor(segment(before));
            let one =
              Option.value_exn(CompletionQuery.chip_at_caret(before));
            Alcotest.(check(string))(
              "Tab",
              expected,
              code(segment(after)),
            );
            Alcotest.(check(string))(
              "One",
              expected,
              code(
                Option.value_exn(
                  CanonicalCompletion.materialize_one(
                    ~sort=Exp,
                    segment(before),
                    one.adjacent_id,
                  ),
                ).
                  completed_seg,
              ),
            );
            Alcotest.(check(string))(
              "All",
              expected,
              code(plan.completed_seg),
            );
            Alcotest.(check(bool))(
              "discharged",
              true,
              List.is_empty(
                CanonicalCompletion.for_editor(segment(after)).insertions,
              ),
            );
          },
        );
      };
      check("#(", "");
      check("1 #( unfinished ", "");
      check("#( a #123 + # b", "\n1");
      check("(1 #( note", "\n)");
      let z = Test_Editing.parse_zipper("1 # here\n¦+ 2");
      Alcotest.(check(bool))(
        "no # on next line",
        true,
        List.is_empty(CompletionQuery.chips_at_caret(z)),
      );
    },
  );

let exposed_spaces =
  Alcotest.test_case(
    "Spaces exposed by splitting a quoted token stay spaces through completion",
    `Quick,
    () => {
      let select = (a, b) => Edit(Select(PointToPoint((at(a), at(b)))));
      let play = (q, accept) =>
        run(
          ~attempt=_ => (),
          ~observe=
            (before, key, clipboard, after) => {
              start((), before, key, clipboard, after);
              switch (key) {
              | Edit(Insert(_)) =>
                Alcotest.(check(bool))(
                  "no space becomes a code token",
                  false,
                  List.mem(
                    words(segment(zipper(after))),
                    " ",
                    ~equal=String.equal,
                  ),
                )
              | _ => ()
              };
            },
          [
            Edit(Paste(q ++ "x + y>=]")),
            select(8, 6),
            Edit(Insert(q)),
            select(5, 2),
            Edit(Destruct(Line(Left))),
            select(3, 2),
            accept,
          ],
        );
      List.iter(
        quotes,
        ~f=q => {
          play(q, Tab);
          play(q, Edit(ApplyCompletion(All)));
        },
      );
    },
  );

/* Materialization can restore the caret just after the call, even
   when no closing bracket was typed there. The plan keeps the call. */
let materialized_calls =
  Alcotest.test_case(
    "Accept-all keeps written calls wherever it restores the caret",
    `Quick,
    () => {
      let all = Edit(ApplyCompletion(All));
      let written = z =>
        Alcotest.(check(int))(
          "still a written call",
          1,
          invocations(segment(z)),
        );
      let play = keys =>
        run(
          ~attempt=_ => (),
          ~observe=
            (before, key, clipboard, after) => {
              start((), before, key, clipboard, after);
              if (key == all) {
                written(zipper(after));
              };
            },
          keys,
        );
      List.iter(
        ["^^probe(", "^^statics(", "^^fold(", "^^slider("],
        ~f=prefix => {
          let paste = Edit(Paste(prefix ++ "1"));
          let inside = [paste, click(at(Token.length(prefix)))];
          play(inside @ [all]);
          /* Repairs on both sides of an intact comment do not expose
             a new invocation. The written call is part of the plan. */
          play([Edit(Paste("3#()#+[" ++ prefix ++ " , ])")), all]);
          play([Edit(Paste("]#()#+[" ++ prefix ++ " , ])")), all]);
          play([paste, all, Edit(Move(Line(Right))), all]);
          let z = Test_Editing.mk_zipper(prefix ++ "¦1");
          let t = List.hd_exn(Segment.incomplete_tiles_deep(segment(z)));
          let one = Test_Editing.perform(z, [ApplyCompletion(One(t.id))]);
          written(one);
          Alcotest.(check(string))(
            "one",
            prefix ++ "1)",
            code(segment(one)),
          );
        },
      );
      /* The clipboard closes the probe inside the open string. */
      play([
        Edit(Paste("\"a.b12>=")),
        Edit(Select(PointToPoint((at(6), at(8))))),
        Edit(Insert("\"")),
        click(at(15)),
        Edit(Probe(ToggleManual)),
        shift(Local(Left, ByToken)),
        Edit(Cut),
        PasteClipboard,
        all,
      ]);
    },
  );

/* A completion can insert on both sides of a comment. That leaves
   the existing comment and the quotes beside it as separate tokens. */
let beside_comments = {
  open QCheck.Gen;
  let* opener = oneof_list(["(", "[", "{"]);
  let* text = oneof_list(["#", "# hi", "1 #"]);
  let* quote = oneof_list(["\"", "`"]);
  let* tail = oneof_list([[], [Edit(Paste(" #"))]]);
  let range = (hi, lo) => [
    click(at(hi)),
    shift(Point(at(lo), Some(ByChar))),
  ];
  let all = Edit(ApplyCompletion(All));
  let bracket = Edit(Insert(opener));
  let wrap = Edit(Insert(quote));
  oneof_list([
    [Edit(Paste("(#")), Tab],
    [
      Edit(Paste(text ++ "\n")),
      shift(Local(Left, ByChar)),
      bracket,
      left,
      Tab,
    ],
    [Edit(Paste(quote ++ "?)" ++ quote))]
    @ range(2, 0)
    @ [Edit(Insert("#")), Edit(Move(End)), bracket, ...tail]
    @ [all],
    type_keys("#  ")
    @ range(4, 0)
    @ [wrap]
    @ range(5, 4)
    @ [
      wrap,
      Edit(ToggleLineComment),
      bracket,
      all,
      Redo,
      Edit(Insert(")")),
      all,
    ],
  ]);
};

let tests = (
  "Completion Law",
  [
    projector,
    witness_after_closer,
    repeated_prefix,
    probe,
    comment_indent,
    open_comment,
    exposed_spaces,
    materialized_calls,
    exposed_bracket,
    ...law(
         ~cases,
         ~start,
         ~kinds=["offer", "tokens"],
         "Tab and accept-all keep code and insert the offer where shown",
       ),
  ]
  @ law(
      ~cases=beside_comments,
      ~count=30,
      ~quick=6,
      ~start,
      ~kinds=["offer", "tokens"],
      "Accepting an offer preserves the comments on both sides",
    ),
);

/* Compare acceptance with what the view offers, before dispatch. A
   single Tab inserts at the focus even if the range runs backwards.
   Accept-all commits the plan. Tab types one delimiter. */
open Haz3lcore;
open Test_EditSequence;
open Test_TextField;
open Poly;

let segment = z => Zipper.clear_buffer(z) |> Zipper.unselect_and_zip;

let unindent = EditingPrelude.unindent;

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
         List.exists(
           ins.delimiters, ~f=(d: CanonicalCompletion.delimiter_info) =>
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

/* Only a chip may add a separator on either side of its landing
   point. Outside an operand gap it must separate a word from the
   next letter, as after the closing 'end' of a filled case. */
let with_operand_padding = (~chip, after, matches) => {
  let f = read(after);
  if (matches(f.text)) {
    true;
  } else if (!chip) {
    false;
  } else {
    let hole =
      switch (Zipper.generalized_neighbor(Right, after)) {
      | Some(Grout({ shape: Convex, _ })) => true
      | Some(
          Grout({ shape: Concave, _ }) | Tile(_) | Secondary(_) | Projector(_),
        )
      | None => false
      };
    let l = String.prefix(f.text, f.focus);
    let r = String.drop_prefix(f.text, f.focus);
    let joins_letter = s =>
      !String.is_empty(s)
      && Token.is_potential_operand(fst(Token.split_nth(s, 1)));
    let left =
      String.is_suffix(l, ~suffix=" ")
      && (
        hole
        || {
          let before = String.drop_suffix(l, 1);
          !String.is_empty(before)
          && Token.is_potential_operand(
               snd(Token.split_nth(before, Token.length(before) - 1)),
             );
        }
      );
    let right =
      String.is_prefix(r, ~prefix=" ")
      && (hole || joins_letter(String.drop_prefix(r, 1)));
    left
    && matches(String.drop_suffix(l, 1) ++ r)
    || right
    && matches(l ++ String.drop_prefix(r, 1))
    || left
    && right
    && matches(String.drop_suffix(l, 1) ++ String.drop_prefix(r, 1));
  };
};

/* Completing a form can reindent its body, even on an earlier line.
   Compare the two sides at the same source offset after removing
   indentation. Keep the separate token check for spaces in literals. */
let insert_at = (key, before: Field.t, offered, after) => {
  let i = String.length(unindent(String.prefix(before.text, before.focus)));
  let old = unindent(before.text);
  let unpad = String.strip(~drop=Char.equal(' '));
  let matches = text => {
    let actual = unindent(text);
    let n = String.length(actual) - String.length(old);
    n >= 0
    && String.is_prefix(actual, ~prefix=String.prefix(old, i))
    && String.is_suffix(actual, ~suffix=String.drop_prefix(old, i))
    && unpad(String.sub(actual, ~pos=i, ~len=n))
    == unpad(unindent(offered));
  };
  if (!with_operand_padding(~chip=key == "chip", after, matches)) {
    wrong(
      "offer",
      key,
      Printf.sprintf(
        "%s, insert %S\n     got %s",
        display(before),
        offered,
        display(read(after)),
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

/* Strip secondary pieces (whitespace and comments) and owed spaces so
   syntax trees compare modulo layout. Comments and exact insertion
   positions are checked separately by `keeps` and `insert_at`. */
let rec without_secondary = seg =>
  Segment.map_deep(
    List.filter_map(
      ~f=
        fun
        | Piece.Secondary(_) => None
        | Piece.Projector(p) => {
            let syntax =
              List.hd(without_secondary([p.syntax]))
              |> Option.value(~default=p.syntax);
            Some(
              Piece.Projector({
                ...p,
                syntax,
              }),
            );
          }
        | (Piece.Tile(_) | Piece.Grout(_)) as piece => Some(piece),
    ),
    seg,
  )
  |> Segment.without_owed_spaces;

let probe_pins = (seg, manuals) => {
  let ids = Segment.IDs.all(seg);
  List.map(manuals, ~f=((id, entry)) =>
    (
      List.findi(ids, ~f=(_, target) => Util.Id.equal(id, target))
      |> Option.map(~f=fst),
      entry,
    )
  );
};

let call_result = z => {
  let seg = segment(z);
  (
    Test_TypingOrder.canonical_ids(seg),
    probe_pins(seg, z.refractors.manuals),
    read(z),
  );
};

let program_without_spaces = z => {
  let seg = without_secondary(segment(z));
  (
    Test_TypingOrder.canonical_ids(seg),
    probe_pins(seg, z.refractors.manuals),
  );
};

/* The shown closer gains its opener. If fusion consumes the tile,
   there must be a new empty pair of the matching kind. */
let paired_with = (~before, ~offered, seg, tid) =>
  switch (Segment.find_ctx(seg, tid)) {
  | Some((_, _, Piece.Tile(t))) => List.mem(t.shards, 0, ~equal=Int.equal)
  | Some((_, _, Piece.Grout(_) | Secondary(_) | Projector(_))) => false
  | None =>
    Option.exists(
      Token.label_of_opening_bracket(offered),
      ~f=label => {
        let pair = String.concat(label);
        let count = seg =>
          List.count(
            Test_CompletionScoreboard.tokens(seg),
            ~f=String.equal(pair),
          );
        count(seg) > count(before);
      },
    )
  };

let type_at_focus =
    (~put_down=false, ~before_space="", ~after_space="", model, offered) => {
  let press = step(ref(""));
  let from =
    Selection.is_empty(zipper(model).selection)
      ? model : press(model, Edit(Unselect));
  let rec separates = (d, rs) =>
    switch (Relatives.pop(d, rs)) {
    | Some((p, rest)) when Piece.is_gap(p) => separates(d, rest)
    | Some((Tile(t), _)) =>
      let tok = Tile.token(t, Tile.l_shard(t));
      let (l, r) =
        d == Util.Direction.Left ? (tok, offered) : (offered, tok);
      let (sort_prev, sort_next) =
        d == Util.Direction.Left ? (t.sort, Sort.Exp) : (Sort.Exp, t.sort);
      !Token.is_opening_bracket(l)
      && SpaceNormalize.needs_space(~sort_prev, ~sort_next, l, r);
    | Some((Grout(_) | Secondary(_) | Projector(_), _))
    | None => false
    };
  let (before, after) =
    if (put_down) {
      let rs = zipper(from).relatives;
      (
        separates(Util.Direction.Left, rs) ? " " : "",
        separates(Util.Direction.Right, rs) ? " " : "",
      );
    } else {
      (before_space, after_space);
    };
  let rec adjacent_right = rs =>
    switch (Relatives.pop(Util.Direction.Right, rs)) {
    | Some((p, rest)) when Piece.is_gap(p) => adjacent_right(rest)
    | Some((Piece.Tile(_), _)) => true
    | Some((Piece.Grout(_) | Secondary(_) | Projector(_), _))
    | None => false
    };
  let keys =
    if (after == " " && adjacent_right(zipper(from).relatives)) {
      let sep = [Edit(Insert(" ")), left];
      sep
      @ type_keys(before ++ offered)
      @ (put_down ? [] : [Edit(Move(Local(Right, ByChar)))]);
    } else {
      let keys = type_keys(before ++ offered ++ after);
      put_down && after != "" ? keys @ [left] : keys;
    };
  List.fold(keys, ~init=from, ~f=press) |> zipper;
};

/* An offered opening delimiter pairs with the incomplete tile shown by
   the offer (either gaining shard 0 or collapsing into an empty pair). */
let pairs_with_shown_partner = (~partner, model, seg, name, offered, after) => {
  let actual = segment(after);
  Option.iter(partner, ~f=tid =>
    if (!paired_with(~before=seg, ~offered, actual, tid)) {
      wrong(
        "partner",
        name,
        Printf.sprintf(
          "%s, Tab %S did not pair with shown partner\n     got %S",
          display(read(zipper(model))),
          offered,
          Printer.of_zipper(~holes="?", after),
        ),
      );
    }
  );
};

/* Tab agrees with typing: accepting an offer yields the same program
   (spaces aside) as typing it at the focus, except that an offered opening
   delimiter in an unfinished program stays paired with its shown partner. */
let tab_agrees_with_typing =
    (~typed, ~partner, model, seg, name, offered, after) => {
  let actual = segment(after);
  pairs_with_shown_partner(~partner, model, seg, name, offered, after);
  let different_partner =
    !Segment.deep_tile_complete(actual)
    && Option.exists(partner, ~f=tid =>
         paired_with(~before=seg, ~offered, actual, tid)
         && !paired_with(~before=seg, ~offered, segment(typed), tid)
       );
  if (!different_partner
      && program_without_spaces(typed) != program_without_spaces(after)) {
    wrong(
      "program",
      name,
      Printf.sprintf(
        "%s, typing %S gives %S\n     got %S",
        display(read(zipper(model))),
        offered,
        Printer.of_zipper(~holes="?", typed),
        Printer.of_zipper(~holes="?", after),
      ),
    );
  };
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
    let insert =
        (
          ~put_down=false,
          ~before_space="",
          ~after_space="",
          ~partner=None,
          name,
          offered,
        ) => {
      let typed =
        type_at_focus(~put_down, ~before_space, ~after_space, model, offered);
      /* Closing a call can open a projector or pin a probe. In that
         case compare the whole edit, including the resulting focus. */
      if (String.contains(offered, ')')
          && invocations(segment(typed)) < invocations(seg)) {
        if (call_result(typed) != call_result(after)) {
          wrong(
            "offer",
            name,
            Printf.sprintf(
              "%s, typing %S gives %s\n     got %s",
              display(before),
              offered ++ after_space,
              describe_call(typed),
              describe_call(after),
            ),
          );
        };
      } else {
        if (z.selection.mode == Normal) {
          preserve(name);
        };
        insert_at(
          name,
          before,
          before_space ++ offered ++ after_space,
          after,
        );
        tab_agrees_with_typing(
          ~typed,
          ~partner,
          model,
          seg,
          name,
          offered,
          after,
        );
      };
    };
    switch (z.selection.mode) {
    | Buffer(Unparsed) =>
      insert("suggestion", Option.value_exn(TyDi.get_unparsed_buffer(z)))
    | Buffer(Parsed) => insert("suggestion", code(z.selection.content))
    | Normal =>
      let (chips, fallback) = CompletionQuery.at_caret(z);
      switch (List.hd(chips)) {
      | Some({ delimiters: [d, ...rest], _ }) =>
        /* The in of a definition can be offered with the separator that
           keeps the following member outside its body. */
        let boundary =
          switch (d.text, d.of_shard, List.last(rest)) {
          | ("in", Some((_, 2)), Some({ text: ";", of_shard: None, _ })) => ";"
          | _ => ""
          };
        let partner =
          switch (d.of_shard, d.typed_len) {
          | (Some((tid, 0)), None) => Some(tid)
          | (Some((_, _)) | None, Some(_) | None) => None
          };
        switch (d.typed_len) {
        | Some(n) =>
          insert(~partner, "chip", String.drop_prefix(d.text, n) ++ boundary)
        | None =>
          let (pad_before, pad_after) = CompletionQuery.padding(z, d);
          let before_space =
            String.substr_replace_all(
              pad_before,
              ~pattern=Token.implicit_hole_marker,
              ~with_="",
            );
          insert(
            ~before_space,
            ~after_space=pad_after ++ boundary,
            ~partner,
            "chip",
            d.text,
          );
        };
      | None
      | Some({ delimiters: [], _ }) =>
        switch (fallback) {
        | Some(t) =>
          let prefix =
            Option.is_some(Zipper.in_comment(Move.unselect_at_focus(z)))
              ? "\n" : "";
          insert(
            ~put_down=true,
            "put down",
            prefix ++ Tile.token(t, Tile.l_shard(t)),
          );
        | None =>
          /* Moving to the next problem is not an edit. */
          insert("move", "")
        }
      };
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

let operand = QCheck.Gen.oneof_list(["abc", "x", "1", "true", "a + 2", "?"]);

let scenarios = {
  open QCheck.Gen;
  let* word = operand;
  let* s =
    oneof_list([
      "if " ++ word,
      "let x = " ++ word,
      "if " ++ word ++ " then 1",
      "case " ++ word,
      "fun x",
      "if a th",
      "let x = 1 i",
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
  let* open_ = oneof_list(EditorKeys.brackets);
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

/* Missing openers: stranded closers, deleted keywords, and comments
   between the caret and the completion's anchor. */
let openers = {
  open QCheck.Gen;
  let* s =
    oneof_list([
      "x : #( a )#)",
      "let f = fun () -> 5 in f )",
      "let f = fun () -> 5 in f ) + (",
      ") )",
      "))",
      "a) b)",
      "?) x\na) ?",
      "(}if",
    ]);
  let* col = int_bound(String.length(s));
  let* sel =
    oneof_list([
      [click(at(col))],
      [shift(Local(Left, ByToken))],
      [click(at(0))],
    ]);
  let* enter = oneof_list([type_keys(s), [Edit(Paste(s))]]);
  let+ deleted_let = bool;
  if (deleted_let) {
    type_keys("2 let x = 1")
    @ [
      Edit(Move(Start)),
      Edit(Move(Local(Right, ByToken))),
      Edit(Move(Local(Right, ByChar))),
      Edit(Destruct(Local(Right, ByToken))),
      Tab,
      Undo,
      Redo,
    ];
  } else {
    enter @ sel @ [Tab, Undo, Redo];
  };
};

let member_tabs = {
  open QCheck.Gen;
  let* (first, _) = oneof_list(Test_MemberCompletion.inner_definitions);
  let+ paste = bool;
  call_before(~paste, "{", first, "\nlet b=2}") @ [Tab, Undo, Redo];
};

let cases =
  QCheck.Gen.oneof_weighted([
    (4, scenarios),
    (2, histories),
    (1, calls),
    (1, openers),
    (1, member_tabs),
  ]);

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
      close([Edit(Paste("^^fold(1 + 2"))]);
      if (!QuickAndSlow.is_quick_run) {
        close(type_keys("^^fold(1 + 2"));
        close(type_keys("^^fold(+"));
        close([Edit(Paste("^^fold(1 +"))]);
        close(type_keys("^^fold(¿+"));
        close(call_before(~paste=true, "case ", "^^fold(1", "| _ => 3 end"));
        /* An existing space stays on its own side of the close. As when
           typing, a fold declines an argument with trailing whitespace. */
        close(
          call_before(~paste=false, "if ", "^^fold(1", " then 2 else 3"),
        );
        close(
          ~folded=false,
          call_before(~paste=true, "if ", "^^fold(1 ", "then 2 else 3"),
        );
      };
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
      close([Edit(Paste("^^probe(1 + 2"))]);
      if (!QuickAndSlow.is_quick_run) {
        close(type_keys("^^probe(1 + 2"));
        close(
          call_before(~paste=false, "case x | ", "^^probe(1", "=> 1 end"),
        );
        close(call_before(~paste=true, "", "^^probe(1", "=> 2"));
        close(
          call_before(~paste=true, "if ", "^^probe(1 ", "then 2 else 3"),
        );
        close([Edit(Paste("^^probe_table(dx"))]);
        /* Cutting a probed fragment puts its invocation on the clipboard. */
        let select = (a, b) =>
          Edit(Select(PointToPoint((at(a), at(b)))));
        close([
          Edit(Paste("^^fold")),
          Edit(Insert("x")),
          select(5, 4),
          Edit(Paste("=>")),
          Edit(Probe(ToggleManual)),
          select(7, 3),
          Edit(Cut),
          Edit(Move(Vertical(Down, ByChar))),
          PasteClipboard,
        ]);
      };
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

/* Issue #3701: Tab accepts a missing opener at the caret as typed,
   inserting only what is shown while keeping the shown partner. */
let opener_at_caret =
  Alcotest.test_case(
    "Tab puts a missing opener at the caret, only what is shown, keeping its partner",
    `Quick,
    () => {
      let run_and_check = (label, keys, expected_code) =>
        run(
          ~attempt=_ => (),
          ~observe=
            (before, key, clipboard, after) => {
              start((), before, key, clipboard, after);
              if (key == Tab) {
                Alcotest.(check(string))(
                  label,
                  expected_code,
                  code(segment(zipper(after))),
                );
              };
            },
          keys,
        );
      /* In `x :? #( a )#)` with `)` selected leftwards, `(` lands after
         the comment (at the focus), not before the hole. */
      run_and_check(
        "x : #( a )#) with ) selected leftwards",
        type_keys("x : #( a )#)") @ [shift(Local(Left, ByToken)), Tab],
        "x : #( a )#( )",
      );
      /* With `let` missing from `2 x = 1`, Tab inserts only `let `,
         not `in`. */
      run_and_check(
        "2 x = 1 with missing let",
        type_keys("2 let x = 1")
        @ [
          Edit(Move(Start)),
          Edit(Move(Local(Right, ByToken))),
          Edit(Move(Local(Right, ByChar))),
          Edit(Destruct(Local(Right, ByToken))),
          Tab,
        ],
        "2 let x = 1",
      );
      /* Keep the empty operand even with another unclosed pair. */
      run_and_check(
        "empty operand",
        type_keys(") + (") @ [click(at(0)), Tab],
        "( ) + (",
      );
      /* Two stranded closers on one line: Tab pairs `(` with the outer
         closer shown by the offer. */
      run(
        ~attempt=_ => (),
        ~observe=start(),
        type_keys(") )") @ [click(at(0)), Tab, Tab],
      );
    },
  );

let opener_with_holes =
  Alcotest.test_case(
    "Tab preserves holes and probes beside a missing bracket",
    `Slow,
    () => {
      /* Empty pairs with a gap on the left, braces, and a probed right hole. */
      run(
        ~attempt=_ => (),
        ~observe=start(),
        [
          Edit(Insert("{")),
          Edit(Insert("(")),
          Edit(Destruct(Local(Right, ByChar))),
          Tab,
        ],
      );
      run(
        ~attempt=_ => (),
        ~observe=start(),
        [
          Edit(Paste("{")),
          Edit(Format(Pretty)),
          Edit(Probe(ToggleManual)),
          Tab,
        ],
      );
      run(
        ~attempt=_ => (),
        ~observe=start(),
        type_keys("(}if")
        @ [Edit(Select(PointToPoint((at(1), at(2))))), Tab],
      );
      run(
        ~attempt=_ => (),
        ~observe=start(),
        type_keys("type=in") @ [click(at(1)), Edit(Paste("[")), Tab],
      );
    },
  );

/* Each input ends at the acceptance site. None means the caret
   should be at the new end, whatever padding the offer supplies. */
let caret_cases = {
  open QCheck.Gen;
  let* word = operand;
  let* left =
    oneof_list([
      "(",
      "[",
      "{",
      "if ",
      "let ",
      "fun ",
      "case ",
      "let x = ",
      "if " ++ word ++ " then ",
    ]);
  let* filled = bool;
  let input = filled ? left ++ word : left;
  let+ paste = bool;
  (
    paste ? [Edit(Paste(input))] : type_keys(input),
    filled ? None : Some(left),
  );
};

/* Tab lands in the first empty place at or after the focus of the completed form, or after
   the accepted text when every place is filled. */
let first_empty_place = ((keys, prefix)) => {
  close_call(
    keys,
    (before, after) => {
      let field = read(after);
      Alcotest.(check(bool))(
        "accepted text",
        true,
        field.text != read(before).text,
      );
      Alcotest.(check(string))(
        "first empty place: " ++ display(field),
        Option.value(prefix, ~default=field.text),
        String.prefix(field.text, field.focus),
      );
      Alcotest.(check(int))("no selection", field.focus, field.anchor);
    },
  );
  true;
};

let caret_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=80,
    "Tab lands in the first empty place at or after the focus or after the accepted text",
    QCheck.make(
      ~print=((keys, _)) => Test_EditSequence.show(keys),
      caret_cases,
    ),
    first_empty_place,
  );

/* The index is in the token stream. Empty pairs count as two brackets. */
let letter_cases = {
  open QCheck.Gen;
  let* spaces = int_range(1, 4);
  let gap = String.make(spaces, ' ');
  let* word = oneof_list(["a", "1", "true", "?"]);
  let* (input, index) =
    oneof_list([
      ("if" ++ gap ++ "then " ++ word ++ " ", 4),
      ("let" ++ gap ++ "= " ++ word ++ " ", 4),
      ("if" ++ gap, 1),
      ("if " ++ word ++ " then" ++ gap, 3),
      ("let x =" ++ gap, 3),
      ("case" ++ gap, 1),
      ("case " ++ word ++ gap, 3),
      ("if " ++ word ++ gap, 3),
      ("let x = " ++ word ++ gap, 5),
      ("fun x" ++ gap, 3),
      ("case x | 1 =", 5),
      ("(" ++ word, 3),
      ("fun" ++ gap, 1),
      ("(", 1),
      ("[", 1),
      ("{", 1),
    ]);
  let+ letter = oneof_list(["z", "q", "b"]);
  (input, index, letter);
};

/* A letter after Tab fills that operand as a separate variable,
   leaving every other token in place. */
let letter_fills_operand = ((input, index, letter)) => {
  run(
    ~attempt=_ => (),
    ~observe=
      (before, key, _, after) =>
        if (key == Tab) {
          let offered = zipper(after);
          Alcotest.(check(bool))(
            "accepted an offer",
            true,
            Option.is_some(CompletionQuery.tab_action(zipper(before))),
          );
          let (l, r) = List.split_n(words(segment(offered)), index);
          let expected = l @ [letter, ...r];
          let filled = zipper(step(ref(""), after, Edit(Insert(letter))));
          Alcotest.(check(list(string)))(
            "tokens after Tab and a letter",
            expected,
            words(segment(filled)),
          );
          let reference =
            Test_TypingOrder.read_whole(String.concat(~sep=" ", expected));
          Alcotest.(check(bool))(
            "letter in the expected operand",
            true,
            Test_MenhirCorpus.equal_terms(
              Test_TypingJudge.term_of(reference),
              Test_TypingJudge.term_of(segment(filled)),
            ),
          );
        },
    type_keys(input) @ [Tab],
  );
  true;
};

let letter_law =
  QuickAndSlow.law(
    ~quick=4,
    ~count=100,
    "A letter after Tab fills the empty place without changing delimiters",
    QCheck.make(
      ~print=((input, _, letter)) => input ++ " Tab " ++ letter,
      letter_cases,
    ),
    letter_fills_operand,
  );

let branch_cases = {
  open QCheck.Gen;
  let letter = oneof([char_range('a', 'z'), char_range('A', 'Z')]);
  let expression = oneof([operand, map(String.make(1), letter)]);
  let* word = expression;
  let* branch = expression;
  let+ spaces = int_range(1, 4);
  (word, branch, String.make(spaces, ' '));
};

/* After filling one operand, Tab advances to the next and never goes back to an earlier gap. */
let tab_advances = ((word, branch, gap)) => {
  let check = (name, keys, expected) => {
    let result = ref(None);
    run(
      ~attempt=_ => (),
      ~observe=(_, _, _, after) => result := Some(zipper(after)),
      keys @ type_keys(branch),
    );
    let final = Option.value_exn(result^) |> Zipper.clear_buffer;
    Alcotest.(check(string))(
      "tab_advances: " ++ name,
      expected ++ branch ++ "¦",
      Test_Editing.printer(final),
    );
  };
  check(
    "condition then branch",
    type_keys("if ") @ [Tab] @ type_keys(word) @ [Tab],
    "if " ++ word ++ " then ",
  );
  check(
    "keep the earlier condition empty",
    type_keys("if" ++ gap ++ "then " ++ word ++ " ") @ [Tab],
    "if?" ++ gap ++ "then " ++ word ++ " else ",
  );
  true;
};

let branch_law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    "Tab advances past the filled operand and any earlier empty condition",
    QCheck.make(
      ~print=
        ((w, b, gap)) =>
          Printf.sprintf(
            "if Tab %s Tab %s / if%sthen %s Tab %s",
            w,
            b,
            gap,
            w,
            b,
          ),
      branch_cases,
    ),
    tab_advances,
  );

module Order = Test_TypingOrder;
module Judge = Test_TypingJudge;

let planned = z => CanonicalCompletion.for_editor(segment(z));

let offer_count = z =>
  List.sum(
    (module Int),
    planned(z).insertions,
    ~f=(ins: CanonicalCompletion.insertion) =>
    List.length(ins.delimiters)
  );

/* Accepting one delimiter leaves the running term and the rest of the preview intact. */
let same_preview = (before, after) => {
  Alcotest.(check(int))(
    "one fewer offer",
    offer_count(before) - 1,
    offer_count(after),
  );
  Alcotest.(check(list(string)))(
    "planned tokens",
    words(planned(before).completed_seg),
    words(planned(after).completed_seg),
  );
  Alcotest.(check(bool))(
    "running term",
    true,
    Test_MenhirCorpus.equal_terms(
      Judge.running(before),
      Judge.running(after),
    ),
  );
};

/* These inputs have no spaces inside their tokens. */
let insert_word = (before, word) => {
  let field = read(before);
  let width = text =>
    String.length(text) - String.count(text, ~f=Char.is_whitespace);
  let rec insert = (n, tokens) =>
    switch (tokens) {
    | _ when n == 0 => [word, ...tokens]
    | [t, ...ts] => [t, ...insert(n - width(t), ts)]
    | [] => Alcotest.fail("caret outside the token stream")
    };
  insert(
    width(String.prefix(field.text, field.focus)),
    words(segment(before)),
  );
};

/* Tab adds exactly the displayed delimiter at the focus. */
let inserts_offer = (before, after) => {
  let chip = Option.value_exn(CompletionQuery.chip_at_caret(before));
  let d = List.hd_exn(chip.delimiters);
  Alcotest.(check(list(string)))(
    "offer at " ++ Test_Editing.printer(before),
    insert_word(before, d.text),
    words(segment(after)),
  );
};

/* A letter at the landing site is a new token and preserves all the others. */
let separate_letter = (after, letter) => {
  let filled = Order.perform(after, Insert(letter));
  Alcotest.(check(list(string)))(
    "letter at " ++ Test_Editing.printer(after),
    insert_word(after, letter),
    words(segment(filled)),
  );
};

let first_offer = z => {
  let offered = z => Option.is_some(CompletionQuery.tab_action(z));
  if (offered(z)) {
    z;
  } else {
    switch (List.find(Test_TabDispatch.positions(z), ~f=offered)) {
    | Some(z) => z
    | None =>
      Alcotest.fail("unreachable offer in " ++ Test_Editing.printer(z))
    };
  };
};

/* For a known gap or filled pair the next letter belongs at this token boundary. */
let forward_operand = (after, letter, index) => {
  let (l, r) = List.split_n(words(segment(after)), index);
  Alcotest.(check(list(string)))(
    "first forward operand",
    l @ [letter, ...r],
    insert_word(after, letter),
  );
};

/* Discharge the preview one Tab at a time, trying a letter on a copy after each. */
let all_offers = ((left, right, expected, letter)) => {
  let rec accept = (expected, z) =>
    if (offer_count(z) > 0) {
      let before = first_offer(z);
      let after = Order.perform(before, ApplyCompletion(Next));
      inserts_offer(before, after);
      same_preview(before, after);
      separate_letter(after, letter);
      Option.iter(expected, ~f=forward_operand(after, letter));
      accept(None, after);
    };
  let initial =
    Order.move_to(
      String.length(left),
      Order.enter(Typed, Zipper.init(), left ++ right),
    );
  Alcotest.(check(bool))("initial offer", true, offer_count(initial) > 0);
  Option.iter(expected, ~f=_ =>
    Alcotest.(check(bool))(
      "offer at requested focus",
      true,
      Option.is_some(CompletionQuery.tab_action(initial)),
    )
  );
  Alcotest.(check(bool))(
    "Accept All preserves the running term",
    true,
    Test_MenhirCorpus.equal_terms(
      Judge.running(initial),
      Judge.running(Judge.accept_all(initial)),
    ),
  );
  accept(expected, initial);
  true;
};

let unfinished = {
  open QCheck.Gen;
  let* name = oneof_list(["t", "x", "y"]);
  let* gap = int_range(1, 3);
  let* word = operand;
  let* (left, right, expected) =
    oneof_list([
      ("let " ++ name ++ String.make(gap, ' '), "in", Some(3)),
      ("let " ++ name, " 1 in " ++ word, Some(5)),
      ("if(", "then", Some(2)),
      ("type", "{type", None),
      ("module M:T{let[1;type", "}", None),
      ("type " ++ name, "{type==a=}in", None),
      ("type " ++ name, "{type " ++ name ++ "==a=1}in", None),
      ("module:a", "{let " ++ name ++ " == b = 1}", None),
      ("", name ++ ")", Some(3)),
      ("", name ++ ")then", Some(3)),
      ("", name ++ ")" ++ word, Some(3)),
      ("if " ++ word ++ " ", "", None),
      ("let x = case(" ++ name ++ ")", "in x", Some(8)),
      ("", ") )", None),
      ("", "?) x\na) ?", None),
      ("let x = (", "", Some(4)),
      ("type", "{let", None),
      ("let x = 1 ", name ++ "}", None),
      ("type t = ", "Int type t = Int " ++ name ++ "}", None),
    ]);
  let+ letter = oneof_list(["q", "z"]);
  (left, right, expected, letter);
};
let sequence_law =
  QuickAndSlow.law(
    ~quick=3,
    ~count=48,
    "Each Tab preserves the preview and leaves room for a letter",
    QCheck.make(
      ~print=((l, r, _, c)) => l ++ "¦" ++ r ++ " Tab " ++ c,
      unfinished,
    ),
    all_offers,
  );

/* In whatever order the offers are accepted, each Tab preserves the preview.
   Carets beside one offer lead to the same program: go on from one of them.
   Returns whether some order accepts every offer. */
let rec any_order = z =>
  offer_count(z) == 0
  || List.fold(
       Test_TabDispatch.positions(z),
       ~init=([], false),
       ~f=((seen, finished), before) =>
       if (Option.is_none(CompletionQuery.tab_action(before))) {
         (seen, finished);
       } else {
         let chip = Option.value_exn(CompletionQuery.chip_at_caret(before));
         let shard = List.hd_exn(chip.delimiters).of_shard;
         let after = Order.perform(before, ApplyCompletion(Next));
         same_preview(before, after);
         if (List.mem(seen, shard, ~equal=Poly.equal)) {
           (seen, finished);
         } else {
           let rest = any_order(after);
           ([shard, ...seen], finished || rest);
         };
       }
     )
  |> snd;

/* A missing opener whose place depends on another offer, or an offer
   beside a typed prefix. */
let dependent_offers = {
  open QCheck.Gen;
  let* name = oneof_list(["x", "y", "a"]);
  let* (definition, body) =
    oneof([
      pair(
        oneof_list(["let x = 1", "module M = 1", "let f(a) = a"]),
        oneof_list(["x", "1", "f(x)", "x + 1"]),
      ),
      pair(return("type t = Int"), oneof_list(["x", "1"])),
    ]);
  let* around = oneof_list(["", "(", "if a then ", "(let y = 2 in ", "[1, "]);
  oneof_list([
    "fun " ++ name ++ "}",
    "fun (" ++ name ++ "}",
    "fun " ++ name ++ "\n" ++ definition ++ " in " ++ body ++ "}",
    "fix " ++ name ++ "}",
    "typfun " ++ name ++ "]",
    "let f = fun " ++ name ++ "}",
    around ++ definition ++ " " ++ body ++ "}",
    definition ++ " " ++ definition ++ " " ++ body ++ "}",
    "case|(=",
    "case " ++ name ++ "|(=",
  ]);
};

let order_law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=80,
    "Tab preserves the preview in every order of the offers",
    QCheck.make(~print=Fn.id, dependent_offers),
    text => {
      ignore(any_order(Order.enter(Typed, Zipper.init(), text)));
      true;
    },
  );

let stacked_offers =
  Alcotest.test_case(
    "Tab keeps the branch after a type alias in place",
    `Quick,
    () => {
      let left = "if a then type t = Int";
      run(
        ~attempt=_ => (),
        ~observe=
          (before, key, _, after) =>
            if (key == Tab) {
              Alcotest.(check(bool))(
                "same running term",
                true,
                Test_MenhirCorpus.equal_terms(
                  Judge.running(zipper(before)),
                  Judge.running(zipper(after)),
                ),
              );
            },
        type_keys(left ++ " 1") @ [click(at(String.length(left))), Tab],
      );
    },
  );

/* Some dependent delimiters can only be accepted together with All. */
let dependent_order =
  List.map(
    [("fun x}", false), ("let x = 1 x}", true), ("case|(=", true)],
    ~f=((text, reachable)) =>
    Alcotest.test_case(
      "a Tab that would move another offer waits: " ++ text, `Quick, () =>
      Alcotest.(check(bool))(
        "some order accepts every offer",
        reachable,
        any_order(Order.enter(Typed, Zipper.init(), text)),
      )
    )
  );

let tests = (
  "Completion Law",
  [
    Alcotest.test_case(
      "Tab leaves the next member outside the new body", `Quick, () =>
      close_call(
        call_before(~paste=true, "{", "let a=let x=1", "\nlet b=2}"), (_, z) =>
        Alcotest.(check(string))(
          "focus",
          "{let a=let x=1 in ?¦;\n  let b=2}",
          Test_Editing.printer(z),
        )
      )
    ),
    projector,
    repeated_prefix,
    probe,
    comment_indent,
    open_comment,
    exposed_spaces,
    materialized_calls,
    exposed_bracket,
    opener_at_caret,
    opener_with_holes,
    stacked_offers,
    ...dependent_order
       @ branch_law
       @ sequence_law
       @ order_law
       @ letter_law
       @ caret_law
       @ law(
           ~cases=beside_comments,
           ~count=30,
           ~quick=6,
           ~start,
           ~kinds=["offer", "tokens"],
           "Accepting an offer preserves the comments on both sides",
         )
       @ law(
           ~cases,
           ~start,
           ~kinds=["offer", "tokens", "program", "partner"],
           "Tab and accept-all keep code and insert the offer where shown",
         ),
  ],
);

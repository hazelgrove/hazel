/* Compare acceptance with what the view offers, before dispatch. A
   single Tab inserts at the focus even if the range runs backwards.
   Accept-all and a missing opener use the completion plan. */
open Haz3lcore;
open Test_EditSequence;
open Test_TextField;
open Poly;

let segment = z => Zipper.clear_buffer(z) |> Zipper.unselect_and_zip;

/* Keep comments, strings and the source of folded code. Empty brackets
   can become a single token when the second bracket arrives. */
let source_words = seg =>
  Test_CompletionScoreboard.tokens_with_ids(
    ~include_comments_and_projectors=true,
    seg,
  )
  |> List.concat_map(~f=((id, t) as source) =>
       Token.is_empty_tuple(t)
       || Token.is_empty_list(t)
       || Token.is_empty_module(t)
         ? List.map(Token.to_list(t), ~f=c => (id, c)) : [source]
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
  let flush = Util.StringUtil.(replace(regexp("\n *"), _, "\n"));
  let i = String.length(flush(String.prefix(before.text, before.focus)));
  let old = flush(before.text);
  let actual = flush(after);
  let n = String.length(actual) - String.length(old);
  let unpad = String.strip(~drop=Char.equal(' '));
  if (n < 0
      || !String.is_prefix(actual, ~prefix=String.prefix(old, i))
      || !String.is_suffix(actual, ~suffix=String.drop_prefix(old, i))
      || unpad(String.sub(actual, ~pos=i, ~len=n)) != unpad(flush(offered))) {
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

let check_accept = (z, key, after) => {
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
  let preserve = () => {
    let original = source_words(seg);
    if (!keeps(plan, original, observed)) {
      fail(show_key(key), List.map(original, ~f=snd));
    };
  };
  switch (key) {
  | Edit(ApplyCompletion(All)) =>
    preserve();
    let expected = words(plan.completed_seg);
    if (expected != observed) {
      fail("accept-all plan", expected);
    };
  | Tab =>
    let before = read(z);
    let insert = (name, offered) =>
      insert_at(name, before, offered, code(actual));
    switch (z.selection.mode) {
    | Buffer(Unparsed) =>
      Option.iter(TyDi.get_unparsed_buffer(z), ~f=insert("suggestion"))
    | Buffer(Parsed) => insert("suggestion", code(z.selection.content))
    | Normal =>
      preserve();
      switch (CompletionQuery.chip_at_caret(z)) {
      | Some({
          delimiters:
            [{ of_shard: Some((id, 0)), typed_len: None, _ }, ..._],
          _,
        }) =>
        /* This form's other missing shards can arrive with its opener. */
        Option.iter(
          CanonicalCompletion.materialize_one(~sort=Exp, seg, id), ~f=one =>
          if (words(one) != observed) {
            fail("opener plan", words(one));
          }
        )
      | Some({ delimiters: [d, ..._], _ }) =>
        insert(
          "chip",
          String.drop_prefix(d.text, Option.value(d.typed_len, ~default=0)),
        )
      | None
      | Some({ delimiters: [], _ }) =>
        if (Zipper.can_put_down(z)) {
          let t = Option.value_exn(Zipper.missing_shards_hd(z));
          insert("put down", Tile.token(t, Tile.l_shard(t)));
        } else {
          /* Moving to the next problem is not an edit. */
          insert("move", "");
        }
      };
    };
  | _ => ()
  };
};

let start = ((), before, key, _clipboard, after) =>
  switch (key) {
  | Tab
  | Edit(ApplyCompletion(All)) =>
    check_accept(zipper(before), key, zipper(after))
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
      "case x | 1 =",
      "if a + b",
      "(" ++ word,
      "[" ++ word,
      "{",
      "x :? # a #)",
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

let cases = QCheck.Gen.oneof_weighted([(2, scenarios), (1, histories)]);

let projector =
  Alcotest.test_case(
    "A fold opened by Tab has the same code and holes as a typed close",
    `Quick,
    () => {
      let close = (keys, key) => {
        let result = ref(None);
        run(
          ~attempt=_ => (),
          ~observe=(_, _, _, m) => result := Some(zipper(m)),
          keys @ [key],
        );
        let z = Option.value_exn(result^);
        Alcotest.(check(bool))(
          "folded",
          true,
          Option.is_some(Test_TypingOrder.fold_of(z)),
        );
        segment(z);
      };
      List.iter(
        [
          type_keys("^^fold(1 + 2"),
          type_keys("^^fold(+"),
          [Edit(Paste("^^fold(1 +"))],
          type_keys("^^fold(¿+"),
        ],
        ~f=keys =>
        Alcotest.(check(EditingPrelude.segment))(
          show(keys),
          close(keys, Edit(Insert(")"))),
          close(keys, Tab),
        )
      );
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

let tests = (
  "Completion Law",
  [
    projector,
    repeated_prefix,
    ...law(
         ~cases,
         ~start,
         ~kinds=["offer", "tokens"],
         "Tab and accept-all keep code and insert the offer where shown",
       ),
  ],
);

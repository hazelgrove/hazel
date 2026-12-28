open Alcotest;
open Haz3lcore;
open Poly;

let show_records = (rs: list(CanonicalCompletion.shard_record), seg): string => {
  let label = id => {
    let rec find = (seg: Segment.t) =>
      List.find_map(seg, ~f=(p: Piece.t) =>
        switch (p) {
        | Tile(t) =>
          Id.equal(t.id, id)
            ? Some(String.concat(~sep="_", Tile.label(t)))
            : List.find_map(t.children, ~f=find)
        | Grout(_)
        | Secondary(_)
        | Projector(_) => None
        }
      );
    Option.value(find(seg), ~default="a tile not there");
  };
  String.concat(
    ~sep=", ",
    List.map(rs, ~f=r =>
      label(r.tile_id)
      ++ " had "
      ++ String.concat(
           ~sep=" ",
           List.map(~f=string_of_int, r.original_shards),
         )
      ++ (List.is_empty(r.prefixes) ? "" : " and a part")
    ),
  );
};

/* what the program is read as after a completion */
let term = (~root: Sort.t, r: CanonicalCompletion.completion_result) => {
  let masks = CanonicalCompletion.masks_of_records(r.shard_records);
  (
    Sort.equal(root, Mod)
      ? MakeTerm.go_mod_root_impl(~masks, r.completed_seg)
      : MakeTerm.go_impl(~masks, r.completed_seg)
  ).
    term;
};

/* Each supplied separator has one distinct ID, marked as unwritten.
   Written semicolons must stay unmarked. */
let supplied_semis_marked =
    (source, result: CanonicalCompletion.completion_result) => {
  let semis = EditingPrelude.find_tiles(Tile.is_semi);
  let written =
    List.fold(semis(source), ~init=Id.Set.empty, ~f=(ids, t: Tile.t) =>
      Id.Set.add(ids, t.id)
    );
  let marked =
    List.fold(result.shard_records, ~init=Id.Set.empty, ~f=(ids, r) =>
      List.is_empty(r.original_shards) ? Id.Set.add(ids, r.tile_id) : ids
    );
  let completed = semis(result.completed_seg);
  !List.contains_dup(List.map(completed, ~f=t => t.id), ~compare=Id.compare)
  && List.for_all(completed, ~f=t =>
       Id.Set.mem(written, t.id) != Id.Set.mem(marked, t.id)
     );
};

/* A second completion must add no delimiter and change no piece,
   including inside a form the first pass has only just closed. */
let settled = (~root, result: CanonicalCompletion.completion_result) => {
  let again =
    CanonicalCompletion.complete_segment_deep(
      ~sort=root,
      result.completed_seg,
    );
  List.is_empty(again.shard_records)
  && List.is_empty(again.insertions)
  && Segment.same_pieces(result.completed_seg, again.completed_seg);
};

/* The item pass gives the whole preview, with the same term, ordered
   insertions and records keyed by the tiles they describe. */
let agrees_with_whole =
    (
      ~root: Sort.t,
      source: Segment.t,
      items: CanonicalCompletion.completion_result,
    )
    : list(string) => {
  let whole = Test_CompletionItems.whole_preview(~sort=root, source);
  let text = Printer.of_segment(~holes="?", ~concave_holes="~");
  let differ = why => [
    why
    ++ ", whole:\n"
    ++ text(whole.completed_seg)
    ++ "\nper item:\n"
    ++ text(items.completed_seg),
  ];
  if (!
        Language.Equality.(syntactic.exp)(
          term(~root, whole),
          term(~root, items),
        )) {
    differ("read otherwise");
  } else if (!
               Test_CompletionItems.same_preview(
                 source,
                 whole.completed_seg,
                 items.completed_seg,
               )) {
    differ("different completed pieces or source IDs");
  } else if (!Poly.equal(items.insertions, whole.insertions)) {
    differ("different chips, anchors or holes");
  } else if (!settled(~root, items)) {
    differ("completion left a second pass work to do");
  } else if (!supplied_semis_marked(source, items)) {
    differ("a semicolon has a duplicate ID or the wrong written status");
  } else {
    let records = (r: CanonicalCompletion.completion_result) =>
      Test_CompletionItems.records_sorted(r.shard_records);
    records(whole) == records(items)
      ? []
      : differ(
          "shard records "
          ++ show_records(records(whole), whole.completed_seg)
          ++ " / "
          ++ show_records(records(items), items.completed_seg),
        );
  };
};

let completion = (~root, source) =>
  agrees_with_whole(
    ~root,
    source,
    CanonicalCompletion.complete_items(~sort=root, source),
  );

/* ---- the law, on programs with a delimiter or two deleted ---- */

module Broken = {
  /* [form]: which form a delimiter belongs to, told apart from the others of
     its program */
  type token = {
    text: string,
    form: option(int),
  };
  let word = (text): list(token) => [
    {
      text,
      form: None,
    },
  ];
  let forms = ref(0);
  /* the delimiters of one form, in order */
  let form = (): (string => list(token)) => {
    incr(forms);
    let form = Some(forms^);
    text => [
      {
        text,
        form,
      },
    ];
  };
  let delim = (text): list(token) => form((), text);

  let pick = (r, xs) =>
    List.nth_exn(xs, Stdlib.Random.State.int(r, List.length(xs)));
  let int = Stdlib.Random.State.int;

  /* what follows a separator: on its line, or on the next, at the level's
     indentation or a step deeper, or after a blank line, since by these a
     form's end is guessed */
  let gap = (r, indent) => {
    let line = String.make(indent, ' ');
    word(
      pick(r, [" ", " ", " ", "\n" ++ line, "\n  " ++ line, "\n\n" ++ line]),
    );
  };

  /* [breaks]: what an expression is after, as a definition's `=`, can end its
     line, also with the expression no deeper than the member it is in */
  let rec expression = (~breaks=false, r, ~indent, depth): list(token) => {
    let sub = () => expression(~breaks, r, ~indent, depth - 1);
    let before_sub = () => breaks ? gap(r, indent) : word(" ");
    let delim = form();
    switch (depth <= 0 ? 0 : int(r, 13)) {
    | 1 =>
      delim("(") @ statements(~breaks, r, ~indent, depth - 1) @ delim(")")
    | 2 => delim("[") @ sub() @ word(", ") @ sub() @ delim("]")
    | 3
    | 4 => sub() @ delim(";") @ gap(r, indent) @ sub()
    | 5
    | 6
    | 7 =>
      delim("let")
      @ word(" " ++ pick(r, ["x", "y"]) ++ " ")
      @ delim("=")
      @ before_sub()
      @ sub()
      @ word(" ")
      @ delim("in")
      @ gap(r, indent)
      @ sub()
    | 8 =>
      delim("if")
      @ word(" x ")
      @ delim("then")
      @ before_sub()
      @ sub()
      @ word(" ")
      @ delim("else")
      @ before_sub()
      @ sub()
    | 9 => sub() @ word(" +") @ before_sub() @ sub()
    | 10 => delim("fun") @ word(" x ") @ delim("->") @ before_sub() @ sub()
    | 11
    | 12 =>
      let rule = _ => {
        let delim = form();
        gap(r, indent)
        @ delim("|")
        @ word(" " ++ pick(r, ["A", "1", "_"]) ++ " ")
        @ delim("=>")
        @ before_sub()
        @ sub();
      };
      delim("case")
      @ word(" ")
      @ sub()
      @ List.concat(List.init(1 + int(r, 2), ~f=rule))
      @ gap(r, indent)
      @ delim("end");
    | _ => word(pick(r, ["1", "2", "x"]))
    };
  }
  /* what a bracket holds: an expression, or some, one after the other */
  and statements = (~breaks=false, r, ~indent, depth) =>
    List.init(1 + int(r, 3), ~f=k =>
      (k == 0 ? [] : delim(";") @ gap(r, indent))
      @ expression(~breaks, r, ~indent, k == 0 ? depth : min(depth, 1))
    )
    |> List.concat;

  /* a module's name, with its signature or without */
  let named = (r, name) =>
    word(
      " "
      ++ name
      ++ " "
      ++ pick(r, ["", "", ": { let a : Int; type T = Int } "]),
    );

  let members = (~breaks=false, r, ~indent, depth): list(token) =>
    List.init(
      1 + int(r, 3),
      ~f=k => {
        /* a definition that starts a line can start it where the member does */
        let indent_in = breaks ? indent : indent + 2;
        let body = () => expression(~breaks, r, ~indent=indent_in, depth);
        let delim = form();
        (k == 0 ? [] : word("\n" ++ String.make(indent, ' ')))
        @ (
          switch (int(r, 6)) {
          | 0 => body()
          | 1 =>
            delim("test")
            @ word(" ")
            @ statements(r, ~indent=indent + 2, depth)
            @ word(" ")
            @ delim("end")
          | 2 =>
            delim("module")
            @ named(r, "N")
            @ delim("=")
            @ word(" { let c = 1 }")
          | _ =>
            delim("let")
            @ word(" " ++ pick(r, ["a", "b"]) ++ " ")
            @ delim("=")
            @ (breaks ? gap(r, indent) : word(" "))
            @ body()
          }
        )
        @ delim(";");
      },
    )
    |> List.concat;

  /* [loads] always includes a module, varies layout and omits the
     final separator. Either parser may handle a text. */
  let program = (~loads=false, ~short=false, r, ~root: Sort.t): list(token) => {
    let members = (~indent) => {
      let members =
        members(
          ~breaks=loads,
          r,
          ~indent,
          short ? 0 : Sort.equal(root, Mod) && !loads ? 3 : 2,
        );
      loads ? List.drop_last_exn(members) : members;
    };
    switch (root, loads ? 0 : int(r, 4)) {
    | (Mod, _) => members(~indent=0)
    | (_, 0) =>
      let delim = form();
      let brace = form();
      delim("module")
      @ named(r, "M")
      @ delim("=")
      @ word(" ")
      @ brace("{")
      @ word("\n  ")
      @ members(~indent=2)
      @ word("\n")
      @ brace("}")
      @ word(" ")
      @ delim("in")
      @ word("\n")
      @ expression(r, ~indent=0, 1);
    | _ => expression(r, ~indent=0, short ? 2 : 4)
    };
  };

  let opens = token =>
    List.mem(
      ["(", "[", "{", "let", "if", "fun", "case", "test", "module"],
      token,
      ~equal=String.equal,
    );
  /* a form that ends with a delimiter of its own */
  let closes = token =>
    List.mem([")", "]", "}", "end"], token, ~equal=String.equal);

  /* a program, and which of its tokens to delete: an opener, two openers next
     to each other or anywhere, any two delimiters, or a form's opener and
     closer, alone or with an opener more */
  let source = (~short=false, ~root, seed: int): (list(token), list(int)) => {
    let r = Stdlib.Random.State.make([|seed|]);
    let tokens = program(~short, r, ~root);
    /* Even a bare name can lose an opener if we put it in a pair. */
    let tokens =
      if (List.exists(tokens, ~f=t => Option.is_some(t.form))) {
        tokens;
      } else {
        let pair = form();
        pair("(") @ tokens @ pair(")");
      };
    let at = is =>
      List.filter_mapi(tokens, ~f=(i, t) =>
        Option.is_some(t.form) && is(t.text) ? Some(i) : None
      );
    let some = (n, places) =>
      List.is_empty(places) ? [] : List.init(n, ~f=_ => pick(r, places));
    let openers = at(opens);
    let neighbours = () =>
      List.take(
        List.drop(openers, int(r, max(1, List.length(openers) - 1))),
        2,
      );
    let both_ends = () =>
      switch (some(1, at(closes))) {
      | [closer] =>
        let form = List.nth_exn(tokens, closer).form;
        List.findi(tokens, ~f=(_, t) => Poly.equal(t.form, form))
        |> Option.value_map(~default=[], ~f=((opener, _)) =>
             [opener, closer]
           );
      | _ => []
      };
    let gone =
      switch (int(r, 8)) {
      | 0
      | 1 => some(1, openers)
      | 2
      | 3 => neighbours()
      | 4 => some(2, openers)
      | 5 => some(2, at(_ => true))
      | 6 => both_ends()
      | _ => both_ends() @ some(1, openers)
      };
    /* Some programs lack the requested kind of delimiter. They still
       undergo a real deletion and both readings. */
    let gone = List.is_empty(gone) ? some(1, at(_ => true)) : gone;
    (tokens, List.dedup_and_sort(gone, ~compare=Int.compare));
  };

  let text = (~without=[], tokens) =>
    String.concat(
      List.mapi(tokens, ~f=(i, t) =>
        List.mem(without, i, ~equal=Int.equal) ? "" : t.text
      ),
    );

  /* where the delimiters are: in a program written out, those to delete */
  let delimiters = tokens =>
    List.filter_mapi(tokens, ~f=(i, t) =>
      Option.is_some(t.form) ? Some(i) : None
    );

  /* [tokens] read whole, then the ones at [gone] deleted key by key, the
     last first: the forms they opened keep their other delimiters, where
     typing the rest would make names of `end` and `then` */
  let deleted = (~root, tokens, gone): Segment.t => {
    let z = Zipper.unzip(CorpusUtil.seg_of(~root, text(tokens)));
    List.fold_right(
      gone,
      ~f=
        (i, z) => {
          let lines =
            String.split(text(List.take(tokens, i + 1)), ~on='\n');
          let after: Util.Point.t = {
            row: List.length(lines) - 1,
            col: String.length(List.last_exn(lines)),
          };
          switch (
            Deletions.delete(
              ~root,
              z,
              (List.nth_exn(tokens, i).text, after),
            )
          ) {
          | Some(z) => z
          | None => fail("inapplicable: " ++ text(tokens))
          };
        },
      ~init=z,
    )
    |> MakeTerm.semantic_source;
  };
};

let typed = (~root, src): Segment.t =>
  switch (CorpusUtil.typed_seg(~root, src)) {
  | Some(seg) => seg
  | None => fail("untypeable: " ++ src)
  };

/* Compare both entering the text left after a deletion and actually
   deleting those delimiters from the original program. */
let deleted_differs = (~short, ~root: Sort.t, seed: int): option(string) => {
  let (tokens, gone) = Broken.source(~short, ~root, seed);
  let src = Broken.text(~without=gone, tokens);
  let changed = Broken.deleted(~root, tokens, gone);
  let printed = Printer.of_segment(~holes="", ~concave_holes="", changed);
  check(bool, "a real deletion", false, List.is_empty(gone));
  check(string, "the chosen delimiters were deleted", src, printed);
  List.find_map(
    [("typed", typed(~root, src)), ("deleted", changed)], ~f=((how, seg)) =>
    switch (completion(~root, seg)) {
    | [] => None
    | diffs =>
      Some(how ++ ":\n" ++ src ++ "\n" ++ String.concat(~sep="\n", diffs))
    }
  );
};

/* The same law at either size. Only the quick programs have
   shallower expressions. */
let sized = (~aims=[], ~quick, ~count, ~differs, name) => {
  let cases = small =>
    QCheck.(
      triple(bool, int_bound(0xffffff), always(~print=Print.bool, small))
    );
  QuickAndSlow.law(
    ~slow_cases=cases(false),
    ~aims,
    ~quick,
    ~count,
    name,
    cases(true),
    ((mod_root, seed, small)) => {
    switch (differs(~short=small, ~root=mod_root ? Sort.Mod : Exp, seed)) {
    | None => true
    | Some(why) => QCheck.Test.fail_report(why)
    }
  });
};

let holds = (~aims=[], ~quick, ~count, ~differs, name) =>
  sized(
    ~aims,
    ~quick,
    ~count,
    ~differs=(~short as _, ~root, seed) => differs(~root, seed),
    name,
  );

let law =
  sized(
    ~quick=2,
    ~count=2000,
    ~differs=deleted_differs,
    "completion by items is completion, openers deleted",
  );

/* A cold read of the same saved pieces must reproduce every ID,
   shard mask, prefix and ordered insertion, holes and anchors included. */
let cold_difference =
    (~root, source, warm: CanonicalCompletion.completion_result) => {
  CanonicalCompletion.clear_items();
  let cold = CanonicalCompletion.complete_items(~sort=root, source);
  if (Poly.equal(warm, cold)) {
    [];
  } else {
    let show = Printer.of_segment(~holes="?", ~concave_holes="~");
    let field =
      !Poly.equal(warm.completed_seg, cold.completed_seg)
        ? "pieces or IDs"
        : !Poly.equal(warm.shard_records, cold.shard_records)
            ? "shard records" : "insertions";
    [
      "warm and cold "
      ++ field
      ++ " differ\nwarm:\n"
      ++ show(warm.completed_seg)
      ++ "\ncold:\n"
      ++ show(cold.completed_seg),
    ];
  };
};

/* ---- the law, after each key of an editing session ---- */

/* some members on lines of their own, each a name and a definition, in a closed
   module or at a Mod root: the bodies, the finished program, and which of its
   tokens to delete, so that any of the members are unfinished, with their `;`
   or without */
let members_and_bodies =
    (~editing=false, ~uniform=false, ~root: Sort.t, seed: int)
    : (list((string, list(Broken.token))), list(Broken.token), list(int)) => {
  let r = Stdlib.Random.State.make([|seed|]);
  let pick = xs => Broken.pick(r, xs);
  let one_in = n => Broken.int(r, n) == 0;
  let (word, delim) = Broken.(word, delim);
  let nested = editing || !Sort.equal(root, Mod) || one_in(2);
  let line = nested ? "\n  " : "\n";
  let names =
    List.take(
      ["a", "b", "c", "d", "e"],
      editing ? Broken.int(r, 6) : 2 + Broken.int(r, 4),
    );
  /* the delimiters written with delim are those an unfinished one lacks */
  let definition = () =>
    pick([
      word("(1") @ delim(")"),
      word("[1") @ delim("]"),
      word("[1, (2") @ delim(")") @ delim("]"),
      word("(1; 2") @ delim(")"),
      word("if true then 1 ") @ delim("else") @ word(" 2"),
      word("case 1 | 1 => 2 ") @ delim("end"),
    ]);
  let members =
    List.mapi(
      names,
      ~f=(k, name) => {
        let last = k == List.length(names) - 1;
        let unfinished = !one_in(3);
        /* A finished value can lose its separator even before a more
           indented member. Keep unfinished members at the old boundary. */
        let deeper = !uniform && !unfinished && seed mod 3 != 1;
        let kept = tokens =>
          List.map(tokens, ~f=(t: Broken.token) =>
            {
              ...t,
              form: None,
            }
          );
        let after =
          word(editing && !last ? " # before #" : "")
          @ (
            last
              ? []
              : deeper || unfinished && one_in(3) ? delim(";") : word(";")
          )
          @ word(pick(["", "", "", " # c #"]))
          @ word(
              last
                ? ""
                : pick(["", "", "", "\n"]) ++ line ++ (deeper ? "    " : ""),
            );
        let body = unfinished ? definition() : kept(definition());
        ((name, body), word("let " ++ name ++ " = ") @ body @ after);
      },
    );
  let (bodies, members) = List.unzip(members);
  let body =
    editing
      ? word(List.is_empty(names) ? "" : "# above #" ++ line)
        @ List.concat(members)
        @ word(line ++ "# footer #")
      : List.concat(members);
  let (before, after) =
    switch (nested, Sort.equal(root, Mod)) {
    | (false, _) => ("", "")
    | (true, true) => ("module M = {" ++ line, "\n};\nlet z = M.a")
    | (true, false) => ("module M = {" ++ line, "\n} in\nM.a")
    };
  let after =
    editing && Sort.equal(root, Exp) ? "\n} in\nlet z = 9 in 0" : after;
  let tokens = word(before) @ body @ word(after);
  (bodies, tokens, Broken.delimiters(tokens));
};
let unfinished_members = (~editing=false, ~uniform=false, ~root, seed) => {
  let (bodies, tokens, gone) =
    members_and_bodies(~editing, ~uniform, ~root, seed);
  (List.map(bodies, ~f=fst), tokens, gone);
};

module Session = {
  type step = {
    at: Util.Point.t,
    keys: list(Action.t),
    what: string,
  };

  let words = [
    "(",
    ")",
    "[",
    "]",
    "{",
    "}",
    ";",
    "\n",
    " ",
    "1",
    " + ",
    "let ",
    "let c = ",
    " in ",
    "module N = {",
    "test ",
    " end",
    "type T = ",
    "fun x -> ",
  ];

  let compared = QuickAndSlow.aim("keys compared");
  let backspaces = QuickAndSlow.aim("Backspaces");
  let deletes = QuickAndSlow.aim("Deletes");
  let refused = QuickAndSlow.aim("blocked deletions");
  let aims = [compared, backspaces, deletes, refused];

  /* At the edge of the program there may be nothing left to delete.
     Compare that unchanged state and keep going. */
  let act = (~edge=false, ~root, z: Zipper.t, a: Action.t): Zipper.t =>
    switch (a, Test_Editing.act(~root, ~statics=CachedStatics.empty, z, a)) {
    | (_, Ok(z)) => z
    | (Move(_), Error(Cant_move)) => z
    | (Destruct(_), Error(Cant_destruct)) when edge =>
      QuickAndSlow.reach(refused);
      z;
    | (_, Error(e)) =>
      fail(Action.show(a) ++ " failed with " ++ Action.Failure.show(e))
    };

  /* somewhere in the program: keys typed or taken away */
  let step = (r, z: Zipper.t): step => {
    let lines =
      String.split(
        Printer.of_segment(~holes="?", MakeTerm.semantic_source(z)),
        ~on='\n',
      );
    let row = Broken.int(r, List.length(lines));
    let at: Util.Point.t = {
      row,
      col: Broken.int(r, 1 + String.length(List.nth_exn(lines, row))),
    };
    switch (Broken.int(r, 6)) {
    | (0 | 3) as k =>
      let direction = k == 0 ? Util.Direction.Left : Right;
      let n = 1 + Broken.int(r, 4);
      {
        at,
        keys:
          List.init(n, ~f=_ => Action.Destruct(Local(direction, ByChar))),
        what: Printf.sprintf("%s %d", k == 0 ? "Backspace" : "Delete", n),
      };
    | _ =>
      let word = Broken.pick(r, words);
      {
        at,
        keys:
          List.map(String.to_list(word), ~f=c =>
            Action.Insert(String.of_char(c))
          ),
        what: "type \"" ++ word ++ "\"",
      };
    };
  };

  let show = (z: Zipper.t): string =>
    Printer.of_segment(
      ~holes="?",
      ~concave_holes="~",
      MakeTerm.semantic_source(z),
    );

  let finished = (~short, r, ~root): Segment.t =>
    CorpusUtil.seg_of(~root, Broken.text(Broken.program(~short, r, ~root)));
  /* or a module with unfinished members, whose completion reads what follows
     them */
  let any = (~short, r, ~root): Segment.t =>
    if (Broken.int(r, 2) == 0) {
      finished(~short, r, ~root);
    } else {
      let (_, tokens, gone) =
        unfinished_members(~root, Broken.int(r, 0xffffff));
      Broken.deleted(~root, tokens, gone);
    };

  /* Keep the whole sequence warm. Only clear the table after its last
     key so that coming back to an earlier version can hit the cache. */
  let cached = (~root, source) => {
    let warm = CanonicalCompletion.complete_items(~sort=root, source);
    () =>
      cold_difference(~root, source, warm)
      @ agrees_with_whole(~root, source, warm);
  };

  /* The first difference after any key, with the edit that led to it. */
  let run =
      (
        ~observe: (~root: Sort.t, Segment.t, unit) => list(string),
        ~program:
           (~short: bool, Stdlib.Random.State.t, ~root: Sort.t) => Segment.t,
        ~short,
        ~root: Sort.t,
        ~steps: int,
        seed: int,
      )
      : option(string) => {
    let r = Stdlib.Random.State.make([|seed|]);
    let z = Zipper.unzip(program(~short, r, ~root));
    let checks = ref([]);
    ignore(
      CanonicalCompletion.complete_items(
        ~sort=root,
        MakeTerm.semantic_source(z),
      ),
    );
    let rec go = (n, z) =>
      if (n == 0) {
        List.find_map(List.rev(checks^), ~f=check => check());
      } else {
        let step = step(r, z);
        let rec keys = (z', ks) =>
          switch (ks) {
          | [] => go(n - 1, z')
          | [k, ...ks] =>
            switch (act(~edge=true, ~root, z', k)) {
            | exception exn =>
              Some(
                Printf.sprintf(
                  "%s at %d:%d raised %s after reaching\n%s",
                  Action.show(k),
                  step.at.row,
                  step.at.col,
                  Exn.to_string(exn),
                  show(z'),
                ),
              )
            | z' =>
              QuickAndSlow.reach(compared);
              switch (k) {
              | Destruct(Local(Left, ByChar)) =>
                QuickAndSlow.reach(backspaces)
              | Destruct(Local(Right, ByChar)) =>
                QuickAndSlow.reach(deletes)
              | _ => ()
              };
              let differs = observe(~root, MakeTerm.semantic_source(z'));
              let check = () =>
                switch (differs()) {
                | [] => None
                | diffs =>
                  Some(
                    Printf.sprintf(
                      "%s at %d:%d of\n%s\ngives\n%s\n%s",
                      step.what,
                      step.at.row,
                      step.at.col,
                      show(z),
                      show(z'),
                      String.concat(~sep="\n", diffs),
                    ),
                  )
                };
              checks := [check, ...checks^];
              keys(z', ks);
            }
          };
        keys(act(~root, z, Move(Point(step.at, None))), step.keys);
      };
    go(steps, z);
  };
};

/* One edit of a finished program must agree with a whole preview at each key. */
let one_edit_law =
  sized(
    ~aims=Session.aims,
    ~quick=2,
    ~count=3000,
    ~differs=
      Session.(
        run(
          ~observe=(~root, source, ()) => completion(~root, source),
          ~program=finished,
          ~steps=1,
        )
      ),
    "completion by items is completion, after each key of an edit",
  );
/* Five edits, also starting unfinished, agree at every key with a
   cold cache and with the whole preview. */
let kept_law =
  sized(
    ~aims=Session.aims,
    ~quick=1,
    ~count=1500,
    ~differs=Session.(run(~observe=cached, ~program=any, ~steps=5)),
    "warm completion agrees with cold and whole completion after each key",
  );

/* ---- the members of a module, some unfinished ---- */

/* the members of the first module, or else of the program; None is a hole or anything
   else that is no `let` of a name */
let definitions_of = (t: Language.Exp.t) => {
  let binder = (m: Language.Mod.t) =>
    switch (Language.IdTagged.term_of(m)) {
    | ModLet(p, e) => Option.map(Language.Pat.get_var(p), ~f=x => (x, e))
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | ModType(_)
    | ModExp(_)
    | ModuleMod(_)
    | ModRenamed(_)
    | ModVal(_) => None
    };
  let rec of_exp = (e: Language.Exp.t) =>
    switch (Language.IdTagged.term_of(e)) {
    | ModuleExp(_, def, _) => of_exp(def)
    | Let(_, _, body) => of_exp(body)
    | Module(items) =>
      let nested =
        List.find_map(items, ~f=m =>
          switch (Language.IdTagged.term_of(m)) {
          | ModuleMod(_, def) => Some(def)
          | _ => None
          }
        );
      switch (nested) {
      | Some(def) => of_exp(def)
      | None => List.map(~f=binder, items)
      };
    | _ => []
    };
  of_exp(t);
};

let members_of = term =>
  List.map(definitions_of(term), ~f=Option.map(~f=fst));

let bodies_checked =
  QuickAndSlow.aim(~minimum=6000, "member bodies compared");
let open_bodies = QuickAndSlow.aim("unfinished bodies");

/* A member keeps the body it would have had on its own. The generator
   knows where that body ends, even without a written separator. */
let body_alone = (~deleted, tokens) => {
  let gone = Broken.delimiters(tokens);
  let source =
    deleted
      ? Broken.deleted(~root=Exp, tokens, gone)
      : typed(~root=Exp, Broken.text(~without=gone, tokens));
  let completed = Test_CompletionItems.whole_preview(~sort=Exp, source);
  QuickAndSlow.reach(bodies_checked);
  if (!List.is_empty(gone)) {
    QuickAndSlow.reach(open_bodies);
  };
  term(~root=Exp, completed);
};

/* Typed or left by deletions, each body belongs to the name it was
   written under, in order, even with unfinished members around it. */
let lost_member = (~root: Sort.t, seed: int): option(string) => {
  let (bodies, tokens, gone) = members_and_bodies(~root, seed);
  let src = Broken.text(~without=gone, tokens);
  let lost = (~deleted, seg) => {
    let items = CanonicalCompletion.complete_items(~sort=root, seg);
    let has = definitions_of(term(~root, items));
    let matches = ((name, body), found) =>
      Option.exists(found, ~f=((x, e)) =>
        String.equal(name, x)
        && Language.Equality.(syntactic.exp)(e, body_alone(~deleted, body))
      );
    let differs =
      List.length(bodies) == List.length(has)
      && List.for_all2_exn(bodies, has, ~f=matches)
        ? []
        : [
          "member names or bodies differ, found "
          ++ String.concat(
               ~sep=" ",
               List.map(~f=Option.value_map(~default="?", ~f=fst), has),
             )
          ++ ":\n"
          ++ Printer.of_segment(
               ~holes="?",
               ~concave_holes="~",
               items.completed_seg,
             ),
        ];
    switch (differs @ completion(~root, seg)) {
    | [] => []
    | why => [deleted ? "deleted" : "typed", ...why]
    };
  };
  switch (
    lost(~deleted=true, Broken.deleted(~root, tokens, gone))
    @ lost(
        ~deleted=false,
        MakeTerm.semantic_source(CorpusUtil.typed_zipper(~root, src)),
      )
  ) {
  | [] => None
  | why => Some(String.concat(~sep="\n", [src, ...why]))
  };
};

let members_law =
  holds(
    ~aims=[bodies_checked, open_bodies],
    ~quick=1,
    ~count=1500,
    ~differs=lost_member,
    "a module keeps every name and its body, unfinished or not",
  );

/* Each entry method must preserve the reading and the completed program.
   IDs are allocated separately. Typing can hold a space in a hole until
   the next key, so compare that space where it would be printed. */
let entry_difference = (~root, ~typed, (how, z)) => {
  let source = MakeTerm.semantic_source(z);
  let completed = CanonicalCompletion.complete_items(~sort=root);
  let left = completed(typed);
  let right = completed(source);
  let same = (a, b) =>
    Segment.same_pieces(
      Test_TypingOrder.(canonical_ids(holes_first(a))),
      Test_TypingOrder.(canonical_ids(holes_first(b))),
    );
  let why =
    if (!
          Language.Equality.(syntactic.exp)(
            term(~root, left),
            term(~root, right),
          )) {
      Some("terms");
    } else if (!same(typed, source)) {
      Some("written pieces");
    } else if (!same(left.completed_seg, right.completed_seg)) {
      Some("completed pieces");
    } else {
      None;
    };
  Option.map(
    why,
    ~f=field => {
      let show = Printer.of_segment(~holes="?", ~concave_holes="~");
      "typed and "
      ++ how
      ++ " differ in "
      ++ field
      ++ "\ntyped:\n"
      ++ show(typed)
      ++ "\n"
      ++ show(left.completed_seg)
      ++ "\n"
      ++ how
      ++ ":\n"
      ++ show(source)
      ++ "\n"
      ++ show(right.completed_seg);
    },
  );
};

/* Loading and typing give the same program. Keep the entire prefix at
   the caret in the reference, independently of both parsers' cuts. */
let entered_alike = (~root, src) => {
  let loaded = CorpusUtil.load_at_end(~root, ~source="load law", src);
  let typed = Test_TypingOrder.typed_zipper(~root, src);
  switch (typed, loaded) {
  | (None, _) => Some("could not type " ++ src)
  | (_, None) => Some("could not load " ++ src)
  | (Some(z), Some(loaded)) =>
    entry_difference(
      ~root,
      ~typed=MakeTerm.semantic_source(z),
      ("loaded", loaded),
    )
    |> Option.map(~f=why => src ++ "\n" ++ why)
  };
};

let unfinished_loads = QuickAndSlow.aim("damaged texts typed and loaded");
let loads_otherwise = (~short, ~root: Sort.t, seed: int): option(string) => {
  let src =
    Broken.text(
      Broken.program(
        ~loads=true,
        ~short,
        Stdlib.Random.State.make([|seed|]),
        ~root,
      ),
    );
  switch (entered_alike(~root, src)) {
  | Some(_) as why => why
  | None =>
    let (tokens, gone) = Broken.source(~short, ~root, seed);
    QuickAndSlow.reach(unfinished_loads);
    entered_alike(~root, Broken.text(~without=gone, tokens));
  };
};
let loaded_law =
  sized(
    ~aims=[unfinished_loads],
    ~quick=1,
    ~count=1500,
    ~differs=loads_otherwise,
    "loading gives the same program as uncut typing",
  );

/* ---- Format reads a missing `;` as a `;` ---- */

/* members over some lines, in nested modules too, each line indented at
   random: the program and which `;`s to delete */
let laid_out_members =
    (~root: Sort.t, seed: int): (list(Broken.token), list(int)) => {
  let r = Stdlib.Random.State.make([|seed|]);
  let pick = xs => Broken.pick(r, xs);
  let (word, delim) = Broken.(word, delim);
  /* any indentation: what separates these members is written or a grout */
  let line = () =>
    word(
      pick(["\n", "\n", "\n", "\n\n"]) ++ String.make(Broken.int(r, 7), ' '),
    );
  let lines = parts => List.concat(List.intersperse(parts, ~sep=line()));
  let rec members = depth =>
    List.init(
      2 + Broken.int(r, 3),
      ~f=_ => {
        let words = xs => lines(List.map(~f=word, xs));
        switch (Broken.int(r, depth <= 0 ? 7 : 9)) {
        | 0 => word("1 + 2")
        | 1 => word("type T = Int")
        | 2 => words(["test", "1 == 1", "end"])
        | 3 => word("let a = 1") @ word(pick(["", " # c #"]))
        | 4 => words(["let f = fun x ->", "x"])
        | 5 => words(["let g = case 1", "| 1 => 2", "| _ =>", "3", "end"])
        | 6 => words(["let h = if true then", "1", "else", "(2 +", "3)"])
        | _ =>
          word("module N = {")
          @ line()
          @ members(depth - 1)
          @ line()
          @ word("}")
        };
      },
    )
    |> List.mapi(~f=(i, member) =>
         (i == 0 ? [] : delim(";") @ line()) @ member
       )
    |> List.concat;
  let tokens =
    Sort.equal(root, Mod)
      ? members(1)
      : word("module M = {") @ line() @ members(1) @ word("\n} in\n1");
  let semis = Broken.delimiters(tokens);
  let gone = List.filter(semis, ~f=_ => Broken.int(r, 2) == 0);
  (tokens, List.is_empty(gone) ? [pick(semis)] : gone);
};

let reformatted = QuickAndSlow.aim(~minimum=1, "layouts changed");
let mixed =
  QuickAndSlow.aim(~minimum=1, "some separators kept, others removed");

/* These comments occupy one line. Indenting can only change spaces.
   In particular, a written semicolon keeps its identity. */
let formatted = (~root, seg) => {
  let out =
    Zipper.unzip(seg)
    |> Perform.reindent_zipper(~root)
    |> Zipper.unselect_and_zip;
  let content =
    Zipper.MapPiece.of_segment(p => Piece.is_space(p) ? [] : [p]);
  if (!Segment.same_pieces(content(seg), content(out))) {
    fail("Format changed more than spacing in " ++ Printer.of_segment(seg));
  };
  if (!Segment.same_pieces(seg, out)) {
    QuickAndSlow.reach(reformatted);
  };
  out;
};

/* Indentation is the same with and without line-end separators.
   Set aside only the exact semicolons deleted from the second program. */
let formats_otherwise = (~root: Sort.t, seed: int): option(string) => {
  let (tokens, gone) = laid_out_members(~root, seed);
  let written = CorpusUtil.seg_of(~root, Broken.text(tokens));
  let missing = Broken.deleted(~root, tokens, gone);
  let semis = EditingPrelude.find_tiles(Tile.is_semi);
  let omit =
    List.zip_exn(Broken.delimiters(tokens), semis(written))
    |> List.filter_map(~f=((i, t: Tile.t)) =>
         List.mem(gone, i, ~equal=Int.equal) ? Some(t.id) : None
       );
  if (List.length(semis(missing))
      + List.length(gone) != List.length(semis(written))) {
    fail(
      "failed to delete the chosen semicolons in " ++ Broken.text(tokens),
    );
  };
  if (!List.is_empty(semis(missing))) {
    QuickAndSlow.reach(mixed);
  };
  let without =
    Zipper.MapPiece.of_segment(p =>
      Piece.is_semi(p) && List.mem(omit, Piece.id(p), ~equal=Id.equal)
        ? [] : [p]
    );
  let print = Printer.of_segment(~holes="", ~concave_holes="");
  let written = print(without(formatted(~root, written)));
  let missing = print(formatted(~root, missing));
  String.equal(written, missing)
    ? None
    : Some(
        Broken.text(~without=gone, tokens)
        ++ "\nwith each `;`:\n"
        ++ written
        ++ "\nwithout some:\n"
        ++ missing,
      );
};

let format_law =
  holds(
    ~aims=[reformatted, mixed],
    ~quick=4,
    ~count=1500,
    ~differs=formats_otherwise,
    "Format lays out members alike, with each `;` and without some",
  );

/* the smallest of each kind, and where the opener goes */
let openers: list((string, Sort.t, string, string)) = [
  ("over a `;`", Exp, "1;\n2)", "(1;\n2)"),
  ("over a `;` in a list", Exp, "1; 2]", "[1; 2]"),
  ("over an `in` on its line", Exp, "let x = 1 in 2)", "(let x = 1 in 2)"),
  (
    "over an `in`, to a list's start",
    Exp,
    "let x = 1 in x, 2]",
    "[let x = 1 in x, 2]",
  ),
  ("not over a line's `let`", Exp, "let x = 1 in\n2)", "let x = 1 in\n(2)"),
  (
    "over the second `let` of a line, not the first",
    Exp,
    "let x = 1 in let y = 2 in\n3)",
    "let x = 1 in (let y = 2 in\n3)",
  ),
  (
    "over a line's `let` that the `case` of the rules below takes in",
    Exp,
    "2;\ncase 2\n\nlet y = 3 in 1\n| _ => 4 )",
    "(2;\ncase 2end\n\ncaselet y = 3 in 1\n| _ => 4end )",
  ),
];

/* compared without the spaces, which an inserted word has none of */
let completes = (~root, seg, want) => {
  let squash = String.filter(~f=c => !Char.is_whitespace(c));
  check(
    string,
    "alike",
    "",
    String.concat(~sep="\n", completion(~root, seg)),
  );
  let got = CanonicalCompletion.complete_items(~sort=root, seg);
  check(
    string,
    "completed",
    squash(want),
    squash(Printer.of_segment(~holes="?", got.completed_seg)),
  );
};

let opener_case = ((name, root, src, want)) =>
  test_case("a lost opener: " ++ name, `Quick, () =>
    completes(~root, typed(~root, src), want)
  );

/* the opener of a member deleted: it goes back into its own member, not over
   the `;` that ends the one above */
let member_openers = [
  ("let a = [1];\n", "test", " 1 == 1 end;\nlet b = 2"),
  ("let a = 1; ", "test", " 1 == 1 end; let b = 2"),
  ("let a = 1;\n", "module", " N = { let c = 1 };\nlet b = 2"),
  ("let a = 1;\n", "case", " 2 | 1 => 2 end;\nlet b = 2"),
  ("let a = 1;\n", "(", "2 + 1);\nlet b = 2"),
  ("let a = 1;\n", "let", " b = (let c = 2 in\n  c);\n3"),
];

let member_case = ((above, opener, below)) =>
  test_case(
    "a member's lost opener: " ++ opener ++ below,
    `Quick,
    () => {
      let tokens = Broken.(word(above) @ delim(opener) @ word(below));
      completes(
        ~root=Mod,
        Broken.deleted(~root=Mod, tokens, [1]),
        Broken.text(tokens),
      );
    },
  );

/* a member that lost its `let` too: the bracket stays in its definition */
let member_two_case =
  test_case("a member's two lost openers", `Quick, () =>
    completes(
      ~root=Mod,
      Broken.deleted(
        ~root=Mod,
        Broken.(
          word("let a = 1;\n")
          @ delim("let")
          @ word(" b = ")
          @ delim("(")
          @ word("let c = 2 in\n  c);\n3")
        ),
        [1, 3],
      ),
      "let a = 1;\nlet b = let c = 2 in\n  (c);\n3",
    )
  );

/* where a level must not be cut, or not without what follows the cut: each
   program with the delimiters deleted from it, and what completion makes of
   the rest */
let cuts =
  Broken.[
    (
      "a `let` without its body before a member",
      Sort.Mod,
      word("let a = let y = 2 in let z = y in ")
      @ delim("z")
      @ word(";\nlet b = 1;"),
      "let a = let y = 2 in let z = y in ?;\nlet b = 1;?",
    ),
    (
      "a bracket before a `let`, its body on the next line",
      Exp,
      word("let y = 1 in fun x -> (let x = x in\n 2") @ delim(")"),
      "let y = 1 in fun x -> (let x = x in\n 2)",
    ),
    (
      "a bracket before a member's `let`",
      Mod,
      word("1;\n  (let x = 1 in x") @ delim(")") @ word(";\nlet b = 2;"),
      "1;\n  (let x = 1 in x);\nlet b = 2;?",
    ),
    (
      "a `let` without its `in` in a member's chain",
      Mod,
      word("let a = let y = 1 in let x = 2 ")
      @ delim("in")
      @ word(" let z = 3 in z;\nlet b = 1;"),
      "let a = let y = 1 in let x = 2 in let z = 3 in z;\nlet b = 1;?",
    ),
    (
      "rules without `case` and `end`",
      Exp,
      delim("case") @ word(" 1 | A => 2 ") @ delim("end"),
      "case 1 | A => 2 end",
    ),
    (
      "rules without `case` and `end`, in a member's bracket",
      Mod,
      word("let a = (")
      @ delim("case")
      @ word(" 1 | A => 2 | B => 3 ")
      @ delim("end")
      @ word(");"),
      "let a = (case 1 | A => 2 | B => 3 end);?",
    ),
    (
      "rules without `case` and `end`, which take all of the level",
      Exp,
      word("let x = 1 in\n")
      @ delim("case")
      @ word(" x | A => 2; 3 ")
      @ delim("end")
      @ word("; 4"),
      "case let x = 1 in x | A => 2; 3; 4 end",
    ),
    (
      "an unfinished form before, which ends at the line of a lost opener",
      Mod,
      delim("test")
      @ word(" ")
      @ delim("let")
      @ word(" y = x in 2; let x = 2 in\n  1 end;"),
      "let y = x in 2; let x = 2 in test 1 end;?",
    ),
    (
      "rules without `case`, whose `end` closes another form's rest",
      Exp,
      delim("case") @ word(" 1 | 2 => 3 end);\n\n1"),
      "case 1 | 2 => (case 3 end);\n\n1 end",
    ),
    (
      "rules without `case` and `end` before a `}` without its `{`",
      Exp,
      word("let b = ")
      @ delim("case")
      @ word(" 1 | A => 2 ")
      @ delim("end")
      @ word("} in\n")
      @ delim("fun")
      @ word(" x -> 2"),
      "let b = {case 1 | A => 2 end} in\nfun x -> 2",
    ),
    (
      "rules without `case` in a module without its `}`",
      Exp,
      word("module M = { ")
      @ delim("case")
      @ word(" 1 | A => 2 in\n  module"),
      "module M = { case 1 | A => 2 end} in\n  module?=?in?",
    ),
  ];
let cut_case = ((name, root, tokens, want)) =>
  test_case("a cut: " ++ name, `Quick, () =>
    completes(
      ~root,
      Broken.deleted(~root, tokens, Broken.delimiters(tokens)),
      want,
    )
  );

/* the `1 +` that a new `let` above it took into its pattern ends at the next
   member, though it is an operator before a member only once it is read as an
   expression again */
let opened_case =
  test_case("a member's name typed above an open operator", `Quick, () =>
    completes(
      ~root=Mod,
      typed(~root=Mod, "let a\n1 + let b = 2;"),
      "let a = ?;\n1 + ?; let b = 2;?",
    )
  );

/* what one form's closer lets the next pass read: the second form that is open
   goes on past the blank line, the hole or the line that the first ended at */
let reaching = [
  ("a blank line", "test (1;\n    x\n\n  ;2", "test (1;\n    x\n)\n  ;2end"),
  ("a blank line, to an argument", "(1 in\n\n(2)", "(1 in?)\n\n(2)"),
  (
    "a line, to an argument",
    "(1; let y = 2 in\n(x)",
    "(1; let y = 2 in?)\n(x)",
  ),
  (
    "a line, the open forms further up",
    "module M = {\n  fun x  x;\n  let y = 1;\n in\n(2)",
    "module M = {\n  fun x  ->x;\n  let y = 1;?\n} in\n(2)",
  ),
];
let reaching_case = ((name, src, want)) =>
  test_case("open forms over " ++ name, `Quick, () =>
    completes(~root=Exp, typed(~root=Exp, src), want)
  );

/* a member that is a chain over some lines ends as a whole: its last part is
   not read as a member that starts on its own line */
let chain_case =
  test_case("a member's chain, its last part unfinished", `Quick, () =>
    completes(
      ~root=Mod,
      typed(~root=Mod, "let a = let y = 1 in\n  let z = 2 in (x;\n  "),
      "let a = let y = 1 in\n  let z = 2 in (x;?)\n  ",
    )
  );

/* where an `else` goes depends on the whole chain: there is a second gap in its
   last part, or a rule, so the first one is not sure to be the place */
let chain_gaps_case = ((name, src, want)) =>
  test_case("an `else` missing in a chain " ++ name, `Quick, () =>
    completes(~root=Mod, typed(~root=Mod, src), want)
  );
let chain_gaps = [
  (
    "with two gaps",
    "if x then 2 let y = 1 in 2 x;",
    "if x then 2 let y = 1 in 2 x;?else?",
  ),
  (
    "with a rule",
    "let b = if x then 1 let y = 2 in 1 | A => 1;",
    "let b = if x then 1 let y = 2 in 1 | A => 1;?else?",
  ),
];

/* two forms are open, so completion reads the item twice: both times it starts
   on a line indented by 3, though the item itself starts after an `in` */
let indented_line_case =
  test_case("two open brackets on an indented line", `Quick, () =>
    completes(
      ~root=Exp,
      typed(~root=Exp, "   let a = 1 in (let b = (2\n  3"),
      "   let a = 1 in (let b = (2) in ?)\n  3",
    )
  );

/* an `in` goes where the member lacks an operator, though the next member
   lacks one too */
let next_gap_case =
  test_case("an `in` missing before a member with a gap", `Quick, () =>
    completes(
      ~root=Mod,
      typed(~root=Mod, "let a = let y = 1  2; 2\n  1;"),
      "let a = let y = 1  in 2; 2\n  1;?",
    )
  );

/* a blank line before a rule does not end the `case` that the rule can belong
   to: of nested ones the innermost that its indentation allows */
let blank_lines = [
  (
    "",
    Sort.Exp,
    "case 1\n\n| 1 => 7\n| _ => 3",
    "case 1\n\n| 1 => 7\n| _ => 3end",
  ),
  (
    ", and one between the rules",
    Exp,
    "case 1\n\n| 1 => 7\n\n\n| _ => 3",
    "case 1\n\n| 1 => 7\n\n\n| _ => 3end",
  ),
  (
    ", after another unfinished form",
    Exp,
    "fun x  fun x -> 1;\n\n1; case 2\n\n| 1 => 2 ",
    "fun x->  fun x -> 1;\n\n1; case 2\n\n| 1 => 2end ",
  ),
  (
    ", in a member",
    Mod,
    "let a = case 1\n\n  | 1 => 7\n\n  | _ => 3\n2;",
    "let a = case 1\n\n  | 1 => 7\n\n  | _ => 3end;\n2;?",
  ),
  (
    ", in a nested `case`",
    Exp,
    "case 1\n| 1 =>\n  case 2\n\n  | 3 => 4\n\n| _ => 5",
    "case 1\n| 1 =>\n  case 2\n\n  | 3 => 4end\n\n| _ => 5end",
  ),
  (
    ", in a nested `case` on its rule's line",
    Exp,
    "case 1\n| 1 => case 2\n  | 3 => 4\n\n| _ => 5",
    "case 1\n| 1 => case 2\n  | 3 => 4end\n\n| _ => 5end",
  ),
];
let blank_line_case = ((name, root, src, want)) =>
  test_case("a blank line before a `case`'s rules" ++ name, `Quick, () =>
    completes(~root, typed(~root, src), want)
  );

/* a grout whose neighbours were molded anew since is not kept where it no longer
   fits: `+` starts a sum in a type, so an operator goes before it there, and as
   an expression's it lacks its operand */
let regrouted =
  test_case(
    "a grout that no longer fits is replaced",
    `Quick,
    () => {
      let seg = typed(~root=Exp, "1 i + 2");
      let concave = Nib.Shape.concave();
      let again =
        List.map(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Grout(g) =>
            Piece.Grout({
              ...g,
              shape: Concave,
            })
          | Tile(_)
          | Secondary(_)
          | Projector(_) => p
          }
        )
        |> Segment.regrout((concave, concave));
      /* on either side of a space */
      let text = seg =>
        Printer.of_segment(~holes="?", ~concave_holes="~", seg)
        |> String.filter(~f=c => !Char.equal(c, ' '));
      check(string, "regrouted", text(seg), text(again));
    },
  );

/* a space typed where the editor puts a grout is owed until the grout goes,
   here for a `=`. A program is read after every key, and the completion of
   `type T` has no use for the grout */
let owed_space =
  test_case(
    "reading a program keeps the space the editor owes",
    `Quick,
    () => {
      let typed =
        List.fold_left(
          ["T", " ", "="],
          ~init=
            Session.act(
              ~root=Exp,
              Zipper.unzip(typed(~root=Exp, "type 2")),
              Move(Point(Util.Point.mk(~row=0, ~col=5), None)),
            ),
          ~f=(z, key) => {
            let z = Session.act(~root=Exp, z, Insert(key));
            ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp));
            z;
          },
        );
      check(string, "typed", "type T =2", Session.show(typed));
    },
  );

/* edits after which an item alone was read otherwise than in its member */
let edits = [
  (
    "a folded member after an unfinished type",
    "type T\ny",
    (1, 1),
    [Action.Project(SetIndicated(Specific(Fold)))],
  ),
  (
    "a `let` typed before the `in` of another, in a member's chain",
    "let b = let y = 1 in let x = 2 in 3;\nlet a = 1;",
    (0, 31),
    List.map(~f=c => Action.Insert(c), ["l", "e", "t", " ", "c"]),
  ),
  (
    "a bracket typed before a chain's last line",
    "let b = let y = 1 in let x = 2 in\n  x;",
    (1, 1),
    [Insert("[")],
  ),
  (
    "a member's `let` deleted into the slot of an `in`",
    "let b = let y = 1 in\n  let x = 2 in 1;\nlet a = 1;",
    (2, 1),
    List.init(3, ~f=_ => Action.Destruct(Local(Left, ByChar))),
  ),
  (
    "a member's `=` deleted, so that it takes that of the `let` after it",
    "let a = let y = 1;\n  1 in\n  2;",
    (0, 10),
    List.init(4, ~f=_ => Action.Destruct(Local(Left, ByChar))),
  ),
  (
    "a `let` typed before a name in a module's signature",
    "module N : { let a : Int; type T = Int } = { let c = 1 };",
    (0, 17),
    List.map(~f=c => Action.Insert(c), ["l", "e", "t", " "]),
  ),
  (
    "a bracket deleted with what is before it, which leaves a hole",
    "let a = [1;\n    let y = 2 in\n\n  1];",
    (3, 4),
    List.init(2, ~f=_ => Action.Destruct(Local(Left, ByChar))),
  ),
];

/* the end of a module deleted, key by key: its members stay its members, with a
   `;` missing after the first too */
let deleted_end_case =
  test_case(
    "the end of a module deleted",
    `Quick,
    () => {
      let z =
        List.fold_left(
          [
            Action.Move(Point(Util.Point.mk(~row=4, ~col=4), None)),
            ...List.init(4, ~f=_ => Action.Destruct(Local(Left, ByChar))),
          ],
          ~init=
            Zipper.unzip(
              CorpusUtil.seg_of(
                "module Shop = {\n  let price = 3\n  test price == 3 end;\n  let count = price\n} in\nShop.count",
              ),
            ),
          ~f=(z, a) =>
          Session.act(~root=Exp, z, a)
        );
      let seg = MakeTerm.semantic_source(z);
      check(
        string,
        "alike",
        "",
        String.concat(~sep="\n", completion(~root=Exp, seg)),
      );
      check(
        list(option(string)),
        "members",
        [Some("price"), None, Some("count")],
        members_of(
          term(
            ~root=Exp,
            CanonicalCompletion.complete_items(~sort=Exp, seg),
          ),
        ),
      );
    },
  );

let after_edit = (~root, source, (row, col), keys) =>
  List.fold_left(
    [Action.Move(Point(Util.Point.mk(~row, ~col), None)), ...keys],
    ~init=Zipper.unzip(source),
    ~f=Test_Editing.act_exn(~root, ~statics=CachedStatics.empty),
  )
  |> MakeTerm.semantic_source;

let edit_case = (~root=Sort.Mod, (name, program, (row, col), keys)) =>
  test_case(
    name,
    `Quick,
    () => {
      let source =
        after_edit(
          ~root,
          CorpusUtil.seg_of(~root, program),
          (row, col),
          keys,
        );
      check(
        string,
        "alike",
        "",
        String.concat(~sep="\n", completion(~root, source)),
      );
    },
  );

/* A selection of just the opener, wrapped in brackets, can separate
   the remaining shards (TypesByDefinition seed 13656694). */
let split_let =
  test_case(
    "supply one let for a separated = and in",
    `Quick,
    () => {
      let seg =
        switch (CorpusUtil.seg_of("let x = 1 in x")) {
        | [Tile(t), ...rest] => List.tl_exn(Tile.disassemble(t)) @ rest
        | _ => fail("expected a let")
        };
      check(list(string), "alike", [], completion(~root=Exp, seg));
      let r = CanonicalCompletion.complete_items(~sort=Exp, seg);
      check(
        list(list(int)),
        "existing shards",
        [[1, 2]],
        List.map(r.shard_records, ~f=r => r.original_shards),
      );
    },
  );

/* Reusing the same pieces in a different context must give a cold completion. */
let changed_context = (~root, before, after) => {
  ignore(CanonicalCompletion.complete_items(~sort=root, before));
  check(
    list(string),
    "completion after changing context",
    [],
    Session.cached(~root, after, ()),
  );
};

let changed_indent = () => {
  let root = Sort.Exp;
  let seg = typed(~root, "1; (1\n  1");
  let spaces =
    List.init(3, ~f=_ => Piece.Secondary(Secondary.mk_space(Id.mk())));
  changed_context(~root, seg, spaces @ seg);
};

let changed_neighbor = () => {
  let root = Sort.Mod;
  let seg = typed(~root, "(1\n1");
  let first = List.take_while(seg, ~f=p => !Piece.is_linebreak(p));
  changed_context(~root, first, seg);
};

/* A member needs a separator after a missing operand. A let-in can
   supply the operand itself. Test both with the closing brace absent. */
let new_members = () =>
  List.iter(
    [
      (Sort.Exp, "{+\n let", "{?+?;\n let?=?}"),
      (Mod, "(\n{+\n let", "(?);\n{?+?;\n let?=?}"),
      (Mod, "{1+\n let x=1 in x", "{1+\n let x=1 in x}"),
      (Mod, "{1+\n type T=Int", "{1+?;\n type T=Int}"),
      (Exp, "{1+\n module M={}", "{1+?;\n module M={}}"),
    ],
    ~f=((root, src, want)) => {
      let source = typed(~root, src);
      let items = CanonicalCompletion.complete_items(~sort=root, source);
      check(list(string), src, [], completion(~root, source));
      check(
        string,
        src,
        want,
        Printer.of_segment(
          ~holes="?",
          ~concave_holes="~",
          items.completed_seg,
        ),
      );
    },
  );

/* A closer below a completed binder belongs on its own line, even
   when another item follows the closer. */
let opener_line = () => {
  let source = typed(~root=Exp, "let=in\n);\n");
  let whole = CanonicalCompletion.complete_segment_deep(~sort=Exp, source);
  let items = CanonicalCompletion.complete_items(~sort=Exp, source);
  let show = Printer.of_segment(~holes="?", ~concave_holes="~");
  let want = "let?=?in\n(?);\n?";
  Test_CompletionItems.check_parity("unaffected binder", source);
  check(string, "whole opener line", want, show(whole.completed_seg));
  check(string, "item opener line", want, show(items.completed_seg));
  check(
    bool,
    "opener chip points to that line",
    true,
    Poly.equal(
      items.insertions,
      CanonicalCompletion.derive_insertions(
        ~original=source,
        ~records=whole.shard_records,
        whole.completed_seg,
      ),
    ),
  );
};

/* The zipper owes a space before 2. A preview cannot spend it. Accepting
   completion removes the hole and gives back exactly that space. */
let reserved_space = () => {
  let root = Sort.Exp;
  let z = Zipper.unzip(typed(~root, "2"));
  let at = Action.Move(Point(Util.Point.mk(~row=0, ~col=0), None));
  let keys = Test_Editing.string_to_ltr_actions("type T ");
  let z =
    List.fold([at, ...keys], ~init=z, ~f=(z, k) =>
      Session.act(~root, z, k)
    );
  let source = MakeTerm.semantic_source(z);
  let show = Printer.of_segment(~holes="?", ~concave_holes="~");
  let preview = CanonicalCompletion.complete_items(~sort=root, source);
  check(string, "preview", "type T=?in2", show(preview.completed_seg));
  check(
    string,
    "accepted",
    "type T=?in 2",
    show(CanonicalCompletion.materialize_all(~sort=root, source)),
  );
  check(list(string), "the previews agree", [], completion(~root, source));
};

/* A chain with a missing operand gets one separator at its end.
   Its ID is the same on either side of a cut. */
let chain_separator = () =>
  List.iter(
    [
      "let=let=(\nlet=",
      "module[\nlet=",
      "let f=let g=let p=1 in {\nlet z=1",
      "let=in+\nlet=",
      "let=in +\nlet=",
      "let=in let=in +\nlet a=1",
      "type=in +\nmodule A={}",
    ],
    ~f=src => {
      let source = typed(~root=Mod, src);
      let whole = Test_CompletionItems.whole_preview(~sort=Mod, source);
      let ids = ps =>
        List.map(EditingPrelude.find_tiles(Tile.is_semi, ps), ~f=t => t.id);
      check(
        int,
        "one missing separator",
        1,
        List.length(ids(whole.completed_seg)),
      );
      check(list(string), src, [], completion(~root=Mod, source));
    },
  );

/* A member boundary survives another pass. Otherwise the next line
   can turn into an application or get swallowed by a missing equals. */
let unfinished_beside = () => {
  let check_member = (src, expected) => {
    let source = typed(~root=Mod, src);
    let items = CanonicalCompletion.complete_items(~sort=Mod, source);
    check(
      list(string),
      "whole and items",
      [],
      completion(~root=Mod, source),
    );
    check(
      string,
      "two members before the last",
      expected,
      Printer.of_segment(~holes="?", items.completed_seg),
    );
  };
  check_member("[(\nmodule[\nlet=", "[(?)];\nmodule[?]=?;\nlet?=?");
  check_member("([\nmodule[;\nlet=", "([?]);\nmodule[?]=?;\nlet?=?");
  check_member("((\n(\n1", "((?));\n(?);\n1");
  check_member("[[\n(\nlet=", "[[?]];\n(?);\nlet?=?");
};

/* A single unfinished line can need two separators. Their IDs
   must be distinct whichever boundary is discovered first. */
let two_boundaries = () =>
  List.iter(
    ["let let=let=1", "let let=1\nlet=", "let module A=1\nlet="],
    ~f=src => {
      let source = typed(~root=Mod, src);
      let items = CanonicalCompletion.complete_items(~sort=Mod, source);
      let semis =
        EditingPrelude.find_tiles(Tile.is_semi, items.completed_seg);
      check(int, src, 2, List.length(semis));
      check(list(string), src, [], completion(~root=Mod, source));
    },
  );

/* A bare blank line closes the case between the two line breaks,
   even if the preceding binder ended an item. */
let end_between_lines = () =>
  List.iter(
    ["let", "type"],
    ~f=head => {
      let src = "case 1\n|1=>" ++ head ++ "=in\n\n1";
      let source = typed(~root=Exp, src);
      let items = CanonicalCompletion.complete_items(~sort=Exp, source);
      check(list(string), src, [], completion(~root=Exp, source));
      check(
        string,
        "end on its own line",
        "case 1\n|1=>" ++ head ++ "?=?in?\nend~\n1",
        Printer.of_segment(
          ~holes="?",
          ~concave_holes="~",
          items.completed_seg,
        ),
      );
    },
  );

/* Keep spaces, comments and both kinds of holes visible when the
   position of a closer matters as much as the term. */
let exact_preview = (~root, ~edit=?, text, expected) => {
  let source = typed(~root, text);
  let source =
    switch (edit) {
    | Some((at, keys)) => after_edit(~root, source, at, keys)
    | None => source
    };
  let items = CanonicalCompletion.complete_items(~sort=root, source);
  check(list(string), text, [], agrees_with_whole(~root, source, items));
  check(
    string,
    text,
    expected,
    Printer.of_segment(~holes="?", ~concave_holes="~", items.completed_seg),
  );
};

/* A type left open above a list cannot give the list a type
   slot. A whole read used to agree on the same misplaced closer. */
let molded_below = () => {
  let src = "x=type T=(\nlet=[(1";
  check(
    list(string),
    src,
    [],
    completion(~root=Mod, typed(~root=Mod, src)),
  );
  exact_preview(
    ~root=Mod,
    "let a=type T=(\nlet b=[1,(2",
    "let a=type T=(?)in?;\nlet b=[1,(2)]",
  );
};

/* A continuing opener to the left of its member cannot swallow
   the next member or a separator on the following line. */
let continuing_opener = () => {
  let preview = exact_preview(~root=Mod);
  preview(
    "module M={\n  let b=if x then 1 2\n(\n  let c=1\n}",
    "module M={\n  let b=if x then 1 else2\n(?);\n  let c=1\n}",
  );
  preview(
    "  let b=[1\n(\n  let c=1\n  let d=1",
    "  let b=[1\n(?)];\n  let c=1~\n  let d=1",
  );
};

/* The two line breaks of a blank line straddle the closer, even
   when the member cut has already separated them. */
let blank_member_line = () => {
  let check_break = exact_preview(~root=Mod);
  let open_case = "case 1\n| _ => 1";
  check_break(open_case ++ "\n\nx", open_case ++ "\nend;\nx");
  check_break(open_case ++ "\nx", open_case ++ "end;\nx");
  check_break(open_case ++ "\n", open_case ++ "end\n");
  check_break(
    "module M = {\n  type T = Int \n\nlet x = 1",
    "module M = {\n  type T = Int \n};\nlet x = 1",
  );
};

/* A multiline closer can follow spaces or a comment that fall
   across an item boundary. */
let trailing_comment = () => {
  let check_closer = exact_preview(~root=Exp);
  List.iter(
    [" ", " # c #"],
    ~f=tail => {
      let body = "case 1\n| _ => let x = 1 in";
      check_closer(body ++ tail ++ "\nx", body ++ "?" ++ tail ++ "end~\nx");
      let body = "if true then\n  1;";
      check_closer(body ++ tail ++ "\n2", body ++ "?" ++ tail ++ "else\n2");
    },
  );
};

/* Closing a signature can turn the next word into an incomplete
   binder. It gets its delimiters without asking for completion twice. */
let newly_open = () => {
  let check = exact_preview(~root=Exp);
  check(":{\nlet", "?:{?}~\nlet?=?in?");
  check("1:{\nmodule", "1:{?}~\nmodule?=?in?");
  check("1:{let x:T\nlet y", "1:{let x:T}~\nlet y=?in?");
};

/* A missing operator before the spaces on a new line cannot
   move that line out of its module. */
let indent_after_gap = () => {
  let root = Sort.Mod;
  let text = "{\n let x= 1";
  let send = Test_Editing.act_exn(~root, ~statics=CachedStatics.empty);
  let edit = remove => {
    let zipper_init =
      List.fold(
        [
          Action.Move(Point(Util.Point.mk(~row=1, ~col=6), None)),
          remove,
          Insert("2"),
        ],
        ~init=Zipper.unzip(typed(~root, text)),
        ~f=send,
      );
    /* Supply the indentation so the test observes the same source
       even if Enter would have indented this line differently. */
    let source =
      Test_TypingOrder.typed_zipper(~zipper_init, "\n", ~root)
      |> Option.value_exn
      |> MakeTerm.semantic_source;
    let items = CanonicalCompletion.complete_items(~sort=root, source);
    check(list(string), text, [], agrees_with_whole(~root, source, items));
    switch (items.completed_seg) {
    | [Tile(t)] when Tile.has_label(t, ["{", "}"]) =>
      let ones =
        EditingPrelude.find_tiles(
          t => Tile.has_label(t, ["1"]),
          List.concat(t.children),
        );
      check(int, "the 1 stays inside the braces", 1, List.length(ones));
    | _ => fail("content escaped the module")
    };
  };
  edit(Select(Resize(Local(Right, ByChar))));
  edit(Destruct(Local(Right, ByChar)));
};

/* An in at the end of an unfinished member still supplies the
   context for the next line, unless it starts a new member. */
let trailing_in = () => {
  let check = exact_preview(~root=Mod);
  check("let:(a b in\ny=", "let?:(a) =b in\ny=?");
  check("let x:(a b in\ny=1", "let x:(a) =b in\ny=1");
  check("let x:(a b in\nlet y=1", "let x:(a) =b in?;\nlet y=1");
};

/* A prefix can close the case before its rule. A newly bare
   rule can reach all the way back over the preceding statement. */
let exposed_rule = () =>
  List.iter(["e", "en"], ~f=prefix =>
    exact_preview(
      ~root=Exp,
      ~edit=((1, 0), Test_Editing.string_to_ltr_actions(prefix)),
      "1;case 1\n\n|1=>1",
      "case1;case 1\nend\n|1=>1end",
    )
  );

/* Reclaiming a binding's equals gives its value an expression
   slot, even when only a sibling still needs a delimiter. */
let reclaimed_equal = () =>
  List.iter([(Sort.Mod, ""), (Exp, " in 0")], ~f=((root, tail)) =>
    exact_preview(
      ~root,
      ~edit=(
        (0, 19),
        List.init(4, ~f=_ => Action.Destruct(Local(Right, ByChar))),
      ),
      "module M={case 1|1=>let y=1 in 1 end;(}" ++ tail,
      "module M={case 1|1=>let y=1 in 1 end;(?)}" ++ tail,
    )
  );

/* A loose infix in must keep both operands together, even when
   the next member has lost an opener on the same line. */
let member_wall = () =>
  exact_preview(
    ~root=Mod,
    ~edit=(
      (0, 9),
      List.init(2, ~f=_ => Action.Destruct(Local(Right, ByChar))),
    ),
    "a in b=1;let=",
    "a in b=1;lett=?",
  );

let tests = (
  "CompletionLaw",
  List.map(~f=opener_case, openers)
  @ List.map(~f=member_case, member_openers)
  @ List.map(~f=cut_case, cuts)
  @ List.map(~f=edit_case(~root=Mod), edits)
  @ List.map(~f=chain_gaps_case, chain_gaps)
  @ List.map(~f=blank_line_case, blank_lines)
  @ List.map(~f=reaching_case, reaching)
  @ [
    edit_case(
      ~root=Exp,
      (
        "An in reclaims an equals across a blank line",
        "let x = let y = 1 in\n\nlet x = x in 1;\nlet y = x in\n  1 in 2",
        (0, 2),
        [Insert("(")],
      ),
    ),
    member_two_case,
    opened_case,
    chain_case,
    indented_line_case,
    next_gap_case,
    deleted_end_case,
    split_let,
    regrouted,
    owed_space,
  ]
  @ law
  @ one_edit_law
  @ kept_law
  @ members_law
  @ loaded_law
  @ format_law
  @ [
    test_case("indentation changes before the item", `Quick, changed_indent),
    test_case("another member follows the item", `Quick, changed_neighbor),
    test_case("members of a just-closed module", `Quick, new_members),
    test_case(
      "opener after a line break and before a cut",
      `Quick,
      opener_line,
    ),
    test_case("only Tab redeems a reserved space", `Quick, reserved_space),
    test_case("separator belongs to the chain", `Quick, chain_separator),
    test_case("end between line breaks", `Quick, end_between_lines),
    test_case("end a member once", `Quick, unfinished_beside),
    test_case("several missing separators", `Quick, two_boundaries),
    test_case(
      "a list below an open type still holds values",
      `Quick,
      molded_below,
    ),
    test_case("a blank line ends a member", `Quick, blank_member_line),
    test_case(
      "a multiline closer after trailing comments",
      `Quick,
      trailing_comment,
    ),
    test_case("one pass finishes a newly exposed binder", `Quick, newly_open),
    test_case(
      "a missing operator has no indentation",
      `Quick,
      indent_after_gap,
    ),
    test_case(
      "a written in takes the following expression",
      `Quick,
      trailing_in,
    ),
    test_case(
      "a prefix closes the case before its rule",
      `Quick,
      exposed_rule,
    ),
    test_case(
      "reclaiming an equals also changes its child sort",
      `Quick,
      reclaimed_equal,
    ),
    test_case("a loose in keeps both operands together", `Quick, member_wall),
    test_case(
      "a continuing opener stays inside its member",
      `Quick,
      continuing_opener,
    ),
  ],
);

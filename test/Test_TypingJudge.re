open Haz3lcore;
open Language;

/* A finished program that was edited is the program that its text says. The
   judge of what a text says is the parser of files, Menhir's, which shares
   nothing with the typing code. Test_TypingOrder compares with the same text
   typed from left to right, where a mistake made in both ways is not seen. */

module Order = Test_TypingOrder;

/* --- The property --- */

/* What the text says, or None if it is no finished program */
let program_of = (text: string): option(Exp.t) =>
  Test_MenhirFuzz.menhir_parse(text);

/* The editor holds the program: no form lacks a delimiter, no delimiter is
   left over, and the term is the program's, up to parentheses. */
let holds = (program: Exp.t, z: Zipper.t): bool => {
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  Segment.deep_tile_complete(seg)
  && Test_MenhirFuzz.equal_terms(
       program,
       MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
     );
};

/* Who says what the program is. The file parser and typing from left to right
   agree on nearly every text. Where they do not, or the file parser refuses a
   text that can be typed, as `let x = y = 1 in 2`, that is a matter of the text
   and not of the edits: the judge is then the text typed from left to right. */
type judge =
  | File
  | Typed_other_than_file
  | Typed_refused_by_file;

type verdict =
  | Unfinished
  | Held(judge)
  | Other_program(judge);

let term_of = (seg: Segment.t): Exp.t =>
  MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Exp).term;

/* Reading a text takes long, and most texts of a history are plainly
   unfinished: a bracket or an `if` has no partner. */
let may_be_finished = (text: string): bool => {
  let words = Order.tokens_of(text);
  let count = w => List.count(words, ~f=String.equal(w));
  List.for_all(
    [
      ("(", ")"),
      ("[", "]"),
      ("{", "}"),
      ("if", "then"),
      ("then", "else"),
    ],
    ~f=((a, b)) =>
    count(a) == count(b)
  );
};

/* A finished reading also needs an operator between operands. Asking
   the term alone misses a word in that place inside a derivation. */
let is_finished = (typed: Segment.t, term: Exp.t): bool => {
  let is_broken = (term: Exp.term) =>
    switch (term) {
    | MultiHole(_)
    | Invalid(_) => true
    /* only what is wrong with the text itself is asked for */
    | _ => false
    };
  let read = Order.reading(typed);
  Reading.is_finished(read)
  && List.is_empty(read.holes)
  && !Programs.has(is_broken, term);
};

let is_program = (text): bool =>
  Option.is_some(program_of(text))
  || may_be_finished(text)
  && {
    let typed = Order.read_whole(text);
    is_finished(typed, term_of(typed));
  };

/* If the text reads as a finished program, the editor holds exactly that. */
let judge = (z: Zipper.t): verdict => {
  let text = Order.print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  let by_typing = judge => {
    let typed = Order.read_whole(text);
    let program = term_of(typed);
    !is_finished(typed, program)
      ? Unfinished : holds(program, z) ? Held(judge) : Other_program(judge);
  };
  switch (program_of(text)) {
  | Some(program) when holds(program, z) => Held(File)
  | Some(program) =>
    holds(program, Zipper.unzip(Order.read_whole(text)))
      ? Other_program(File) : by_typing(Typed_other_than_file)
  | None =>
    may_be_finished(text) ? by_typing(Typed_refused_by_file) : Unfinished
  };
};

/* --- Histories --- */

/* A word, space or symbol of some moment of the history, by its number */
type word = {
  id: int,
  text: string,
};

type removal =
  | Backspace
  | Delete
  | Cut;

/* Words are named by their ids, so that an edit still says something when a
   word or an edit before it is left out. */
type edit =
  | Add(Order.entry, list(int))
  | Remove(removal, list(int))
  /* Cut the first of each pair and paste them as the second ones. */
  | Move(list((int, int)))
  | Copy(list((int, int)))
  /* Select from after the first to before the second, and type the first. */
  | Wrap(int, int)
  /* Select the first ones, and type or paste the others over them. */
  | Over(Order.entry, list(int), list(int))
  /* Back to what was there so many edits ago */
  | Undo(int);

/* All words there ever are, in their order in the text, and the edits, from the
   empty program on. */
type history = {
  words: list(word),
  edits: list(edit),
};

let text_of = (there: list(word)): string =>
  String.concat(List.map(there, ~f=w => w.text));

/* The text left of the word */
let offset_of = (there: list(word), id): int =>
  List.take_while(there, ~f=w => w.id != id)
  |> List.sum((module Int), ~f=w => String.length(w.text));

/* Each step has the text it should leave and what is there. */
type step = {
  now: string,
  z: Zipper.t,
};

/* One edit: the words after it, and the states after each of its keys */
type stage = {
  edit,
  after: list(word),
  steps: list(step),
};

let single = (edit, after, z): stage => {
  edit,
  after,
  steps: [
    {
      now: text_of(after),
      z,
    },
  ],
};

/* Select, copy as CodeEditable does, delete, and paste at the offset of what is
   left. */
let cut_and_paste = (z, from, until, place) => {
  open Order;
  let z = z |> move_to(from) |> select_until(from, until);
  let copied = Printer.copied(~shown=false, ~holes="", ~concave_holes="", z);
  let cache = Parser.segment_cache^;
  if (copied.is_whole) {
    Parser.set_segment_cache(Some(copied.segment), copied.text);
  };
  Exn.protect(
    ~f=
      () => {
        let cut = perform(z, Destruct(Local(Left, ByChar)));
        (cut, cut |> move_to(place) |> perform(_, Paste(copied.text)));
      },
    ~finally=() => Parser.segment_cache := cache,
  );
};

/* The states after each key of the edit, of which each leaves the words that
   are then there. */
let steps_of = (words, there: list(word), z, edit): list(stage) => {
  let one = (after, steps) => [
    {
      edit,
      after,
      steps,
    },
  ];
  let is_there = id => List.exists(there, ~f=w => w.id == id);
  let among = (ids, w) => List.mem(ids, w.id, ~equal=Int.equal);
  let with_ = ids =>
    List.filter(words, ~f=w => among(ids, w) || is_there(w.id));
  let without = ids => List.filter(there, ~f=w => !among(ids, w));
  /* The first words of `ids` that are next to each other in `line` */
  let run = (ids, line) =>
    List.drop_while(line, ~f=w => !among(ids, w))
    |> List.take_while(~f=among(ids));
  let length = there => String.length(text_of(there));
  let apply = (there, edits) => {
    let before = text_of(there);
    let (_, steps) =
      List.fold(
        edits,
        ~init=((before, z), []),
        ~f=(((text, z), steps), edit) => {
          let more = Order.steps_from(z, text, edit);
          (
            List.last(more) |> Option.value(~default=(text, z)),
            steps
            @ List.map(more, ~f=((now, z)) =>
                {
                  now,
                  z,
                }
              ),
          );
        },
      );
    steps;
  };
  switch (edit) {
  | Add(entry, ids) =>
    let ids = List.filter(ids, ~f=id => !is_there(id));
    let after = with_(ids);
    let run = run(ids, after);
    let after = with_(List.map(run, ~f=w => w.id));
    switch (run) {
    | [] => []
    | [first, ..._] =>
      let at = offset_of(after, first.id);
      let s = text_of(run);
      one(
        after,
        apply(
          there,
          [
            switch (entry) {
            | Typed => Order.Type(at, s)
            | Pasted => Over(Pasted, at, at, s)
            },
          ],
        ),
      );
    };
  | Remove(how, ids) =>
    let run = run(ids, there);
    switch (run) {
    | [] => []
    | [first, ..._] =>
      let from = offset_of(there, first.id);
      let n = length(run);
      let keys = f => List.init(n, ~f);
      one(
        without(List.map(run, ~f=w => w.id)),
        apply(
          there,
          switch (how) {
          | Backspace => keys(i => Order.Key(from + n - i, Left))
          | Delete => keys(_ => Order.Key(from, Right))
          | Cut => [Order.Cut(from, from + n)]
          },
        ),
      );
    };
  | Move(pairs)
  | Copy(pairs) =>
    let pairs =
      List.filter(pairs, ~f=((a, b)) => is_there(a) && !is_there(b));
    let run = run(List.map(pairs, ~f=fst), there);
    let ids = List.map(run, ~f=w => w.id);
    let new_ =
      List.filter_map(ids, ~f=List.Assoc.find(pairs, ~equal=Int.equal));
    let removed =
      switch (edit) {
      | Move(_) => ids
      | Add(_)
      | Remove(_)
      | Copy(_)
      | Wrap(_)
      | Over(_)
      | Undo(_) => []
      };
    let after = List.filter(with_(new_), ~f=w => !among(removed, w));
    switch (run, new_) {
    | ([first, ..._], [new_first, ..._]) =>
      let from = offset_of(there, first.id);
      let until = from + length(run);
      let at = offset_of(after, new_first);
      if (List.is_empty(removed)) {
        one(after, apply(there, [Order.Copied(from, until, at)]));
      } else {
        /* A cut can remove a delimiter without touching any of its letters.
           In `let _=in` it makes `let_`. Check each action on its own. */
        let (cut, pasted) = cut_and_paste(z, from, until, at);
        [
          single(Remove(Cut, removed), without(removed), cut),
          single(Add(Pasted, new_), after, pasted),
        ];
      };
    | _ => []
    };
  | Over(entry, old, ids) =>
    let old = run(old, there);
    let ids = List.filter(ids, ~f=id => !is_there(id));
    let old_ids = List.map(old, ~f=w => w.id);
    let new_ =
      run(ids, List.filter(with_(ids), ~f=w => !among(old_ids, w)));
    let after =
      List.filter(with_(List.map(new_, ~f=w => w.id)), ~f=w =>
        !among(old_ids, w)
      );
    switch (old, new_) {
    | ([first, ..._], [new_first, ..._])
        when offset_of(there, first.id) == offset_of(after, new_first.id) =>
      let from = offset_of(there, first.id);
      let until = from + length(old);
      one(
        after,
        apply(there, [Order.Over(entry, from, until, text_of(new_))]),
      );
    | _ => []
    };
  /* `stages` knows what was there. */
  | Undo(_) => []
  | Wrap(first, last) =>
    let after = with_([first, last]);
    let from = offset_of(after, first);
    switch (List.find(words, ~f=w => w.id == first)) {
    | Some({ text: ("(" | "[" | "{") as opening, _ })
        when
          List.exists(words, ~f=w => w.id == last)
          && !is_there(first)
          && !is_there(last)
          && offset_of(after, last) > from
          + 1 =>
      let until = offset_of(after, last) - 1;
      [
        single(
          edit,
          after,
          Order.(
            z
            |> move_to(from)
            |> select_until(from, until)
            |> perform(_, Insert(opening))
          ),
        ),
      ];
    | Some(_)
    | None => []
    };
  };
};

let text_in = (z: Zipper.t): string =>
  Order.print(Zipper.unselect_and_zip(~erase_buffer=true, z));

/* What the editor makes of the text by itself, as a space beside pasted code, is
   not a fault here: the history ends before it. */
let stages = ({ words, edits }: history): list(stage) => {
  /* `past` has what was there before each edit, latest first. */
  let rec go = (past, there, z, edits) =>
    switch (edits) {
    | [] => []
    | [edit, ...edits] =>
      let actions =
        switch (edit) {
        | Undo(n) =>
          switch (List.nth(past, n - 1)) {
          | Some((there, z)) => [single(edit, there, z)]
          | None => []
          }
        | Add(_)
        | Remove(_)
        | Move(_)
        | Copy(_)
        | Wrap(_)
        | Over(_) => steps_of(words, there, z, edit)
        };
      /* Undo counts the generator's edits even when one takes two actions. */
      let rec record = (before, last, actions) =>
        switch (actions) {
        | [] => go([(there, z), ...past], before, last, edits)
        | [{ after, steps, _ } as action, ...rest] =>
          let expected =
            List.take_while(steps, ~f=({ now, z }) =>
              String.equal(text_in(z), now)
            );
          if (List.length(expected) < List.length(steps)) {
            [
              {
                ...action,
                steps: expected,
              },
            ];
          } else {
            let last =
              Option.value_map(List.last(steps), ~default=last, ~f=s => s.z);
            [action, ...record(after, last, rest)];
          };
        };
      record(there, z, actions);
    };
  go([], [], Zipper.init(), edits);
};

let show_history = ({ words, _ } as history: history): string => {
  let is_after = (id, w) =>
    List.drop_while(words, ~f=w => w.id != id)
    |> List.exists(~f=w' => w'.id == w.id);
  let text = ids =>
    List.filter(words, ~f=w => List.mem(ids, w.id, ~equal=Int.equal))
    |> text_of;
  let show = (there, edit) =>
    switch (edit) {
    | Add(Typed, ids) => Printf.sprintf("type %S", text(ids))
    | Add(Pasted, ids) => Printf.sprintf("paste %S", text(ids))
    | Remove(how, ids) =>
      Printf.sprintf(
        "%s %S",
        switch (how) {
        | Backspace => "Backspace over"
        | Delete => "Delete over"
        | Cut => "select and delete"
        },
        text(ids),
      )
    | Move(pairs) =>
      Printf.sprintf("cut and paste %S", text(List.map(pairs, ~f=fst)))
    | Copy(pairs) =>
      Printf.sprintf("copy and paste %S", text(List.map(pairs, ~f=fst)))
    | Over(entry, old, new_) =>
      Printf.sprintf(
        "select %S and %s %S",
        text(old),
        Poly.equal(entry, Order.Typed) ? "type" : "paste",
        text(new_),
      )
    | Undo(n) => Printf.sprintf("undo %d", n)
    | Wrap(first, last) =>
      Printf.sprintf(
        "select %S and type %S",
        List.drop_while(there, ~f=w => !is_after(first, w))
        |> List.take_while(~f=w => !is_after(last, w))
        |> text_of,
        text([first]),
      )
    };
  List.folding_map(
    stages(history), ~init=[], ~f=(there, { edit, after, _ }) =>
    (after, Printf.sprintf("%s -> %S", show(there, edit), text_of(after)))
  )
  |> String.concat(~sep="\n  ");
};

/* --- Ids --- */

/* History words survive edits by name. Within one word, distinguish
   characters by offset, including repeated symbols such as >>>. */
let forms = (~paste, there: list(word), z) => {
  let origins =
    List.concat_map(there, ~f=w =>
      List.init(String.length(w.text), ~f=i => (w.id, i))
    )
    |> Array.of_list;
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  Order.check_ids(seg);
  Order.tiles_by_place(
    ~paste,
    ~moved=i => Some(origins[i]),
    Order.reading(seg),
  );
};

/* A wrap that divides a form requires distinct IDs inside and outside.
   Continue checking every other form in the same edit. */
let splits_a_form = (after, edit, places) =>
  switch (edit) {
  | Wrap(first, last) =>
    let inside =
      List.drop_while(after, ~f=w => w.id != first)
      |> List.take_while(~f=w => w.id != last);
    let selected = ((chars, _, _)) =>
      List.exists(inside, ~f=w => w.id == fst(List.hd_exn(chars)));
    List.exists(places, ~f=selected) && !List.for_all(places, ~f=selected);
  | Add(_)
  | Remove(_)
  | Move(_)
  | Copy(_)
  | Over(_)
  | Undo(_) => false
  };

let lost_id = (before, now, there, after, edit) =>
  List.find_map(
    before,
    ~f=((places, form: list(Reading.token))) => {
      let old = List.hd_exn(form);
      switch (List.Assoc.find(now, places, ~equal=Poly.equal)) {
      | Some(form: list(Reading.token))
          when
            !Id.equal(List.hd_exn(form).tile, old.tile)
            && !splits_a_form(after, edit, places) =>
        let describe = (token: Reading.token) =>
          Printf.sprintf(
            "%S at %d (%s of %s)",
            token.word,
            token.at,
            String.concat(
              ~sep=",",
              List.map(token.shards, ~f=Int.to_string),
            ),
            String.concat(~sep=" ", Form.label_of(token.form)),
          );
        Some((
          describe(old) ++ " became " ++ describe(List.hd_exn(form)),
          Printf.sprintf("%S -> %S", text_of(there), text_of(after)),
        ));
      | Some(_)
      | None => None
      };
    },
  );

/* Compare one editor action at a time. Several typed keys can change a
   token and change it back. Undo restores the earlier snapshot's IDs. */
let first_lost_id = (~observe=_ => (), history): option((string, string)) =>
  List.folding_map(
    stages(history),
    ~init=([], Zipper.init()),
    ~f=((there, z), { edit, after, steps }) =>
    switch (edit, steps) {
    | (Undo(_), _)
    | (_, []) => (
        (
          after,
          List.last(steps) |> Option.value_map(~default=z, ~f=s => s.z),
        ),
        None,
      )
    /* A quote can cut a stage short. Only the full text has the word
       positions in `after`. */
    | (_, [{ z: z', now }]) when String.equal(now, text_of(after)) =>
      let paste =
        switch (edit) {
        | Add(Pasted, _)
        | Over(Pasted, _, _)
        | Copy(_) => true
        | Add(Typed, _)
        | Over(Typed, _, _)
        | Remove(_)
        | Move(_)
        | Wrap(_)
        | Undo(_) => false
        };
      let now = forms(~paste, after, z');
      observe(List.length(now));
      (
        (after, z'),
        lost_id(forms(~paste, there, z), now, there, after, edit),
      );
    | (_, [_, ..._]) => ((after, List.last_exn(steps).z), None)
    }
  )
  |> List.find_map(~f=Fn.id);

/* --- Completion --- */

/* What runs: the term of the code with all that is missing filled in */
let running = (z: Zipper.t): Exp.t =>
  MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

let accept_all = (z: Zipper.t): Zipper.t =>
  Order.perform(z, ApplyCompletion(All));

/* Even whole tiles can be missing an enclosing form. */
let offer = (z: Zipper.t): option(Segment.t) => {
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let guess =
    CanonicalCompletion.for_editor(~probed=Zipper.manual_ids(z), seg);
  Segment.deep_tile_complete(seg) && List.is_empty(guess.insertions)
    ? None : Some(guess.completed_seg);
};

/* Tab at the caret, as long as it accepts something */
let rec accept_by_tab = (~tries=30, z: Zipper.t): Zipper.t =>
  switch (CompletionQuery.tab_action(z)) {
  | Some(a) when tries > 0 =>
    accept_by_tab(~tries=tries - 1, Order.perform(z, a))
  | Some(_)
  | None => z
  };

/* As it is saved, a hole is a space. */
let saved_text = (z: Zipper.t): string =>
  Printer.of_segment(
    ~holes=" ",
    ~concave_holes=" ",
    Zipper.unselect_and_zip(~erase_buffer=true, z),
  );

type acceptance =
  /* Nothing is missing, or a loose delimiter is left over all the same. */
  | Not_finished
  | Same
  | Another(string);

/* Accepting all that is offered leaves the program that was running: it is the
   term of what is there then, and the one that its text says. */
let accepted_is_running = (~accept, z: Zipper.t): acceptance => {
  let guess = offer(z);
  let accepted = Option.is_some(guess) ? accept(z) : z;
  let text = saved_text(accepted);
  let typed = lazy(Order.read_whole(text));
  /* Both the guess and its acceptance must be complete. Accepting can
     supply a delimiter that the guess still lacks, or make another offer. */
  if (!Option.exists(guess, ~f=Segment.deep_tile_complete)
      || Option.is_some(offer(accepted))
      || !Reading.is_finished(Order.reading(Lazy.force(typed)))) {
    Not_finished;
  } else {
    let ran = running(z);
    let differs = (what, term) =>
      Test_MenhirCorpus.equal_terms(ran, term)
        ? None
        : Some(
            Printf.sprintf(
              "%S ran %s; accepted, %S, %s %s",
              text_in(z),
              QCheck_Util.show_core_exp(ran),
              text,
              what,
              QCheck_Util.show_core_exp(term),
            ),
          );
    switch (
      Option.first_some(
        differs("runs", running(accepted)),
        differs("reads as", term_of(Lazy.force(typed))),
      )
    ) {
    | None => Same
    | Some(what) => Another(what)
    };
  };
};

/* --- Generator --- */

/* A quoted label or string is one word: its quotes come in pairs. */
let rec join_quoted = (tokens: list(string)): list(string) =>
  switch (tokens) {
  | [] => []
  | [("\"" | "`") as quote, ...rest] =>
    switch (List.split_while(rest, ~f=t => !String.equal(t, quote))) {
    | (inside, [_, ...rest]) => [
        String.concat([quote, ...inside] @ [quote]),
        ...join_quoted(rest),
      ]
    | (_, []) => tokens
    }
  | [t, ...rest] => [t, ...join_quoted(rest)]
  };
let words_of = text => join_quoted(Order.tokens_of(text));

/* The words of a tree, each with whether it is in the first text and in the
   last. A form can be left out of either, all but one of its children: so an
   edit puts forms around what is there, or takes them away. */
let rec two_texts =
        (st, ~first, ~last, Node(kind, parts): Order.tree)
        : list((string, bool, bool)) => {
  let children =
    List.filter_mapi(parts, ~f=(i, part) =>
      switch (part) {
      | Sub(Node(k, _)) when Poly.equal(k, kind) => Some(i)
      | Sub(_)
      | Text(_) => None
      }
    );
  let kept =
    List.is_empty(children) ? (-1) : QCheck.Gen.oneof_list(children, st);
  let out = () => kept >= 0 && Stdlib.Random.State.int(st, 5) == 0;
  let (first', last') = (first && !out(), last && !out());
  List.concat_mapi(parts, ~f=(i, part) =>
    switch (part) {
    | Text(s) when List.length(parts) == 1 => [(s, first', last')]
    | Text(s) => List.map(words_of(s), ~f=w => (w, first', last'))
    | Sub(t) when i == kept => two_texts(st, ~first, ~last, t)
    | Sub(t) => two_texts(st, ~first=first', ~last=last', t)
    }
  );
};

/* What several forms have, and the words that open them */
let is_delimiter = (w: word) =>
  Reading.is_member(Reading.delimiters, w.text);

/* From the one text to the other: some edits of delimiters, then, to `finish`,
   what is missing is added and what is too much is taken away, in any order. */
let gen_edits =
    (~finish=true, ~upto, texts: list((string, bool, bool)), st): history => {
  let int = Stdlib.Random.State.int(st);
  let pick = l => List.nth_exn(l, int(List.length(l)));
  let typed_or_pasted = () => int(3) == 0 ? Order.Pasted : Typed;
  let removal = () => pick([Backspace, Delete, Cut, Cut]);
  let line =
    ref(
      List.mapi(texts, ~f=(id, (text, first, last)) =>
        (
          {
            id,
            text,
          },
          first,
          last,
        )
      ),
    );
  /* A delimiter can be in two words, so that one letter makes it: `i`, `n`. */
  let delimiters = ref(Int.Set.empty);
  line :=
    List.concat_map(line^, ~f=((w, first, last)) =>
      if (is_delimiter(w)) {
        let n = String.length(w.text);
        if (n > 1 && int(3) == 0) {
          let k = 1 + int(n - 1);
          let more = {
            id: List.length(texts) + w.id,
            text: String.drop_prefix(w.text, k),
          };
          delimiters := Set.add(Set.add(delimiters^, w.id), more.id);
          [
            (
              {
                ...w,
                text: String.prefix(w.text, k),
              },
              first,
              last,
            ),
            (more, first, last),
          ];
        } else {
          delimiters := Set.add(delimiters^, w.id);
          [(w, first, last)];
        };
      } else {
        [(w, first, last)];
      }
    );
  let fresh = ref(2 * List.length(texts));
  let edits = ref([]);
  let ids_of = List.map(~f=(w: word) => w.id);
  /* The bool is whether the word is there. */
  let set = (ids, now) =>
    line :=
      List.map(line^, ~f=((w, there, last)) =>
        (w, List.mem(ids, w.id, ~equal=Int.equal) ? now : there, last)
      );
  let there = (): list(word) =>
    List.filter_map(line^, ~f=((w, there, _)) => there ? Some(w) : None);
  /* What was there before each edit, latest first */
  let past = ref([]);
  let do_ = (edit, ~gone=[], ids) => {
    past := [ids_of(there()), ...past^];
    edits := [edit, ...edits^];
    set(gone, false);
    set(ids, true);
  };
  let add = ids => do_(Add(typed_or_pasted(), ids), ids);
  let remove = ids => do_(Remove(removal(), ids), ~gone=ids, []);
  let move = pairs =>
    do_(
      Move(pairs),
      ~gone=List.map(pairs, ~f=fst),
      List.map(pairs, ~f=snd),
    );
  /* New words before the word or at the end, not there yet */
  let insert = (~before: option(int), texts: list(string)): list(int) => {
    let new_ =
      List.map(
        texts,
        ~f=text => {
          incr(fresh);
          let w = {
            id: fresh^,
            text,
          };
          if (is_delimiter(w)) {
            delimiters := Set.add(delimiters^, w.id);
          };
          (w, false, false);
        },
      );
    let (left, right) =
      switch (before) {
      | None => (line^, [])
      | Some(id) => List.split_while(line^, ~f=((w, _, _)) => w.id != id)
      };
    line := left @ new_ @ right;
    List.map(new_, ~f=((w, _, _)) => w.id);
  };
  let place = () => {
    let there = there();
    int(8) == 0 || List.is_empty(there) ? None : Some(pick(there).id);
  };
  let some_word = (): word => {
    let there = there();
    let delimiters = List.filter(there, ~f=w => Set.mem(delimiters^, w.id));
    pick(List.is_empty(delimiters) || int(5) == 0 ? there : delimiters);
  };
  /* The word, sometimes with what follows it */
  let range = (): list(word) => {
    let w = some_word();
    let from = List.drop_while(there(), ~f=w' => w'.id != w.id);
    List.take(from, pick([1, 1, 1, 2, 2, 3, 5, 8]));
  };
  let moved = (run, before) => {
    let new_ = insert(~before, List.map(run, ~f=w => w.text));
    List.zip_exn(ids_of(run), new_);
  };
  let wrap = () => {
    let opening = pick(["(", "[", "{"]);
    let run = range();
    let last = List.last_exn(run);
    let first = insert(~before=Some(List.hd_exn(run).id), [opening]);
    let after =
      List.drop_while(there(), ~f=w => w.id != last.id) |> List.tl_exn;
    let closing =
      insert(
        ~before=Option.map(List.hd(after), ~f=w => w.id),
        [Order.closing(opening)],
      );
    do_(Wrap(List.hd_exn(first), List.hd_exn(closing)), first @ closing);
    (first, closing);
  };
  let edit_once = () =>
    switch (int(11)) {
    | 8 =>
      /* Over a part, words that are somewhere else, or one that it has not */
      let old = range();
      let new_ =
        insert(
          ~before=Some(List.hd_exn(old).id),
          List.map(range(), ~f=w => w.text),
        );
      let old = ids_of(old);
      do_(Over(typed_or_pasted(), old, new_), ~gone=old, new_);
    | 9 =>
      let n = 1 + int(3);
      switch (List.nth(past^, n - 1)) {
      | Some(before) when n < List.length(past^) =>
        do_(Undo(n), ~gone=ids_of(there()), before)
      | Some(_)
      | None => ()
      };
    | 0
    | 1 => remove(ids_of(range()))
    | 2 =>
      let ids = ids_of(range());
      remove(ids);
      add(ids);
    | 3 =>
      let pairs = moved(range(), place());
      do_(Copy(pairs), List.map(pairs, ~f=snd));
    | 4 => move(moved(range(), place()))
    | 5 =>
      /* To beside another one of the same */
      let w = some_word();
      let same =
        List.filter(there(), ~f=w' =>
          w'.id != w.id && String.equal(w.text, w'.text)
        );
      if (!List.is_empty(same)) {
        move(moved([w], Some(pick(same).id)));
      };
    | 6 => ignore(wrap())
    | 7 =>
      let (first, last) = wrap();
      List.iter(int(2) == 0 ? [first, last] : [last, first], ~f=remove);
    | _ =>
      let ids = insert(~before=place(), [" ", some_word().text, " "]);
      add(ids);
    };
  let first = ids_of(there());
  do_(Add(Typed, first), first);
  for (_ in 1 to int(upto + 1)) {
    if (!List.is_empty(there())) {
      edit_once();
    };
  };
  if (finish) {
    /* A word that is too much can be moved to where one is missing. */
    List.iter(line^, ~f=((w, is_there, last)) =>
      if (is_there && !last && Set.mem(delimiters^, w.id) && int(2) == 0) {
        let missing =
          List.filter(line^, ~f=((w', there', last')) =>
            last' && !there' && String.equal(w.text, w'.text)
          );
        if (!List.is_empty(missing)) {
          let (w', _, _) = pick(missing);
          move([(w.id, w'.id)]);
        };
      }
    );
    let parts = pick([1, 3, 6]);
    let runs =
      List.filter(line^, ~f=((_, there, last)) => there || last)
      |> List.group(~break=((_, there, last), (_, there', last')) =>
           !(Bool.equal(there, there') && Bool.equal(last, last'))
           || int(parts) == parts
           - 1
           && parts > 1
         )
      |> List.filter(~f=run => {
           let (_, there, last) = List.hd_exn(run);
           !Bool.equal(there, last);
         });
    List.iter(
      QCheck.Gen.shuffle_list(runs, st),
      ~f=run => {
        let ids = List.map(run, ~f=((w, _, _)) => w.id);
        let (_, there, _) = List.hd_exn(run);
        there ? remove(ids) : add(ids);
      },
    );
  };
  {
    words: List.map(line^, ~f=((w, _, _)) => w),
    edits: List.rev(edits^),
  };
};

/* Forms with a delimiter that does not come first, and one in ten of the others */
let sharing = {
  let shares = form =>
    List.exists(
      words_of(form),
      ~f=Reading.is_member(Reading.later_delimiters),
    );
  kind => {
    let (sharing, others) = List.partition_tf(Order.forms(kind), ~f=shares);
    sharing @ List.take(others, List.length(sharing) / 10);
  };
};

/* With leaves that are one word whatever stands beside them */
let rec with_plain_leaves = (Node(kind, parts): Order.tree): Order.tree =>
  switch (parts) {
  | [Text(s)] when !List.mem(words_of(s), s, ~equal=String.equal) =>
    Node(kind, [Text(List.hd_exn(Order.leaves(kind)))])
  | _ =>
    Node(
      kind,
      List.map(parts, ~f=(part: Order.part) =>
        switch (part) {
        | Text(_) => part
        | Sub(t) => Order.Sub(with_plain_leaves(t))
        }
      ),
    )
  };

/* Ends in a finished text, unless none of 20 trees gives one. */
let rec gen_history =
        (~tries=20, ~finish=true, ~forms, ~plain, ~size, ~upto, st): history => {
  let tree = Order.gen_tree(~forms, E, size, st);
  let texts =
    two_texts(
      st,
      ~first=true,
      ~last=true,
      plain ? with_plain_leaves(tree) : tree,
    );
  let last =
    List.filter_map(texts, ~f=((s, _, last)) => last ? Some(s) : None)
    |> String.concat;
  tries > 0 && !is_program(last)
    ? gen_history(
        ~tries=tries - 1,
        ~finish,
        ~forms,
        ~plain,
        ~size,
        ~upto,
        st,
      )
    : gen_edits(~finish, ~upto, texts, st);
};

/* One edit less, some words less, or words replaced by a number */
let shrink_history = ({ words, edits }: history): QCheck.Iter.t(history) => {
  let n = List.length(words);
  let rec sizes = k => k == 0 ? [] : [k, ...sizes(k / 2)];
  let chunks =
    List.concat_map(sizes(n / 2), ~f=k =>
      List.map(List.range(0, n, ~stride=k), ~f=i => (i, i + k))
    );
  QCheck.Iter.(
    of_list(
      List.mapi(edits, ~f=(i, _) =>
        {
          words,
          edits: List.filteri(edits, ~f=(j, _) => i != j),
        }
      )
      @ List.map(chunks, ~f=((i, j)) =>
          {
            edits,
            words: List.filteri(words, ~f=(k, _) => k < i || k >= j),
          }
        )
      @ List.filter_map(chunks, ~f=((i, j)) =>
          j - i > 1
            ? Some({
                edits,
                words:
                  List.filter_mapi(words, ~f=(k, w) =>
                    k == i
                      ? Some({
                          ...w,
                          text: "1",
                        })
                      : k > i && k < j ? None : Some(w)
                  ),
              })
            : None
        ),
    )
  );
};

/* --- The laws --- */

/* Each is one of the random histories that end in a finished text, unless
   `finish` is false: then they stop anywhere. */
let histories = (~finish=true, ~forms=sharing, ~size, ~upto, ()) => {
  open QCheck.Gen;
  let gen = {
    let* size = int_range(1, size);
    st => gen_history(~finish, ~forms, ~plain=true, ~size, ~upto, st);
  };
  /* Each smaller history is judged after every key, so a failure would take many
     minutes: this is the number of them that are tried. */
  let left = ref(300);
  let shrink = (history, yield) =>
    shrink_history(history, smaller =>
      if (left^ > 0) {
        decr(left);
        yield(smaller);
      }
    );
  QCheck.make(gen, ~print=show_history, ~shrink);
};

let fail = (property, history, what) =>
  QCheck.Test.fail_reportf(
    "%s:\n  %s\n%s",
    property,
    show_history(history),
    what,
  );

/* The states after each key, but for those of the first text */
let edited_states = (history): list(step) =>
  switch (stages(history)) {
  | [] => []
  | [_, ...stages] => List.concat_map(stages, ~f=stage => stage.steps)
  };

/* If the text reads as a finished program, the editor holds that program,
   whatever edits led there. */
let finished_text_is_the_program = (~count, history): bool =>
  List.for_all(
    edited_states(history),
    ~f=({ now, z }) => {
      let verdict = judge(z);
      count(verdict);
      switch (verdict) {
      | Other_program(_) =>
        fail(
          "finished_text_is_the_program",
          history,
          Printf.sprintf(
            "%S is held as %s",
            now,
            QCheck_Util.show_core_exp(running(z)),
          ),
        )
      | Held(_)
      | Unfinished => true
      };
    },
  );

let finished_texts = {
  let aim = QuickAndSlow.aim;
  let by_file =
    aim(~minimum=400, "states held as the file parser reads them");
  let refused =
    aim(~minimum=100, "held as typed in order, refused by the file parser");
  let otherwise =
    aim("held as typed in order, which the file parser reads otherwise");
  let count = verdict =>
    switch (verdict) {
    | Held(File) => QuickAndSlow.reach(by_file)
    | Held(Typed_refused_by_file) => QuickAndSlow.reach(refused)
    | Held(Typed_other_than_file) => QuickAndSlow.reach(otherwise)
    | Unfinished
    | Other_program(_) => ()
    };
  QuickAndSlow.law(
    ~quick=1,
    ~count=800,
    ~aims=[by_file, refused, otherwise],
    ~slow_cases=histories(~size=6, ~upto=4, ()),
    "a finished text is the program, whatever edits led there",
    histories(~size=2, ~upto=2, ()),
    finished_text_is_the_program(~count),
  );
};

/* Every tile made of the same characters keeps its ID across one action. */
let forms_keep_their_ids = (~observe, history): bool =>
  switch (first_lost_id(~observe, history)) {
  | None => true
  | Some((form, text)) =>
    fail(
      "forms_keep_their_ids",
      history,
      Printf.sprintf("%s with another ID in %s", form, text),
    )
  };

let same_ids = {
  let several =
    QuickAndSlow.aim(~minimum=400, "edits that leave two forms or more");
  QuickAndSlow.law(
    ~quick=3,
    ~count=400,
    ~aims=[several],
    ~slow_cases=histories(~size=6, ~upto=6, ()),
    "a key, paste, copy or move preserves the IDs of unchanged tiles",
    histories(~size=3, ~upto=3, ()),
    forms_keep_their_ids(~observe=n =>
      if (n > 1) {
        QuickAndSlow.reach(several);
      }
    ),
  );
};

/* A program without static errors has the value of its text run from a file. */
let has_the_value_of_its_text =
    (text, z: Zipper.t): option((string, string)) => {
  let from_file =
    PersistentZipper.parse_text(~source="test", ~root=Exp, text)
    |> Option.value_exn
    |> Order.value_of;
  let edited = Order.value_of(z);
  String.equal(from_file, edited) ? None : Some((from_file, edited));
};

/* A program that runs, on one line, edited and put right again. It is pasted, as
   a quote that is typed brings its partner. */
let gen_edited_program = (~size, ~upto): QCheck.Gen.t(history) => {
  open QCheck.Gen;
  let* text =
    Programs.gen({
      ...Programs.running,
      quotations: false,
      size,
    });
  let words =
    String.split_lines(text)
    |> List.map(~f=String.strip)
    |> String.concat(~sep=" ")
    |> words_of
    |> List.map(~f=w => (w, true, true));
  st => {
    let history = gen_edits(~upto, words, st);
    let edits =
      List.mapi(history.edits, ~f=(i, edit) =>
        switch (edit) {
        | Add(Typed, words) when i == 0 => Add(Pasted, words)
        | _ => edit
        }
      );
    {
      ...history,
      edits,
    };
  };
};

let values_after_edits = {
  let compared = QuickAndSlow.aim(~minimum=10, "programs run both ways");
  let cases = (~size, ~upto) =>
    QCheck.make(gen_edited_program(~size, ~upto), ~print=show_history);
  let holds = history =>
    switch (stages(history)) {
    | [{ after, _ }, ...edited] =>
      let program = text_of(after);
      switch (List.last(List.concat_map(edited, ~f=stage => stage.steps))) {
      | Some({ now, z }) when String.equal(now, program) =>
        QuickAndSlow.reach(compared);
        switch (has_the_value_of_its_text(program, z)) {
        | None => true
        | Some((from_file, edited)) =>
          fail(
            "has_the_value_of_its_text",
            history,
            Printf.sprintf("from a file %s, edited %s", from_file, edited),
          )
        };
      | Some(_)
      | None => true
      };
    | [] => true
    };
  QuickAndSlow.law(
    ~quick=1,
    ~count=150,
    ~aims=[compared],
    ~slow_cases=cases(~size=3, ~upto=4),
    "an edited program has the value of its text run from a file",
    cases(~size=1, ~upto=2),
    holds,
  );
};

/* --- Completion, the law --- */

type gesture =
  | All_at_once
  | Tab;

let accept = (gesture, z) =>
  switch (gesture) {
  | All_at_once => accept_all(z)
  | Tab => accept_by_tab(z)
  };

/* Where accepting still gives another program: whether an offer is of the kind,
   by what is there before it and after, and an example, with the gesture that
   shows it. Each is to be repaired; then its example fails, and it leaves the
   list. */
type wrong_offer = {
  name: string,
  covers: (Zipper.t, Zipper.t) => bool,
  example: (gesture, history),
};

let typed_in_order = (texts: list(string)): history => {
  words:
    List.mapi(texts, ~f=(id, text) =>
      {
        id,
        text,
      }
    ),
  edits: [Add(Typed, List.mapi(texts, ~f=(id, _) => id))],
};

/* How many more of the words there are after it */
let offered = (words: list(string), before, after): int => {
  let count = z =>
    List.count(
      Order.tokens_in(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      ~f=Reading.is_member(words),
    );
  count(after) - count(before);
};
let is_offered = (words, before, after) => offered(words, before, after) > 0;

let wrong_offers = [
  {
    name: "a form that is held as it was before the edits, in an unfinished text",
    covers: (before, _) => {
      let text = text_in(before);
      Option.is_some(
        Order.difference(text, Order.read_whole(text), before),
      );
    },
    example: {
      let typed = typed_in_order(["type", "{", "= ", "}", "="]);
      (
        All_at_once,
        {
          ...typed,
          edits:
            typed.edits @ [Remove(Backspace, [3]), Remove(Delete, [1])],
        },
      );
    },
  },
];

/* While a text is unfinished, what runs is the text with all filled in that
   completion offers. Accepting that leaves the program that was running. */
let accepting_leaves_what_runs = (~count, gesture, history): bool =>
  List.for_all(stages(history), ~f=({ steps, _ }) =>
    switch (List.last(steps)) {
    | None => true
    | Some({ z, _ }) =>
      let accept = accept(gesture);
      switch (accepted_is_running(~accept, z)) {
      | Not_finished => true
      | Same =>
        count(None);
        true;
      | Another(what) =>
        let after = accept(z);
        switch (List.find(wrong_offers, ~f=o => o.covers(z, after))) {
        | Some(offer) =>
          count(Some(offer));
          true;
        | None => fail("accepting_leaves_what_runs", history, what)
        };
      };
    }
  );

let accepted_offers = (~quick, ~count, name, gesture) => {
  let accepted =
    QuickAndSlow.aim(~minimum=count / 15, "unfinished texts, all accepted");
  let known = QuickAndSlow.aim("of the kinds of wrong_offers");
  let histories = histories(~finish=false, ~forms=Order.forms);
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims=[accepted, known],
    ~slow_cases=histories(~size=5, ~upto=8, ()),
    name,
    histories(~size=3, ~upto=3, ()),
    accepting_leaves_what_runs(gesture, ~count=offer =>
      QuickAndSlow.reach(Option.is_none(offer) ? accepted : known)
    ),
  );
};

/* Pin manual probes on operand holes of an unfinished zipper. `mask = 0`
   probes every operand hole; nonzero masks probe a random subset. */
let with_probed_holes = (mask: int, z: Zipper.t): Zipper.t => {
  let holes =
    Segment.holes(Zipper.unselect_and_zip(~erase_buffer=true, z))
    |> List.filter(~f=(g: Grout.t) => Poly.equal(g.shape, Grout.Convex));
  List.foldi(holes, ~init=z, ~f=(i, z, g: Grout.t) =>
    mask == 0 || mask lsr (i mod 30) land 1 == 1
      ? Zipper.add_manual(g.id, Probe, z) : z
  );
};

/* With manual probes on holes of an unfinished program, reading the completed
   term equals reading the text after Accept All. */
let probed_holes_agree_with_accept_all = (~count, (mask, history)): bool =>
  List.for_all(stages(history), ~f=({ steps, _ }) =>
    switch (List.last(steps)) {
    | None => true
    | Some({ z, _ }) =>
      let z_probed = with_probed_holes(mask, z);
      if (List.is_empty(z_probed.refractors.manuals)) {
        true;
      } else {
        /* Warm the unprobed entry first so stale memo keys are caught too. */
        ignore(running(z));
        switch (accepted_is_running(~accept=accept_all, z_probed)) {
        | Not_finished => true
        | Same =>
          count(None);
          true;
        | Another(what) =>
          let after = accept_all(z_probed);
          switch (List.find(wrong_offers, ~f=o => o.covers(z_probed, after))) {
          | Some(offer) =>
            count(Some(offer));
            true;
          | None => fail("probed_holes_agree_with_accept_all", history, what)
          };
        };
      };
    }
  );

let accepted_offers_with_probed_holes = (~quick, ~count) => {
  let accepted =
    QuickAndSlow.aim(
      ~minimum=count / 15,
      "unfinished texts with probed holes, all accepted",
    );
  let known = QuickAndSlow.aim("of the kinds of wrong_offers");
  let cases = (~size, ~upto) => {
    let h = histories(~finish=false, ~forms=Order.forms, ~size, ~upto, ());
    let mask =
      QCheck.Gen.(
        oneof_weighted([(1, return(0)), (1, int_range(1, 1023))])
      );
    QCheck.make(
      QCheck.Gen.pair(mask, h.gen),
      ~print=
        ((m, hist)) =>
          Printf.sprintf("mask=%d\n  %s", m, show_history(hist)),
      ~shrink=
        ((m, hist), yield) =>
          Option.iter(h.shrink, ~f=s => s(hist, hist' => yield((m, hist')))),
    );
  };
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims=[accepted, known],
    ~slow_cases=cases(~size=5, ~upto=8),
    "with probes on holes, the completed term equals reading the text after Accept All",
    cases(~size=3, ~upto=3),
    probed_holes_agree_with_accept_all(~count=offer =>
      QuickAndSlow.reach(Option.is_none(offer) ? accepted : known)
    ),
  );
};

let still_wrong = ({ name, covers, example: (gesture, history) }) =>
  Alcotest.test_case(
    "accepted otherwise than it ran: " ++ name,
    `Slow,
    () => {
      let { z, _ } = List.last_exn(List.last_exn(stages(history)).steps);
      switch (accepted_is_running(~accept=accept(gesture), z)) {
      | Another(_) =>
        Alcotest.(check(bool))(
          "is of its kind",
          true,
          covers(z, accept(gesture, z)),
        )
      | Same
      | Not_finished =>
        Alcotest.fail("it is repaired: strike it from wrong_offers")
      };
    },
  );

/* --- Examples --- */

/* The words between the bars */
let of_bars = (text): list(string) => String.split(text, ~on='|');

/* The brackets, words 1 and 3, are deleted in either order. Before the whole
   text was read anew, the order decided which `=` belongs to what: every form
   was complete, and one text was two programs. */
let bracket_was_there = text =>
  Alcotest.test_case(
    "without its brackets: " ++ String.concat(of_bars(text)), `Quick, () =>
    List.iter(
      [[1, 3], [3, 1]],
      ~f=order => {
        let typed = typed_in_order(of_bars(text));
        let edits =
          typed.edits @ List.map(order, ~f=id => Remove(Backspace, [id]));
        let last = ref(None);
        ignore(
          finished_text_is_the_program(
            ~count=verdict => last := Some(verdict),
            {
              ...typed,
              edits,
            },
          ),
        );
        switch (last^) {
        | Some(Held(_)) => ()
        | Some(Unfinished | Other_program(_))
        | None => Alcotest.fail("the text is not judged, or not held")
        };
      },
    )
  );

let brackets_that_were_there =
  List.map(
    ~f=bracket_was_there,
    ["let |(|x = y|)| = 1 in 2", "let x : |(|a = b|)| = 1 in x"],
  );

/* Unfinished texts of several lines, or with a bracket too much or too few */
let accepted_example = (history: history) =>
  Alcotest.test_case(
    "accepted, it is what ran: " ++ String.escaped(show_history(history)),
    `Slow,
    () =>
    List.iter(
      [All_at_once, Tab],
      ~f=gesture => {
        let accepted = ref(0);
        let count = _ => incr(accepted);
        ignore(accepting_leaves_what_runs(~count, gesture, history));
        if (Poly.equal(gesture, All_at_once) && accepted^ == 0) {
          Alcotest.fail("nothing was accepted");
        };
      },
    )
  );

let accepted_examples =
  List.map(
    ~f=
      ((texts, edits)) => {
        let typed = typed_in_order(of_bars(texts));
        accepted_example({
          ...typed,
          edits: typed.edits @ edits,
        });
      },
    [
      ("let a = |(|1 in a + 2", []),
      ("(|(a|, c)", []),
      ("let x : |(|a = b|)| = 1 in x", [Remove(Backspace, [3])]),
      ("let a = (1 + 2\nlet b = 3 in\na + b", []),
      ("case x |", []),
      ("let:B| |{let=}in", [Remove(Cut, [1])]),
      ("type| t = Int = 1 in 1", [Remove(Cut, [0])]),
      ("type| T = { let x : Int } in 1", [Remove(Cut, [0])]),
    ],
  )
  @ [
    /* Typed in this order, the `==` stands before the `=` of the form. */
    accepted_example({
      ...typed_in_order(["module=", "{", "= =", "in", "}"]),
      edits: [
        Add(Typed, [0, 1, 3]),
        Add(Typed, [4]),
        Over(Typed, [1], [2]),
      ],
    }),
  ];

/* With just the middle delimiter left, completing the opener gives
   two pieces the same id. The closer belongs after the second. */
let offer_around_middle =
  Alcotest.test_case(
    "the offered else follows then when if is also missing",
    `Quick,
    () => {
      let check = (at, expected) => {
        let (_, z) =
          List.last_exn(Order.steps("if true then 1", Key(at, Left)));
        let guess = Option.value_exn(offer(z));
        Alcotest.(check(list(string)))(
          "offered tokens",
          expected,
          Order.tokens_in(guess),
        );
      };
      check(1, ["if", "f", "true", "then", "1", "else"]);
      check(2, ["if", "true", "then", "1", "else"]);
    },
  );

let check_offers = (expected, accept, z) => {
  let offers =
    CanonicalCompletion.for_editor(
      ~probed=Zipper.manual_ids(z),
      Zipper.zip(z),
    ).
      insertions
    |> List.concat_map(~f=(i: CanonicalCompletion.insertion) =>
         List.map(i.delimiters, ~f=(d: CanonicalCompletion.delimiter_info) =>
           d.text
         )
       );
  Alcotest.(check(list(string)))(text_in(z), expected, offers);
  switch (accepted_is_running(~accept, z)) {
  | Same => ()
  | Not_finished => Alcotest.fail("nothing completed in " ++ text_in(z))
  | Another(msg) => Alcotest.fail(msg)
  };
};

/* Before an enclosing brace is supplied the inner brace can be
   read temporarily as a module. Its written equals sign belongs to
   the final signature, also in the preview. */
let implied_brace =
  Alcotest.test_case(
    "a signature stays a signature inside an offered brace",
    `Quick,
    () => {
      let check = check_offers(["{"]);
      List.iter(
        [
          "m:{let x=1}}",
          "m:{module I=B}}",
          "m:{let x#c#=1}}",
          "m:{let x=1}\n}",
          "m:{let x}}",
          "m:{type T=I}}",
        ],
        ~f=text =>
        List.iter(
          [Order.Typed, Pasted],
          ~f=entry => {
            check(accept_all, Order.enter(entry, Zipper.init(), text));
            let z = Order.enter(entry, Zipper.init(), "{" ++ text);
            let missing =
              Order.perform(
                Order.move_to(~side=Right, 0, z),
                Destruct(Local(Right, ByChar)),
              );
            check(z => accept_by_tab(z), missing);
          },
        )
      );
    },
  );

/* A missing '=' can be all that makes the right hand side a type.
   Its declarations need no '=' of their own. A written one stays
   written, also in the list of offers. */
let before_a_signature =
  Alcotest.test_case(
    "complete a type definition before its signature items",
    `Quick,
    () => {
      let check = check_offers(["="]);
      List.iter(
        [Order.Typed, Pasted],
        ~f=entry => {
          let enter = Order.enter(entry, Zipper.init());
          List.iter(
            [
              "{type T{let x}}",
              "{type T{module N:S}}",
              "type T {let x:Int} in 1",
              "type T {let a\nlet b} in 1",
              "type T {let x:Int;module M:{let z}} in 0",
              "1:{type T{let x}}",
              "{type T{let x=1}}",
              "{type T{module I={}}}",
              "type T {let x=1;let y} in 1",
            ],
            ~f=text =>
            check(accept_all, enter(text))
          );
          let missing =
            Order.perform(
              Order.move_to(~side=Right, 7, enter("{type T={let x}}")),
              Destruct(Local(Right, ByChar)),
            );
          check(accept_all, missing);
          check(z => accept_by_tab(z), missing);
        },
      );
    },
  );

let restored_item = (speed, name, prefixes) =>
  Alcotest.test_case(name, speed, () =>
    List.iter(prefixes, ~f=prefix =>
      List.iter(
        [
          "let x=1 in x",
          "type T=Int in 1",
          "module M=1 in M",
          "let x=let a=1 in a in x",
          "let x=1 in x;2",
          "let x=1 in x;let y=1",
        ],
        ~f=body => {
          let z = Order.enter(Typed, Zipper.init(), prefix ++ body);
          let text = text_in(z);
          let i = String.substr_index_exn(text, ~pattern=body);
          List.iter(
            [Util.Direction.Right, Left],
            ~f=side => {
              let repaired = Order.retype(side, text, i, z);
              Alcotest.(check(string))("restored", text, text_in(repaired));
              check_offers(["}"], accept_all, repaired);
            },
          );
        },
      )
    )
  );

let separate_lines =
  Alcotest.test_case(
    "a new line between items keeps its place after an edit",
    `Quick,
    () => {
      let check = (expected, z) => {
        let text = text_in(z);
        let whole = Order.read_whole(text);
        switch (Order.against_whole(text, whole, z)) {
        | Alike => ()
        | Hysteresis => Alcotest.fail("kept a delimiter in " ++ text)
        | Otherwise(why) => Alcotest.fail(text ++ " " ++ why)
        };
        switch (judge(z)) {
        | Held(_) => ()
        | Other_program(_) => Alcotest.fail("another program in " ++ text)
        | Unfinished => Alcotest.fail("unfinished " ++ text)
        };
        Alcotest.(check(bool))(
          text,
          true,
          holds(term_of(Order.read_whole(expected)), z),
        );
      };
      /* A quick run types every other text, and pastes the rest. */
      let in_turn = (entry, i, _) =>
        !QuickAndSlow.is_quick_run
        || Bool.equal(Poly.(entry == Order.Typed), i % 2 == 0);
      List.iter(
        [Order.Typed, Pasted],
        ~f=entry => {
          List.iter(
            [
              ("module M = {", "let x = 1", "let y = 2 } in M.y"),
              ("let m = {", "let x = 1", "let y = 2 } in m.y"),
              ("module M = {", "let x = 1", "type T = Int } in M"),
              ("module M = {", "type T = Int", "module I = {} } in M"),
              ("module M = {", "let x = 1", "let y = 2 in y } in M"),
              ("1:{", "let x", "let y}"),
              ("1:{", "type T=Int", "let y:T}"),
            ]
            |> List.filteri(~f=in_turn(entry)),
            ~f=((prefix, first, last)) => {
              let z =
                Order.enter(entry, Zipper.init(), first ++ "\n" ++ last);
              check(
                prefix ++ first ++ ";" ++ last,
                Order.enter(entry, Order.move_to(0, z), prefix),
              );
            },
          );
          List.iter(
            [("(2)", "1(2)"), ("-2", "1-2")]
            |> List.filteri(~f=in_turn(entry)),
            ~f=((suffix, body)) => {
              let z =
                Order.enter(
                  entry,
                  Zipper.init(),
                  "let x=1\n" ++ suffix ++ "} in M.x",
                );
              check(
                "module M={let x=" ++ body ++ "} in M.x",
                Order.enter(entry, Order.move_to(0, z), "module M={"),
              );
            },
          );
          List.iter(
            ["{1;\n  2}", "{1;#c#\n  2}", "1:{let x;\n  let y}"]
            |> List.filteri(~f=in_turn(entry)),
            ~f=text => {
              let z = Order.enter(entry, Zipper.init(), text);
              let at = String.index_exn(text, ';');
              let erase = (side, i) =>
                Order.perform(
                  Order.move_to(~side, i, z),
                  Destruct(Local(side, ByChar)),
                );
              check(text, erase(Right, at));
              check(text, erase(Left, at + 1));
            },
          );
        },
      );
      List.iter(["{1 2}", "{1\n  (2 3)}", "1\n2"], ~f=text =>
        switch (judge(Order.enter(Typed, Zipper.init(), text))) {
        | Unfinished => ()
        | _ => Alcotest.fail("missing operator in " ++ text)
        }
      );
    },
  );

/* The `in` makes the definition an expression even while the
   middle delimiter is only offered, also when the braces came last. */
let member_with_in =
  Alcotest.test_case(
    "accepting a missing equals sign in a module preserves the expression",
    `Quick,
    () => {
      let check = z =>
        switch (accepted_is_running(~accept=accept_all, z)) {
        | Same => ()
        | Another(what) => Alcotest.fail(what)
        | Not_finished =>
          Alcotest.fail("nothing completed in " ++ text_in(z))
        };
      List.iter(
        ["module M{}in", "let x 1 in", "type t a in"],
        ~f=text => {
          check(Order.enter(Typed, Zipper.init(), "{" ++ text ++ "}"));
          check(
            snd(
              List.last_exn(
                Order.steps(text, Wrap(0, String.length(text), "{")),
              ),
            ),
          );
        },
      );
    },
  );

/* The bar comes before `in`, so its rule belongs to the value of the
   `let`. Tab inserts just the arrow at the bar. The preview already
   shows the case around the rule, ending before `in`. */
let rule_in_definition =
  Alcotest.test_case(
    "the arrow and the case around its rule are offered together",
    `Quick,
    () => {
      let z =
        Order.enter(Typed, Zipper.init(), "case let=Ain")
        |> Order.move_to(10)
        |> Order.perform(_, Insert("|"));
      let check_offer = z => {
        Alcotest.(check(option(list(string))))(
          "the inner case ends before in",
          Some([
            "case",
            "let",
            "=",
            "case",
            "A",
            "|",
            "=>",
            "end",
            "in",
            "end",
          ]),
          Option.map(offer(z), ~f=Order.tokens_in),
        );
        switch (accepted_is_running(~accept=accept_all, z)) {
        | Same => ()
        | Another(what) => Alcotest.fail(what)
        | Not_finished =>
          Alcotest.fail("one acceptance should finish both cases")
        };
      };
      check_offer(z);
      let rule = accept_by_tab(~tries=1, z);
      Alcotest.(check(list(string)))(
        "Tab at the bar inserts just the arrow",
        ["case", "let", "=", "A", "|", "=>", "in"],
        Order.tokens_in(Zipper.zip(rule)),
      );
      check_offer(rule);
    },
  );

/* Offering the outer = turns a signature into a module. Its member needs
   an = there, also before the == that stood behind it in the signature. */
let member_offered =
  Alcotest.test_case(
    "the guess finishes a definition that a new module opens", `Quick, () =>
    List.iter(
      ["let", "module"],
      ~f=member => {
        let check = op => {
          let text = "module:a{" ++ member ++ op ++ "}";
          let z = Order.enter(Typed, Zipper.init(), text);
          Alcotest.(check(bool))(
            text,
            true,
            Segment.deep_tile_complete(Option.value_exn(offer(z))),
          );
          Alcotest.(check(bool))(
            "accepted",
            true,
            Reading.is_finished(Order.reading(Zipper.zip(accept_all(z)))),
          );
          switch (accepted_is_running(~accept=accept_all, z)) {
          | Same => ()
          | Not_finished => Alcotest.fail("unfinished: " ++ text)
          | Another(what) => Alcotest.fail(what)
          };
        };
        check("==");
        check("=");
      },
    )
  );

/* In a module the first `=` ends a definition, also that of an `==`. A brace
   that is offered before such a form would cut the `==` in two. */
let brace_after_definition =
  Alcotest.test_case(
    "no brace is offered before a form that it would cut", `Quick, () =>
    List.iter(
      [
        ("let x == a = 1 in b }", "let x == a = 1 in {b }"),
        ("type t == a = 1 in b }", "type t == a = 1 in {b }"),
        ("module == = in }", "module == = in { }"),
        ("1; let x == a = 1 in b }", "1; let x == a = 1 in {b }"),
        (
          "let y = 2 in y; let x == a = 1 in b }",
          "let y = 2 in y; let x == a = 1 in {b }",
        ),
        /* Inside of another form, or of an operator, it is no definition. */
        (
          "let y = 2 in let x == a = 1 in b }",
          "{let y = 2 in let x == a = 1 in b }",
        ),
        ("1 + let x == a = 1 in b }", "{1 + let x == a = 1 in b }"),
        ("let (x == a) = 1 in b }", "{let (x == a) = 1 in b }"),
        ("theorem x == a = 1 in b }", "{theorem x == a = 1 in b }"),
      ],
      ~f=((text, expected)) => {
        let z = Order.enter(Typed, Zipper.init(), text);
        let words = text =>
          List.filter(words_of(text), ~f=w => !String.equal(w, " "));
        Alcotest.(check(list(string)))(
          text,
          words(expected),
          words(text_in(accept_all(z))),
        );
        switch (accepted_is_running(~accept=accept_all, z)) {
        | Same => ()
        | Not_finished => Alcotest.fail("unfinished: " ++ text)
        | Another(what) => Alcotest.fail(what)
        };
      },
    )
  );

/* The closing bracket offered after the arrow belongs to the type
   application. It cannot extend the arrow of the recursive type. */
let tab_after_arrow =
  Alcotest.test_case(
    "Tab closes the type application after the recursive type",
    `Slow,
    () => {
      let z = Order.enter(Typed, Zipper.init(), "@<rec-");
      switch (accepted_is_running(~accept=accept(Tab), z)) {
      | Same => ()
      | Not_finished =>
        Alcotest.fail("unfinished: " ++ text_in(accept(Tab, z)))
      | Another(what) => Alcotest.fail(what)
      };
    },
  );

/* Deleting the suffix lands on the far side of the operand hole.
   With no spaces in it the words on either side still touch. */
let tab_after_gap =
  Alcotest.test_case(
    "Tab separates the closing word even across an empty hole", `Quick, () =>
    List.iter(
      ["test", "case", "of_jdmt", "of_alfa_exp"],
      ~f=word => {
        let typed = typed_in_order([word, "end "]);
        let history = {
          ...typed,
          edits: typed.edits @ [Remove(Delete, [1])],
        };
        let { z, _ } = List.last_exn(List.last_exn(stages(history)).steps);
        Alcotest.(check(string))("after Delete", word, text_in(z));
        Alcotest.(check(string))(
          "after Tab",
          word ++ " end",
          text_in(accept(Tab, z)),
        );
      },
    )
  );

/* After a wrap what was wrapped stays selected, and Tab unselects at focus
   before inserting what is offered rather than overwriting the wrapped code. */
let tab_over_a_selection =
  Alcotest.test_case(
    "Tab after a wrap keeps the selected code",
    `Quick,
    () => {
      let wrap = text => {
        let history = {
          words:
            List.mapi(["(", text, ")"], ~f=(id, text) =>
              {
                id,
                text,
              }
            ),
          edits: [Add(Typed, [1]), Wrap(0, 2)],
        };
        List.last_exn(List.last_exn(stages(history)).steps).z;
      };
      let z = wrap("if a");
      Alcotest.(check(string))("wrapped", "(if a)", text_in(z));
      Alcotest.(check(string))(
        "after one Tab",
        "(if a then )",
        text_in(accept_by_tab(~tries=1, z)),
      );
      Alcotest.(check(string))(
        "after both Tabs",
        "(if a then  else )",
        text_in(accept_by_tab(z)),
      );
      let z2 = wrap("case | a =");
      Alcotest.(check(string))(
        "wrapped witness",
        "(case | a =)",
        text_in(z2),
      );
      Alcotest.(check(string))(
        "after Tab on witness",
        "(case | a =>  end)",
        text_in(accept_by_tab(z2)),
      );
      /* A char-level selection whose focus sits inside a token suppresses
         completion chips, whereas a whole-token selection keeps them. */
      let z_if = Order.enter(Typed, Zipper.init(), "if foo");
      let sel_left =
        Order.perform(z_if, Select(Resize(Local(Left, ByChar))));
      let sel_right =
        z_if
        |> Order.move_to(3)
        |> Order.perform(_, Select(Resize(Local(Right, ByChar))));
      let sel_whole =
        z_if
        |> Order.move_to(3)
        |> Order.perform(_, Select(Resize(Local(Right, ByToken))));
      Alcotest.(check(bool))(
        "char selection focus Left inside token hides chips",
        true,
        List.is_empty(CompletionQuery.chips_at_caret(sel_left)),
      );
      Alcotest.(check(bool))(
        "char selection focus Right inside token hides chips",
        true,
        List.is_empty(CompletionQuery.chips_at_caret(sel_right)),
      );
      Alcotest.(check(bool))(
        "whole-token selection keeps chips",
        false,
        List.is_empty(CompletionQuery.chips_at_caret(sel_whole)),
      );
    },
  );

/* Empty brackets closed around nothing run as empty pairs (`()`, `[]`, `{}`),
   agreeing with Tab and Accept All; a written space inside closed brackets
   keeps the hole. */
let empty_bracket_offers =
  Alcotest.test_case(
    "empty brackets close to empty pairs in virtual completion",
    `Quick,
    () => {
      List.iter(
        [
          ("f(", [All_at_once, Tab]),
          ("let x = (", [All_at_once, Tab]),
          ("[", [All_at_once, Tab]),
          ("{", [All_at_once, Tab]),
          ("type(", [All_at_once]),
          ("type x(", [All_at_once]),
          ("of_prop (a", [All_at_once]),
          ("of_alfa_typ(d(", [All_at_once]),
        ],
        ~f=((text, gestures)) => {
          let z = Order.enter(Typed, Zipper.init(), text);
          List.iter(gestures, ~f=gesture =>
            switch (accepted_is_running(~accept=accept(gesture), z)) {
            | Same => ()
            | Another(what) => Alcotest.fail(what)
            | Not_finished =>
              Alcotest.fail(text ++ ": should finish on accept")
            }
          );
        },
      );
      let f_open = Order.enter(Typed, Zipper.init(), "f(");
      let f_spaced = Order.enter(Typed, Zipper.init(), "f( )");
      Alcotest.(check(bool))(
        "f( runs as f() while f( ) keeps its hole",
        false,
        Test_MenhirCorpus.equal_terms(running(f_open), running(f_spaced)),
      );
      /* Tile.close_empty_pair preserves ApEmpty at MPat directly without
         relying on a later remold pass. */
      let mpat_ap: Tile.t = {
        id: Id.mk(),
        form: Form.Compound(Ap),
        sort: Sort.MPat,
        shards: [0, 1],
        children: [
          [Piece.Grout(Grout.mk_fits_shape(Nib.Shape.concave()))],
        ],
      };
      let closed_mpat = Tile.close_empty_pair(~keep_hole=_ => false, mpat_ap);
      Alcotest.(check(bool))(
        "MPat Ap collapses directly to ApEmpty at MPat",
        true,
        Form.equal(closed_mpat.form, Form.Compound(ApEmpty))
        && Sort.equal(closed_mpat.sort, Sort.MPat),
      );
      /* Manually probed holes inside open empty brackets stay as holes in
         both virtual completion and Accept All / Tab, and toggling a probe
         on the same segment never returns a stale cached completion. */
      List.iter(
        ["f(^^probe()", "(^^probe()", "[^^probe()", "{^^probe()"],
        ~f=text => {
          let z = Order.enter(Typed, Zipper.init(), text);
          List.iter([All_at_once, Tab], ~f=gesture =>
            switch (accepted_is_running(~accept=accept(gesture), z)) {
            | Same => ()
            | Another(what) => Alcotest.fail(what)
            | Not_finished =>
              Alcotest.fail(text ++ ": should finish on accept")
            }
          );
        },
      );
      let f_probed = with_probed_holes(0, f_open);
      Alcotest.(check(bool))(
        "f( runs as f() before probing and as f(?) after probing the same segment",
        false,
        Test_MenhirCorpus.equal_terms(running(f_open), running(f_probed)),
      );
      let f_open_seg = Zipper.unselect_and_zip(~erase_buffer=true, f_open);
      Alcotest.(check(bool))(
        "for_editor memo distinguishes probed from unprobed on the same segment",
        false,
        Poly.equal(
          CanonicalCompletion.for_editor(
            ~probed=Zipper.manual_ids(f_open),
            f_open_seg,
          ).
            completed_seg,
          CanonicalCompletion.for_editor(
            ~probed=Zipper.manual_ids(f_probed),
            f_open_seg,
          ).
            completed_seg,
        ),
      );
      /* Missing openers before lone closers must still be offered and
         accepted by Tab. */
      List.iter(
        [")", "]", "}"],
        ~f=closer => {
          let z =
            Order.enter(Typed, Zipper.init(), closer) |> Order.move_to(0);
          Alcotest.(check(bool))(
            closer ++ ": missing opener chip is offered before closer",
            true,
            Option.is_some(CompletionQuery.chip_at_caret(z)),
          );
          switch (accepted_is_running(~accept=accept_by_tab, z)) {
          | Same => ()
          | Another(what) => Alcotest.fail(what)
          | Not_finished => Alcotest.fail(closer ++ ": Tab should finish")
          };
        },
      );
    },
  );

/* A closing bracket placed before a written prefix (`=` of `=>`) anchors
   before that prefix, never after it. */
let prefix_before_bracket_closer =
  Alcotest.test_case(
    "a closing bracket stays before a delimiter prefix", `Quick, () =>
    List.iter(
      [
        ("case|(=", 6, "case|(=>  end", "case|()=>  end"),
        ("case|(a=", 7, "case|(a=>  end", "case|(a)=>  end"),
        ("case|[=", 6, "case|[=>  end", "case|[]=>  end"),
      ],
      ~f=((text, before_eq, expected_at_end, expected_full)) => {
        let z = Order.enter(Typed, Zipper.init(), text);
        switch (accepted_is_running(~accept=accept_all, z)) {
        | Same => ()
        | Another(what) => Alcotest.fail(what)
        | Not_finished => Alcotest.fail(text ++ ": accept_all not finished")
        };
        /* At the end (after `=`), Tab completes `=>` and `end`, never
           putting `)`/`]` after `=`. */
        let at_end = accept_by_tab(z);
        Alcotest.(check(string))(
          text ++ ": Tab at end does not trap = inside brackets",
          expected_at_end,
          text_in(at_end),
        );
        /* Accepting before `=` closes the bracket there, and then Tab
           at the end finishes the exact program that was running. */
        let closed =
          z
          |> Order.move_to(before_eq)
          |> accept_by_tab
          |> Order.move_to(before_eq + 2)
          |> accept_by_tab;
        Alcotest.(check(string))(
          text ++ ": bracket before prefix",
          expected_full,
          text_in(closed),
        );
        Alcotest.(check(bool))(
          text ++ ": accepted matches running",
          true,
          Test_MenhirCorpus.equal_terms(running(z), running(closed)),
        );
      },
    )
  );

/* A text is one program, pasted or typed. */
let typed_or_pasted = text =>
  Alcotest.test_case(
    "typed and pasted: " ++ text,
    `Quick,
    () => {
      let whole = Order.read_whole(text);
      List.iter(
        [Order.Typed, Pasted],
        ~f=entry => {
          let z = Order.enter(entry, Zipper.init(), text);
          Alcotest.(check(option(string)))(
            "is read as the text",
            None,
            Order.difference(text, whole, z),
          );
        },
      );
    },
  );

let derivation_operator =
  Alcotest.test_case(
    "a word between operands leaves a derivation unfinished", `Quick, () =>
    List.iter(
      [
        ("of_jdmt ? t x end", false),
        ("of_alfa_exp ? t x end", false),
        ("of_jdmt matched_arrow ? t matched_arrow with 1 end", false),
        ("of_jdmt matched_arrow ? with 1 end", true),
      ],
      ~f=((text, finished)) => {
        let read = Order.read_whole(text);
        Alcotest.(check(bool))(
          text,
          finished,
          is_finished(read, term_of(read)),
        );
      },
    )
  );

let move_across_a_delimiter =
  Alcotest.test_case(
    "cut and paste check the forms on each side of the cut", `Quick, () =>
    List.iter(
      [
        ("let", "_=in"),
        ("fun", "x->x"),
        ("type", "t=Int in 1"),
        ("1", "./x"),
      ],
      ~f=((keyword, body)) => {
        let history = {
          ...typed_in_order([keyword, " ", " ", body]),
          edits: [Add(Typed, [0, 1, 3]), Move([(1, 2)])],
        };
        let text = keyword ++ " " ++ body;
        Alcotest.(check(list(string)))(
          "states observed",
          [text, keyword ++ body, text],
          List.map(stages(history), ~f=stage => text_of(stage.after)),
        );
        Alcotest.(check(option(pair(string, string))))(
          "the first form with another id",
          None,
          first_lost_id(history),
        );
      },
    )
  );

let paste_inside_a_form =
  Alcotest.test_case(
    "pasting over half of a form keeps the id of the brackets around it",
    `Quick,
    () => {
      let typed = typed_in_order(["(", "(", "a", ")", ")"]);
      let history = {
        words:
          List.concat_map(typed.words, ~f=w =>
            w.id == 1
              ? [
                w,
                {
                  id: 5,
                  text: "(",
                },
              ]
              : [w]
          ),
        edits: typed.edits @ [Over(Pasted, [1, 2], [5])],
      };
      Alcotest.(check(option(pair(string, string))))(
        "the first form with another id",
        None,
        first_lost_id(history),
      );
    },
  );

/* The first keys of a paste can temporarily enclose the next form.
   Its own delimiters must survive that intermediate sort together. */
let paste_before_form =
  Alcotest.test_case(
    "a complete form keeps its delimiters when a paste starts like it",
    `Quick,
    () =>
    List.iter(
      [
        ("of_alfa_typ ", "reca->", "rec->->"),
        ("of_alfa_typ ", "rec a->", "rec->->"),
        ("of_alfa_typ ", "reca->", "rec a -> a end"),
        ("1 : ", "reca->", "rec a -> a"),
        ("", "funa ", "fun x -> x"),
        ("", "leta ", "let x = 1 in x"),
      ],
      ~f=((before, pasted, form)) => {
        let tokens = words_of(form);
        let history = {
          ...typed_in_order([before, pasted, ...tokens]),
          edits: [
            Add(Typed, [0, ...List.range(2, 2 + List.length(tokens))]),
            Add(Pasted, [1]),
          ],
        };
        let old_form = ({ after, steps, _ }: stage) => {
          let { z, _ } = List.last_exn(steps);
          let (places, form) =
            List.find_exn(
              forms(~paste=true, after, z),
              ~f=((places, form)) => {
                let t = List.hd_exn(form);
                let (chars, _, _) = List.hd_exn(places);
                fst(List.hd_exn(chars)) == 2
                && List.length(t.shards)
                == List.length(Form.label_of(t.form))
                && List.length(t.shards) > 1;
              },
            );
          (places, List.hd_exn(form).tile);
        };
        let stages = stages(history);
        Alcotest.(check(bool))(
          before ++ pasted ++ form,
          true,
          Poly.equal(
            old_form(List.hd_exn(stages)),
            old_form(List.last_exn(stages)),
          ),
        );
      },
    )
  );

let tests = [
  (
    "Typing Judge",
    brackets_that_were_there
    @ accepted_examples
    @ List.map(~f=still_wrong, wrong_offers)
    @ [tab_after_arrow, typed_or_pasted("1.2...1.2")]
    @ [
      tab_after_gap,
      tab_over_a_selection,
      empty_bracket_offers,
      prefix_before_bracket_closer,
      paste_inside_a_form,
      move_across_a_delimiter,
      derivation_operator,
    ]
    @ finished_texts
    @ same_ids
    @ values_after_edits
    @ accepted_offers(
        ~quick=1,
        ~count=500,
        "accepting all that is offered leaves the program that ran",
        All_at_once,
      )
    @ accepted_offers(
        ~quick=1,
        ~count=300,
        "accepting with Tab leaves the program that ran",
        Tab,
      )
    @ accepted_offers_with_probed_holes(~quick=1, ~count=300)
    @ [
      member_with_in,
      separate_lines,
      implied_brace,
      before_a_signature,
      restored_item(
        `Quick,
        "retyping the opener recovers its in before offering a brace",
        ["{", "{let a=1;"],
      ),
      restored_item(
        `Slow,
        "retyping the opener also works after a comment or a line break",
        [
          "{#c#",
          "{1;\n",
          "{let a=1\n  ",
          "{module N=1\n  ",
          "{type A=Int\n  ",
        ],
      ),
      paste_before_form,
      rule_in_definition,
      member_offered,
      offer_around_middle,
      brace_after_definition,
    ],
  ),
];

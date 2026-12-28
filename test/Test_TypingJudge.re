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
    [("(", ")"), ("[", "]"), ("{", "}"), ("if", "then"), ("then", "else")],
    ~f=((a, b)) =>
    count(a) == count(b)
  );
};

/* Typed from left to right, no delimiter of the text is loose or missing. */
let has_all_delimiters = (typed: Segment.t): bool =>
  !List.exists(Order.reading(typed).tokens, ~f=Reading.is_loose);

/* Nor is anything empty, broken or no form of its place. */
let is_finished = (typed: Segment.t, term: Exp.t): bool => {
  let is_broken = (term: Exp.term) =>
    switch (term) {
    | MultiHole(_)
    | Invalid(_) => true
    /* only what is wrong with the text itself is asked for */
    | _ => false
    };
  has_all_delimiters(typed)
  && List.is_empty(Order.reading(typed).holes)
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
      ? Unfinished
      : holds(program, z) ? Held(judge) : Other_program(judge);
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

/* Select, copy as CodeEditable does, delete, and paste at the offset of what is
   left. */
let cut_and_paste = (z, from, until, place): Zipper.t => {
  open Order;
  let z = z |> move_to(from) |> select_until(from, until);
  let copied = Printer.copied(~shown=false, ~holes="", ~concave_holes="", z);
  let cache = Parser.segment_cache^;
  if (copied.is_whole) {
    Parser.set_segment_cache(Some(copied.segment), copied.text);
  };
  Exn.protect(
    ~f=
      () =>
        z
        |> perform(_, Destruct(Local(Left, ByChar)))
        |> move_to(place)
        |> perform(_, Paste(copied.text)),
    ~finally=() => Parser.segment_cache := cache,
  );
};

/* The states after each key of the edit, of which each leaves the words that
   are then there. */
let steps_of = (words, there: list(word), z, edit): (list(word), list(step)) => {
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
            steps @ List.map(more, ~f=((now, z)) => {now, z}),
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
    | [] => (there, [])
    | [first, ..._] =>
      let at = offset_of(after, first.id);
      let s = text_of(run);
      (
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
    | [] => (there, [])
    | [first, ..._] =>
      let from = offset_of(there, first.id);
      let n = length(run);
      let keys = f => List.init(n, ~f);
      (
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
    let after =
      List.filter(with_(new_), ~f=w => !among(removed, w));
    switch (run, new_) {
    | ([first, ..._], [new_first, ..._]) =>
      let from = offset_of(there, first.id);
      let until = from + length(run);
      let at = offset_of(after, new_first);
      (
        after,
        List.is_empty(removed)
          ? apply(there, [Order.Copied(from, until, at)])
          : [
            {
              now: text_of(after),
              z: cut_and_paste(z, from, until, at),
            },
          ],
      );
    | _ => (there, [])
    };
  | Over(entry, old, ids) =>
    let old = run(old, there);
    let ids = List.filter(ids, ~f=id => !is_there(id));
    let old_ids = List.map(old, ~f=w => w.id);
    let new_ = run(ids, List.filter(with_(ids), ~f=w => !among(old_ids, w)));
    let after =
      List.filter(with_(List.map(new_, ~f=w => w.id)), ~f=w =>
        !among(old_ids, w)
      );
    switch (old, new_) {
    | ([first, ..._], [new_first, ..._])
        when offset_of(there, first.id) == offset_of(after, new_first.id) =>
      let from = offset_of(there, first.id);
      let until = from + length(old);
      (after, apply(there, [Order.Over(entry, from, until, text_of(new_))]));
    | _ => (there, [])
    };
  /* `states_of` knows what was there. */
  | Undo(_) => (there, [])
  | Wrap(first, last) =>
    let after = with_([first, last]);
    let from = offset_of(after, first);
    switch (List.find(words, ~f=w => w.id == first)) {
    | Some({text: ("(" | "[" | "{") as opening, _})
        when
          List.exists(words, ~f=w => w.id == last)
          && !is_there(first)
          && !is_there(last)
          && offset_of(after, last) > from + 1 =>
      let until = offset_of(after, last) - 1;
      (
        after,
        [
          {
            now: text_of(after),
            z:
              Order.(
                z
                |> move_to(from)
                |> select_until(from, until)
                |> perform(_, Insert(opening))
              ),
          },
        ],
      );
    | Some(_)
    | None => (there, [])
    };
  };
};

let text_in = (z: Zipper.t): string =>
  Order.print(Zipper.unselect_and_zip(~erase_buffer=true, z));

/* One edit: the words after it, and the states after each of its keys */
type stage = {
  edit,
  after: list(word),
  steps: list(step),
};

/* What the editor makes of the text by itself, as a space beside pasted code, is
   not a fault here: the history ends before it. */
let stages = ({ words, edits }: history): list(stage) => {
  /* `past` has what was there before each edit, latest first. */
  let rec go = (past, there, z, edits) =>
    switch (edits) {
    | [] => []
    | [edit, ...edits] =>
      let (after, steps) =
        switch (edit) {
        | Undo(n) =>
          switch (List.nth(past, n - 1)) {
          | Some((there, z)) => (there, [{ now: text_of(there), z }])
          | None => (there, [])
          }
        | Add(_)
        | Remove(_)
        | Move(_)
        | Copy(_)
        | Wrap(_)
        | Over(_) => steps_of(words, there, z, edit)
        };
      let as_expected =
        List.take_while(steps, ~f=({ now, z }) =>
          String.equal(text_in(z), now)
        );
      let stage = steps => { edit, after, steps };
      List.length(as_expected) < List.length(steps)
        ? [stage(as_expected)]
        : [
          stage(steps),
          ...go(
               [(there, z), ...past],
               after,
               Option.value_map(List.last(steps), ~default=z, ~f=s => s.z),
               edits,
             ),
        ];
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
    stages(history),
    ~init=[],
    ~f=(there, { edit, after, _ }) =>
    (after, Printf.sprintf("%s -> %S", show(there, edit), text_of(after)))
  )
  |> String.concat(~sep="\n  ");
};

/* --- Ids --- */

/* The forms with several delimiters, by the words that these are */
let forms = (there: list(word), z: Zipper.t): list((list(int), Tile.t)) => {
  let words =
    List.folding_map(
      there,
      ~init=0,
      ~f=(at, w) => {
        let stop = at + String.length(w.text);
        (stop, (w.id, at, stop));
      },
    );
  let words_at = (at, stop) =>
    List.filter_map(words, ~f=((id, from, until)) =>
      from < stop && at < until ? Some(id) : None
    );
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let tiles = EditingPrelude.find_tiles(Tile.is_multidelimiter, seg);
  let tokens = Order.reading(seg).tokens;
  List.map(
    tiles,
    ~f=t => {
      let own =
        List.filter(tokens, ~f=(token: Reading.token) =>
          Id.equal(token.tile, t.id)
        );
      (
        List.concat_map(own, ~f=token =>
          words_at(token.at, Reading.stop(token))
        ),
        t,
      );
    },
  );
};

/* A finished form that has the same words before and after an edit has the same
   id: what hangs on it, as a probe, stays there. The first that has not */
let lost_id =
    ((there, z): (list(word), Zipper.t), (after, z'): (list(word), Zipper.t))
    : option(string) => {
  let before = forms(there, z);
  List.find_map(forms(after, z'), ~f=((words, t')) =>
    List.find(before, ~f=((words', t)) =>
      List.equal(Int.equal, words, words')
      && Tile.is_complete(t)
      && Tile.is_complete(t')
      && List.equal(String.equal, Tile.label(t), Tile.label(t'))
      && !Id.equal(t.id, t'.id)
    )
    |> Option.map(~f=_ => String.concat(~sep=" ", Tile.label(t')))
  );
};

/* The first state, after the first text was typed, that breaks the property */
let first_other =
    (~observe=_ => (), ~known=_ => false, history): option(step) => {
  let stages = stages(history);
  let stages =
    switch (stages) {
    | [{ edit: Add(Typed, _), _ }, ...rest] => rest
    | _ => stages
    };
  List.concat_map(stages, ~f=stage => stage.steps)
  |> List.find(~f=({ z, _ }) => {
       let verdict = judge(z);
       observe(verdict);
       switch (verdict) {
       | Other_program(_) => !known(z)
       | Unfinished
       | Held(_) => false
       };
     });
};

/* The first edit after which a form has another id, and the form */
let first_lost_id = (history): option((string, string)) =>
  List.folding_map(
    stages(history),
    ~init=([], Zipper.init()),
    ~f=((there, z), { after, steps, _ }) => {
      let z' = Option.value_map(List.last(steps), ~default=z, ~f=s => s.z);
      let is_whole =
        String.equal(text_in(z'), text_of(after))
        && String.equal(text_in(z), text_of(there));
      (
        (after, z'),
        is_whole
          ? lost_id((there, z), (after, z'))
            |> Option.map(~f=form => (form, text_of(after)))
          : None,
      );
    },
  )
  |> List.find_map(~f=Fn.id);

/* --- Completion --- */

/* What runs: the term of the code with all that is missing filled in */
let running = (z: Zipper.t): Exp.t =>
  MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

let accept_all = (z: Zipper.t): Zipper.t =>
  Order.perform(z, ApplyCompletion(All));

let is_unfinished = (z: Zipper.t): bool =>
  !Segment.deep_tile_complete(
     Zipper.unselect_and_zip(~erase_buffer=true, z),
   );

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
  let accepted = is_unfinished(z) ? accept(z) : z;
  let text = saved_text(accepted);
  let typed = lazy(Order.read_whole(text));
  if (!is_unfinished(z)
      || is_unfinished(accepted)
      || !has_all_delimiters(Lazy.force(typed))) {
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
              Test_MenhirFuzz.print_core(ran),
              text,
              what,
              Test_MenhirFuzz.print_core(term),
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
let is_delimiter = (w: word) => Reading.is_member(Reading.delimiters, w.text);

/* From the one text to the other: some edits of delimiters, then, to `finish`,
   what is missing is added and what is too much is taken away, in any order. */
let gen_edits = (~finish=true, ~upto, texts: list((string, bool, bool)), st): history => {
  let int = Stdlib.Random.State.int(st);
  let pick = l => List.nth_exn(l, int(List.length(l)));
  let typed_or_pasted = () => int(3) == 0 ? Order.Pasted : Typed;
  let removal = () => pick([Backspace, Delete, Cut, Cut]);
  let line =
    ref(
      List.mapi(texts, ~f=(id, (text, first, last)) =>
        ({id, text}, first, last)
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
          let more = { id: List.length(texts) + w.id, text: String.drop_prefix(w.text, k) };
          delimiters := Set.add(Set.add(delimiters^, w.id), more.id);
          [({ ...w, text: String.prefix(w.text, k) }, first, last), (more, first, last)];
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
    do_(Move(pairs), ~gone=List.map(pairs, ~f=fst), List.map(pairs, ~f=snd));
  /* New words before the word or at the end, not there yet */
  let insert = (~before: option(int), texts: list(string)): list(int) => {
    let new_ =
      List.map(
        texts,
        ~f=text => {
          incr(fresh);
          let w = { id: fresh^, text };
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
    | 4 =>
      move(moved(range(), place()));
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
         || int(parts) == parts - 1 && parts > 1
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
    List.exists(words_of(form), ~f=Reading.is_member(Reading.later_delimiters));
  kind => {
    let (sharing, others) =
      List.partition_tf(Order.forms(kind), ~f=shares);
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
let rec gen_history = (~tries=20, ~finish=true, ~forms, ~plain, ~size, ~upto, st): history => {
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
    ? gen_history(~tries=tries - 1, ~finish, ~forms, ~plain, ~size, ~upto, st)
    : gen_edits(~finish, ~upto, texts, st);
};

/* One edit less, some words less, or words replaced by a number */
let shrink_history = ({words, edits}: history): QCheck.Iter.t(history) => {
  let n = List.length(words);
  let rec sizes = k => k == 0 ? [] : [k, ...sizes(k / 2)];
  let chunks =
    List.concat_map(sizes(n / 2), ~f=k =>
      List.map(List.range(0, n, ~stride=k), ~f=i => (i, i + k))
    );
  QCheck.Iter.(
    of_list(
      List.mapi(edits, ~f=(i, _) =>
        {words, edits: List.filteri(edits, ~f=(j, _) => i != j)}
      )
      @ List.map(chunks, ~f=((i, j)) =>
          {edits, words: List.filteri(words, ~f=(k, _) => k < i || k >= j)}
        )
      @ List.filter_map(chunks, ~f=((i, j)) =>
          j - i > 1
            ? Some({
                edits,
                words:
                  List.filter_mapi(words, ~f=(k, w) =>
                    k == i
                      ? Some({...w, text: "1"})
                      : k > i && k < j ? None : Some(w)
                  ),
              })
            : None
        ),
    )
  );
};

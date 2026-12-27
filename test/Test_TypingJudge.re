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

type verdict =
  | Unfinished
  | Held
  /* The same text typed from left to right is not the program either, and is
     what the editor holds: a matter of the text and not of the edits. */
  | Parsers_disagree
  /* It is not the program, but typed from left to right it would be. */
  | Other_program
  /* It is neither the program nor what is typed from left to right. */
  | Unlike_both
  /* The file parser refuses the text, and typed from left to right it is a
     finished program, which the editor holds or not. */
  | Held_as_typed
  | Other_than_typed;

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

/* Typed from left to right, no delimiter of the text is loose or missing, and
   nothing is empty, broken or no form of its place. */
let is_finished = (typed: Segment.t, term: Exp.t): bool => {
  let { tokens, holes, _ }: Reading.t = Order.reading(typed);
  let is_broken = (term: Exp.term) =>
    switch (term) {
    | MultiHole(_)
    | Invalid(_) => true
    /* only what is wrong with the text itself is asked for */
    | _ => false
    };
  List.is_empty(holes)
  && !List.exists(tokens, ~f=Reading.is_loose)
  && !Programs.has(is_broken, term);
};

let is_program = (text): bool =>
  Option.is_some(program_of(text))
  || may_be_finished(text)
  && {
    let typed = Order.read_whole(text);
    is_finished(typed, term_of(typed));
  };

/* If the text reads as a finished program, the editor holds exactly that. The
   file parser refuses some programs that can be typed, as `let x = y = 1 in 2`.
   For these the judge is the same text typed from left to right. */
let judge = (z: Zipper.t): verdict => {
  let text = Order.print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  let typed = lazy(Order.read_whole(text));
  let term = lazy(term_of(Lazy.force(typed)));
  let as_typed = () =>
    Option.is_none(Order.difference(text, Lazy.force(typed), z));
  switch (program_of(text)) {
  | None =>
    may_be_finished(text)
    && is_finished(Lazy.force(typed), Lazy.force(term))
      ? holds(Lazy.force(term), z) ? Held_as_typed : Other_than_typed
      : Unfinished
  | Some(program) when holds(program, z) => Held
  | Some(program) =>
    if (holds(program, Zipper.unzip(Lazy.force(typed)))) {
      Other_program;
    } else if (as_typed()) {
      Parsers_disagree;
    } else {
      Unlike_both;
    }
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
  | Wrap(int, int);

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
      | Wrap(_) => []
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

/* What the editor makes of the text by itself, as a space beside pasted code, is
   not a fault here: the history ends before it. */
let steps = ({ words, edits }: history): list(step) => {
  let rec go = (there, z, edits) =>
    switch (edits) {
    | [] => []
    | [edit, ...edits] =>
      let (there, steps) = steps_of(words, there, z, edit);
      let as_expected =
        List.take_while(steps, ~f=({ now, z }) =>
          String.equal(
            Order.print(Zipper.unselect_and_zip(~erase_buffer=true, z)),
            now,
          )
        );
      List.length(as_expected) < List.length(steps)
        ? as_expected
        : as_expected
          @ go(
              there,
              Option.value_map(List.last(steps), ~default=z, ~f=s => s.z),
              edits,
            );
    };
  go([], Zipper.init(), edits);
};

let show_history = ({ words, edits }: history): string => {
  let is_after = (id, w) =>
    List.drop_while(words, ~f=w => w.id != id)
    |> List.exists(~f=w' => w'.id == w.id);
  let show = (there, edit) => {
    let text = ids =>
      List.filter(words, ~f=w => List.mem(ids, w.id, ~equal=Int.equal))
      |> text_of;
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
    | Wrap(first, last) =>
      Printf.sprintf(
        "select %S and type %S",
        List.drop_while(there, ~f=w => !is_after(first, w))
        |> List.take_while(~f=w => !is_after(last, w))
        |> text_of,
        text([first]),
      )
    };
  };
  List.folding_map(
    edits,
    ~init=([], Zipper.init()),
    ~f=((there, z), edit) => {
      let (after, steps) = steps_of(words, there, z, edit);
      let z = Option.value_map(List.last(steps), ~default=z, ~f=s => s.z);
      ((after, z), show(there, edit) ++ " -> " ++ Printf.sprintf("%S", text_of(after)));
    },
  )
  |> String.concat(~sep="\n  ");
};

/* The first state, after the first text was typed, that breaks the property */
let first_other =
    (~observe=_ => (), ~known=_ => false, history): option(step) => {
  let typed =
    switch (history.edits) {
    | [Add(Typed, _) as first, ..._] =>
      List.length(steps({...history, edits: [first]}))
    | _ => 0
    };
  List.drop(steps(history), typed)
  |> List.find(~f=({z, _}) => {
       let verdict = judge(z);
       observe(verdict);
       switch (verdict) {
       | Other_program
       | Other_than_typed
       | Unlike_both => !known(z)
       | Unfinished
       | Held
       | Held_as_typed
       | Parsers_disagree => false
       };
     });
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

/* From the one text to the other: some edits of delimiters, then what is
   missing is added and what is too much is taken away, in any order. */
let gen_edits = (~upto, texts: list((string, bool, bool)), st): history => {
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
  let do_ = edit => edits := [edit, ...edits^];
  let add = ids => {
    do_(Add(typed_or_pasted(), ids));
    set(ids, true);
  };
  let remove = ids => {
    do_(Remove(removal(), ids));
    set(ids, false);
  };
  /* New words, there from now on, before the word or at the end */
  let insert = (~before: option(int), texts: list(string)): list(int) => {
    let n = List.length(line^);
    let new_ = List.mapi(texts, ~f=(i, text) => ({id: n + i, text}, true, false));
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
    let delimiters = List.filter(there, ~f=is_delimiter);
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
      do_(Wrap(List.hd_exn(first), List.hd_exn(closing)));
      (first, closing);
  };
  let edit_once = () =>
    switch (int(9)) {
    | 0
    | 1 => remove(ids_of(range()))
    | 2 =>
      let ids = ids_of(range());
      remove(ids);
      add(ids);
    | 3 => do_(Copy(moved(range(), place())))
    | 4 =>
      let run = range();
      let pairs = moved(run, place());
      do_(Move(pairs));
      set(ids_of(run), false);
    | 5 =>
      /* To beside another one of the same */
      let w = some_word();
      let same =
        List.filter(there(), ~f=w' =>
          w'.id != w.id && String.equal(w.text, w'.text)
        );
      if (!List.is_empty(same)) {
        do_(Move(moved([w], Some(pick(same).id))));
        set([w.id], false);
      };
    | 6 => ignore(wrap())
    | 7 =>
      let (first, last) = wrap();
      List.iter(int(2) == 0 ? [first, last] : [last, first], ~f=remove);
    | _ =>
      let ids = insert(~before=place(), [" ", some_word().text, " "]);
      do_(Add(typed_or_pasted(), ids));
    };
  let first = ids_of(there());
  do_(Add(Typed, first));
  for (_ in 1 to int(upto + 1)) {
    if (!List.is_empty(there())) {
      edit_once();
    };
  };
  /* A word that is too much can be moved to where one is missing. */
  List.iter(line^, ~f=((w, is_there, last)) =>
    if (is_there && !last && is_delimiter(w) && int(2) == 0) {
      let missing =
        List.filter(line^, ~f=((w', there', last')) =>
          last' && !there' && String.equal(w.text, w'.text)
        );
      if (!List.is_empty(missing)) {
        let (w', _, _) = pick(missing);
        do_(Move([(w.id, w'.id)]));
        set([w.id], false);
        set([w'.id], true);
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
let rec gen_history = (~tries=20, ~forms, ~plain, ~size, ~upto, st): history => {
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
    ? gen_history(~tries=tries - 1, ~forms, ~plain, ~size, ~upto, st)
    : gen_edits(~upto, texts, st);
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

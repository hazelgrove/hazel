open Haz3lcore;
open Language;

/* How a text is read: which form each of its tokens is a part of, and where its
   holes are. Two readings of one text are compared token by token. Where they
   dispute whose a token is, an exception can cover that dispute alone; the
   rest of the text is compared all the same (reads_alike). */

type token = {
  at: int,
  word: string,
  form: Form.t,
  sort: Sort.t,
  /* The delimiters of its form that are there, and which of the form's it is */
  shards: list(int),
  shard: int,
  tile: Id.t,
  /* Where the brackets around it end, or the text */
  upto: int,
};

type hole = {
  at: int,
  shape: Grout.shape,
};

type t = {
  text: string,
  tokens: list(token),
  holes: list(hole),
};

/* What is folded is read as its code. A hole stands before the spaces that it
   is among. */
let of_segment = (~print, seg: Segment.t): t => {
  let width = seg => String.length(print(seg));
  let rec go = (at, seg: Segment.t): (list(token), list(hole)) => {
    let upto = at + width(seg);
    let (_, found) =
      List.fold_map(
        seg,
        ~init=at,
        ~f=(at, p: Piece.t) => {
          let found =
            switch (p) {
            | Tile(t) =>
              let (_, parts) =
                List.fold_mapi(
                  t.shards,
                  ~init=at,
                  ~f=(i, at, shard) => {
                    let word = Tile.token(t, shard);
                    let child = List.nth(t.children, i);
                    let inside = at + String.length(word);
                    let token = {
                      at,
                      word,
                      form: t.form,
                      sort: t.sort,
                      shards: t.shards,
                      shard,
                      tile: t.id,
                      upto,
                    };
                    let (tokens, holes) =
                      Option.value_map(
                        child,
                        ~default=([], []),
                        ~f=go(inside),
                      );
                    (
                      inside + Option.value_map(child, ~default=0, ~f=width),
                      ([token, ...tokens], holes),
                    );
                  },
                );
              (
                List.concat_map(parts, ~f=fst),
                List.concat_map(parts, ~f=snd),
              );
            | Grout({ shape, _ }) => (
                [],
                [
                  {
                    at,
                    shape,
                  },
                ],
              )
            | Secondary(_) => ([], [])
            | Projector(pr) => go(at, Piece.unparenthesize(pr.syntax))
            };
          (at + width([p]), found);
        },
      );
    (List.concat_map(found, ~f=fst), List.concat_map(found, ~f=snd));
  };
  let (tokens, holes) = go(0, EditingPrelude.holes_first(seg));
  {
    text: print(seg),
    tokens,
    holes,
  };
};

let stop = (t: token) => t.at + String.length(t.word);

/* The words of the forms that have several: `let`, `=`, `in` */
let delimiters = {
  let labels =
    List.map(Form.forms, ~f=((_, { label, _ }: Form.def)) => label);
  List.filter(labels, ~f=label => List.length(label) > 1) |> List.concat;
};

/* Those that do not come first, as `in` */
let later_delimiters =
  List.concat_map(Form.forms, ~f=((_, { label, _ }: Form.def)) =>
    List.drop(label, 1)
  );
let is_member = List.mem(~equal=String.equal);
let empty_pairs = ["()", "[]", "{}"];

/* Whether the two readings have the same token here, as the same one of the
   same delimiters. Which form has these (`(` and `)` are a group's or a
   call's) goes with its place, as the sort does. But a stray `end` can stand
   for an operand or between two. */
let same_owner = (a: token, b: token) =>
  a.at == b.at
  && String.equal(a.word, b.word)
  && Poly.equal(Form.label_of(a.form), Form.label_of(b.form))
  && Poly.equal(a.shards, b.shards)
  && a.shard == b.shard
  && (
    Poly.equal(a.form, b.form)
    || List.length(Form.label_of(a.form)) > 1
    || !is_member(later_delimiters, a.word)
  );

/* Whether the change of the one text into the other leaves every delimiter its
   form: neither reading has a delimiter in the part that changed, and in a
   fresh one no token outside of it changes its owner. */
let leaves_owners = (~before: t, ~fresh as after: t, ~got: t): bool => {
  let shorter =
    Int.min(String.length(before.text), String.length(after.text));
  let left = String.length(String.common_prefix2(before.text, after.text));
  let right =
    Int.min(
      shorter - left,
      String.length(String.common_suffix2(before.text, after.text)),
    );
  let kept = ({ text, tokens, _ }) => {
    let length = String.length(text);
    List.partition_map(tokens, ~f=t =>
      if (stop(t) <= left) {
        First(t);
      } else if (t.at >= length - right) {
        /* By its distance from the end */
        First({
          ...t,
          at: t.at - length,
        });
      } else {
        Second(t);
      }
    );
  };
  let (before, removed) = kept(before);
  let (after, added) = kept(after);
  let (_, there) = kept(got);
  !
    List.exists(removed @ added @ there, ~f=t =>
      is_member(delimiters @ empty_pairs, t.word)
    )
  && List.equal(same_owner, before, after);
};

/* --- Disputes --- */

/* Tokens that the two readings divide or own differently, with the other
   delimiters of all the forms that claim one of them. */
type dispute = {
  fresh: list(token),
  got: list(token),
  /* The program, read whole, has all the delimiters of its forms, and no
     others */
  finished: bool,
};

/* A delimiter whose form is not finished, or which is of no form that its place
   has (sort Any), as the `->` after `fund x` */
let is_loose = (t: token) =>
  List.length(t.shards) < List.length(Form.label_of(t.form))
  || is_member(delimiters, t.word)
  && (
    switch (t.form) {
    | Compound(_) => Sort.equal(t.sort, Any)
    | Tok(_)
    | TokInfix(_) => true
    }
  );

let disputes = (fresh: t, got: t): list(dispute) => {
  let finished = !List.exists(fresh.tokens, ~f=is_loose);
  let tokens =
    List.map(fresh.tokens, ~f=t => (true, t))
    @ List.map(got.tokens, ~f=t => (false, t));
  let same = ((of_fresh, a: token), (of_fresh', b: token)) =>
    Bool.equal(of_fresh, of_fresh') && a.at == b.at;
  /* Two delimiters of one form, or two claims to one place */
  let linked = ((of_fresh, a: token), (of_fresh', b: token)) =>
    Bool.equal(of_fresh, of_fresh')
      ? Id.equal(a.tile, b.tile) : a.at < stop(b) && b.at < stop(a);
  let rec all_linked = found => {
    let more =
      List.filter(tokens, ~f=t =>
        !List.mem(found, t, ~equal=same) && List.exists(found, ~f=linked(t))
      );
    List.is_empty(more) ? found : all_linked(more @ found);
  };
  let is_disputed = ((of_fresh, t)) =>
    !List.exists((of_fresh ? got : fresh).tokens, ~f=same_owner(t));
  let in_order =
    List.sort(~compare=(a: token, b) => Int.compare(a.at, b.at));
  List.filter(tokens, ~f=is_disputed)
  |> List.fold(~init=[], ~f=(found, t) =>
       List.exists(found, ~f=List.mem(_, t, ~equal=same))
         ? found : [all_linked([t]), ...found]
     )
  |> List.rev_map(~f=dispute => {
       let (fresh, got) = List.partition_tf(dispute, ~f=fst);
       {
         fresh: in_order(List.map(fresh, ~f=snd)),
         got: in_order(List.map(got, ~f=snd)),
         finished,
       };
     });
};

/* From the first of the disputed delimiters to the last */
let extent = ({ fresh, got, _ }: dispute): (int, int) => {
  let tokens = fresh @ got;
  (
    List.fold(tokens, ~init=Int.max_value, ~f=(n, t) => Int.min(n, t.at)),
    List.fold(tokens, ~init=0, ~f=(n, t) => Int.max(n, stop(t))),
  );
};

/* --- The rest --- */

/* What is read differently outside of the disputes, or None. A form or sort may
   differ in the operands of a disputed form: the token before it, and what
   follows it up to the end of the brackets around it. A hole may differ within
   a disputed form, and beside anything that may differ and does. */
let difference_outside =
    (disputes: list(dispute), fresh: t, got: t): option(string) => {
  let blank = i =>
    i >= 0
    && i < String.length(fresh.text)
    && Char.is_whitespace(fresh.text.[i]);
  let rec skip_left = i => blank(i - 1) ? skip_left(i - 1) : i;
  let rec skip_right = i => blank(i) ? skip_right(i + 1) : i;
  let is_operand = (t: token) =>
    List.exists(
      disputes,
      ~f=d => {
        let (from, _) = extent(d);
        let upto =
          List.fold(d.fresh @ d.got, ~init=0, ~f=(n, t) =>
            Int.max(n, t.upto)
          );
        skip_left(from) <= stop(t) && t.at <= upto;
      },
    );
  let differ =
    List.filter_map(fresh.tokens, ~f=t =>
      List.find(got.tokens, ~f=t' =>
        same_owner(t, t')
        && !(Poly.equal(t.form, t'.form) && Sort.equal(t.sort, t'.sort))
      )
      |> Option.map(~f=t' => (t, t'))
    );
  let places =
    List.map(disputes, ~f=extent)
    @ List.map(differ, ~f=((t, _)) => (t.at, stop(t)));
  let hole = (which, a, b) =>
    List.find(a.holes, ~f=h =>
      !List.mem(b.holes, h, ~equal=Poly.equal)
      && !
           List.exists(places, ~f=((from, until)) =>
             skip_left(from) <= h.at && h.at <= skip_right(until)
           )
    )
    |> Option.map(~f=(h: hole) =>
         Printf.sprintf("%s hole at %d", which, h.at)
       );
  let show = (t: token) =>
    Form.show(t.form) ++ " of sort " ++ Sort.show(t.sort);
  switch (List.find(differ, ~f=((t, _)) => !is_operand(t))) {
  | Some((t, t')) =>
    Some(
      Printf.sprintf(
        "`%s` at %d is %s, not %s",
        t.word,
        t.at,
        show(t'),
        show(t),
      ),
    )
  | None =>
    Option.first_some(hole("no", fresh, got), hole("an extra", got, fresh))
  };
};

/* --- The property --- */

/* The one thing that may be read otherwise, under its name. */
type exception_ = {
  name: string,
  covers: dispute => bool,
};

type verdict =
  | Alike
  | Excused(list(string))
  | Otherwise(string);

let show_dispute = ({ fresh, got, _ }: dispute) => {
  let words = tokens =>
    String.concat(
      ~sep=" ",
      List.map(tokens, ~f=t =>
        Printf.sprintf("`%s`(%d, %s)", t.word, t.at, Form.show(t.form))
      ),
    );
  words(got) ++ " instead of " ++ words(fresh);
};

/* Two readings of a text are alike: each token is the same delimiter of the
   same form unless a named exception covers that dispute, and outside of these
   the forms, sorts and holes are the same. */
let reads_alike = (~exceptions, fresh: t, got: t): verdict => {
  let disputes = disputes(fresh, got);
  let name = d => List.find(exceptions, ~f=({ covers, _ }) => covers(d));
  switch (List.find(disputes, ~f=d => Option.is_none(name(d)))) {
  | Some(d) => Otherwise(show_dispute(d))
  | None =>
    switch (difference_outside(disputes, fresh, got), disputes) {
    | (Some(difference), _) => Otherwise(difference)
    | (None, []) => Alike
    | (None, [_, ..._]) =>
      Excused(
        List.filter_map(disputes, ~f=name)
        |> List.map(~f=({ name, _ }) => name)
        |> List.dedup_and_sort(~compare=String.compare),
      )
    }
  };
};

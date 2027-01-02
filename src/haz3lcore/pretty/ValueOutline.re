/* Andrew Blinn's drawer outline (#2865). Paths identify occurrences, so two
   uses of a shared subtree can be opened independently. A source supplies
   a bounded one-line printer and one level of children on demand. */
open Util;

module Paths = Stdlib.Map.Make(String);
type choice =
  | Open(bool)
  | Show(int);
type folds = {
  opened: Paths.t(bool),
  shown: Paths.t(int),
};
let no_folds = {
  opened: Paths.empty,
  shown: Paths.empty,
};
let change = (folds, key, choice) =>
  switch (choice) {
  | Open(b) => {
      ...folds,
      opened: Paths.add(key, b, folds.opened),
    }
  | Show(n) => {
      ...folds,
      shown: Paths.add(key, n, folds.shown),
    }
  };

let closed = (folds, key) =>
  Poly.(Paths.find_opt(key, folds.opened) == Some(false));
let ellipsis = "…";
let count_note = (n, noun) =>
  string_of_int(n) ++ " more " ++ noun ++ (n == 1 ? "" : "s");
let cols = Unicode.Width.columns_of_string;
let child_key = (key, i) =>
  String.is_empty(key) ? string_of_int(i) : key ++ "." ++ string_of_int(i);

/* The count may walk a list spine. Taking a page neither allocates a node
   for the tail nor asks a printer about its members. */
type node('source) = {
  origin: option('source),
  segment: option(Lazy.t(Segment.t)),
  label_segment: option((Lazy.t(Segment.t), string)),
  reveal: bool,
  inline: int => option(string),
  shape: shape('source),
}
and shape('source) =
  | Leaf(int => Segment.t)
  | Group(group('source))
and group('source) = {
  /* An alias is a reference. Never infer a request to follow it from the
     space occupied by its spelling. */
  reference: option(string),
  noun: string,
  opener: string,
  closer: string,
  separator: string,
  /* What stands for the group when it is folded and not on one line. */
  brief: string,
  count: Lazy.t(int),
  take: int => list((string, node('source))),
};
let from = (value, n) => {
  ...n,
  origin: Some(value),
};
let with_label_segment = (seg, sep, n) => {
  ...n,
  label_segment: Some((seg, sep)),
};
let leaf = (~reveal=false, ~segment=?, ~inline, pretty) => {
  reveal,
  origin: None,
  segment,
  label_segment: None,
  inline,
  shape: Leaf(pretty),
};
let group_by =
    (
      ~reveal=false,
      ~reference=?,
      ~noun="item",
      ~inline,
      ~opener,
      ~closer,
      ~separator,
      ~brief=opener ++ ellipsis ++ closer,
      ~children,
      items,
    ) => {
  origin: None,
  segment: None,
  label_segment: None,
  reveal,
  inline,
  shape:
    Group({
      reference,
      noun,
      opener,
      closer,
      separator,
      brief,
      count: lazy(List.length(items)),
      take: n => List.take(items, n) |> children,
    }),
};

let group =
    (
      ~reveal=false,
      ~reference=?,
      ~noun=?,
      ~inline,
      ~opener,
      ~closer,
      ~separator,
      ~brief=?,
      ~child,
      items,
    ) =>
  group_by(
    ~reveal,
    ~reference?,
    ~noun?,
    ~inline,
    ~opener,
    ~closer,
    ~separator,
    ~brief?,
    ~children=List.map(~f=child),
    items,
  );

type body('source) =
  | Text(string, option('source))
  | Segment(Segment.t)
  | Summary(string, string)
  | Pretty(string, Segment.t, int)
  | More(string, int, int, string);

type out('source) =
  | Row(string, option((Segment.t, string)), body('source), string)
  | Block(block('source))
and block('source) = {
  key: string,
  label: string,
  label_seg: option((Segment.t, string)),
  opener: string,
  kids: list(out('source)),
  closer: string,
  suffix: string,
};

/* A sum or a definition has nothing after its last row, unless it has to
   be separated from a next entry. */
let last_row = (closer, suffix) =>
  Option.some_if(
    !(String.is_empty(closer) && String.is_empty(suffix)),
    closer ++ suffix,
  );
let closing_row = (b: block('source)) => last_row(b.closer, b.suffix);

let rec rows = (o: out('source)): int =>
  switch (o) {
  | Row(_, _, Pretty(_, _, r), _) => max(1, r)
  | Row(_, _, Text(_) | Segment(_) | Summary(_) | More(_), _) => 1
  | Block(b) =>
    let ends = Option.is_some(closing_row(b)) ? 2 : 1;
    List.fold_left(~f=(acc, k) => acc + rows(k), ~init=ends, b.kids);
  };

let row_count = seg =>
  Measured.of_segment(seg, ProjectorCore.Shape.Map.empty, Id.Map.empty)
  |> Measured.total_rows;

let flat = (n, room) =>
  room < 1 ? None : Option.filter(n.inline(room), ~f=s => cols(s) <= room);

/* The cost of opening a group is its children and its closing delimiter.
   Spend rows breadth first. A long root gets a prefix and a count. No trial
   layouts of the hidden suffix or of a folded group's children. */
let fit = (~width, ~rows, ~folds, root) => {
  let queue = Queue.create();
  let remaining = ref(rows - 1);
  let base = ref(no_folds);
  Queue.enqueue(queue, ("", root, 0, width, ""));
  while (remaining^ > 0 && !Queue.is_empty(queue)) {
    let (key, n, indent, room, suffix) = Queue.dequeue_exn(queue);
    switch (n.shape) {
    | Leaf(_) => ()
    | Group(g)
        when
          Option.is_none(g.reference)
          && !closed(folds, key)
          && Option.is_none(flat(n, room)) =>
      let count = Lazy.force(g.count);
      let finish = Option.is_some(last_row(g.closer, suffix)) ? 1 : 0;
      let whole = count + finish <= remaining^;
      let shown =
        whole ? count : String.is_empty(key) ? remaining^ - finish - 1 : 0;
      if (shown > 0) {
        base := change(base^, key, Open(true));
        if (!whole) {
          base := change(base^, key, Show(shown));
        };
        remaining := remaining^ - finish - (whole ? count : shown + 1);
        if (remaining^ > 0) {
          List.iteri(
            g.take(shown),
            ~f=(i, (label, child)) => {
              let suffix = i == count - 1 ? "" : g.separator;
              let end_cols = cols(suffix);
              let room = width - indent - 2 - cols(label) - end_cols;
              Queue.enqueue(
                queue,
                (child_key(key, i), child, indent + 2, room, suffix),
              );
            },
          );
        };
      };
    | Group(_) => ()
    };
  };
  base^;
};

let layout = (~width, ~rows, ~fit_rows=?, ~folds, root) => {
  /* A row in the context shares the automatic budget with its neighbours.
     Opening it by hand may still request a whole page. */
  let budget = Option.value(fit_rows, ~default=rows);
  let base = fit(~width, ~rows=budget, ~folds, root);
  let chunk = max(1, rows - 3);
  let rec emit = (key, indent, label, n, suffix) => {
    let room = width - indent - cols(label) - cols(suffix);
    let room = n.reveal ? max(20, room) : room;
    let auto = Paths.mem(key, base.opened);
    let choice = Paths.find_opt(key, folds.opened);
    /* The diagnostic can request the path to a marked row even if
       that takes it below the fold. An explicit close still wins. */
    let reveal =
      n.reveal
      && !auto
      && Option.is_none(choice)
      && Option.is_none(flat(n, room));
    let opened = Option.value(choice, ~default=auto || reveal);
    let label_seg =
      Option.map(n.label_segment, ~f=((seg, sep)) =>
        (Lazy.force(seg), sep)
      );
    let row = body => Row(label, label_seg, body, suffix);
    switch (n.shape) {
    | Group(g) when opened =>
      let count = Lazy.force(g.count);
      let limit =
        Paths.find_opt(key, base.shown)
        |> Option.value(~default=auto ? count : chunk);
      let shown =
        min(
          count,
          max(
            limit,
            Option.value(Paths.find_opt(key, folds.shown), ~default=0),
          ),
        );
      let kids =
        List.mapi(g.take(shown), ~f=(i, (label, child)) => {
          emit(
            child_key(key, i),
            indent + 2,
            label,
            child,
            i == count - 1 ? "" : g.separator,
          )
        });
      let more =
        shown < count
          ? [
            Row(
              "",
              None,
              More(key, count - shown, min(count, shown + chunk), g.noun),
              "",
            ),
          ]
          : [];
      Block({
        key,
        label,
        label_seg,
        opener: g.opener,
        kids: kids @ more,
        closer: g.closer,
        suffix,
      });
    | Group({ reference: Some(name), _ }) => row(Text(name, n.origin))
    | Group(g) =>
      switch (Poly.(choice == Some(false)) ? None : flat(n, room)) {
      | Some(s) => row(Text(s, n.origin))
      | None => row(Summary(key, g.brief))
      }
    | Leaf(pretty) =>
      switch (flat(n, room)) {
      | Some(s) =>
        switch (n.segment) {
        | Some(seg) => row(Segment(Lazy.force(seg)))
        | None => row(Text(s, n.origin))
        }
      | None
          when
            opened
            || budget > 1
            && String.is_empty(key)
            && Option.is_none(choice) =>
        let seg = pretty(max(20, room));
        row(Pretty(key, seg, row_count(seg)));
      | None => row(Summary(key, ellipsis))
      }
    };
  };
  emit("", 0, "", root, "");
};

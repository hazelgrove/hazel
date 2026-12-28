/* An entry holds a program and what was read of it (its parse, its
   completion), and every edit makes a new program, so only a few large ones
   are kept. Many small ones are asked for at once: the code blocks of a lesson
   at every draw, an exercise's cells at every key. Every table of whole
   programs is made here, so all obey the same bounds. [is_large] is asked of a
   new entry's key and value, never on a hit. */
/* [previous] is a hint on a miss. Keep the parts needed for an edit
   beside the result, subject to exactly the same eviction. Neither the
   previous key nor its value is a link in the new entry. */
let small_bound = 64;
let large_bound = 8;

let memo = (~is_large, f) => {
  open Core.Hash_queue;
  let table = () => create(Core.Hashtbl.Hashable.poly);
  let (small, large) = (table(), table());
  let find = key =>
    switch (lookup_and_move_to_back(small, key)) {
    | Some(_) as found => found
    | None => lookup_and_move_to_back(large, key)
    };
  (hint, key) =>
    switch (find(key)) {
    | Some(value) => value
    | None =>
      let value = f(find, hint, key);
      let (table, bound) =
        is_large(key, value) ? (large, large_bound) : (small, small_bound);
      if (length(table) >= bound) {
        ignore(dequeue_front(table));
      };
      ignore(enqueue_back(table, key, value));
      value;
    };
};

let is_large = Segment.has_more_pieces(~than=1000);

/* One structural summary of a segment: a content hash over all nested
   pieces (so edits inside a top-level let or module body do not collide
   in the hash bucket and force whole-program structural equality) and
   whether the segment exceeds the large-program piece threshold (matching
   Segment.has_more_pieces ~than:1000). Cached on the Segment.t pointer in
   [shared] so MakeTerm, Measured, and prior-hint lookups compute it once. */
let seg_summary = (seg: Segment.t): (int, bool) => {
  let count = ref(0);
  let hash = ref(0);
  let rec go_seg = (seg: Segment.t) =>
    switch (seg) {
    | [] => ()
    | [Secondary({ content: Whitespace(s), _ }), ...tl] =>
      incr(count);
      let len = String.length(s);
      hash := hash^ * 31 + (len > 0 ? Char.to_int(s.[0]) + len : 0);
      go_seg(tl);
    | [
        Tile({ form: Form.Tok(tok) | Form.TokInfix(tok), children: [], _ }),
        ...tl,
      ] =>
      incr(count);
      hash := hash^ * 31 + String.hash(tok);
      go_seg(tl);
    | [p, ...tl] =>
      incr(count);
      go_inner(p);
      go_seg(tl);
    }
  and go_kids = (kids: list(Segment.t)) =>
    switch (kids) {
    | [] => ()
    | [k, ...ks] =>
      go_seg(k);
      go_kids(ks);
    }
  and go_inner = (p: Piece.t) =>
    switch (p) {
    | Tile({ form, children, _ }) =>
      hash :=
        hash^
        * 31
        + (
          switch (form) {
          | Form.Tok(tok)
          | Form.TokInfix(tok) => String.hash(tok)
          | Form.Compound(fam) => Stdlib.Hashtbl.hash(fam)
          }
        );
      go_kids(children);
    | Projector({ syntax, _ }) => go_inner(syntax)
    | Secondary({ content: Whitespace(s), _ }) =>
      let len = String.length(s);
      hash := hash^ * 31 + (len > 0 ? Char.to_int(s.[0]) + len : 0);
    | Secondary({ content: Comment(s), _ }) =>
      hash := hash^ * 31 + String.hash(s)
    | Grout(_) => hash := hash^ * 31 + 1
    };
  go_seg(seg);
  (hash^, count^ > 1000);
};

/* On undo or deletion a newly zipped segment can equal one already
   cached, down to the ids. After the first exact hit let the other
   passes compare against that same object. Remember the equivalence
   and its summary only for the lifetime of the new zip. No history of stamps. */
let shared: Util.PhysMemo.t(Segment.t, (Segment.t, int, bool)) =
  Util.PhysMemo.create();
type key('a) = ('a, Segment.t);

/* A bounded polymorphic hash sees only the start of the program. A
   change inside a top-level definition or near the end then compares
   the whole program with each old one, on lookup and again on insertion.
   Mix in all tokens and delimiters once per Segment.t. The complete
   original key still decides equality, including nested pieces,
   whitespace, masks and IDs. */
let incremental = f => {
  let index = ((context, original)) => {
    let (seg, stamp, large) =
      switch (Util.PhysMemo.find(shared, original)) {
      | Some(entry) => entry
      | None =>
        let (stamp, large) = seg_summary(original);
        (original, stamp, large);
      };
    ((stamp, (context, seg)), large);
  };
  let get =
    memo(
      ~is_large=(_, (_, large, _)) => large,
      (find, (prev, large), (_, (_, seg) as key)) => {
        let prior =
          Option.bind(prev, ~f=k => find(fst(index(k))))
          |> Option.map(~f=((_, _, v)) => v);
        (seg, large, f(prior, key));
      },
    );
  (~previous=?, (_, original) as key) => {
    let ((stamp, _) as indexed, large) = index(key);
    let (saved, _, value) = get((previous, large), indexed);
    /* Record the first representative, even on a miss (itself).
       Later hits cannot link representatives into a chain. */
    ignore(
      Util.PhysMemo.find_or_add(shared, original, ~compute=() =>
        (saved, stamp, large)
      ),
    );
    value;
  };
};

let hinted = (~is_large, f) =>
  memo(~is_large, (_, hint, key) => f(hint, key));

let by_size = f => {
  let memo = incremental((_, key) => f(key));
  key => memo(key);
};

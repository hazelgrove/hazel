open Alcotest;
open Haz3lcore;
open Language;
open Poly;
module P = ItemProgram;
module S = EditSession;

/* After every step of an editing session, what the editor keeps item by
   item is what it would compute from nothing: normalized segment, parse,
   layout, view, completion, statics, evaluation request.

   Three tests hold it, on programs of items that define and use types
   through modules (ItemProgram):
   - every small program with every edit of a whole item (statics);
   - every kind of edit with every way a use can reach what it changes: it
     fails if one of these pairs is never tried;
   - random sessions through the editor's own update functions, with
     characters typed, undo, redo and probes in between (every layer).

   The law does not hold yet. The differences below are known, and a
   session goes on past them, from cold caches; each has its smallest
   example among the "Known Bug" tests. Any other difference fails */

type known =
  /* per-item statics keeps a stale item: which bug, KnownStale says */
  | Stale(KnownStale.bug)
  /* unfinished syntax that is read or completed otherwise item by item */
  | Shape(LayerCheck.shape)
  | Phantom_item
  | Adopted_ids
  | Broken_member
  | Token_sort
  | Lone_label
  | Alias_in_request
  | Warning_list
  | Lost_opener;

let name =
  fun
  | Stale(bug) => KnownStale.name(bug)
  | Shape(shape) => LayerCheck.show_shape(shape)
  | Phantom_item => "#2937 3: a member without `=` or its `;` runs on into the next; item by item the record has items for which there is no piece"
  | Adopted_ids => "#2937 2: a module of one broken member: whether the member's ids are the module's"
  | Broken_member => "a broken member the whole parse records and the parse by items doesn't"
  | Token_sort => "the sort recorded for a token that is no operator"
  | Lone_label => "an element with a label alone: recorded as a tuple or as its element"
  | Alias_in_request => "an annotation that isn't its value's type goes to the evaluator with its alias not written out"
  | Warning_list => "the list of warnings has unused variables whose own infos have no warning"
  | Lost_opener => "a `)` or `}` that lost its opener: what it closed has no info";

/* the known bugs that explain [diffs] of [s], and the differences left */
let excuse =
    (s: S.t, diffs: list(LayerCheck.diff))
    : (list(known), list(LayerCheck.diff)) => {
  let shapes =
    List.map(
      ~f=x => Shape(x),
      LayerCheck.shapes(~root=s.root, s.model.editor.syntax.segment),
    );
  let (statics, rest) =
    List.partition_tf(diffs, ~f=((l, _)) => LayerCheck.is_statics(l));
  let of_rest = ((layer, why): LayerCheck.diff) => {
    let says = prefix => String.is_prefix(why, ~prefix);
    switch (layer) {
    | Request_types => [Alias_in_request]
    | Record when says("an item no piece") => [Phantom_item]
    | Record when says("one broken member") => [Adopted_ids]
    | Record
        when String.is_substring(why, ~substring="only whole: Broken module") => [
        Broken_member,
      ]
    | Record
        when
          List.for_all(["Tuple Item", "Tuple literal"], ~f=substring =>
            String.is_substring(why, ~substring)
          ) => [
        Lone_label,
      ]
    | Record
        when says("term_data") && String.is_suffix(why, ~suffix=": sort") => [
        Token_sort,
      ]
    | Completion
    | Term
    | Record => shapes
    | Normalize
    | Layout
    | View
    | Request
    | Result
    | Types
    | Marks
    | Warnings
    | Context
    | Elaboration
    | Probes
    | Infos => []
    };
  };
  let (excused, left) =
    List.partition_map(rest, ~f=d =>
      switch (of_rest(d)) {
      | [] => Second(d)
      | known => First(known)
      }
    );
  let of_statics =
    switch (statics, DefStatics.cached(s.model.statics.term)) {
    | ([], _) => Some([])
    | (_, None) => None
    | (_, Some(ds)) =>
      switch (
        KnownStale.explain(
          ds,
          LayerCheck.statics_of(~settings=S.settings.core, ds),
        )
      ) {
      | Ok(bugs) => Some(List.map(~f=b => Stale(b), bugs))
      | Error(_) =>
        let all = says =>
          List.for_all(statics, ~f=((_, why)) =>
            String.is_prefix(why, ~prefix=says)
          );
        if (all("no info")
            && List.mem(shapes, Shape(LayerCheck.Not_prefix), ~equal=(==))) {
          Some([Lost_opener]);
        } else if (all("warnings: missing []")) {
          Some([Warning_list]);
        } else {
          None;
        };
      }
    };
  let (known, left) =
    switch (of_statics) {
    | Some(known) => (known, left)
    | None => ([], statics @ left)
    };
  (
    List.dedup_and_sort(~compare=Poly.compare, known @ List.concat(excused)),
    left,
  );
};

/* ---- the smallest example of each known difference ---- */

/* what is done to the program, by its text: a step replaces what differs
   in one paste, as S.write does, or types */
type edit =
  | To(string)
  | Type(int, int, list(string));

let go = (s: S.t, edit: edit): S.t =>
  switch (edit) {
  | To(src) => S.write(src, s)
  | Type(row, col, keys) =>
    S.acts(
      [
        Move(
          Point(
            {
              row,
              col,
            },
            None,
          ),
        ),
        ...List.map(~f=k => Action.Insert(k), keys),
      ],
      s,
    )
  };

/* skipped while [bug] shows after the last of [edits]; fails once it
   doesn't, or if there is a difference no known bug explains */
let known_bug = (~root: Sort.t=Exp, bug: known, title, src, edits) =>
  test_case("Known Bug: " ++ title, `Quick, () =>
    S.watched(() => {
      let s = List.fold_left(~f=go, ~init=S.load(~root, src), edits);
      switch (excuse(s, S.check(~eval=true, s))) {
      | (_, [_, ..._] as left) => fail(LayerCheck.show(left))
      | (known, []) when List.mem(known, bug, ~equal=(==)) => skip()
      | (_, []) => fail(name(bug) ++ " is fixed: make it an ordinary test")
      };
    })
  );

let known_bugs = [
  known_bug(
    Stale(Behind_module),
    "#2939 1a: `let x : M.T = 1` keeps no error when A, which M.T is, becomes String",
    "type A = Int in module M = { type T = A } in let x : M.T = 1 in x",
    [
      To(
        "type A = String in module M = { type T = A } in let x : M.T = 1 in x",
      ),
    ],
  ),
  known_bug(
    Stale(Behind_module),
    "#2939 1b: so through an alias of M.T",
    "type A = Int in module M = { type T = A } in type B = M.T in let x : B = 1 in x",
    [
      To(
        "type A = String in module M = { type T = A } in type B = M.T in let x : B = 1 in x",
      ),
    ],
  ),
  known_bug(
    Stale(Behind_module),
    "#2939 1c: so through a module alias",
    "type A = Int in module M = { type T = A } in module N = M in let x : N.T = 1 in x",
    [
      To(
        "type A = String in module M = { type T = A } in module N = M in let x : N.T = 1 in x",
      ),
    ],
  ),
  known_bug(
    Stale(Value_of_member),
    "#2939 2: `x + 1` keeps no error when x's type M.T becomes String",
    "module M = { type T = Int } in let x : M.T = 1 in let y = x + 1 in y",
    [
      To(
        "module M = { type T = String } in let x : M.T = 1 in let y = x + 1 in y",
      ),
    ],
  ),
  known_bug(
    Stale(Expected_member),
    "#2939 3a: a member keeps no error when the type its module's signature gives it changes",
    "type A = Int in module M : { type T = A } = { type T = Int } in M",
    [
      To(
        "type A = String in module M : { type T = A } = { type T = Int } in M",
      ),
    ],
  ),
  known_bug(
    Stale(Expected_member),
    "#2939 3b: so for a value",
    "type A = (Int, ?) in module M : { let x : A } = { let x = (1, 2) } in M",
    [
      To(
        "type A = (String, ?) in module M : { let x : A } = { let x = (1, 2) } in M",
      ),
    ],
  ),
  known_bug(
    Stale(Proof),
    "#2939 5a: a type alias of a proof type keeps the old type of a value it names",
    "let x = 1 in type P = proof_of x == 1 end in 0",
    [To("let x = \"hi\" in type P = proof_of x == 1 end in 0")],
  ),
  known_bug(
    Stale(Proof),
    "#2939 5b: so an annotation",
    "let x = 1 in let f : proof_of x == 1 end -> Int = fun p -> 0 in f",
    [
      To(
        "let x = \"hi\" in let f : proof_of x == 1 end -> Int = fun p -> 0 in f",
      ),
    ],
  ),
  known_bug(
    Stale(Proof),
    "#2939 5c: so a proof object",
    "let x = 1 in let p = proof_object x + 1 == 2 end in p",
    [To("let x = \"hi\" in let p = proof_object x + 1 == 2 end in p")],
  ),
  known_bug(
    Stale(Derivation),
    "#2939 6: a derivation keeps its errors when the value it quotes becomes one",
    "let $p = 1 in of_prop $p end",
    [To("let $p = of_prop Truth end in of_prop $p end")],
  ),
  known_bug(
    Stale(Wrapped_root),
    "#2939 7: a program that is a module in parentheses",
    "({ let x = 1 })",
    [],
  ),
  known_bug(
    Stale(Base_name),
    "#2939 8: a type member with a base type's name",
    "module M : { type Int = String } = { type Int = String } in M",
    [],
  ),
  known_bug(
    Stale(Renamed_member),
    "`let x : M.T` keeps no error when M's member T is renamed",
    "module M = { type T = Int } in let x : M.T = 1 in x",
    [To("module M = { type U = Int } in let x : M.T = 1 in x")],
  ),
  known_bug(
    Stale(Left_scope),
    "an item added above: the module's type names M, which is not in scope there",
    "let z = 1 in module M = { type T = Int } in module N = { type T = Int } in let x : M.T = 1 in x",
    [
      To(
        "let z = 1 in let y = 1 in module M = { type T = Int } in module N = { type T = Int } in let x : M.T = 1 in x",
      ),
    ],
  ),
  known_bug(
    ~root=Mod,
    Stale(Moved_binder),
    "x has no info when its `let` comes apart",
    "module M = { type T = Int };\nmodule M : { type T = Int };\nlet x : Int;\np",
    [
      To(
        "module M : { type T = Int };\nmodule M = { type T = Int };\nlet x : Int;\np",
      ),
    ],
  ),
  known_bug(
    Stale(Operator),
    "`1 & 2` still evaluates to 2, as `1` over `2` did",
    "let x = 1 in\n1\n2",
    [Type(2, 0, ["&"])],
  ),
  known_bug(
    Alias_in_request,
    "x's annotation goes to the evaluator as T, not Int",
    "type T = Int in let x : T = true in x",
    [],
  ),
  known_bug(
    ~root=Mod,
    Shape(Grout_in_chain),
    "#2937 1: `a` takes the next member when its `;` is deleted",
    "let a = 1 in\na;\nlet c = 3",
    [To("let a = 1 in\na\nlet c = 3")],
  ),
  known_bug(
    Adopted_ids,
    "#2937 2: a module of one broken member",
    "module M = {\n  let x\n} in\nM",
    [],
  ),
  known_bug(
    Lone_label,
    "`t=1` alone is recorded as a tuple item, not a tuple",
    "0 + t=1",
    [],
  ),
  known_bug(
    ~root=Mod,
    Phantom_item,
    "#2937 3: `let b` without `=` takes the next member",
    "let a = 1\nlet b\nlet c = 2",
    [],
  ),
];

/* ---- every edit of small programs ---- */

let statics = (~prev=?, ~root, seg) =>
  DefStatics.calc(
    ~settings=S.settings.core,
    ~prev?,
    MakeTerm.semantic_term(~root, seg),
  );

/* [ds] against whole-program statics, past the known bugs */
let agrees = (~what: unit => string, ds: DefStatics.t): unit => {
  let r = LayerCheck.statics_of(~settings=S.settings.core, ds);
  if (r.diffs != []) {
    switch (KnownStale.explain(ds, r)) {
    | Ok(_) => ()
    | Error(at) =>
      fail(what() ++ "\nat " ++ at ++ "\n" ++ LayerCheck.show(r.diffs))
    };
  };
};

type trial = {
  ids: Stdlib.Hashtbl.t(string, Id.t),
  program: P.t,
  base: DefStatics.t,
};

let segment = (~ids, p) =>
  switch (P.segment(~ids, p)) {
  | Some(seg) => seg
  | None => fail("not read as written:\n" ++ P.text(p))
  };

let trial = (~ids=Stdlib.Hashtbl.create(64), p: P.t): trial => {
  let base = statics(~root=p.root, segment(~ids, p));
  agrees(~what=() => P.text(p), base);
  {
    ids,
    program: p,
    base,
  };
};

/* the edit [e], and back: a use of a name deleted finds it again */
let try_edit = ({ ids, program: p, base }: trial, e: P.edit): trial => {
  let p' = Lazy.force(e.after);
  let root = p.root;
  let told = (a, b, ()) =>
    e.kind ++ "\n" ++ P.text(a) ++ "\n=>\n" ++ P.text(b);
  let there = statics(~prev=base, ~root, segment(~ids, p'));
  agrees(~what=told(p, p'), there);
  agrees(~what=told(p', p), statics(~prev=there, ~root, segment(~ids, p)));
  {
    ids,
    program: p',
    base: there,
  };
};

/* unfinished edits take the typed parser, ten times as slow: on one
   program in ten */
let edits = (~nth, p: P.t): list(P.edit) =>
  List.filter(P.edits(p), ~f=e =>
    nth mod 10 == 0 || !String.is_prefix(e.kind, ~prefix="unfinished")
  );

/* every edit of every [stride]th program of [size] items */
let every_edit = (~root: Sort.t=Exp, ~stride=1, size, ()) => {
  let n = ref(0);
  P.iter_programs(
    ~root,
    ~size,
    p => {
      incr(n);
      if (n^ mod stride == 0) {
        let t = trial(p);
        List.iter(edits(~nth=n^ / stride, p), ~f=e =>
          ignore(try_edit(t, e))
        );
      };
    },
  );
};

/* every [stride]th edit after every edit */
let every_pair = (~stride, size, ()) => {
  let n = ref(0);
  P.iter_programs(
    ~root=Exp,
    ~size,
    p => {
      let t = trial(p);
      List.iter(
        edits(~nth=1, p),
        ~f=e => {
          let t = lazy(try_edit(t, e));
          List.iter(
            edits(~nth=1, Lazy.force(e.after)),
            ~f=e => {
              incr(n);
              if (n^ mod stride == 0) {
                ignore(try_edit(Lazy.force(t), e));
              };
            },
          );
        },
      );
    },
  );
};

/* ---- every way to reach what an edit changes ---- */

/* the pairs there are none of */
let never = (kind: string, hop: P.hop): bool => {
  let has = substring => String.is_substring(kind, ~substring);
  /* no use of a name nothing had */
  has("new name")
  /* nothing refers to a `use` */
  || has("use")
  /* uses have what they name above them, so one added here is no use's:
     trying each edit backwards has deleted names come back */
  || has("insert type top, a name from below")
  || has("insert type between, a name from below")
  || (
    switch (hop) {
    /* a type names a module in a path, and a signature by its module */
    | Direct =>
      has("a name from below")
      && has("insert type")
      || List.exists(
           [
             "signature",
             "delete module",
             "rename module",
             "insert module",
             "move down module",
             "a module, module",
             "unfinished module",
           ],
           ~f=has,
         )
    /* the lets inserted are numbers */
    | Module_alias => has("insert let a name from above")
    | Alias
    | Member
    | Deep_member
    | Signature
    | Value => false
    }
  );
};

let program = (seed: int): P.t => {
  let rand = Stdlib.Random.State.make([|seed|]);
  let picks =
    List.init(2 + seed mod 5, ~f=_ => Stdlib.Random.State.bits(rand));
  P.random(~root=seed mod 4 == 0 ? Mod : Exp, picks);
};

/* programs that have every pair between them, some of which are rare: they
   only save the search */
let rich = [
  11110,
  11538,
  7568,
  3576,
  3924,
  5546,
  6576,
  9631,
  1464,
  6108,
  9945,
  4465,
  8149,
  4778,
  2307,
  3876,
  6587,
  144,
];

/* each pair of a kind of edit and a way for a use to reach what it changes,
   on [rich] and 100 * [times] random programs, at most [times] + 1 times
   each; fails if one is never tried */
let every_way = (~times, ()) => {
  let tried = Stdlib.Hashtbl.create(256);
  let count = k =>
    Option.value(~default=0, Stdlib.Hashtbl.find_opt(tried, k));
  let kinds = Stdlib.Hashtbl.create(64);
  let short = () =>
    List.concat_map(
      Stdlib.List.of_seq(Stdlib.Hashtbl.to_seq_keys(kinds)), ~f=kind =>
      List.filter_map(P.hops, ~f=hop =>
        count((kind, hop)) == 0 && !never(kind, hop)
          ? Some(kind ++ ", " ++ P.show_hop(hop)) : None
      )
    );
  let programs = ref(0);
  let more = ref(rich);
  while (more^ != []
         || programs^ < 100
         * times
         || programs^ < 6000
         && short() != []) {
    incr(programs);
    let seed =
      switch (more^) {
      | [seed, ...rest] =>
        more := rest;
        seed;
      | [] => programs^
      };
    let p = program(seed);
    let g = P.graph(p);
    let t = lazy(trial(p));
    List.iter(
      P.edits(p),
      ~f=e => {
        Stdlib.Hashtbl.replace(kinds, e.kind, ());
        let cells = P.cells(g, e);
        if (List.exists(cells, ~f=c => count(c) <= times)) {
          ignore(try_edit(Lazy.force(t), e));
          List.iter(cells, ~f=c =>
            Stdlib.Hashtbl.replace(tried, c, count(c) + 1)
          );
        };
      },
    );
  };
  switch (short()) {
  | [] => ()
  | missing => fail("never tried: " ++ String.concat(~sep="; ", missing))
  };
};

/* ---- random sessions ---- */

type session = {
  s: S.t,
  p: P.t,
  /* the program each text was written from, which an undo is back at */
  written: list((string, P.t)),
};

/* the law at [s]; past a known bug, [s] goes on from cold caches */
let holds = (~eval, s: S.t): S.t =>
  switch (excuse(s, S.check(~eval, s))) {
  | ([], []) => s
  | (known, []) =>
    let stale =
      List.exists(
        known,
        ~f=
          fun
          | Stale(_)
          | Lost_opener
          | Warning_list => true
          | Shape(_)
          | Phantom_item
          | Adopted_ids
          | Broken_member
          | Token_sort
          | Lone_label
          | Alias_in_request => false,
      );
    stale ? S.afresh(s) : s;
  | (_, left) =>
    QCheck.Test.fail_report(
      "after: " ++ S.text(s) ++ "\n" ++ LayerCheck.show(left),
    )
  };

let nth = (xs, n) => List.nth_exn(xs, n mod List.length(xs));

/* [actions] one by one, each followed by the law */
let each = (~eval, actions, s) =>
  List.fold_left(
    ~f=
      (s, a) =>
        switch (S.act(a, s)) {
        | Some(s) => holds(~eval, s)
        | None => s
        | exception e =>
          /* the editor raises on some pastes and selections whatever the
             caches: only what they add is this law's */
          let s = S.afresh(s);
          switch (S.act(a, s)) {
          | exception _ => s
          | Some(_)
          | None => raise(e)
          };
        },
    ~init=s,
    actions,
  );

let program_at = (st: session, s: S.t): P.t =>
  List.Assoc.find(st.written, S.text(s), ~equal=String.equal)
  |> Option.value(~default=st.p);

/* one step: characters typed somewhere, an undo or a few, a redo, a probe,
   else an edit of a whole item, pasted or typed */
let step = (st: session, (op, n): (int, int)): session => {
  let eval = n mod 5 == 0;
  let to_somewhere: Action.t = {
    let src = S.text(st.s);
    Move(Point(S.point_at(src, n mod (String.length(src) + 1)), None));
  };
  switch (op mod 16) {
  | 0
  | 1
  | 2 =>
    let keys =
      List.init(1 + op / 16 mod 6, ~f=i =>
        Test_RoundtripFuzz.action_of(n / 7 + i * (op * 7919 + 31))
      );
    {
      ...st,
      s: each(~eval, [to_somewhere, ...keys], st.s),
    };
  | 3
  | 4 =>
    let rec back = (k, s) =>
      k == 0
        ? s
        : (
          switch (S.undo(s)) {
          | Some(s) => back(k - 1, holds(~eval, s))
          | None => s
          }
        );
    let s = back(1 + n mod 4, st.s);
    {
      ...st,
      s,
      p: program_at(st, s),
    };
  | 5 =>
    switch (S.redo(st.s)) {
    | None => st
    | Some(s) =>
      let s = holds(~eval, s);
      {
        ...st,
        s,
        p: program_at(st, s),
      };
    }
  | 6 => {
      ...st,
      s: each(~eval, [to_somewhere, Probe(ToggleManual)], st.s),
    }
  | _ =>
    let es = P.edits(st.p);
    let kinds =
      List.dedup_and_sort(
        ~compare=String.compare,
        List.map(~f=(e: P.edit) => e.kind, es),
      );
    let kind = nth(kinds, n);
    let e =
      nth(
        List.filter(es, ~f=e => String.equal(e.kind, kind)),
        n / List.length(kinds),
      );
    let p = Lazy.force(e.after);
    let goal = P.text(p);
    let actions = S.toward(S.text(st.s), goal);
    let typed =
      op / 16 mod 4 == 0
        ? List.concat_map(
            actions,
            ~f=
              fun
              | Paste(put) when String.length(put) < 40 =>
                List.map(String.to_list(put), ~f=c =>
                  Action.Insert(String.of_char(c))
                )
              | a => [a],
          )
        : actions;
    {
      s: each(~eval, typed, st.s),
      p,
      written: [(goal, p), ...st.written],
    };
  };
};

let session = ((mod_root, (picks, ops))): bool =>
  S.watched(() => {
    let root: Sort.t = mod_root ? Mod : Exp;
    let p = P.random(~root, picks);
    let src = P.text(p);
    let s = holds(~eval=true, S.load(~root, src));
    ignore(
      List.fold_left(
        ~f=step,
        ~init={
          s,
          p,
          written: [(src, p)],
        },
        ops,
      ),
    );
    true;
  });

let sessions = (~count, ~items, ~steps) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="random sessions keep what is computed from nothing",
      ~count,
      QCheck.(
        pair(
          bool,
          pair(
            list_size(Gen.int_range(2, items), int_bound(0xffffff)),
            list_size(
              Gen.int_range(steps / 2, steps),
              pair(int_bound(0xffff), int_bound(0xffffff)),
            ),
          ),
        )
      ),
      session,
    ),
  );

/* the weekly extended run tries more, as it has QCheck do */
let long = Option.is_some(Stdlib.Sys.getenv_opt("QCHECK_LONG"));

let tests = (
  "PerItemLaw",
  known_bugs
  @ [
    test_case(
      "every kind of edit, each way a use reaches it",
      `Quick,
      every_way(~times=0),
    ),
    test_case(
      "every kind of edit, many times each way a use reaches it",
      `Slow,
      every_way(~times=long ? 100 : 2),
    ),
    test_case(
      "every edit of a module of one member",
      `Slow,
      every_edit(~root=Mod, 1),
    ),
    test_case("every edit of a program of one item", `Slow, every_edit(1)),
    test_case(
      "every edit of programs of two items",
      `Slow,
      every_edit(~stride=long ? 1 : 10, 2),
    ),
    test_case(
      "every edit after every edit of a program of one item",
      `Slow,
      every_pair(~stride=long ? 1 : 20, 1),
    ),
    test_case(
      "every edit of some programs of three items",
      `Slow,
      every_edit(~stride=long ? 97 : 1999, 3),
    ),
    sessions(~count=4, ~items=4, ~steps=10),
  ],
);

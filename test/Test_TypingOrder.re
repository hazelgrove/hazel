open Haz3lcore;
open Language;

/* Code typed in any order reads like the same text read whole. A random
   program is cut at one or two places, and the pieces are typed or pasted in
   any order, each where it belongs; then one character is deleted and typed
   again. After both, the segment and the term must be those of the text read
   from left to right. */

/* --- Programs --- */

/* What a program is made of, by the sort of its place, so that a
   counterexample shrinks to a smaller program of the same kind. */
type kind =
  | E
  | P
  | T
  | TP
  | M
  | S
  | DE
  | DT
  | DP;

type tree =
  | Node(kind, list(part))
and part =
  | Text(string)
  | Sub(tree);

let rec text_of = (Node(_, parts): tree): string =>
  String.concat(
    List.map(
      parts,
      ~f=
        fun
        | Text(s) => s
        | Sub(t) => text_of(t),
    ),
  );

let leaves = {
  let literals = [
    "?",
    "??",
    "\"b\"",
    "`a-b`",
    "1.2",
    "true",
    "^x",
    "undefined",
    "[]",
    "()",
  ];
  fun
  | E => ["a", "1"] @ literals @ ["{}", "_", "A"]
  | P => ["x", "_", "1"] @ literals @ ["A"]
  | T => ["Int", "a", "?", "??", "_", "`a-b`", "()", "{}"]
  | TP => ["t", "?", "??"]
  | M => ["1", "let x = 1"]
  | S => ["let x : Int", "type t = Int"]
  | DE => ["a", "1", "true", "_", "[]", "()"]
  | DT => ["a", "1", "?"]
  | DP => ["x"];
};

/* Template holes name the sort of the part to generate. */
let kinds: list((kind, Sort.t, string)) = [
  (E, Exp, "%e"),
  (P, Pat, "%p"),
  (T, Typ, "%t"),
  (TP, TPat, "%q"),
  (M, Mod, "%m"),
  (S, Sig, "%s"),
  (DE, Drv(Exp), "%d"),
  (DT, Drv(Typ), "%u"),
  (DP, Drv(Pat), "%v"),
];
let kind_of_letter = c => {
  let (kind, _, _) =
    List.find_exn(kinds, ~f=((_, _, s)) => Char.equal(c, s.[1]));
  kind;
};

let hole = (sort: Sort.t) =>
  switch (sort) {
  | Label
  | Drv(TPat) => "a"
  | MPat => "M"
  | Rul => "%e | %p => %e"
  | _ =>
    let (_, _, s) =
      List.find_exn(kinds, ~f=((_, k, _)) => Sort.equal(sort, k));
    s;
  };

/* The mold supplies the holes between delimiters and on each side.
   Supply a spelling only where a sort alone would be ambiguous. */
let template = ((family: Form.family, { label, mold, _ }: Form.def)) => {
  let outside = (n: Nib.t) =>
    switch (n.shape) {
    | Convex => []
    | Concave(_) => [hole(n.sort)]
    };
  let (l, r) = mold.nibs;
  let body = () =>
    Util.Aba.mk(label, mold.in_) |> Util.Aba.join(Fn.id, hole);
  let spaced = String.concat(~sep=" ");
  let out = mold.out;
  switch (family, out) {
  /* No keystroke makes these derivation delimiters into one form. */
  | (Subst | Glb | Rule, _) => []
  | (Ap | ApEmpty, _) =>
    let head =
      switch (out) {
      | Exp => "f"
      | Drv(Exp) => "a"
      | Typ
      | TPat => "T"
      | _ => "A"
      };
    [head ++ String.concat(body())];
  | (Case, Drv(Exp)) => ["case %d | L(x) => %d | R(y) => %d end"]
  | (HintedTest, _) => ["hint a test %e end"]
  | (ModuleExp, _) => ["module M = {%m} in %e", "module M : %t = {%m} in %e"]
  | (ModuleMod, _) => ["module M = {%m}", "module M : %t = {%m}"]
  | (SigModule, _) => ["module M : %t"]
  | (SigLet, _) => ["let %p : %t"]
  | (UnaryMinus, Pat) => ["-1"]
  | (Dot, Exp | Typ) => ["(" ++ hole(out) ++ ") . a"]
  | (TupleLabeled, _) => ["(a = " ++ hole(out) ++ ")"]
  | (Comma, Exp | Pat | Typ | Drv(Pat)) => [
      "(" ++ hole(out) ++ ", " ++ hole(out) ++ ")",
    ]
  | (ListLit | ModBody | Parens, _) => [String.concat(body())]
  | (Cons, _) => [String.concat(outside(l) @ body() @ outside(r))]
  | _ => [spaced(outside(l) @ body() @ outside(r))]
  };
};

/* Without the spaces beside symbols, so that symbols come to touch: the
   `let x=-1 in x` that people write. */
let tight = (form: string): string => {
  let is_symbol = i =>
    i >= 0
    && i < String.length(form)
    && !Char.equal(form.[i], '%')
    && Token.is_potential_operator(String.of_char(form.[i]));
  String.filteri(form, ~f=(i, c) =>
    !(Char.equal(c, ' ') && (is_symbol(i - 1) || is_symbol(i + 1)))
  );
};

let forms = {
  let by_sort =
    List.map(
      kinds,
      ~f=((kind, sort, _)) => {
        let rows =
          List.filter(Form.forms, ~f=((_, def)) =>
            Sort.equal(def.mold.out, sort)
          );
        /* Boundary spellings and labels beginning with a keyword. */
        let more =
          switch (kind) {
          | E => [
              "(? = %e)",
              "(?? = %e)",
              "[%e, %e]",
              "(a = %e, b = %e)",
              "(`a-b` = %e)",
              "(_ = %e, %e)",
              "( = %e)",
              "f(a = %e)",
              "(letter = %e, types = %e)",
              "f(modules = %e)",
              "(%e) . theorems",
              "case %e | %p => %e | %p => %e end",
            ]
          | P => [
              "(a = %p, `a-b` = %p)",
              "(_ = %p)",
              "(letter = %p, theorems = %p)",
              "[%p, %p]",
            ]
          | T => [
              "(a = %t, `a-b` = %t)",
              "(types = %t, modules = %t)",
              "+ A(%t) + B",
            ]
          | M => ["%e"]
          | _ => []
          };
        let spaced = List.concat_map(rows, ~f=template) @ more;
        (kind, spaced @ List.map(spaced, ~f=tight));
      },
    );
  kind => List.Assoc.find_exn(by_sort, kind, ~equal=Poly.equal);
};

let check_atoms = () => {
  /* Labels are literal leaves in the tuple templates. */
  let label = word =>
    List.exists(
      forms(E),
      ~f=String.is_prefix(_, ~prefix="(" ++ word ++ " = "),
    );
  let samples =
    List.map(kinds, ~f=((kind, s, _)) => (s, leaves(kind)))
    @ [
      (Label, List.filter(leaves(E), ~f=label)),
      (MPat, [hole(MPat)]),
      (Drv(TPat), [hole(Drv(TPat))]),
    ];
  let check = atom => {
    let (accepts, molds) = Form.get_atomic_form(atom);
    List.iter(
      molds,
      ~f=(m: Mold.t) => {
        let words = List.Assoc.find_exn(samples, m.out, ~equal=Sort.equal);
        if (!List.exists(words, ~f=accepts)) {
          Alcotest.failf(
            "no leaf for %s at %s",
            Form.show_atomic_form(atom),
            Sort.show(m.out),
          );
        };
      },
    );
  };
  /* Saved holes, partial delimiters and editor triggers aren't source leaves. */
  List.iter(
    Form.all_of_atomic_form,
    ~f=
      fun
      | ImplicitHoleMarker
      | ConcaveHoleMarker
      | InfixDelimiterPrefix
      | ProjectorInvoke => ()
      | atom => check(atom),
  );
};

/* Of the given forms, by default of all */
let gen_tree = (~forms=forms, kind: kind, size: int): QCheck.Gen.t(tree) => {
  open QCheck.Gen;
  let rec go = (kind, size): t(tree) => {
    let leaf = oneof_list(leaves(kind)) >|= (s => Node(kind, [Text(s)]));
    switch (forms(kind)) {
    | [] => leaf
    | forms when size > 0 =>
      let* form = oneof_list(forms);
      switch (String.split(form, ~on='%')) {
      | [] => leaf
      | [first, ...rest] =>
        let size = (size - 1) / Int.max(1, List.length(rest));
        let+ parts =
          rest
          |> List.map(~f=s =>
               go(kind_of_letter(s.[0]), size)
               >|= (t => [Sub(t), Text(String.drop_prefix(s, 1))])
             )
          |> flatten_list;
        Node(kind, [Text(first), ...List.concat(parts)]);
      };
    | _ => leaf
    };
  };
  go(kind, size);
};

/* --- Typing --- */

let settings = CoreSettings.on;
let syntax = lazy(CachedSyntax.init(Zipper.init()));

let perform_at = (~root, ~syntax, z: Zipper.t, a: Action.t): Zipper.t =>
  Test_Editing.perform_one(
    ~settings,
    ~statics=CachedStatics.empty,
    ~syntax,
    ~root,
    a,
    z,
  )
  |> Result.ok
  |> Option.value(~default=z);

let perform = (z, a) =>
  perform_at(~root=Exp, ~syntax=Lazy.force(syntax), z, a);

/* What is projected, as its code. */
let print =
  Printer.of_segment(
    ~holes="", ~concave_holes="", ~refractors=[], ~projector_to_segment=pr =>
    Piece.unparenthesize(pr.syntax)
  );

/* How many characters of the text are left of the caret. */
let offset = (z: Zipper.t): int => {
  let left_of = ((a, (pre, _)): Ancestors.generation): Segment.t =>
    pre
    @ [
      Piece.Tile({
        id: a.id,
        form: a.form,
        sort: a.sort,
        shards: fst(a.shards),
        children: fst(a.children),
      }),
    ];
  let whole =
    List.map(~f=left_of, z.relatives.ancestors)
    @ [fst(z.relatives.siblings)]
    |> List.concat;
  let inner =
    switch (z.caret) {
    | Outer => 0
    | Inner(n) => n + 1
    };
  String.length(print(whole)) + inner;
};

/* Stand before a zero-width hole to reach the preceding character,
   or after it for forward Delete. */
let rec move_to = (~tries=1000, ~side=Util.Direction.Left, target, z) => {
  let step = d => perform(z, Move(Local(d, ByChar)));
  let across_hole =
    switch (z.caret, Zipper.generalized_neighbor(side, z)) {
    | (Outer, Some(Grout(g))) => g.spaces == 0
    | (Outer, Some(Tile(_) | Secondary(_) | Projector(_)) | None)
    | (Inner(_), _) => false
    };
  if (tries == 0) {
    z;
  } else if (offset(z) < target) {
    move_to(~side, ~tries=tries - 1, target, step(Right));
  } else if (offset(z) > target) {
    move_to(~side, ~tries=tries - 1, target, step(Left));
  } else if (across_hole) {
    move_to(~side, ~tries=tries - 1, target, step(side));
  } else {
    z;
  };
};

type entry =
  | Typed
  | Pasted;

let enter = (entry, z, piece) =>
  switch (entry) {
  | _ when String.is_empty(piece) => z
  | Pasted => perform(z, Paste(piece))
  | Typed =>
    String.fold(piece, ~init=z, ~f=(z, c) =>
      perform(z, Insert(String.of_char(c)))
    )
  };

/* --- Cases --- */

type case = {
  tree,
  /* As fractions of the text, in thousandths, so that they keep their place
     when it shrinks. */
  cuts: list(int),
  /* The pieces in the order they are entered, by any total order. */
  ranks: list(int),
  entry,
  retyped: int,
  side: Util.Direction.t,
};

/* After a quoted label or string, and not inside or right before it.
   The quotes come in pairs: one typed alone makes both, also where it touches
   another, and one deleted takes the other along. */
let at = (text, thousandths) => {
  let i = String.length(text) * thousandths / 1000;
  let outside = (i, quote) => {
    let quotes = String.count(String.prefix(text, i), ~f=Char.equal(quote));
    if (quotes
        % 2 == 1
        || i < String.length(text)
        && Char.equal(text.[i], quote)) {
      String.index_from(text, quotes % 2 == 1 ? i : i + 1, quote)
      |> Option.value_map(~default=i, ~f=i => i + 1);
    } else {
      i;
    };
  };
  outside(outside(i, '`'), '"');
};

/* The fraction of which `at` makes this offset */
let thousandths = (~length, offset) =>
  (offset * 1000 + length - 1) / Int.max(1, length);

/* From left to right, each with its rank. */
let pieces = ({ tree, cuts, ranks, _ }: case): list((int, string)) => {
  let text = text_of(tree);
  let cuts = List.map(cuts, ~f=at(text)) |> List.sort(~compare=Int.compare);
  let stops = cuts @ [String.length(text)];
  let starts = [0, ...cuts];
  List.map2_exn(starts, stops, ~f=(start, stop) =>
    String.sub(text, ~pos=start, ~len=stop - start)
  )
  |> List.zip_exn(List.take(ranks, List.length(stops)));
};

/* The text that was entered, and what is there. */
let entered = (case: case): (string, Zipper.t) => {
  let pieces = pieces(case);
  /* The pieces that are there, by rank, as they were entered */
  let there = (ranks, done_) =>
    List.filter_map(ranks, ~f=((rank, _)) =>
      List.Assoc.find(done_, rank, ~equal=Int.equal)
    )
    |> String.concat;
  let (z, done_) =
    List.sort(pieces, ~compare=((r, _), (r', _)) => Int.compare(r, r'))
    |> List.fold(
         ~init=(Zipper.init(), []),
         ~f=((z, done_), (rank, piece)) => {
           let left = List.take_while(pieces, ~f=((r, _)) => r != rank);
           let at = String.length(there(left, done_));
           (
             enter(case.entry, move_to(at, z), piece),
             [(rank, piece), ...done_],
           );
         },
       );
  (there(pieces, done_), z);
};

let key_name = (side: Util.Direction.t) =>
  switch (side) {
  | Left => "Backspace"
  | Right => "Delete"
  };

let show_case = (case: case): string => {
  let pieces = pieces(case);
  let list = (~sep, f) => String.concat(~sep, List.map(pieces, ~f));
  Printf.sprintf(
    "%s, %s as %s, then character %d retyped with %s",
    list(~sep=" ~ ", ((_, p)) => "\"" ++ p ++ "\""),
    switch (case.entry) {
    | Typed => "typed"
    | Pasted => "pasted"
    },
    list(~sep=",", ((r, _)) => Int.to_string(r + 1)),
    at(text_of(case.tree), case.retyped),
    key_name(case.side),
  );
};

let read_whole = text =>
  Option.value_exn(Parser.to_segment(text, ~root=Exp));

/* The segment with ids that depend only on where each first occurs, so that the
   terms of equal segments have the same ones. */
let canonical_ids = (seg: Segment.t): Segment.t => {
  let n = ref(0);
  let make = () => {
    incr(n);
    Id.derive(~salt=Int.to_string(n^), Id.invalid);
  };
  fst(Segment.IDs.replace(~make, seg));
};

let holes_first = EditingPrelude.holes_first;
let reading = Reading.of_segment(~print);

/* Compare the text, then the pieces and the term, then, if the pieces
   differ, each token and hole (Reading.reads_alike). */
let against_whole = (text, read: Segment.t, z): Reading.verdict => {
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let term = seg =>
    MakeTerm.from_zip_for_sem(
      Zipper.unzip(canonical_ids(holes_first(seg))),
      ~root=Exp,
    ).
      term;
  if (!String.equal(print(seg), text)) {
    Otherwise(Printf.sprintf("the text is %S, not %S", print(seg), text));
  } else if (EditingPrelude.equal_segment(
               holes_first(read),
               holes_first(seg),
             )) {
    Exp.fast_equal(term(read), term(seg))
      ? Alike : Otherwise("it has another term");
  } else {
    switch (Reading.reads_alike(reading(read), reading(seg))) {
    | Alike => Otherwise("it has other pieces")
    | (Hysteresis | Otherwise(_)) as verdict => verdict
    };
  };
};

/* The difference, also where it is hysteresis */
let difference = (text, read, z): option(string) =>
  switch (against_whole(text, read, z)) {
  | Alike => None
  | Hysteresis => Some("a form kept its partners")
  | Otherwise(what) => Some(what)
  };

let retype = (side: Util.Direction.t, text, i, z) =>
  i >= String.length(text)
    ? z
    : z
      |> move_to(~side, Poly.equal(side, Left) ? i + 1 : i)
      |> perform(_, Destruct(Local(side, ByChar)))
      |> perform(_, Insert(String.of_char(text.[i])));

/* What follows from an edit that raises names the edit, as any other fault. */
let raising = (what, f) =>
  try(f()) {
  | e => Error(what ++ ", it raised " ++ Exn.to_string(e))
  };

/* Report the first disagreement in code or term, on entry or after retyping. */
let first_disagreement = (case: case): option(string) => {
  let compare = (stage, enter) =>
    raising(
      stage,
      () => {
        let (text, z) = enter();
        switch (difference(text, read_whole(text), z)) {
        | None => Ok((text, z))
        | Some(what) => Error(stage ++ ", " ++ what)
        };
      },
    );
  compare("entered", () => entered(case))
  |> Result.bind(~f=((text, z)) =>
       compare("retyped", () =>
         (text, retype(case.side, text, at(text, case.retyped), z))
       )
     )
  |> Result.error;
};

let is_word = c => Char.is_alphanum(c) || Char.equal(c, '_');
let is_symbol = c => String.mem("+-*:=<>|@", c);

let leaf = (kind, text) => Node(kind, [Text(text)]);

let example =
    (~entry=Typed, ~retyped=0, ~side=Util.Direction.Left, tree, pieces, ranks)
    : case => {
  let n = String.length(text_of(tree));
  assert(String.equal(text_of(tree), String.concat(pieces)));
  let thousandths = thousandths(~length=n);
  {
    tree,
    cuts:
      List.drop_last_exn(pieces)
      |> List.folding_map(
           ~init=0,
           ~f=(start, piece) => {
             let stop = start + String.length(piece);
             (stop, thousandths(stop));
           },
         ),
    ranks: List.map(ranks, ~f=r => r - 1),
    entry,
    retyped: thousandths(retyped),
    side,
  };
};

/* --- The check --- */

/* Nine in ten are of more than one leaf, and not entered from left to right. */
let gen_case = (~size): QCheck.Gen.t(case) => {
  open QCheck.Gen;
  let mostly = (often, seldom) =>
    oneof_weighted([(9, often), (1, seldom)]);
  let* n = mostly(int_range(Int.min(2, size), size), return(0));
  let* tree = gen_tree(E, n);
  let* two = bool;
  let length = String.length(text_of(tree));
  let+ cuts =
    shuffle_list(List.range(1, Int.max(2, length)))
    >|= List.take(_, two ? 2 : 1)
  and+ ranks =
    two
      ? mostly(
          oneof_list([
            [0, 2, 1],
            [1, 0, 2],
            [1, 2, 0],
            [2, 0, 1],
            [2, 1, 0],
          ]),
          return([0, 1, 2]),
        )
      : mostly(return([1, 0]), return([0, 1]))
  and+ typed = bool
  and+ retyped = int_bound(999)
  and+ side = oneof_list(Util.Direction.[Left, Right]);
  {
    tree,
    cuts: List.map(cuts, ~f=thousandths(~length)),
    ranks,
    entry: typed ? Typed : Pasted,
    retyped,
    side,
  };
};

/* One part replaced by a leaf, or by a smaller one of its own. */
let rec shrink_tree = (Node(kind, parts): tree): list(tree) => {
  let is_sub =
    fun
    | Sub(_) => true
    | Text(_) => false;
  let to_leaf =
    List.exists(parts, ~f=is_sub)
      ? List.take(leaves(kind), 1) |> List.map(~f=leaf(kind)) : [];
  let to_part =
    List.filter_map(
      parts,
      ~f=
        fun
        | Sub(Node(k, _) as t) when Poly.equal(k, kind) => Some(t)
        | Sub(_)
        | Text(_) => None,
    );
  let within =
    List.concat_mapi(parts, ~f=(i, part) =>
      switch (part) {
      | Text(_) => []
      | Sub(t) =>
        List.map(shrink_tree(t), ~f=t =>
          Node(kind, List.mapi(parts, ~f=(j, p) => i == j ? Sub(t) : p))
        )
      }
    );
  to_leaf @ to_part @ within;
};

let arb_case = (~size) =>
  QCheck.make(gen_case(~size), ~print=show_case, ~shrink=(case, yield) =>
    List.iter(shrink_tree(case.tree), ~f=tree =>
      yield({
        ...case,
        tree,
      })
    )
  );

/* Symbols that touch, typed one by one in the order that `ranks` gives them,
   with what is around them already there. */
type run = {
  symbols: list(string),
  ranks: list(int),
  around: (string, string),
};

let run_text = ({ symbols, around: (left, right), _ }: run) =>
  left ++ String.concat(symbols) ++ right;

let typed_by_rank = ({ symbols, ranks, around: (left, right) }: run) => {
  let ranked = List.zip_exn(ranks, symbols);
  List.sort(ranked, ~compare=((r, _), (r', _)) => Int.compare(r, r'))
  |> List.fold(
       ~init=enter(Typed, Zipper.init(), left ++ right),
       ~f=(z, (rank, symbol)) => {
         let there =
           List.take_while(ranked, ~f=((r, _)) => r != rank)
           |> List.count(~f=((r, _)) => r < rank);
         move_to(String.length(left) + there, z)
         |> perform(_, Insert(symbol));
       },
     );
};

let gen_run = {
  open QCheck.Gen;
  let* n = int_range(2, 4);
  let* symbols =
    list_size(
      return(n),
      oneof_list(String.to_list("=-!><@,|:.+&~/")) >|= String.of_char,
    );
  let* ranks = shuffle_list(List.init(n, ~f=Fn.id));
  let+ around =
    oneof_list([
      ("a", "b"),
      ("a ", " b"),
      ("1", "2"),
      ("a+", ".5"),
      ("f@<A", "b"),
      ("type T = A", "B in 1"),
      ("type T ", "A in 1"),
      ("let x ", "b in x"),
      ("fun x", "b"),
      ("case 1|x", "b end"),
      /* A bar among them is the only one that the case has. */
      ("case 1", "b end"),
      ("of_jdmt a", "b end"),
    ]);
  {
    symbols,
    ranks,
    around,
  };
};

/* Symbols that touch are the same tokens and the same term in whatever order
   they were typed: those that their text has. */
let touching_symbols_read_as_text = (run, z) =>
  switch (difference(run_text(run), read_whole(run_text(run)), z)) {
  | None => true
  | Some(d) =>
    QCheck.Test.fail_reportf("touching_symbols_read_as_text: %s", d)
  };

/* The caret stands after the symbol typed last. */
let caret_follows_last_symbol = ({ ranks, around: (left, _), _ }: run, z) => {
  let last = List.length(ranks) - 1;
  let expected =
    String.length(left)
    + List.length(List.take_while(ranks, ~f=r => r != last))
    + 1;
  offset(z) == expected
  || QCheck.Test.fail_reportf(
       "caret_follows_last_symbol: at %d, not %d",
       offset(z),
       expected,
     );
};

let any_order_of_symbols =
  QuickAndSlow.law(
    ~quick=25,
    ~count=4000,
    "symbols that touch, typed in any order, agree with their text",
    QCheck.make(gen_run, ~print=run =>
      Printf.sprintf(
        "%S, its symbols typed in the order %s",
        run_text(run),
        String.concat(~sep=" ", List.map(run.ranks, ~f=Int.to_string)),
      )
    ),
    run => {
      let z = typed_by_rank(run);
      touching_symbols_read_as_text(run, z)
      && caret_follows_last_symbol(run, z);
    },
  );

/* --- Edits to a program that may be broken --- */

type folded =
  /* Backspace or Delete, on the left or right of it. */
  | Key_beside(Util.Direction.t, Util.Direction.t)
  | Unfold;

/* One edit of a program that was typed in order, by offsets in its text. */
type edit =
  | Type(int, string)
  /* Select from the one offset to the other, and type the opening bracket. */
  | Wrap(int, int, string)
  /* Select from the one offset to the other, and delete it. */
  | Cut(int, int)
  /* Backspace or Delete at the offset. */
  | Key(int, Util.Direction.t)
  /* Select from the one offset to the other, and type or paste over it. */
  | Over(entry, int, int, string)
  /* Copy from the one offset to the other, and paste that at the third. */
  | Copied(int, int, int)
  /* Fold what is between the two, and do this to the projector. */
  | Folded(int, int, folded)
  /* Accept the completion that is offered at the offset, or all there are. */
  | Complete(int)
  | Complete_all(int)
  /* Accept a suggestion of the assistant's. */
  | Suggested(int, string);

let without = (text, from, until) =>
  String.prefix(text, from) ++ String.drop_prefix(text, until);

/* What a Backspace or a Delete at the offset leaves: all but the character there. */
let after_key = (text, i, d: Util.Direction.t): string =>
  switch (d) {
  | Left when i > 0 => without(text, i - 1, i)
  | Right when i < String.length(text) => without(text, i, i + 1)
  | Left
  | Right => text
  };

let closing =
  fun
  | "(" => ")"
  | "[" => "]"
  | "{" => "}"
  | c => failwith("closing: " ++ c);

let text_after = (text, edit): string => {
  let insert = (s, i, text) =>
    String.prefix(text, i) ++ s ++ String.drop_prefix(text, i);
  switch (edit) {
  | Type(i, s) => insert(s, i, text)
  | Suggested(i, s) => insert(s, i, text)
  | Copied(from, until, i) =>
    insert(String.slice(text, from, until), i, text)
  | Key(i, d) => after_key(text, i, d)
  /* `completed` and `fold_and` say what they do. */
  | Complete(_)
  | Complete_all(_)
  | Folded(_) => text
  | Wrap(from, until, c) =>
    text |> insert(closing(c), until) |> insert(c, from)
  | Cut(from, until) => without(text, from, until)
  | Over(entry, from, until, s) =>
    /* A quote typed over a selection goes around it. */
    let s =
      Poly.equal(entry, Typed) && String.equal(s, "\"")
        ? s ++ String.slice(text, from, until) ++ s
        : Util.StringUtil.unix_linebreaks(s);
    insert(s, from, without(text, from, until));
  };
};

let rec select_until = (~tries=1000, from, until, z) =>
  tries == 0
  || String.length(
       Printer.copied(~shown=false, ~holes="", ~concave_holes="", z).text,
     )
  >= until
  - from
    ? z
    : select_until(
        ~tries=tries - 1,
        from,
        until,
        perform(z, Select(Resize(Local(Right, ByChar)))),
      );

/* The text that a completion should give: whichever it does, if that has all of
   `text`, else `text`. One completion adds to a single place. */
let completed = (~all: bool, text, z): string => {
  let after = print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  let rec is_within = (text, after) =>
    switch (text, after) {
    | ([], _) => true
    | ([_, ..._], []) => false
    | ([c, ...text], [d, ...after]) =>
      is_within(Char.equal(c, d) ? text : [c, ...text], after)
    };
  let length = String.length(text);
  let in_one_place = i =>
    String.is_prefix(after, ~prefix=String.prefix(text, i))
    && String.is_suffix(after, ~suffix=String.drop_prefix(text, i));
  let kept =
    String.length(after) >= length
    && (
      all
        ? is_within(String.to_list(text), String.to_list(after))
        : List.exists(List.range(0, length + 1), ~f=in_one_place)
    );
  kept ? after : text;
};

/* `text` with its lines indented as the editor did. */
let indented = (text, z): string => {
  let after = print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  let flush = Util.StringUtil.(replace(regexp("\n *"), _, "\n"));
  String.equal(flush(text), flush(after)) ? after : text;
};

let fold_of = z => {
  let found = ref([]);
  let _ =
    ZipperBase.MapPiece.go(
      p => {
        switch (p) {
        | Projector(pr) => found := [pr, ...found^]
        | Tile(_)
        | Grout(_)
        | Secondary(_) => ()
        };
        [p];
      },
      z,
    );
  List.hd(found^);
};

/* Fold what is selected, and do this to the projector, which stands for a part
   of the text. None if it is no term. */
let fold_and = (text, z, then_): option((string, Zipper.t)) => {
  open Util.OptUtil.Syntax;
  let z = perform(z, Project(SetIndicated(Specific(Fold))));
  let z = perform(z, Unselect);
  let* pr = fold_of(z);
  let at = side => Move.jump_to_side_of_id(side, z, pr.id);
  let* start = at(Left);
  let from = offset(start);
  let until = from + String.length(print(Piece.unparenthesize(pr.syntax)));
  let+ (z, action, text) =
    switch (then_) {
    | Unfold =>
      let+ z = Zipper.select(Right, start);
      (z, Action.Project(RemoveIndicated), text);
    | Key_beside(side, d) =>
      let+ z = at(side);
      let z = move_to(~side=d, offset(z), z);
      let text =
        switch (side, d) {
        | (Right, Left) => text
        | (Left, Right) => without(text, from, until)
        | (Left, Left) => after_key(text, from, Left)
        | (Right, Right) => after_key(text, until, Right)
        };
      (z, Action.Destruct(Local(d, ByChar)), text);
    };
  (text, perform(z, action));
};

/* The zipper keeps the whole boundary tokens of a partial selection.
   Compare what would actually be copied, including both inner offsets. */
let selected = z =>
  Printer.copied(~shown=false, ~holes="", ~concave_holes="", z).text;

let check_ids = seg => {
  let ids =
    EditingPrelude.find_tiles(_ => true, seg)
    |> List.map(~f=(t: Tile.t) => t.id);
  if (List.contains_dup(ids, ~compare=Id.compare)) {
    failwith("two tiles share an id in " ++ print(seg));
  };
};

/* A known fault, with an example of the same name: the blank between two
   operands, selected alone, is not selected any more once a bracket is typed
   around it. */
let blank_is_deselected =
  QuickAndSlow.aim("known fault: a wrapped blank is deselected");
let deselects_a_blank = (before: Zipper.t, after: Zipper.t) => {
  let blank =
    fun
    | Piece.Grout(_)
    | Secondary(_) => true
    | Tile(_)
    | Projector(_) => false;
  let is_grout =
    fun
    | Piece.Grout(_) => true
    | _ => false;
  List.for_all(before.selection.content, ~f=blank)
  && List.exists(before.selection.content, ~f=is_grout)
  && String.is_empty(selected(after));
};

let check_selection = (before: Zipper.t, a: Action.t, after) => {
  /* The syntax of a manual probe is not in the selected text. A
     probed hole can move from its edge to its interior on wrapping. */
  let selected = (z: Zipper.t) =>
    selected({
      ...z,
      refractors: Refractors.init,
    });
  let words = String.filter(~f=c => !Char.is_whitespace(c));
  let check = (f, expected) => {
    let got = selected(after);
    if (!String.equal(f(expected), f(got))) {
      failwith(
        Printf.sprintf(
          "%s selected %S instead of %S",
          Action.show(a),
          got,
          expected,
        ),
      );
    };
  };
  switch (a) {
  | Insert(c)
      when
        Token.is_opening_bracket(c)
        && !String.is_empty(selected(before))
        && deselects_a_blank(before, after) =>
    QuickAndSlow.reach(blank_is_deselected)
  | Insert(c) when Token.is_opening_bracket(c) =>
    /* A boundary inside a literal or an empty pair can round out to keep it
       closed. */
    let literal = p =>
      Option.exists(Piece.token_of(p), ~f=token =>
        Token.is_string_or_comment(token)
        || Reading.is_member(Reading.empty_pairs, token)
      );
    let content = before.selection.content;
    if (!(
          Zipper.has_char_selection(before)
          && (
            Option.exists(List.hd(content), ~f=literal)
            || Option.exists(List.last(content), ~f=literal)
          )
        )) {
      /* A bracket at the edge that is an empty pair with the new one brings that
         along. */
      let expected = selected(before);
      let close = closing(c);
      let left = String.is_prefix(expected, ~prefix=close) ? c : "";
      let right = String.is_suffix(expected, ~suffix=c) ? close : "";
      if (!
            List.mem(
              [
                left ++ expected,
                expected ++ right,
                left ++ expected ++ right,
              ],
              selected(after),
              ~equal=String.equal,
            )) {
        check(Fn.id, expected);
      };
    };
  | AdjustIndent(_)
  | Format(_) => check(words, selected(before))
  | _ => ()
  };
};

/* What there is after each key of the edit, with the text it should have. */
let steps_from = (z, text, edit): list((string, Zipper.t)) => {
  let selected = (from, until) =>
    z |> move_to(from) |> select_until(from, until);
  let after = z => [(indented(text_after(text, edit), z), z)];
  switch (edit) {
  | Type(i, s)
  | Over(Typed, i, _, s) when !String.is_empty(s) =>
    let (init, prefix) =
      switch (edit) {
      | Over(Typed, _, until, _) => (
          selected(i, until),
          (s => Over(Typed, i, until, s)),
        )
      | _ => (move_to(i, z), (s => Type(i, s)))
      };
    List.folding_map(
      List.range(1, String.length(s) + 1),
      ~init,
      ~f=(z, n) => {
        let z = enter(Typed, z, String.of_char(s.[n - 1]));
        (z, (text_after(text, prefix(String.prefix(s, n))), z));
      },
    );
  | Wrap(from, until, c) =>
    let before = selected(from, until);
    let z = perform(before, Insert(c));
    check_selection(before, Insert(c), z);
    after(z);
  | Cut(from, until) =>
    after(
      selected(from, until) |> perform(_, Destruct(Local(Left, ByChar))),
    )
  | Key(i, d) =>
    let z = move_to(~side=d, i, z);
    [(after_key(text, i, d), perform(z, Destruct(Local(d, ByChar))))];
  | Type(_, _)
  | Over(Typed, _, _, _) => after(z)
  | Over(Pasted, from, until, s) =>
    after(selected(from, until) |> perform(_, Paste(s)))
  | Copied(from, until, i) =>
    let copied = selected(from, until);
    let Printer.{ segment, text: s, is_whole } =
      Printer.copied(~shown=false, ~holes="", ~concave_holes="", copied);
    /* A whole copy can be cached. It must paste just as its text does,
       even in an unfinished program. */
    let cache = Parser.segment_cache^;
    let target = move_to(i, z);
    Exn.protect(
      ~f=
        () => {
          Parser.segment_cache := None;
          if (is_whole) {
            Parser.set_segment_cache(Some(segment), s);
          };
          let pasted = perform(target, Paste(s));
          if (Option.is_some(Parser.segment_cache^)) {
            Parser.segment_cache := None;
            let plain = Zipper.unselect_and_zip(perform(target, Paste(s)));
            Option.iter(difference(print(plain), plain, pasted), ~f=why =>
              failwith(
                "pasting a copy differs from pasting its text: " ++ why,
              )
            );
          };
          after(pasted);
        },
      ~finally=() => Parser.segment_cache := cache,
    );
  | Folded(from, until, then_) => [
      fold_and(text, selected(from, until), then_)
      |> Option.value(~default=(text, z)),
    ]
  | Complete(i) =>
    let z = perform(move_to(i, z), ApplyCompletion(Next));
    [(completed(~all=false, text, z), z)];
  | Complete_all(i) =>
    let z = perform(move_to(i, z), ApplyCompletion(All));
    [(completed(~all=true, text, z), z)];
  | Suggested(i, s) =>
    let z = move_to(i, z);
    switch (z.caret) {
    /* Inside a token there is no place for one. */
    | Inner(_) => [(text, z)]
    | Outer =>
      let shown = perform(z, Buffer(Set(LLM(s))));
      ignore(MakeTerm.from_zip_for_sem(shown, ~root=Exp));
      after(perform(shown, Buffer(Accept)));
    };
  };
};

let steps = (text, edit) =>
  steps_from(enter(Typed, Zipper.init(), text), text, edit);

[@deriving show]
type fault =
  | Raises(string)
  | Other_text(string)
  | Stale_molds
  | Stale_holes
  | Read_otherwise(string);

/* A second pass on the same pieces must preserve even the sorts, the
   placement of holes among spaces and the spaces owed. Only the IDs of
   newly made holes can differ. */
let unsettled = (~root, ~z: Zipper.t, seg) => {
  let without_grout_ids =
    Zipper.MapPiece.of_segment(
      fun
      | Grout(g) => [
          Grout({
            ...g,
            id: Id.invalid,
          }),
        ]
      | p => [p],
    );
  /* A probe on an empty operand makes it explicit, as when saved. */
  let operands =
    Zipper.MapPiece.of_segment(
      fun
      | Grout({ shape: Convex, _ } as g)
          when List.Assoc.mem(z.refractors.manuals, g.id, ~equal=Id.equal) => [
          Piece.mk_tile((Tok(Token.implicit_hole_marker), Exp), []),
        ]
      | p => [p],
      seg,
    );
  let outside = Nib.Shape.concave();
  /* The missing operator before a probed group is significant too.
     Spell it as in a saved program so the bare remold cannot read
     the group as a call. Check the actual holes separately below. */
  let marked =
    List.is_empty(z.refractors.manuals)
      ? seg
      : Segment.map_deep(
          scope =>
            List.mapi(scope, ~f=(i, p) =>
              switch ((p: Piece.t)) {
              | Grout({ shape: Concave, _ }) =>
                switch (
                  Segment.next_content(
                    ~skip=Segment.skip_secondary,
                    scope,
                    i + 1,
                  )
                ) {
                | Some((_, Tile({ id, sort, form, _ })))
                    when
                      (
                        Poly.equal(form, Form.Compound(Parens))
                        || Poly.equal(form, Form.Tok(Token.empty_tuple))
                      )
                      && List.Assoc.mem(
                           z.refractors.manuals,
                           id,
                           ~equal=Id.equal,
                         ) =>
                  Piece.mk_tile((Tok(Token.concave_hole_marker), sort), [])
                | _ => p
                }
              | _ => p
              }
            ),
          seg,
        );
  if (!Poly.equal(marked, Segment.remold_deep(marked, root))) {
    Some(Stale_molds);
  } else if (!
               Poly.equal(
                 without_grout_ids(operands),
                 without_grout_ids(
                   Segment.regrout((outside, outside), operands),
                 ),
               )) {
    Some(Stale_holes);
  } else {
    None;
  };
};

/* The text includes any spaces owed by holes. */
let text_is_expected = (text, seg) => String.equal(print(seg), text);

/* Each tile has its own id, a term can be made, and remolding and regrouting change nothing. */
let settlement_fault = (~root, z, seg) => {
  check_ids(seg);
  ignore(MakeTerm.from_zip_for_sem(z, ~root));
  unsettled(~root, ~z, seg);
};

let fault_of = (text, z): option(fault) => {
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  text_is_expected(text, seg)
    ? settlement_fault(~root=Exp, z, seg) : Some(Other_text(print(seg)));
};

/* What a law compared: finished programs, and unfinished ones that were as typed
   from left to right, or not */
type tally = {
  finished: QuickAndSlow.aim,
  alike: QuickAndSlow.aim,
  hysteresis: QuickAndSlow.aim,
};
let tally = () => {
  finished: QuickAndSlow.aim("finished, each the program of its text"),
  alike: QuickAndSlow.aim("unfinished and as typed from left to right"),
  hysteresis: QuickAndSlow.aim("unfinished, where a form kept its partners"),
};
let aims = ({ finished, alike, hysteresis }) => [
  finished,
  alike,
  hysteresis,
];
let count = ({ finished, alike, hysteresis }, text, verdict: Reading.verdict) =>
  switch (verdict) {
  | Alike =>
    QuickAndSlow.reach(
      Reading.is_finished(reading(read_whole(text))) ? finished : alike,
    )
  | Hysteresis => QuickAndSlow.reach(hysteresis)
  | Otherwise(_) => ()
  };

/* The first law: if the text reads as a finished program, the editor holds exactly
   that program, whatever edits led there: tokens, forms, sorts, holes and term. */
let finished_is_its_text = (text, z): option(string) => {
  let read = read_whole(text);
  Reading.is_finished(reading(read)) ? difference(text, read, z) : None;
};

/* The second law: an unfinished program has hysteresis. What it is can depend on
   how it was typed, as complete forms keep their partners until the text is
   finished: all of their delimiters, also where one touches a word that it would be
   one with, as `let` in `xlet y = 1`. The other tokens are those of the text, and
   the holes and sorts fit the forms that are there. */
let unfinished_has_its_tokens = (text, z): option(string) => {
  let there = reading(Zipper.unselect_and_zip(~erase_buffer=true, z)).tokens;
  let read = reading(read_whole(text)).tokens;
  let is_there = (t: Reading.token) =>
    List.exists(there, ~f=(t': Reading.token) =>
      t.at == t'.at && String.equal(t.word, t'.word)
    );
  /* What touches such a word on its right is cut after it: `in1.2` is `in` and
     `1.2` while its `in` is a form's, not `in1`, `.` and `2`. */
  let rec is_cut_after_a_kept_word = (t: Reading.token) =>
    Reading.has_a_kept_word(there, t)
    /* Ask at the point where the operator was read. A later `in` can
       turn the module definition that ended at the `=` of `=>` into a
       let expression, in which that same `=` is a middle delimiter. */
    || List.exists(there, ~f=whole =>
         whole.at <= t.at
         && t.at < Reading.stop(whole)
         && Token.is_potential_operator(whole.word)
         && Reading.closes_inside(
              reading(read_whole(String.prefix(text, Reading.stop(whole)))).
                tokens,
              whole,
            )
       )
    || List.exists(read, ~f=before =>
         Reading.stop(before) == t.at && is_cut_after_a_kept_word(before)
       );
  List.find(read, ~f=t => !is_there(t) && !is_cut_after_a_kept_word(t))
  |> Option.map(~f=(t: Reading.token) =>
       Printf.sprintf("the token `%s`(%d) is not there", t.word, t.at)
     );
};

/* Both laws for what is there: it is the program of its text, or it differs from it
   by hysteresis alone; and it is settled. */
let obeys_its_text = (~tally, ~property, text, z) => {
  let fail = QCheck.Test.fail_reportf("%s: %s in %S", property);
  let verdict = against_whole(text, read_whole(text), z);
  count(tally, text, verdict);
  switch (verdict) {
  | Alike => true
  | Hysteresis =>
    let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
    switch (
      settlement_fault(~root=Exp, z, seg),
      unfinished_has_its_tokens(text, z),
    ) {
    | (None, None) => true
    | (Some(fault), _) => fail(show_fault(fault), text)
    | (_, Some(what)) => fail(what, text)
    };
  | Otherwise(what) => fail(what, text)
  };
};

let tokens_in = seg =>
  List.map(reading(seg).tokens, ~f=(t: Reading.token) => t.word);

let out_of_order =
  QuickAndSlow.aim(
    ~minimum=1200,
    "of more than three tokens and not from left to right",
  );

/* However its pieces arrived, the program reads whole, and does so after a
   character of it is retyped. */
let typed_in_any_order = (~tally, case) => {
  let property = "typed_in_any_order";
  let (text, z) = entered(case);
  let ranks =
    List.filter_map(pieces(case), ~f=((rank, piece)) =>
      String.is_empty(piece) ? None : Some(rank)
    );
  if (!List.is_sorted(ranks, ~compare=Int.compare)
      && List.length(tokens_in(Zipper.unselect_and_zip(z))) > 3) {
    QuickAndSlow.reach(out_of_order);
  };
  obeys_its_text(~tally, ~property, text, z)
  && obeys_its_text(
       ~tally,
       ~property=property ++ ", retyped",
       text,
       retype(case.side, text, at(text, case.retyped), z),
     );
};

let any_order = {
  let tally = tally();
  let cases = size => arb_case(~size);
  QuickAndSlow.law(
    ~aims=[out_of_order, ...aims(tally)],
    ~quick=5,
    ~count=2000,
    ~slow_cases=cases(5),
    "pieces in any order agree with reading whole before and after retyping",
    cases(3),
    typed_in_any_order(~tally),
  );
};

/* fault_of checks the original text and settlement, including the fold.
   Its surroundings see a single operand, even when it hides loose
   delimiters. Mark its place with a string, which cannot join a
   neighboring token. Restore the projector before choosing sorts:
   a string ends a type annotation where a fold need not. */
let with_fold_as_operand = (text, z) =>
  switch (fold_of(z)) {
  | None => (text, read_whole(text), z)
  | Some(pr) =>
    let word = {|"fold"|};
    let operand = Piece.mk_tile(Form.classify_label(Exp, [word]), []);
    let mask = (
      fun
      | Piece.Projector(_) => [operand]
      | (Tile(_) | Secondary(_) | Grout(_)) as p => [p]
    );
    let z = Zipper.MapPiece.go(mask, z);
    let text = print(Zipper.unselect_and_zip(~erase_buffer=true, z));
    let read =
      Zipper.MapPiece.of_segment(
        fun
        | Tile(t) when Tile.has_label(t, [word]) => [Piece.Projector(pr)]
        | (Tile(_) | Secondary(_) | Grout(_) | Projector(_)) as p => [p],
        read_whole(text),
      );
    (
      text,
      Zipper.MapPiece.of_segment(mask, Segment.settle(~was=[], read, Exp)),
      z,
    );
  };

/* After one edit too, and if the edit leaves every delimiter its form, there is no
   hysteresis either. */
let edit_obeys_its_text = (~before, edit, text, z): Reading.verdict => {
  let (text, read, z) =
    switch (edit) {
    | Folded(_) => with_fold_as_operand(text, z)
    | Type(_)
    | Wrap(_)
    | Cut(_)
    | Key(_)
    | Over(_)
    | Copied(_)
    | Complete(_)
    | Complete_all(_)
    | Suggested(_) => (text, read_whole(text), z)
    };
  switch (against_whole(text, read, z)) {
  | Alike => Alike
  | Otherwise(_) as verdict => verdict
  | Hysteresis =>
    let got = reading(Zipper.unselect_and_zip(~erase_buffer=true, z));
    let at =
      switch (edit) {
      | Type(i, _)
      | Wrap(i, _, _)
      | Cut(i, _)
      | Key(i, Right)
      | Over(_, i, _, _)
      | Copied(_, _, i)
      | Suggested(i, _) => i
      | Key(i, Left) => Int.max(0, i - 1)
      | Folded(_)
      | Complete(_)
      | Complete_all(_) => String.length(text)
      };
    let what =
      Reading.leaves_owners(~at, ~before, ~fresh=reading(read), ~got)
        ? Some("no delimiter was edited, but a form kept its partners")
        : unfinished_has_its_tokens(text, z);
    Option.value_map(what, ~default=Reading.Hysteresis, ~f=what =>
      Otherwise(what)
    );
  };
};

/* Whatever edit finishes an unfinished text gives its program: here the one that
   puts back what `edit` changed, by hand. */
let other_after_finishing = (~before, edit, text, z): option(fault) => {
  let is_unfinished = text =>
    !Reading.is_finished(reading(read_whole(text)));
  let folds =
    switch (edit) {
    | Folded(_) => true
    | _ => false
    };
  if (folds || !is_unfinished(text) || is_unfinished(before)) {
    None;
  } else {
    let left = String.length(String.common_prefix2(before, text));
    let right =
      Int.min(
        Int.min(String.length(before), String.length(text)) - left,
        String.length(String.common_suffix2(before, text)),
      );
    let until = String.length(text) - right;
    let put_back =
      String.sub(
        before,
        ~pos=left,
        ~len=String.length(before) - right - left,
      );
    let is_typed = !String.exists(put_back, ~f=c => String.mem("\"`#\n", c));
    let edit =
      String.is_empty(put_back)
        ? Cut(left, until)
        : Over(is_typed ? Typed : Pasted, left, until, put_back);
    let (_, z) = List.last_exn(steps_from(z, text, edit));
    /* A quote that is deleted takes another along. */
    let there = print(Zipper.unselect_and_zip(~erase_buffer=true, z));
    String.equal(there, before)
      ? finished_is_its_text(before, z)
        |> Option.map(~f=what => Read_otherwise("put back, " ++ what))
      : None;
  };
};

/* A form of which the edit changes no delimiter, and which is there again after it,
   is the same: it keeps its id, and with that its probes, its fold and the caret. */
let forms_lost_their_ids = (~start, text, edit, after, z): option(fault) => {
  /* Where what was at `i` is now, if the edit left it */
  let moved = i =>
    switch (edit) {
    | Type(at, s) => Some(i < at ? i : i + String.length(s))
    | Cut(from, until) =>
      i < from ? Some(i) : i >= until ? Some(i - (until - from)) : None
    | Over(_, from, until, s) =>
      i < from
        ? Some(i)
        : i >= until ? Some(i - (until - from) + String.length(s)) : None
    | Wrap(from, until, _) => Some(i < from ? i : i < until ? i + 1 : i + 2)
    | Key(at, Left) => i < at - 1 ? Some(i) : i >= at ? Some(i - 1) : None
    | Key(at, Right) => i < at ? Some(i) : i > at ? Some(i - 1) : None
    | Copied(_)
    | Folded(_)
    | Complete(_)
    | Complete_all(_)
    | Suggested(_) => None
    };
  let forms = (reading: Reading.t) =>
    List.filter(reading.tokens, ~f=t =>
      List.length(Form.label_of(t.form)) > 1
    )
    |> List.sort_and_group(~compare=(a: Reading.token, b) =>
         Id.compare(a.tile, b.tile)
       );
  let places = (~moved, form: list(Reading.token)) =>
    List.map(form, ~f=t =>
      Option.map(moved(t.at), ~f=at => (at, t.word, t.shard))
    )
    |> Option.all;
  /* Wrapping only part of a form separates the ids of its delimiters
     (Insert.wrap_balanced). */
  let is_split = (form: list(Reading.token)) =>
    switch (edit) {
    | Wrap(from, until, _) =>
      let is_wrapped = (t: Reading.token) => from <= t.at && t.at < until;
      List.exists(form, ~f=is_wrapped) && !List.for_all(form, ~f=is_wrapped);
    | _ => false
    };
  let before = Zipper.unselect_and_zip(start);
  let code = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let now = reading(code);
  let now_at =
    List.filter_map(forms(now), ~f=form =>
      Option.map(places(~moved=i => Some(i), form), ~f=at =>
        (at, List.hd_exn(form).tile)
      )
    );
  let finished = Reading.is_finished(reading(read_whole(after)));
  let at_edge = (~operator=false, form: list(Reading.token)) =>
    switch (edit) {
    | Type(i, s) when Token.is_potential_operator(s) =>
      List.exists(form, ~f=t =>
        List.length(t.shards) == List.length(Form.label_of(t.form))
        && Token.is_potential_operator(t.word)
        && (!operator || Form.is_compound([s], t.place.parent))
        && (
          t.shard == 0
          && i == t.at
          || t.shard == List.length(t.shards)
          - 1
          && i == Reading.stop(t)
        )
      )
    | Type(_)
    | Cut(_)
    | Over(_)
    | Wrap(_)
    | Key(_)
    | Copied(_)
    | Folded(_)
    | Complete(_)
    | Complete_all(_)
    | Suggested(_) => false
    };
  String.equal(now.text, text_after(text, edit))
    ? List.find_map(forms(reading(before)), ~f=form =>
        switch (
          places(~moved, form)
          |> Option.bind(~f=List.Assoc.find(now_at, _, ~equal=Poly.equal))
        ) {
        | None when !finished && at_edge(form) =>
          Some(
            Read_otherwise("a symbol took a delimiter from a complete form"),
          )
        | Some(id)
            when
              (finished || at_edge(form))
              && !Id.equal(id, List.hd_exn(form).tile)
              && !is_split(form) =>
          Some(
            Read_otherwise(
              Printf.sprintf(
                "the form of `%s` has another id",
                List.hd_exn(form).word,
              ),
            ),
          )
        /* With an operator of the right sort beside the form, the
           token reader itself must still be able to read it. Otherwise
           its refusal can hide a bad join by leaving the edit alone. */
        | Some(_)
            when
              at_edge(~operator=true, form)
              && Reading.is_finished(now)
              && Option.is_none(Reassociate.read(~root=Exp, code)) =>
          Some(
            Read_otherwise(
              "reading the tokens lost a complete form at the edit",
            ),
          )
        | Some(_)
        | None => None
        }
      )
    : None;
};

/* After each key, and as the caret leaves the place, which takes what was
   edited apart and puts it together again. `observe` gets the last key's. */
let fault_after = (~observe=(_, _) => (), text, edit): option(fault) =>
  switch (
    {
      let start = enter(Typed, Zipper.init(), text);
      let steps = steps_from(start, text, edit);
      let (last_text, last) = List.last_exn(steps);
      let left =
        List.folding_map(
          List.range(0, 3),
          ~init=last,
          ~f=(z, _) => {
            let z = perform(z, Move(Local(Right, ByToken)));
            (z, (last_text, z));
          },
        );
      let observe_at = List.length(steps) - 1;
      let before = reading(read_whole(text));
      let keys =
        List.find_map(
          List.mapi(steps @ left, ~f=(i, step) => (i, step)),
          ~f=((i, (now, z))) =>
          switch (fault_of(now, z)) {
          | Some(fault) => Some(fault)
          | None =>
            let verdict = edit_obeys_its_text(~before, edit, now, z);
            if (i == observe_at) {
              observe(now, verdict);
            };
            switch (verdict) {
            | Alike
            | Hysteresis => None
            | Otherwise(what) => Some(Read_otherwise(what))
            };
          }
        );
      switch (keys) {
      | Some(_) => keys
      | None =>
        Option.first_some(
          other_after_finishing(~before=text, edit, last_text, last),
          forms_lost_their_ids(~start, text, edit, last_text, last),
        )
      };
    }
  ) {
  | exception e => Some(Raises(Exn.to_string(e)))
  | fault => fault
  };

let show_edit = ((text, edit)): string =>
  switch (edit) {
  | Type(i, s) => Printf.sprintf("\"%s\", at %d type \"%s\"", text, i, s)
  | Wrap(from, until, c) =>
    Printf.sprintf(
      "\"%s\", select \"%s\" (%d) and type \"%s\"",
      text,
      String.slice(text, from, until),
      from,
      c,
    )
  | Cut(from, until) =>
    Printf.sprintf(
      "\"%s\", delete \"%s\" (%d)",
      text,
      String.slice(text, from, until),
      from,
    )
  | Key(i, d) =>
    Printf.sprintf(
      "\"%s\", at %d press %s",
      text,
      i,
      Util.Direction.equal(d, Left) ? "Backspace" : "Delete",
    )
  | Copied(from, until, i) =>
    Printf.sprintf(
      "\"%s\", copy \"%s\" (%d) and paste it at %d",
      text,
      String.slice(text, from, until),
      from,
      i,
    )
  | Folded(from, until, then_) =>
    Printf.sprintf(
      "\"%s\", fold \"%s\" (%d) and %s",
      text,
      String.slice(text, from, until),
      from,
      switch (then_) {
      | Unfold => "unfold it"
      | Key_beside(side, d) =>
        (Util.Direction.equal(d, Left) ? "press Backspace" : "press Delete")
        ++ (Util.Direction.equal(side, Left) ? " before it" : " after it")
      },
    )
  | Over(entry, from, until, s) =>
    Printf.sprintf(
      "\"%s\", select \"%s\" (%d) and %s \"%s\"",
      text,
      String.sub(text, ~pos=from, ~len=until - from),
      from,
      switch (entry) {
      | Typed => "type"
      | Pasted => "paste"
      },
      s,
    )
  | Complete(i) =>
    Printf.sprintf("\"%s\", at %d accept the completion", text, i)
  | Complete_all(i) =>
    Printf.sprintf("\"%s\", at %d accept all completions", text, i)
  | Suggested(i, s) =>
    Printf.sprintf("\"%s\", at %d accept the suggested \"%s\"", text, i, s)
  };

/* The text's words, spaces and symbols. */
let tokens_of = (text): list(string) =>
  String.to_list(text)
  |> List.group(~break=(a, b) =>
       !(is_word(a) && is_word(b) || is_symbol(a) && is_symbol(b))
     )
  |> List.map(~f=String.of_char_list);

/* A program with, more often than not, two of its delimiters swapped or one of
   them missing; then a form opened in it, or a part of it, whole tokens or not,
   wrapped, deleted, typed or pasted over, copied, or folded, with something done
   to the projector; or a completion or a suggestion accepted. */
let gen_local_edit = (~size): QCheck.Gen.t((string, edit)) => {
  open QCheck.Gen;
  let is_delimiter = t => String.length(t) > 1 || !is_word(t.[0]);
  let break_ = (tokens): t(list(string)) => {
    let places =
      List.filter_mapi(tokens, ~f=(i, t) =>
        is_delimiter(t) && !String.equal(t, " ") ? Some(i) : None
      );
    switch (places) {
    | [] => return(tokens)
    | [_, ..._] =>
      let* i = oneof_list(places);
      let* j = oneof_list(places);
      let nth = List.nth_exn(tokens);
      oneof_list([
        List.filteri(tokens, ~f=(k, _) => k != i),
        List.mapi(tokens, ~f=(k, t) =>
          k == i ? nth(j) : k == j ? nth(i) : t
        ),
      ]);
    };
  };
  let* tree = int_bound(size) >>= gen_tree(E);
  /* No quoted label or string: an edit in one is an edit of its quotes (see `at`). */
  let tokens =
    text_of(tree)
    |> String.substr_replace_all(~pattern="`a-b`", ~with_="c")
    |> String.substr_replace_all(~pattern={|"b"|}, ~with_="b")
    |> tokens_of;
  let* times = int_bound(2);
  let* tokens =
    List.fold(List.range(0, times), ~init=return(tokens), ~f=(tokens, _) =>
      tokens >>= break_
    );
  /* The caret does not stop between the spaces that indent a line. */
  let tokens = List.drop_while(tokens, ~f=String.equal(" "));
  let text = String.concat(tokens);
  let stops =
    List.folding_map(
      tokens,
      ~init=0,
      ~f=(start, t) => {
        let stop = start + String.length(t);
        (stop, stop);
      },
    );
  let stop = oneof_list([0, ...stops]);
  let operators = ["=", "+", "-", "/", ">", "/\\"];
  let openers = [
    "let ",
    "if ",
    "test ",
    "hint ",
    "case ",
    "fun ",
    "type ",
    "(",
    "[",
    "{",
    "of_alfa_exp ",
    "of_alfa_typ ",
    "of_alfa_pat ",
  ];
  let anywhere = int_bound(String.length(text));
  let* by_char = bool;
  let* i = by_char ? anywhere : stop;
  let* j = by_char ? anywhere : stop;
  let (from, until) = (Int.min(i, j), Int.max(i, j));
  /* Also edit a closed case. An open parenthesis alone would make
     the text unfinished even if the rule lost its first delimiter. */
  let edge = (left, symbol, right) => (
    left ++ right,
    Type(String.length(left), symbol),
  );
  let typed =
    oneof_list(
      List.map(openers @ operators, ~f=s => (text, Type(i, s)))
      @ [
        edge("(id", "+", "@<Int>"),
        edge("(id@<Int>", "=", ""),
        by_char
          ? edge("case 1 ", "+", "| x => x + 1 end")
          : edge("of_alfa_exp case 1 ", "+", "| x => x + 1 end end"),
        edge("(case a | x =>", ">", " x end"),
        edge("(fun x ->", ".", " x"),
        edge("({let x =", "=", " 1}"),
      ],
    );
  /* What a type or a signature has in it is not what an expression has. */
  let pasted =
    oneof_list([
      "Int",
      "Int -> Int",
      "1 : proof_of",
      "1 : Int",
      "(1 : A + B)",
      "1 : {let x : Int; type t = Int}",
      "{let x = 1; type t = Int}",
      "type t = Int in 1",
      "\"a b\"",
    ]);
  let suggested =
    oneof_list([
      "Int",
      "1",
      "1 + 2",
      "= 1 in",
      "end",
      "-> 1",
      ") + (",
      "{1}",
      "| 1 => 2",
      "x",
    ]);
  let direction = oneof_list([Util.Direction.Left, Right]);
  let accepted =
    oneof([
      return(Complete(i)),
      return(Complete_all(i)),
      oneof([pasted, suggested]) >|= (s => Suggested(i, s)),
      oneof([pasted, return("a\r\nb")])
      >|= (s => Over(Pasted, from, until, s)),
    ]);
  let here = gen => gen >|= (edit => (text, edit));
  let key = direction >|= (d => Key(i, d));
  from == until
    ? oneof([typed, here(accepted), here(key)])
    : oneof([
        typed,
        here(accepted),
        here(key),
        here(
          {
            let* k = anywhere;
            let+ at = stop;
            Copied(from, until, by_char ? k : at);
          },
        ),
        here(
          {
            let* side = direction;
            let* d = direction;
            oneof_list([Key_beside(side, d), Unfold])
            >|= (then_ => Folded(from, until, then_));
          },
        ),
        here(oneof_list(["(", "[", "{"]) >|= (c => Wrap(from, until, c))),
        return((text, Cut(from, until))),
        here(
          {
            /* A quote pasted by itself is closed, as one typed is. */
            let* (entry, over) =
              oneof_list([
                (Typed, ["x", "1", "=", "\""]),
                (Pasted, ["", "x", "1", "="]),
              ]);
            let over =
              Token.is_potential_operator(String.slice(text, from, until))
                ? over @ operators : over;
            oneof_list(over) >|= (s => Over(entry, from, until, s));
          },
        ),
      ]);
};

/* An unrelated annotation must not prevent a later edit from
   changing which forms the rest of the program belongs to. */
let annotated = "let f : () -> Int = fun () -> 1 in\n";
let gen_edit = (~size) => {
  open QCheck.Gen;
  let after_annotation = {
    let* line =
      oneof_list([
        annotated,
        "module N : () -> Int = {} in\n",
        "let g = 1 : Int : Int -> Int in\n",
      ]);
    let* body = oneof([return("1"), gen_tree(E, size) >|= text_of]);
    let+ side = oneof_list(Util.Direction.[Left, Right]);
    let before = line ++ "module M = {";
    let at = String.length(before);
    (
      before ++ "x let y = " ++ body ++ "} in M.y",
      Key(Util.Direction.equal(side, Left) ? at + 1 : at, side),
    );
  };
  oneof_weighted([(24, gen_local_edit(~size)), (1, after_annotation)]);
};

/* A later edit can change a tile before the caret. Start some runs
   beside such a tile, then allow further edits on the same zipper. */
let before_caret: list((Sort.t, string, list(Action.t))) = {
  let point = (row, col) =>
    Action.Move(Point(Util.Point.mk(~row, ~col), None));
  let delete = Action.Destruct(Local(Right, ByChar));
  [
    /* DeepReassociate keeps the outer let complete as the inner
       one is typed. Both close when the i goes before the n. */
    (
      Exp,
      "let a = 1 in n",
      [point(0, 8)]
      @ Test_Editing.string_to_ltr_actions("let b = ")
      @ [point(0, 21), Insert("i"), Insert("z")],
    ),
    (
      Exp,
      "f",
      [
        Buffer(Set(LLM("(1, 2)"))),
        Select(Resize(Local(Right, ByToken))),
        Buffer(Clear),
        Move(Local(Left, ByChar)),
      ],
    ),
    (
      Exp,
      "1 + ^^probe(x)",
      List.init(4, ~f=_ => Action.Destruct(Local(Left, ByChar)))
      @ [Probe(RemoveAll)],
    ),
    (Exp, "(", [Buffer(Set(LLM("1)"))), Buffer(Accept)]),
    (Sort.Exp, "(a\n1)", [point(1, 0), Insert("=")]),
    (Exp, "(a\n= 1)", [point(1, 2), delete]),
    (
      Exp,
      "x\nth 2",
      [point(1, 0), Insert("#"), Insert("c"), Insert("#")],
    ),
    (
      Exp,
      "module M : { module N : { type T; let x : T le } }",
      [point(0, 47), Insert("t")],
    ),
    (
      Mod,
      "let f = 1 in f(2)",
      [
        point(0, 10),
        Select(Resize(Line(Right))),
        Select(Resize(Local(Left, ByChar))),
        delete,
      ],
    ),
  ];
};

let gen_actions = (~size) => {
  open QCheck.Gen;
  let* (root, text, first) =
    oneof([
      oneof_list(before_caret),
      {
        let* (kind, root) = oneof_list([(M, Sort.Mod), (E, Exp)]);
        let* tree = gen_tree(kind, size);
        let+ left = int_bound(12);
        (
          root,
          text_of(tree),
          List.init(left, ~f=_ => Action.Move(Local(Left, ByToken))),
        );
      },
    ]);
  let+ edits = list_size(int_range(1, 8), int_bound(1000000));
  (
    root,
    text,
    first @ List.map(edits, ~f=Test_RoundtripFuzz.wide_action_of),
  );
};

/* Run the same observations on every prefix, including the one before
   another edit could accidentally repair it. A quote may step over its
   matching closer and a key can replace the same selected text. */
let must_preserve_probes = (before: Zipper.t, a: Action.t) =>
  switch (a) {
  | Copy
  | Move(_)
  | Format(_)
  | AdjustIndent(_)
  | Select(_)
  | Unselect => true
  | Insert(c) =>
    !Selection.is_empty(before.selection)
    && !Zipper.has_char_selection(before)
    && Token.is_opening_bracket(c)
  | Reparse
  | Buffer(_)
  | Paste(_)
  | Cut
  | Project(_)
  | Destruct(_)
  | Put_down
  | ApplyCompletion(_)
  | Introduce
  | Probe(_)
  | ToggleLineComment
  | Structural(_) => false
  };

/* Wrapping and layout preserve the range, and a printed key changes the text. */
let check_key_and_range = (before: Zipper.t, a: Action.t, z, seg, fail) => {
  if (!Selection.is_empty(before.selection)
      && !Selection.is_buffer(before.selection)) {
    check_selection(before, a, z);
  };
  switch (a) {
  | Insert(c)
      when
        !Token.is_string_or_comment_delim(c)
        && Selection.is_empty(before.selection)
        && !String.equal(c, " ")
        && !String.equal(c, "\n")
        && String.equal(print(seg), print(Zipper.unselect_and_zip(before))) =>
    fail("lost printed key")
  | _ => ()
  };
};

/* A live probe survives a move or layout and no two probes share a target. */
let check_live_probes = (before: Zipper.t, a, z: Zipper.t, seg, fail) => {
  let ids = List.map(z.refractors.manuals, ~f=fst);
  /* Moving or formatting may not discard a live manual probe, even
     when it is on a hole. Deleting its target is a different action. */
  let preserves = must_preserve_probes(before, a);
  if (preserves && !List.is_empty(before.refractors.manuals)) {
    let live =
      Segment.ids(Zipper.unselect_and_zip(Buffer.buffer_clear(before)));
    List.iter(before.refractors.manuals, ~f=((id, _)) =>
      if (List.mem(live, id, ~equal=Id.equal)
          && !(
               List.mem(ids, id, ~equal=Id.equal)
               && List.mem(Segment.ids(seg), id, ~equal=Id.equal)
             )) {
        fail("lost a probe");
      }
    );
  };

  if (List.contains_dup(ids, ~compare=Id.compare)) {
    fail("duplicate probe");
  };
};

let observe = (~root, before: Zipper.t, a: Action.t, z: Zipper.t) => {
  let seg = Zipper.unselect_and_zip(Buffer.buffer_clear(z));
  let fail = what =>
    QCheck.Test.fail_reportf(
      "%s after %s in %S",
      what,
      Action.show(a),
      print(seg),
    );
  check_key_and_range(before, a, z, seg, fail);
  check_live_probes(before, a, z, seg, fail);
  switch (settlement_fault(~root, z, seg)) {
  | None => ()
  | Some(Stale_molds) => fail("stale molds")
  | Some(_) => fail("stale holes")
  };
  z;
};

/* Every successful action leaves settled code and respects keys, ranges and probes. */
let action_sequence = ((root, text, actions)) => {
  let step = (z, a) =>
    perform_at(~root, ~syntax=CachedSyntax.init(z), z, a)
    |> observe(~root, z, a);
  let z =
    String.fold(text, ~init=Zipper.init(), ~f=(z, c) =>
      step(z, Insert(String.of_char(c)))
    );
  ignore(List.fold(actions, ~init=z, ~f=step));
  true;
};

/* Histories not obtained by editing a tree just once. An edit can expose
   another delimiter of a form, then a second edit changes its owner.
   Offsets are those of the current text, so reuse steps and its oracle. */
let gen_history = {
  open QCheck.Gen;
  let* bracket = oneof_list(["(", "[", "{"]);
  let* word = oneof_list(["a", "x", "y"]);
  let* digit = oneof_list(["1", "2", "3"]);
  let* binder = oneof_list(["fun", "fix"]);
  let* declaration = oneof_list(["let", "type"]);
  let* entry = oneof_list([Typed, Pasted]);
  let* tail = oneof_list(["z", "x", "b"]);
  let prefix = declaration ++ " x = ";
  let i = String.length(prefix);
  let start = prefix ++ word ++ " in " ++ word;
  let pair = bracket ++ closing(bracket);
  let name = binder ++ " f : ";
  oneof_list([
    (
      start,
      [
        Over(Typed, i, i + 1, "1 in " ++ digit),
        Wrap(i + 5, i + 9, bracket),
      ],
    ),
    (start, [Wrap(i - 2, i - 1, bracket)]),
    (
      "(let x 1, " ++ word ++ " = 2)",
      [Type(7, "= "), Over(Pasted, 10, 10, " in z")],
    ),
    ("f((a " ++ word ++ "))", [Type(4, ")"), Key(9, Left)]),
    (pair, [Cut(1, 2), Type(1, digit ++ closing(bracket))]),
    ("let" ++ tail, [Cut(3, 4), Type(3, " x = 1 in x")]),
    ("let x = . " ++ digit ++ " in 2", [Key(8, Left), Type(7, "=")]),
    ("f(1)" ++ word, [Over(entry, 1, 4, tail)]),
    (name ++ " -> 3", [Over(entry, 8, 8, "Int -> Int")]),
    (name ++ " -> (1 : Int -> Int)", [Copied(17, 27, 8)]),
    (name ++ "Int > Int -> 3", [Type(12, "-")]),
    ("fun " ++ word ++ " : Int -> a) -> x", [Type(4, "(")]),
    ("let " ++ word ++ " in a)", [Over(entry, 4, 4, "(")]),
    (
      "(test (if " ++ digit ++ " then 1) else " ++ word ++ ") end)",
      [Over(entry, 17, 17, "(")],
    ),
    ("case" ++ tail ++ " || 1 => " ++ digit ++ " end", [Cut(4, 7)]),
    ("x : M.fun " ++ word ++ " -> 1", [Cut(6, 10)]),
    ("(e." ++ word ++ " let x = 3)", [Cut(5, 10)]),
    ("case let x = 1 | 2 => " ++ digit ++ " end", [Cut(5, 10)]),
    ("(r." ++ word ++ "(x) let (y) = 3)", [Cut(6, 14)]),
  ]);
};

let check_history = ((text, edits)) => {
  /* Construct the whole history before comparing. An earlier difference
     in ownership must not hide a duplicate id on the following wrap. */
  let step = ((text, z), edit) => {
    let results = steps_from(z, text, edit);
    List.iter(results, ~f=((_, z)) =>
      check_ids(Zipper.unselect_and_zip(z))
    );
    (List.last_exn(results), (text, edit, results));
  };
  let states =
    List.folding_map(
      edits,
      ~init=(text, enter(Typed, Zipper.init(), text)),
      ~f=step,
    );
  List.iter(states, ~f=((text, edit, results)) => {
    List.iter(
      results,
      ~f=((now, z)) => {
        let fail = reason =>
          QCheck.Test.fail_reportf(
            "%s after %s in %S",
            reason,
            show_edit((text, edit)),
            now,
          );
        switch (fault_of(now, z)) {
        | Some(_) => fail("changed text, stale mold or hole")
        | None => ()
        };
        Option.iter(difference(now, read_whole(now), z), ~f=fail);
      },
    )
  });
  true;
};

let histories = {
  let show = ((text, edits)) =>
    String.concat(~sep=", ", List.map(edits, ~f=e => show_edit((text, e))));
  QuickAndSlow.law(
    ~quick=4,
    ~count=200,
    "read each key of the scripted edit histories as a whole",
    QCheck.make(~print=show, gen_history),
    check_history,
  );
};

/* Check the text, settlement and reading after each key and three moves. */
let single_edit = (~observe, (text, edit)) =>
  switch (fault_after(~observe, text, edit)) {
  | None => true
  | Some(fault) =>
    QCheck.Test.fail_reportf("single_edit: %s", show_fault(fault))
  };

let single_edits = {
  let tally = tally();
  let cases = size => QCheck.make(gen_edit(~size), ~print=show_edit);
  QuickAndSlow.law(
    ~quick=3,
    ~count=5000,
    ~aims=aims(tally) @ [blank_is_deselected],
    ~slow_cases=cases(6),
    "one edit leaves the expected text and settled code that reads whole",
    cases(3),
    single_edit(~observe=count(tally)),
  );
};

/* Give both deletion keys and both kinds of replacement the same digit.
   A digit inside a numeral cannot be a hole or a delimiter. */
let digit_in_definition = {
  open QCheck.Gen;
  let* value = int_range(10, 999);
  let* body = int_bound(2) >>= gen_tree(E);
  let* replacement = int_range(1, 9) >|= Int.to_string;
  let value = Int.to_string(value);
  let+ i = int_bound(String.length(value) - 1);
  let prefix = "let x = ";
  (
    prefix ++ value ++ " in " ++ text_of(body),
    String.length(prefix) + i,
    Char.equal(value.[i], replacement.[0]) ? "0" : replacement,
  );
};

/* Editing one digit of a let must change exactly that digit and read whole. */
let edit_digit_reads_whole = ((text, i, digit)) => {
  let check = (edit, expected) => {
    let (_, z) = List.last_exn(steps(text, edit));
    switch (difference(expected, read_whole(expected), z)) {
    | None => true
    | Some(d) =>
      QCheck.Test.fail_reportf(
        "edit_digit_reads_whole: %s, expected %S, %s",
        show_edit((text, edit)),
        expected,
        d,
      )
    };
  };
  let deleted = without(text, i, i + 1);
  let replaced =
    String.prefix(text, i) ++ digit ++ String.drop_prefix(text, i + 1);
  check(Key(i + 1, Left), deleted)
  && check(Key(i, Right), deleted)
  && check(Over(Typed, i, i + 1, digit), replaced)
  && check(Over(Pasted, i, i + 1, digit), replaced);
};

let digit_edits =
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    "deleting or replacing a digit in a let changes only that digit and reads whole",
    QCheck.make(digit_in_definition, ~print=((text, _, _)) => text),
    edit_digit_reads_whole,
  );

let action_sequences = {
  let show = ((root, text, actions)) =>
    Printf.sprintf(
      "%s %S: %s",
      Sort.show(root),
      text,
      Test_RoundtripFuzz.show_actions(actions),
    );
  let cases = size => QCheck.make(gen_actions(~size), ~print=show);
  QuickAndSlow.law(
    ~quick=1,
    ~count=1000,
    ~aims=[blank_is_deselected],
    ~slow_cases=cases(6),
    "action sequences preserve settled code, printed keys, ranges and live probes",
    cases(3),
    action_sequence,
  );
};

/* The rules of a `case` that is broken stay rules, where the same text read whole
   has a loose `|` and `=>`, and a hole after the `end`. That is the hysteresis of
   an unfinished program. */
let rules_outlive_their_case = {
  let shown = seg => {
    let rules =
      EditingPrelude.find_tiles(
        t => Tile.is_case_rule(t) && Tile.is_complete(t),
        seg,
      );
    (
      Printer.of_segment(
        ~holes="?",
        ~concave_holes="~",
        ~refractors=[],
        holes_first(seg),
      ),
      List.length(rules),
    );
  };
  List.map(
    [
      (
        ("case x | a => 0 end", Key(0, Util.Direction.Right)),
        "ase~ x | a => 0 end",
        "ase~ x | a => 0 end?",
      ),
      (
        ("case x | a => 0 end", Key(5, Left)),
        "casex | a => 0 end",
        "casex | a => 0 end?",
      ),
    ],
    ~f=((edit, left, whole)) =>
    Alcotest.test_case(
      "rules outlive their case: " ++ show_edit(edit),
      `Quick,
      () => {
        let (text, z) = List.last_exn(steps(fst(edit), snd(edit)));
        let check = Alcotest.(check(pair(string, int)));
        check(
          "after the edit, one rule",
          (left, 1),
          shown(Zipper.unselect_and_zip(~erase_buffer=true, z)),
        );
        check("read whole, no rule", (whole, 0), shown(read_whole(text)));
      },
    )
  );
};

/* From action sequences at seed 8. Once this fails, the fault is repaired:
   strike it and deselects_a_blank. */
let wrapped_blank =
  Alcotest.test_case(
    "known fault: a wrapped blank is deselected",
    `Quick,
    () => {
      let before =
        enter(Typed, enter(Typed, Zipper.init(), "n") |> move_to(0), "1 ")
        |> perform(_, Select(Resize(Local(Left, ByToken))));
      let after = perform(before, Insert("("));
      Alcotest.(check(pair(string, string)))(
        "selected before and after",
        (" ", ""),
        (selected(before), selected(after)),
      );
      Alcotest.(check(string))(
        "text",
        "1( )n",
        print(Zipper.unselect_and_zip(~erase_buffer=true, after)),
      );
    },
  );

let check_no_fault = (text, edit) =>
  Alcotest.(check(option(string)))(
    text_after(text, edit),
    None,
    Option.map(fault_after(text, edit), ~f=show_fault),
  );

let no_fault_case = (~speed=`Slow, text, edit) =>
  Alcotest.test_case(show_edit((text, edit)), speed, () =>
    check_no_fault(text, edit)
  );

/* Without a fault, and the same as the text read whole. */
let edit_case = (speed, (text, edit)) =>
  Alcotest.test_case(
    show_edit((text, edit)),
    speed,
    () => {
      let (after, z) = List.last_exn(steps(text, edit));
      check_no_fault(text, edit);
      Alcotest.(check(EditingPrelude.segment))(
        after,
        holes_first(read_whole(after)),
        holes_first(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      );
    },
  );

/* Reassociate.read makes of the tokens what typing them from left to right
   makes, whatever forms they are in, or nothing if that is unfinished. */
let tokens_read_as_typed = (text): bool => {
  let typed = read_whole(text);
  /* A quote that is typed alone brings another. */
  let text = print(typed);
  let is_finished = Reading.is_finished(reading(typed));
  switch (Reassociate.read(~root=Exp, typed)) {
  | None =>
    !is_finished || QCheck.Test.fail_reportf("nothing is read in %S", text)
  | Some(read) =>
    let what =
      is_finished
        ? difference(text, typed, Zipper.unzip(read))
        : Reading.is_finished(reading(read))
            ? Some("it is finished only if read from its tokens") : None;
    switch (what) {
    | None => true
    | Some(what) => QCheck.Test.fail_reportf("%s in %S", what, text)
    };
  };
};

/* Programs, half of them with a token left out or twice there */
let texts_to_read = (~size) => {
  open QCheck.Gen;
  let gen = {
    let* tree = gen_tree(E, size);
    let tokens = tokens_of(text_of(tree));
    let+ at = int_bound(2 * List.length(tokens))
    and+ twice = bool;
    List.concat_mapi(tokens, ~f=(i, token) =>
      i == at ? twice ? [token, token] : [] : [token]
    )
    |> String.concat;
  };
  QCheck.make(gen, ~print=Printf.sprintf("%S"));
};

let tokens_as_typed =
  QuickAndSlow.law(
    ~quick=20,
    ~count=5000,
    "a text read from its tokens is the text typed",
    texts_to_read(~size=5),
    tokens_read_as_typed,
  );

/* In a module, a definition with an `in` is an expression. However it is entered, and
   after any edit that leaves it finished, such a module is the one of its text. */
let members_with_in = {
  open QCheck.Gen;
  let forms =
    fun
    | E => ["{%m}", "let x = %e in %e", "(%e, %e)"]
    | M => [
        "%m; %m",
        "%m; %m",
        "let x = %e",
        "type t = %t",
        "module M = {%m}",
        "let x = %e in %e",
        "type t = %t in %e",
        "module M = {%m} in %e",
        "use %t in %e",
      ]
    | P
    | T
    | TP
    | S
    | DE
    | DT
    | DP => [];
  let gen = size => {
    let* tree = gen_tree(~forms, M, size) >|= text_of;
    let* text =
      oneof_list(["{" ++ tree ++ "}", "module M = {" ++ tree ++ "} in 1"]);
    let n = String.length(text);
    let* i = int_bound(n - 1);
    let+ edit =
      oneof([
        oneof_list(Util.Direction.[Left, Right]) >|= (d => Key(i, d)),
        oneof_list([";", " in ", "let y = ", " ", "1", "}"])
        >|= (s => Type(i, s)),
        int_range(1, 8) >|= (k => Cut(i, Int.min(n, i + k))),
      ]);
    (text, edit);
  };
  let is_its_text = (what, text, z) => {
    let read = read_whole(text);
    switch (difference(text, read, z)) {
    | Some(d) when Reading.is_finished(reading(read)) =>
      QCheck.Test.fail_reportf("%s: %s in %S", what, d, text)
    | Some(_)
    | None => true
    };
  };
  let cases = size => QCheck.make(gen(size), ~print=show_edit);
  let finished = QuickAndSlow.aim("finished after the edit");
  QuickAndSlow.law(
    ~quick=4,
    ~count=400,
    ~aims=[finished],
    ~slow_cases=cases(9),
    "a definition with an `in` is an expression in a module",
    cases(5),
    ((text, edit)) => {
      let (after, z) = List.last_exn(steps(text, edit));
      if (Reading.is_finished(reading(read_whole(after)))) {
        QuickAndSlow.reach(finished);
      };
      Reading.is_finished(reading(read_whole(text)))
      && is_its_text("typed", text, enter(Typed, Zipper.init(), text))
      && is_its_text("pasted", text, enter(Pasted, Zipper.init(), text))
      && is_its_text("edited", after, z);
    },
  );
};

let word_for_an_operator =
  Alcotest.test_case(
    "a word between two operands leaves a text unfinished", `Quick, () =>
    List.iter(["1 : + abs t->_", "a t b"], ~f=text =>
      Alcotest.(check(pair(bool, bool)))(
        text,
        (true, false),
        (
          tokens_read_as_typed(text),
          Reading.is_finished(reading(read_whole(text))),
        ),
      )
    )
  );

/* A finished program with other line breaks and indentation is the same program. */
let layout_is_no_matter = ((text, text')): bool => {
  let read = read_whole(text);
  let term = seg =>
    MakeTerm.from_zip_for_sem(Zipper.unzip(canonical_ids(seg)), ~root=Exp).
      term;
  !Reading.is_finished(reading(read))
  || Exp.fast_equal(term(read), term(read_whole(text')))
  || QCheck.Test.fail_report("another program with other line breaks");
};

/* A program, and the same with some of its blanks replaced */
let laid_out_twice = (~size) => {
  open QCheck.Gen;
  let gen = {
    let* tree = gen_tree(E, size);
    let text = text_of(tree);
    let+ tokens =
      List.map(tokens_of(text), ~f=token =>
        String.for_all(token, ~f=Char.is_whitespace)
          ? oneof_list([token, "\n", "\n    ", "  \n \n"]) : return(token)
      )
      |> flatten_list;
    (text, String.concat(tokens));
  };
  QCheck.make(gen, ~print=((a, b)) => Printf.sprintf("%S\n%S", a, b));
};

let other_layouts =
  QuickAndSlow.law(
    ~quick=10,
    ~count=2000,
    "a finished program with other line breaks is the same program",
    laid_out_twice(~size=5),
    layout_is_no_matter,
  );

/* --- Words that are changed --- */

/* A word of a program that was typed in order, at an offset. */
type change = {
  text: string,
  at: int,
  word: string,
  into: string,
  side: Util.Direction.t,
};

let show_change = ({ text, at, word, into, side }: change): string =>
  Printf.sprintf(
    "\"%s\", \"%s\" (%d) into \"%s\" and back with %s",
    text,
    word,
    at,
    into,
    key_name(side),
  );

/* Delete the differing suffix from either end and type the new suffix. */
let retype_word = (z, ~side: Util.Direction.t, ~at, ~word, ~into): Zipper.t => {
  let same = String.length(String.common_prefix2(word, into));
  let side = same == String.length(word) ? Util.Direction.Left : side;
  let start = at + (Poly.equal(side, Left) ? String.length(word) : same);
  /* Restoring a deleted suffix types at the caret left by deletion.
     Moving to the same offset could step across a misplaced hole. */
  let at_start =
    same == String.length(word) && offset(z) == start
      ? z : move_to(~side, start, z);
  List.fold(
    List.range(same, String.length(word)), ~init=at_start, ~f=(z, _) =>
    perform(z, Destruct(Local(side, ByChar)))
  )
  |> enter(Typed, _, String.drop_prefix(into, same));
};

let replacements =
  fun
  | ")" => ["]", "}"]
  | "]" => [")", "}"]
  | "}" => [")", "]"]
  | "(" => ["[", "{"]
  | "[" => ["(", "{"]
  | "{" => ["(", "["]
  | "->" => ["=>"]
  | "=" => ["=="]
  | _ => [];

let changed_text = ({ text, at, word, into, _ }: change) =>
  String.prefix(text, at)
  ++ into
  ++ String.drop_prefix(text, at + String.length(word));

/* The first delimiter of a form that lost its beginning and could stand alone */
let left_over = z => {
  let tiles =
    Segment.incomplete_tiles_deep(
      Zipper.unselect_and_zip(~erase_buffer=true, z),
    );
  List.find_map(tiles, ~f=t =>
    if (List.exists(tiles, ~f=t' =>
          Id.equal(t.id, t'.id) && Tile.has_end(Left, t')
        )) {
      None;
    } else {
      let token = Tile.token(t, Tile.l_shard(t));
      Option.some_if(Form.is_compound([token], t.sort), token);
    }
  );
};

/* Removing a keyword frees every orphan delimiter that could stand alone. */
let lost_keyword_frees_its_delimiters = z =>
  switch (left_over(z)) {
  | None => true
  | Some(token) =>
    QCheck.Test.fail_reportf("lost_keyword_frees_its_delimiters: `%s`", token)
  };

/* While a word is changed the program obeys its text, and so when it is back. */
let change_and_restore =
    (~tally, { text, at, word, into, side } as change: change) => {
  let z =
    retype_word(enter(Typed, Zipper.init(), text), ~side, ~at, ~word, ~into);
  let back = retype_word(z, ~side, ~at, ~word=into, ~into=word);
  obeys_its_text(
    ~tally,
    ~property="changed_obeys_its_text",
    changed_text(change),
    z,
  )
  && (
    !(is_word(word.[0]) && Form.Expansion.is_leading(word))
    || lost_keyword_frees_its_delimiters(z)
  )
  && obeys_its_text(
       ~tally,
       ~property="changed_back_obeys_its_text",
       text,
       back,
     );
};

let changed_case = (~side=Util.Direction.Left, speed, (text, word, into)) => {
  let change = {
    text,
    at: String.substr_index_exn(text, ~pattern=word),
    side,
    word,
    into,
  };
  Alcotest.test_case(
    show_change(change),
    speed,
    () => {
      ignore(change_and_restore(~tally=tally(), change));
      /* Also type the mistake in the first place. The round trip starts
         with the let already complete, so its delimiters can stay paired. */
      if (!is_word(into.[0])) {
        let wrong = changed_text(change);
        let corrected =
          retype_word(
            enter(Typed, Zipper.init(), wrong),
            ~side,
            ~at=change.at,
            ~word=into,
            ~into=word,
          );
        Alcotest.(check(bool))(
          "correct the typed mistake",
          true,
          Option.is_none(difference(text, read_whole(text), corrected)),
        );
      };
    },
  );
};

/* While it is a keyword, the word takes the `=` or arrow after it. */
let changed_words =
  List.concat_map(["letter", "types", "modules", "theorems"], ~f=into =>
    List.map(
      [
        ("(b = 1)", "b"),
        ("f(b = 1)", "b"),
        ("(a = 1, b = 2)", "b"),
        ("{ b = 1 }", "b"),
        ("type t = (b = Int) in 1", "b"),
        ("type t = + A(b = Int) in 1", "b"),
        ("let (b = x) = 1 in x", "b"),
        ("let A(b = x) = 1 in x", "b"),
        ("fun b = x -> x", "b"),
        ("case 1 | b = x => x end", "b"),
        ("e.b", "b"),
      ],
      ~f=((text, word)) =>
      (text, word, into)
    )
  )
  @ [
    ("a:rec t->a->a", "->", "=>"),
    ("let map : (a -> b, [a]) -> [b] = fun (f, xs) -> x in", "[b]", "[b}"),
    ("let x = 1 in x", "let", "lett"),
    ("let x = 1 in x", "let", "le"),
    ("type t = Int in 1", "type", "types"),
    ("module M : T.a = 1 in 1", "module", "modules"),
    ("module M = {let x = 1} in M.x", "module", "modules"),
    ("fun x -> x", "fun", "fund"),
    ("fix x -> x", "fix", "fixe"),
    ("typfun t -> 1", "typfun", "typfuns"),
    ("1 : poly t -> t", "poly", "polyp"),
    ("(let x = 1 in x, 2)", "let", "letter"),
    ("if a then b else c", "if", "iffy"),
    ("test 1 end", "test", "tests"),
    ("case 1 | a => 2 end", "case", "cases"),
  ];

/* Choose the kind of edit first, so that programs without a delimiter
   don't make delimiter edits rarer. */
let gen_change = (~size): QCheck.Gen.t(change) => {
  open QCheck.Gen;
  let* delimiter = bool;
  let rec draw = () => {
    let* tree = int_bound(size) >>= gen_tree(E);
    let text = text_of(tree);
    let words =
      /* Change a whole token. The two brackets of () and the digits
         of a float are no more separate words than the letters of a name. */
      tokens_in(read_whole(text))
      |> List.folding_map(
           ~init=0,
           ~f=(pos, t) => {
             let start = String.substr_index_exn(~pos, text, ~pattern=t);
             (start + String.length(t), (start, t));
           },
         )
      |> List.filter(~f=((_, t)) =>
           delimiter
             ? !List.is_empty(replacements(t))
             : (Char.is_lowercase(t.[0]) || Char.equal(t.[0], '1'))
               && !
                    List.mem(
                      ["in", "then", "else", "end"],
                      t,
                      ~equal=String.equal,
                    )
         );
    if (List.is_empty(words)) {
      draw();
    } else {
      let* (at, word) = oneof_list(words);
      let* side = oneof_list(Util.Direction.[Left, Right]);
      let+ into =
        oneof_list(
          delimiter
            ? replacements(word)
            : Form.Expansion.is_leading(word)
                ? [word ++ "s", word ++ "ter", String.drop_suffix(word, 1)]
                : [
                  "letter",
                  "types",
                  "modules",
                  "theorems",
                  "funny",
                  "iffy",
                  "tests",
                ],
        );
      {
        text,
        at,
        word,
        into,
        side,
      };
    };
  };
  draw();
};

let changed_word = {
  let tally = tally();
  let cases = size => QCheck.make(gen_change(~size), ~print=show_change);
  QuickAndSlow.law(
    ~quick=3,
    ~count=3000,
    ~aims=aims(tally),
    ~slow_cases=cases(6),
    "a program with a changed word reads whole and changing back restores the reading",
    cases(4),
    change_and_restore(~tally),
  );
};

/* --- Examples of hysteresis --- */

type example =
  | Pieces(case)
  | Edited(string, edit)
  | Changed(change);

let show_example =
  fun
  | Pieces(case) => show_case(case)
  | Edited(text, edit) => show_edit((text, edit))
  | Changed(change) => show_change(change);

/* The text that the example leaves, and what is there */
let left_by = (example): (string, Zipper.t) =>
  switch (example) {
  | Pieces(case) => entered(case)
  | Edited(text, edit) => List.last_exn(steps(text, edit))
  | Changed({ text, at, word, into, side } as change) => (
      changed_text(change),
      retype_word(
        enter(Typed, Zipper.init(), text),
        ~side,
        ~at,
        ~word,
        ~into,
      ),
    )
  };

let reversed = (left, right) =>
  Pieces(example(leaf(E, left ++ right), [left, right], [2, 1]));

/* Unfinished programs that are not as typed from left to right, with a word of the
   form that kept its partners, and its offset */
let kept_partners: list((example, (string, int))) = [
  /* The `=>` stays the rule's for the `|` to come back. */
  (Edited("case x | a => b | c => d end", Key(17, Left)), ("=>", 19)),
  /* In `fun1.2->[]` the arrow has no expression form. Until the
     text is finished the function keeps both its delimiters. */
  (Edited("fun 1.2->[]", Key(4, Left)), ("->", 6)),
  /* The `->` waits for the `n`. */
  (Edited("fun q -> q", Key(3, Left)), ("->", 5)),
];

let kept_partners_case = ((example, (word, at))) => {
  let shown = show_example(example);
  Alcotest.test_case(
    shown,
    `Quick,
    () => {
      let (text, z) = left_by(example);
      let read = read_whole(text);
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      let disputed =
        List.concat_map(
          Reading.disputes(reading(read), reading(seg)),
          ~f=(d: Reading.dispute) =>
          List.map(d.got, ~f=(t: Reading.token) => (t.word, t.at))
        );
      Alcotest.(check(bool))(
        "the form kept its partner, or strike it from the examples",
        true,
        List.mem(disputed, (word, at), ~equal=Poly.equal),
      );
      Alcotest.(check(bool))(
        "and nothing else differs",
        true,
        Poly.equal(against_whole(text, read, z), Reading.Hysteresis),
      );
    },
  );
};

/* --- Texts that several edits finish --- */

/* Edits of a finished program, one after another, of which the last leaves a
   finished program too: it is the program of its text. */
let finished_by = [
  (
    annotated ++ "module M = {x let y = 1} in M.y",
    [Key(String.length(annotated) + 12, Right)],
  ),
  (
    annotated ++ "let x : (a = b) = 1 in x",
    List.map([14, 8], ~f=i => Key(String.length(annotated) + i, Right)),
  ),
  ("module M={let x=1}in 1", [Cut(0, 10), Type(0, "module M={")]),
  (
    "module M={let x=1}in 1",
    [Cut(0, 10), Over(Pasted, 0, 0, "module M={")],
  ),
  ("module M={let x=1}in 1", [Cut(17, 18), Type(17, "}")]),
  ("let x=1}in 1", [Type(0, "module M={")]),
  ("use{let x : Int}in 1", [Cut(0, 4), Type(0, "use{")]),
  ("of_alfa_exp val", [Cut(0, 12)]),
  ("of_jdmt matched_sum", [Cut(0, 8)]),
  ("let c = 1 in 2 )", [Type(0, "(")]),
  ("let x = 1 in y in z", [Type(8, "let y = ")]),
  ("()", [Wrap(1, 2, "(")]),
  ("f(f())", [Wrap(5, 6, "(")]),
  ("let x = 1 i)n x", [Key(12, Left)]),
  ("use 1 in 2", [Type(0, "pa")]),
  ("use 1 in 2", [Over(Pasted, 0, 0, "pa")]),
  ("fun t -> 1", [Type(0, "typ")]),
  ("fun t -> 1", [Over(Pasted, 0, 0, "typ")]),
  ("{x let y=1}", [Key(2, Left)]),
  ("{x let y=1}", [Key(1, Right)]),
  ("{typetype T((t))=Int}", [Cut(1, 5)]),
  (
    "{typetype T((t))=Int}",
    [Key(1, Right), Key(1, Right), Key(1, Right), Key(1, Right)],
  ),
  ("{x let y=1;let z=2}", [Key(2, Left)]),
  ("let (x = y) = 1 in with", [Cut(10, 11), Cut(4, 5)]),
  ("\"let x = 1 in x\"", [Key(16, Left)]),
  (
    "let (x = y) = 1 in (b)",
    [Type(20, "["), Cut(10, 11), Cut(4, 5), Cut(18, 19)],
  ),
  ("let (x=y)=1 in ()", [Wrap(16, 17, "("), Cut(8, 9), Cut(4, 5)]),
  ("module M={let a=1}in 1", [Cut(0, 6), Type(0, "module")]),
  /* Replace the arrow with an expression operator and the name must join. */
  ("fun 1.2->[]", [Key(4, Left), Over(Typed, 6, 8, "+")]),
  ("{let a = 1 2}", [Type(11, "in ")]),
  ("{let a = 1; let b = 2 b}", [Type(22, "in ")]),
  ("{type t = Int 1}", [Type(14, "in ")]),
  (
    "module M = {let a = {let b = 1 b} a} in M",
    [Type(31, "in "), Type(37, "in ")],
  ),
  ("{let a = 1 in 2}", [Key(13, Left), Type(12, "n")]),
  ("{let a = 1 in 2}", [Cut(11, 14), Type(11, "+ ")]),
];

let finished_by_case = (~is_finished=true, (text, edits)) =>
  Alcotest.test_case(
    String.concat(
      ~sep="; then ",
      List.map(edits, ~f=e => show_edit((text, e))),
    )
    |> String.escaped,
    `Quick,
    () => {
      let start = (text, Zipper.unzip(read_whole(text)));
      let (_, z) =
        List.fold(edits, ~init=start, ~f=((text, z), edit) =>
          List.last_exn(steps_from(z, text, edit))
        );
      let after = print(Zipper.unselect_and_zip(~erase_buffer=true, z));
      let read = read_whole(after);
      Alcotest.(check(bool))(
        "finished: " ++ after,
        is_finished,
        Reading.is_finished(reading(read)),
      );
      Alcotest.(check(option(string)))(
        after,
        None,
        difference(after, read, z),
      );
    },
  );

/* 2888/F50, F54, F51: what is beside or in a projector, or selected, is kept. */
let probe_triggers = ["^^probe", "^^probe_table", "^^statics"];
let kept = {
  let text = z => print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  let backspace = Action.Destruct(Local(Left, ByChar));
  let folded = () =>
    enter(Typed, Zipper.init(), "1")
    |> perform(_, Select(All))
    |> perform(_, Project(SetIndicated(Specific(Fold))))
    |> perform(_, Unselect);
  let projectors = z =>
    List.count(
      Zipper.unselect_and_zip(z),
      ~f=
        fun
        | Piece.Projector(_) => true
        | Tile(_)
        | Grout(_)
        | Secondary(_) => false,
    );
  let select_right =
    perform(_, Action.Select(Resize(Local(Right, ByChar))));
  /* `[1]== 2`, with the caret after the projector */
  let equals = () => {
    let z = folded();
    List.fold(List.range(0, 4), ~init=enter(Typed, z, "== 2"), ~f=(z, _) =>
      perform(z, Move(Local(Left, ByChar)))
    );
  };
  let case = (name, z, (expected, count)) =>
    Alcotest.test_case(
      name,
      `Quick,
      () => {
        let z = z();
        Alcotest.(check(string))("text", expected, text(z));
        Alcotest.(check(int))("projectors", count, projectors(z));
      },
    );
  [
    case(
      "after a projector: a Delete",
      () => equals() |> perform(_, Destruct(Local(Right, ByChar))),
      ("1= 2", 1),
    ),
    case(
      "after a projector: a part of a token deleted",
      () => equals() |> select_right |> perform(_, backspace),
      ("1= 2", 1),
    ),
    case(
      "after a projector: a token deleted",
      () => equals() |> select_right |> select_right |> perform(_, backspace),
      ("1 2", 1),
    ),
    case(
      "after a projector: a Backspace in a token",
      () =>
        equals()
        |> perform(_, Move(Local(Right, ByChar)))
        |> perform(_, backspace),
      ("1= 2", 1),
    ),
    Alcotest.test_case(
      "a probe on a projector goes to its code",
      `Quick,
      () => {
        let z = folded();
        let id = Piece.id(List.hd_exn(Zipper.unselect_and_zip(z)));
        let z = Zipper.add_manual(id, Probe, z) |> perform(_, backspace);
        Alcotest.(check(list(string)))(
          "the probed terms",
          List.map(Zipper.unselect_and_zip(z), ~f=p =>
            Id.to_string(Piece.id(p))
          ),
          List.map(z.refractors.manuals, ~f=((id, _)) => Id.to_string(id)),
        );
      },
    ),
    Alcotest.test_case(
      "a probe typed around an unfinished operand",
      `Quick,
      () => {
        let z = enter(Typed, Zipper.init(), "^^probe(a +)");
        Alcotest.(check(string))("text", "(a +)", String.strip(text(z)));
        Alcotest.(check(int))(
          "probes",
          1,
          List.length(z.refractors.manuals),
        );
      },
    ),
    Alcotest.test_case(
      "a probe that is pasted, or its argument",
      `Quick,
      () => {
        let probes = (z: Zipper.t) =>
          List.map(z.refractors.manuals, ~f=((_, entry)) =>
            (ProjectorCore.Kind.name(entry.kind), entry.model)
          );
        let same = (typed, pasted) => {
          Alcotest.(check(string))(
            "text",
            String.strip(text(typed)),
            String.strip(text(pasted)),
          );
          Alcotest.(check(int))("one", 1, List.length(probes(pasted)));
          Alcotest.(check(list(pair(string, string))))(
            "probes",
            probes(typed),
            probes(pasted),
          );
        };
        List.iter(
          probe_triggers,
          ~f=trigger => {
            /* Menhir does not read the first */
            List.iter(["(a +)", "(a)"], ~f=argument =>
              same(
                enter(Typed, Zipper.init(), trigger ++ argument),
                enter(Pasted, Zipper.init(), trigger ++ argument),
              )
            );
            let before = enter(Typed, Zipper.init(), trigger);
            same(enter(Typed, before, "(a)"), enter(Pasted, before, "(a)"));
          },
        );
      },
    ),
    Alcotest.test_case(
      "a probe on a hole",
      `Quick,
      () => {
        let probed = (name, z: Zipper.t) => {
          Alcotest.(check(int))(
            name ++ ": probes",
            1,
            List.length(z.refractors.manuals),
          );
          Alcotest.(check(int))(name ++ ": projectors", 0, projectors(z));
        };
        List.iter(
          ["1 + ^^probe()", "1 + ^^probe_table()", "1 + ^^statics()"],
          ~f=src => {
            let z = enter(Typed, Zipper.init(), src);
            probed(src, z);
            probed(src ++ ", reparsed", perform(z, Reparse));
          },
        );
      },
    ),
    Alcotest.test_case(
      "selected when a projector whose code ends in a hole is removed",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "1 + ")
          |> perform(_, Select(All))
          |> perform(_, Project(SetIndicated(Specific(Fold))))
          |> perform(_, Unselect)
          |> enter(Typed, _, "2")
          |> perform(_, Move(Local(Left, ByChar)))
          /* The hole after it, and it */
          |> perform(_, Select(Resize(Local(Left, ByToken))))
          |> perform(_, Select(Resize(Local(Left, ByToken))))
          |> perform(_, Project(RemoveIndicated));
        Alcotest.(check(string))("text", "1 + 2", text(z));
        Alcotest.(check(string))(
          "selected",
          "1 +",
          String.strip(print(z.selection.content)),
        );
      },
    ),
    Alcotest.test_case(
      "selected when a suggestion comes",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "1 + 2") |> perform(_, Select(All));
        let suggested = perform(z, Buffer(Set(LLM("9"))));
        Alcotest.(check(string))(
          "text",
          "1 + 2",
          text(perform(suggested, Buffer(Clear))),
        );
      },
    ),
  ];
};

/* 2888/F26: a form's parts must not be taken out of their order, where it once
   raised. Which part belongs to which form then depends on the order. */
let edits_out_of_order = [
  ("if a else = 1 in then 2", Type(3, "let ")),
  ("hint a end = 1 in test 2", Type(5, "let ")),
  /* Found by the random check. */
  ("module M = let{ x in 1} = a", Type(11, "hint ")),
  ("module M let {= x in 1} = 1", Wrap(16, 17, "(")),
  ("let [_, xlet = let _ = a in a in ] x = 1 in a", Type(36, "if ")),
  /* A form around the caret gets its end when another loses its own. */
  ("let 1 typfun a in = t -> a", Type(15, "let ")),
  ("let 1 typfun a in = t -> a", Cut(15, 17)),
  /* 2888/F36: a delimiter that is wrapped, and the form it was of. */
  ("let x = 1 in f(2)", Wrap(6, 7, "(")),
  ("if a then 1 else f(2)", Wrap(5, 9, "(")),
  /* 2888/F37: a part of a delimiter, deleted or typed over. */
  ("let 1 typfun a in = t -> a", Cut(15, 16)),
  ("let 1 typfun ab in = t -> a", Cut(14, 17)),
  ("let 1 typfun a in = t -> a", Over(Typed, 15, 16, "x")),
  ("let 1 typfun a in = t -> a", Over(Pasted, 15, 16, "x")),
  ("let 1 typfun a in = t -> a", Over(Typed, 15, 16, "\"")),
  /* Its term once raised: the form's middle put before its beginning. */
  ("let x = 1", Type(3, "l")),
  /* 2888/F48: a suggestion beside a hole. */
  ("1 : ", Suggested(0, "Int")),
  /* Completed: a child is split between two slots, or goes in brackets. */
  ("type t  a in 1", Complete_all(6)),
  ("let x : Int} in a", Complete_all(4)),
  /* Also around a hole, `=>` and `|` are two tokens. */
  ("case 1|b(x|x=>1 end", Complete_all(5)),
  /* The selection ends between the two brackets of an empty pair. */
  ("?? @< }{ >", Wrap(0, 7, "{")),
  ("1...a", Wrap(2, 5, "(")),
  ("pause 1...a in [] ++ ?", Wrap(8, 20, "{")),
  /* All delimiters are there, once read from left to right: no form is kept
     that was there before. */
  ("(a, c)", Wrap(0, 2, "(")),
  ("fun t -> 1", Type(0, "typ")),
  ("(test (if 1 then) else a) end)", Type(16, " (")),
  ("(test (if 1 then) else a) end)", Over(Pasted, 16, 16, " (")),
];

/* What a token opens depends on the sort around it. An edit outside of a form can
   change that for all that it holds: a module's items and a signature's. */
let edits_around = [
  ("use module M={let x=1} in x", Cut(4, 13)),
  ("{module M:a={let x=1}}", Key(4, Right)),
  /* And so can one before it: the `test` is the `hint`'s, `proof_of` is a
     type's, and `|` is a `case`'s. */
  ("1 test 2 end", Type(0, "hint ")),
  ("hint a test true end", Cut(0, 7)),
  ("= proof_of", Type(0, "type t ")),
  ("cas a | b => c", Type(3, "e")),
  ("{modulemodule M : a={let x=1}}", Over(Pasted, 1, 19, "x")),
  ("{type t = {let x : Int; type u}; let y = 1}", Cut(1, 10)),
  (
    "module M : {let x : Int; module N : {let y : Int}} = {} in x",
    Cut(8, 10),
  ),
  ("let x = {let y = 1; type t = Int} in x", Type(5, " : {} -> ")),
  ("1 {let x = 1; module N = {type t = Int}}", Type(1, " :")),
  /* The caret is in what is read again. */
  ("let x = 1", Wrap(0, 9, "{")),
  ("let x = 1; let y = 2}", Type(0, "{")),
  ("1 : let x : Int; let y : Int", Wrap(4, 28, "{")),
  ("module M = let x = 1 in M.x", Wrap(11, 20, "{")),
  ("let x : {let x : Int} = 1 in x", Wrap(8, 21, "{")),
  ("let m : let x : Int = 1 in m", Wrap(8, 19, "{")),
  ("M : ? = {let x = 1} ", Wrap(8, 19, "{")),
];

/* A delimiter that a deletion joins to a word or breaks, where the form has
   another one later, and again when it is typed back. */
let edits_of_delimiters = [
  ("let x = 1 in _ in 2", Key(13, Util.Direction.Left)),
  ("let x = 1 in y in 2", Key(12, Right)),
  ("if a then b then c else d", Key(7, Left)),
  ("if a ten b then c else d", Type(6, "h")),
];

/* A decimal after a word is a decimal once it is no longer the word's. */
let edits_beside_decimals = [
  ("a1.2", Type(1, " + ")),
  ("f(a1.2)", Type(3, ", ")),
  ("a1.2", Over(Pasted, 1, 1, "\"b\"")),
  ("a1.2.3", Type(1, " ")),
  ("a1.2", Key(1, Left)),
  ("a1.2", Key(0, Right)),
  ("a1.2", Over(Typed, 0, 1, "3")),
  ("a1.2", Over(Pasted, 0, 1, "b + ")),
  ("a1.2", Wrap(0, 1, "(")),
  ("a.2", Over(Typed, 0, 1, "1")),
];

/* A bracket or an `if` typed into a member of a module or of a signature, whose
   sort is not the body's (#2575). */
let edits_of_members = [
  ("module M = { type T = Int } in 1", Type(22, "+A(")),
  ("module M = { type T = +A(Int } in 1", Type(28, ")")),
  ("let M = { type T = Int } in 1", Type(19, "+A(")),
  ("module M : { type T = Int } = { type T = Int } in 1", Type(22, "+A(")),
  ("module M = { let x = foo } in 1", Type(22, "(")),
  ("module M = { module N = foo } in 1", Type(25, "(")),
  ("module M = { foo } in 1", Type(14, "(")),
  ("module M = { let x = 1; foo } in 1", Type(25, "(")),
  ("module M = { foo } in 1", Type(13, "f(")),
  ("module M = { type T = Int } in 1", Type(25, " if")),
  ("type T = Int in 1", Type(12, " if")),
];

/* A key typed into symbols, or into a number, cuts all that touches it as typed
   from the left: `++` `>` `>`, and `12a` `.` `5`. */
let edits_into_a_run = [
  ("a+>>b", Type(2, "+")),
  ("a +>> b", Type(3, "+")),
  ("12.5", Type(2, "a")),
  ("1 + 12.5", Type(6, "a")),
  /* Around a part of the run, both parts begin anew. */
  ("a>=<b", Wrap(2, 5, "(")),
  ("a>=<b", Wrap(0, 2, "(")),
  ("a1.2", Wrap(1, 4, "(")),
  /* Also over the hole that a symbol has after it. */
  ("(x &, y)", Type(4, "&")),
  /* `1.ules.1.2` is one token, a number that is not finished; what is left of
     it is three. */
  ("modules.1.2", Type(3, ".1.2 .")),
  ("1.b.2", Cut(0, 2)),
  ("1.b.2", Wrap(2, 5, "(")),
  ("1.let.2", Cut(0, 2)),
  /* Nor is `.2` a token. */
  ("let x = 1.2 in x", Key(8, Right)),
  ("let x = 1.2 in x", Over(Typed, 8, 9, "3")),
];

let edits = [
  ("f(1)b", Cut(1, 4)),
  ("f(1)b", Over(Typed, 1, 4, "o")),
  ("let a in a)", Type(4, "(")),
  ("if a else b)", Type(3, "(")),
  ("fun f :  -> 3", Over(Pasted, 8, 8, "Int -> Int")),
  ("fun f : Int > Int -> 3", Type(12, "-")),
  ("f()", Over(Typed, 2, 3, "1)")),
  ("letzz", Over(Typed, 3, 5, " x = 1 in x")),
  ("if_ a then b else c", Over(Typed, 2, 3, " ")),
  ("letzz = 1 in 2", Wrap(3, 5, "(")),
  ("()", Cut(1, 2)),
  ("[]", Cut(1, 2)),
  ("{}", Cut(1, 2)),
  ("letx", Cut(3, 4)),
  /* A delimiter displaced by reassociation, and one left beyond the
     caret, its parent or a label. */
  ("fun x : Int -> a) -> x", Type(4, "(")),
  ("(e.a let x = 3)", Cut(5, 10)),
  ("(r.a(x) let (y) = 3)", Cut(6, 14)),
  ("case (x) let (y) = 1 end", Cut(7, 15)),
  ("case let x = 1 | 2 => 3 end", Cut(5, 10)),
  /* A label that is a keyword on the way, typed before its `=`. */
  ("(= 1)", Type(1, "letter")),
  ("f(= 1)", Type(2, "types")),
  ("(b = 1, = 2)", Type(8, "modules")),
  ("let A(= x) = 1 in x", Type(6, "letter")),
  ("type t = (= Int) in 1", Type(10, "theorems")),
  /* A label's `=` goes or comes, and nothing else is there to remold. */
  ("(a =", Key(4, Left)),
  ("(a = 1)", Key(4, Left)),
  ("(a = 1)", Cut(3, 5)),
  ("(1, `a-b` = 1)", Key(11, Left)),
  ("(a + b = 1)", Cut(2, 5)),
  ("(e.a = 1)", Key(3, Left)),
  ("(e.b + a)", Cut(3, 6)),
  ("(a = 1)", Wrap(1, 2, "(")),
  ("1 : (a = Int)", Wrap(5, 6, "{")),
  ("(a = 1)", Folded(1, 2, Key_beside(Right, Left))),
  /* 2888/F29: what follows a wrapped selection. */
  ("1 + - 2", Wrap(2, 3, "(")),
  ("1 + (2)", Wrap(2, 3, "(")),
  ("1 : A + B", Wrap(0, 3, "(")),
  ("let x f(1)", Wrap(0, 5, "(")),
  /* 2888/F30: a form without its middle, but with its end. */
  ("let x in y end", Type(0, "test ")),
  /* 2888/F31: its sort changes, and so does its child's. */
  ("let x : Int in y end", Type(0, "of_alfa_exp ")),
  /* 2888/F32: a token of no sort. */
  ("1 : rec t -> t", Type(4, "^w^ ")),
  /* Part of a token, and of a form, found by the random check. */
  ("1a", Wrap(1, 2, "(")),
  ("{let x  1; 1}", Wrap(11, 12, "(")),
  /* A hole is no space of the text in quotes. */
  ("1 a", Over(Typed, 0, 3, "\"")),
  /* 2888/F46: what is left of a word is a delimiter. */
  ("let x = 1 inx", Wrap(12, 13, "(")),
  ("test 1 endx", Wrap(10, 11, "(")),
  ("if 1 then 2 elsex", Wrap(16, 17, "(")),
  ("if 1 thenx else 2", Wrap(9, 10, "(")),
  ("let x =y in 1", Wrap(7, 8, "(")),
  ("let x =(y : Int) in 1", Wrap(7, 16, "{")),
  /* What is pasted replaces what is selected, also a bracket or a quote. */
  ("f(1, 2)", Over(Pasted, 2, 6, "\"a b\"")),
  ("[a, 1", Over(Pasted, 4, 5, "\"a b\"")),
  /* A part of a word, with a bracket after it. */
  ("{module M = {module M }}", Over(Pasted, 3, 20, "{let x = 1")),
  /* 2888/F49: nothing is pasted. */
  ("1 : Int + 2", Over(Pasted, 2, 3, "")),
  ("let x = 1 - 2 in x", Over(Pasted, 6, 7, "")),
  ("1 + x", Over(Pasted, 4, 5, "")),
  /* 2888/F50: a projector's code is given back by a Backspace after it. */
  ("1 == 2", Folded(0, 1, Key_beside(Right, Left))),
  ("1== 2", Folded(0, 1, Key_beside(Right, Left))),
  /* 2888/F51: a suggestion is read where it stands. */
  ("(1)", Suggested(2, "x")),
  ("case a | 1 => 2  end", Suggested(16, "| 3 => 4")),
  /* 2888/F52: the word that is left is a delimiter. */
  ("if 1 thenx else 2", Cut(9, 10)),
  ("if 1 thenx else 2", Key(10, Left)),
  ("if 1 thenx else 2", Key(9, Right)),
  ("hint a testx 1 end", Cut(11, 12)),
  /* 2888/F53: a copied piece. */
  ("(a = 1); let x  1 in x", Copied(3, 4, 15)),
];

/* What is projected is an operand, so what follows an `x : Int` is no type's
   while that is projected (2888/F48). */
let projected =
  Alcotest.test_case(
    "projected, and not any more",
    `Quick,
    () => {
      let fold = Action.Project(SetIndicated(Specific(Fold)));
      let sound = (name, z) => {
        let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
        Alcotest.(check(EditingPrelude.segment))(
          name,
          Segment.remold_deep(seg, Exp),
          seg,
        );
      };
      let text = "1 : Int -> Bool";
      let before = enter(Typed, Zipper.init(), text);
      let z =
        before |> move_to(0) |> select_until(0, 7) |> perform(_, fold);
      sound("projected", z);
      let has_projector =
        List.exists(
          ~f=
            fun
            | Piece.Projector(_) => true
            | Tile(_)
            | Grout(_)
            | Secondary(_) => false,
        );
      Alcotest.(check(bool))(
        "there is a projector",
        true,
        has_projector(Zipper.unselect_and_zip(z)),
      );
      let z =
        z
        |> perform(_, Select(Resize(Local(Left, ByToken))))
        |> perform(_, Project(RemoveIndicated));
      sound("not projected", z);
      Alcotest.(check(string))(
        "the text",
        text,
        print(Zipper.unselect_and_zip(z)),
      );
    },
  );

/* 2888/F31: the `rec` is no derivation's any more, and its child neither. */
let keyword_deleted =
  Alcotest.test_case(
    "a derivation's keyword deleted",
    `Quick,
    () => {
      let keyword = "of_alfa_typ ";
      let rest = "rec t -> a + 1 end";
      let z =
        enter(Typed, Zipper.init(), keyword ++ rest)
        |> move_to(String.length(keyword));
      let z =
        List.fold(String.to_list(keyword), ~init=z, ~f=(z, _) =>
          perform(z, Destruct(Local(Left, ByChar)))
        );
      let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      Alcotest.(check(string))("text", rest, print(seg));
      Alcotest.(check(EditingPrelude.segment))(
        "molds",
        Segment.remold_deep(seg, Exp),
        seg,
      );
    },
  );

/* 2888/F27: a type's run in a derivation ends where the type outside does. */
let subtracts_in_a_derivation = text =>
  Alcotest.test_case(
    text,
    `Quick,
    () => {
      let rec sorts = (seg: Segment.t): list(Sort.t) =>
        List.concat_map(seg, ~f=(p: Piece.t) =>
          switch (p) {
          | Tile(t) =>
            (Poly.equal(Tile.label(t), ["-"]) ? [t.sort] : [])
            @ List.concat_map(t.children, ~f=sorts)
          | Grout(_)
          | Secondary(_)
          | Projector(_) => []
          }
        );
      Alcotest.(check(bool))(
        "the `-` is an expression's",
        true,
        Poly.equal(sorts(read_whole(text)), [Sort.Drv(Exp)]),
      );
      Alcotest.(check(int))(
        "no holes",
        0,
        List.length(Segment.holes(read_whole(text))),
      );
    },
  );

/* 2888/F28: a space that a hole stands in for is given back when the hole is
   filled or not needed any more, whatever was deleted elsewhere, and goes with
   the hole when that is deleted. */
let owed_spaces = {
  let owed = z =>
    List.sum(
      (module Int),
      Segment.holes(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      ~f=g =>
      g.spaces
    );
  let split = () =>
    enter(Typed, Zipper.init(), "ab") |> move_to(1) |> enter(Typed, _, " ");
  let text = z => print(Zipper.unselect_and_zip(~erase_buffer=true, z));
  [
    Alcotest.test_case(
      "given back after a deletion elsewhere",
      `Quick,
      () => {
        let z = split() |> move_to(3) |> enter(Typed, _, "c");
        let z = perform(z, Destruct(Local(Left, ByChar)));
        Alcotest.(check(int))("owed", 1, owed(z));
        Alcotest.(check(string))(
          "filled",
          "a +b",
          text(z |> move_to(2) |> enter(Typed, _, "+")),
        );
      },
    ),
    /* 2888/F38 */
    Alcotest.test_case(
      "stays where it stood",
      `Quick,
      () => {
        let typed_left = (text', s) =>
          enter(Typed, Zipper.init(), text')
          |> move_to(1)
          |> enter(Typed, _, " ")
          |> move_to(1)
          |> enter(Typed, _, s)
          |> text;
        Alcotest.(check(string))("words", "a+ b", typed_left("ab", "+"));
        Alcotest.(check(string))("symbols", "+1 +", typed_left("++", "1"));
      },
    ),
    /* 2888/F44 */
    Alcotest.test_case(
      "kept when a completion is accepted",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "if ++")
          |> move_to(4)
          |> enter(Typed, _, " ")
          |> move_to(6)
          |> perform(_, ApplyCompletion(Next));
        Alcotest.(check(int))("owed", 1, owed(z));
        Alcotest.(check(string))(
          "filled",
          "if +1 +  then ",
          text(z |> move_to(4) |> enter(Typed, _, "1")),
        );
      },
    ),
    Alcotest.test_case(
      "copied, all of them",
      `Quick,
      () => {
        let hole: Piece.t = Grout(Grout.mk(~spaces=2, Concave));
        let z = Zipper.unzip([hole, ...read_whole("b")]);
        Alcotest.(check(string))(
          "copied",
          "  b",
          Printer.copied(~shown=true, perform(z, Select(All))).text,
        );
      },
    ),
    Alcotest.test_case(
      "gone with the hole",
      `Quick,
      () => {
        let z = perform(split(), Select(All)) |> enter(Typed, _, "x");
        Alcotest.(check(string))("text", "x", text(z));
        Alcotest.(check(int))("owed", 0, owed(z));
      },
    ),
    Alcotest.test_case(
      "two holes that become one, or none",
      `Quick,
      () => {
        let hole = (): Piece.t => Grout(Grout.mk(~spaces=1, Concave));
        let concave = Nib.Shape.concave();
        let regrouted = shapes =>
          print(Segment.regrout(shapes, [hole(), hole()]));
        Alcotest.(check(string))("one", "  ", regrouted((Convex, Convex)));
        Alcotest.(check(string))(
          "none",
          "  ",
          regrouted((Convex, concave)),
        );
      },
    ),
  ];
};

/* A piece typed last, in the middle. */
let entered_case = (~speed=`Slow, ~entry=Typed, ~retyped=0, pieces, ranks) => {
  let case =
    example(
      ~entry,
      ~retyped,
      leaf(E, String.concat(pieces)),
      pieces,
      ranks,
    );
  Alcotest.test_case(show_case(case), speed, () =>
    Alcotest.(check(bool))(
      "reads as the text read whole",
      true,
      Option.is_none(first_disagreement(case)),
    )
  );
};

/* Once exceptions (2888/F35). */
let in_any_order = [
  entered_case(~speed=`Quick, ["let x = 1", ".2 in x"], [2, 1]),
  entered_case(~entry=Pasted, ["let x = 1", ".2 in x"], [2, 1]),
  entered_case(~speed=`Quick, ["f(g", "(", ") + h)"], [1, 3, 2]),
  entered_case(~speed=`Quick, ["_a", "."], [2, 1]),
  entered_case(
    ~entry=Pasted,
    ["of", "_alfa_pat x end ... 1.2 **", ". _"],
    [3, 2, 1],
  ),
  entered_case(["test test", " a end", " end"], [1, 3, 2]),
  entered_case(["(let ", "x = 1 in 1", ", b = 2)"], [1, 3, 2]),
  entered_case(["((fix (x", ")", " -> a))"], [1, 3, 2]),
  entered_case(~retyped=9, ["", "f @< Int > > a"], [1, 2]),
  entered_case(["f @< a -", "> a >"], [2, 1]),
  entered_case(~speed=`Quick, ~retyped=2, ["(())"], [1]),
  entered_case(~speed=`Quick, ["((", ")", ")"], [1, 3, 2]),
  entered_case(~speed=`Quick, [">= ", "="], [2, 1]),
  entered_case(~speed=`Quick, [">. ", "."], [2, 1]),
  entered_case(~speed=`Quick, ["(", "()", ")"], [3, 2, 1]),
  entered_case(~speed=`Quick, ~entry=Pasted, ["[", "[]", "]"], [3, 2, 1]),
  entered_case(["a >= 1 ", "+ 1"], [2, 1]),
  /* A space typed between two symbols, where a hole stands in for it. */
  entered_case(["a : ", "+ A(a) + B"], [2, 1]),
  /* A symbol that another joins for a while. */
  entered_case(["let (x, x) ", "= a in a"], [2, 1]),
  /* A keyword typed right before its own delimiter, with a label's `=` later. */
  entered_case(["(a ", "= let x = a ", "in a, b = a)"], [1, 3, 2]),
  entered_case(["(a ", "= type t = a ", "in a, types = a)"], [1, 3, 2]),
  entered_case(["(let ", "x = a ", "in a, b = a)"], [3, 1, 2]),
  entered_case(["if 1 ", "then a else 1"], [2, 1]),
  entered_case(~speed=`Quick, ["1", ".2"], [2, 1]),
  entered_case(~speed=`Quick, ["(f(", "))"], [2, 1]),
  entered_case(["hint a test a ", "end"], [2, 1]),
  entered_case(["hint a hint ", "test"], [2, 1]),
  /* Two symbols that make one, with a hole between them. */
  entered_case(["fix _ ", "-", "> 1"], [3, 2, 1]),
  entered_case(["test 1::1 ", "end"], [2, 1]),
  entered_case(~entry=Pasted, ["1:", ":1"], [2, 1]),
  /* A bracket of a type, and an expression in one. */
  entered_case(["let x : [Int, a", "]", " = 1 in x"], [1, 3, 2]),
  entered_case(["a : (", "fun x -> 1", ")"], [1, 3, 2]),
  entered_case(~entry=Pasted, ["type t = {let", " x : Int} in a"], [2, 1]),
  /* A letter typed into `()`, with another `)` after it. */
  entered_case(["(i", "n (x", ") a)"], [3, 2, 1]),
  /* What the fast parser reads otherwise. */
  entered_case(~entry=Pasted, ["of_alfa_exp ", "a end"], [2, 1]),
  /* And a word that is a derivation's keyword. */
  entered_case(~entry=Pasted, ["of_prop ", "a end"], [2, 1]),
  entered_case(~entry=Pasted, ["of_ctx ", "a end"], [2, 1]),
  entered_case(~entry=Pasted, ["of_jdmt ", "a end"], [2, 1]),
  /* 2888/F42: and one that is a type's. */
  entered_case(~entry=Pasted, ["", "1 : proof_of"], [1, 2]),
  entered_case(~entry=Pasted, ["", "type t = proof_of in 1"], [1, 2]),
  /* A sort that the fast parser gives an operator, and typing does not. */
  entered_case(~entry=Pasted, ["", "(1 : A + B)"], [1, 2]),
  /* 2888/F43 */
  entered_case(~entry=Pasted, ["", "1 : { let x : Int; type t }"], [1, 2]),
  /* A pair with nothing in it, before a closing bracket or an operator. */
  entered_case(~speed=`Quick, ["[()", "]"], [2, 1]),
  entered_case(~speed=`Quick, ["f([]", ")"], [2, 1]),
  entered_case(["{()", "}"], [2, 1]),
  entered_case(["!()", "*"], [2, 1]),
  entered_case(["f({}", ") != ", "! A"], [2, 3, 1]),
  entered_case(["f(g", "(", ")", ")"], [1, 3, 2, 4]),
  entered_case(["let x = 1 in ", "1.2"], [2, 1]),
  entered_case(["l", "et x = 1 in ", "1.2"], [1, 3, 2]),
  entered_case(["the", "orem () = a in ", "1.2"], [1, 3, 2]),
  entered_case(
    ~entry=Pasted,
    ["t", "heorem 1.2 = ", "1.2 in 1.2"],
    [1, 3, 2],
  ),
  /* 2888/F18: a word that gets its form from what is typed around it later. */
  entered_case(["of_jdmt ", "consistent a ~ a end"], [2, 1]),
  entered_case(["case ", "a | b => c end"], [2, 1]),
  entered_case(["case a | ", "(b | c)", " => d end"], [1, 3, 2]),
  entered_case(["of_alfa_typ ", "rec a -> a + 1 end"], [2, 1]),
  entered_case(["1 : ", "{ let x : Int; type T = Int -> Int }"], [2, 1]),
];

/* As it can come from a file. Enter in a string makes a text box instead. */
let string_over_lines = "\"b\n  c\"";

/* Code without spaces, where a symbol often stands before the sign that
   begins an operand: a negative number, a negation or a sum type. */
let compact_source = {
  open QCheck.Gen;
  let* sum = int_bound(3) >|= Int.equal(0);
  let* tree =
    int_bound(4)
    >>= (
      size =>
        sum
          ? pure(leaf(T, "A+B"))
          : oneof_weighted([
              (4, gen_tree(E, size)),
              (1, pure(leaf(E, string_over_lines))),
            ])
    );
  let* op = sum ? pure("+") : oneof_list(["-", "!"]);
  let* (around, tail) =
    sum
      ? oneof_list([
          ("type t=", " in 1"),
          ("let x:", "=? in x"),
          ("let x:Int->", "=? in x"),
          ("let x:(Int,", ")=? in x"),
          ("let x:[", "]=? in x"),
        ])
      : oneof_list([
          ("let x=", " in x"),
          /* The inner in belongs to an expression used as a module item. */
          ("let m={let x=", " in x}in m"),
          ("[1,", "]"),
          ("(1,", ")"),
          ("(fun x->", ")(2)"),
          ("case 1|x=>", " end"),
          ("1+", ""),
          ("", ""),
        ]);
  let text = text_of(tree);
  let rec compact = tokens =>
    switch (tokens) {
    | [] => ""
    | [a] => a
    | [a, b, ...rest] =>
      let space = is_word(a.[String.length(a) - 1]) && is_word(b.[0]);
      a ++ (space ? " " : "") ++ compact([b, ...rest]);
    };
  let item = Node(E, [Text("let x="), Sub(tree), Text(" in x")]);
  return((
    String.is_substring(around, ~substring="{")
      ? Node(M, [Sub(item)]) : tree,
    around
    ++ (String.is_empty(around) ? "" : op)
    ++ compact(tokens_in(read_whole(text)))
    ++ tail,
  ));
};
/* A child has the same pieces and term on load and paste as when typed,
   including the syntax inside a projector. */
let reads_as_typed = text => {
  let read = read_whole(text);
  let file =
    PersistentZipper.parse_text(~source="annotation", ~root=Exp, text)
    |> Option.value_exn;
  let plain = print(read);
  if (String.is_substring(plain, ~substring="^^")) {
    QCheck.Test.fail_reportf("unexpanded projector in %s", text);
  };
  let check = (via, z) =>
    switch (difference(plain, read, z)) {
    | None => true
    | Some(d) =>
      QCheck.Test.fail_reportf(
        "reads_as_typed: %s %s, %s. Typed %s, got %s",
        via,
        text,
        d,
        EditingPrelude.print_seg(read),
        EditingPrelude.print_seg(Zipper.zip(z)),
      )
    };
  check("loaded", file)
  && check("pasted", enter(Pasted, Zipper.init(), text));
};

/* Whether the decoration is on the number, beside it, or around the whole
   expression, it must not hide a token boundary from the file reader. */
let decorated_numbers = {
  open QCheck.Gen;
  let* number = oneof_list(["1.2.3", "1..2", "1.2.a", "_.1", "1.2"]);
  let* trigger = oneof_list(["^^probe", "^^statics", "^^fold"]);
  let* n = int_range(2, 5);
  let* at = int_bound(n - 1);
  let* decorated = int_bound(n);
  let+ (l, r) = oneof_list([("(", ")"), ("[", "]")]);
  let wrap = (i, text) =>
    i == decorated ? trigger ++ "(" ++ text ++ ")" : text;
  let entries =
    List.init(n, ~f=i => wrap(i, i == at ? number : Int.to_string(i)));
  wrap(n, l ++ String.concat(~sep=", ", entries) ++ r);
};

let annotated_child = {
  open QCheck.Gen;
  let* term = oneof_list(["1", "a", "f()", "^^slider(2)", string_over_lines]);
  let* annotation = oneof_list(["A + B", "A ... b", "+ A", "Int", "(A + B)"]);
  let child = term ++ " : " ++ annotation;
  let* child =
    oneof_list([
      child,
      "(" ++ child ++ ")",
      "^^fold(" ++ child ++ ")",
      "^^table([(x = " ++ child ++ ", y = 2)])",
    ]);
  let+ (l, r) =
    oneof_list([
      ("", ""),
      ("(", ")"),
      ("f(", ")"),
      ("let x = ", " in x"),
      ("^^fold(", ")"),
    ]);
  (term, l ++ child ++ r);
};

/* FastParse.weave names the operators that Menhir gives to the type where typing
   ends it, so each of the grammar is tried. */
let every_operator_after_a_type =
  Alcotest.test_case(
    "every operator after a type in brackets",
    `Quick,
    () => {
      let operators =
        List.filter_map(Form.forms, ~f=((_, { label, mold, _ }: Form.def)) =>
          switch (label) {
          | [token] => Mold.is_infix_op(mold) ? Some(token) : None
          | []
          | [_, _, ..._] => None
          }
        )
        |> List.dedup_and_sort(~compare=String.compare);
      List.iter(operators, ~f=operator =>
        List.iter(
          ["(1 : A ", "[a : Int "],
          ~f=start => {
            let closing = String.is_prefix(start, ~prefix="(") ? ")" : "]";
            let text = start ++ operator ++ " b" ++ closing;
            Alcotest.(check(bool))(text, true, reads_as_typed(text));
          },
        )
      );
    },
  );

/* The fast reader must handle annotated atoms even inside a projector. */
let fast_reader_accepts = text =>
  Result.is_ok(
    FastParse.parsed_of_text(
      ~loading=true,
      ~materialize=Triggers.invoked_projector,
      ~root=Exp,
      text,
    ),
  );

let annotated_child_reads_as_typed = ((term, text)) => {
  /* A call to f with no arguments in a fold can require the fallback. */
  let atom = !String.equal(term, "f()");
  reads_as_typed(text)
  && (
    !atom
    || fast_reader_accepts(text)
    || QCheck.Test.fail_reportf("fast_reader_accepts: %s", text)
  );
};

/* What is loaded, pasted or read is what was in the text. */
let keeps_text = (text, z) =>
  String.equal(print(Zipper.zip(z)), text)
  || QCheck.Test.fail_reportf(
       "keeps_text: %S became %S",
       text,
       print(Zipper.zip(z)),
     );

/* Entered so, complete compact code is the program that it is in a file. */
let reads_as_in_a_file = (enter, text) => {
  let term = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let file =
    PersistentZipper.parse_text(~source="compact", ~root=Exp, text)
    |> Option.value_exn;
  let entered = enter(text);
  keeps_text(text, file)
  && keeps_text(text, entered)
  && Test_MenhirFuzz.equal_terms(term(file), term(entered))
  || QCheck.Test.fail_reportf(
       "reads_as_in_a_file: file %s, entered as %s; terms %s / %s",
       Test_Editing.printer(file),
       Test_Editing.printer(entered),
       Test_MenhirFuzz.print_core(term(file)),
       Test_MenhirFuzz.print_core(term(entered)),
     );
};

let compact_code = {
  let law = (name, enter) => {
    let skipped = QuickAndSlow.aim("incomplete or rejected by file parser");
    QuickAndSlow.law(
      ~quick=8,
      ~count=800,
      ~aims=[skipped],
      name,
      QCheck.make(~print=snd, compact_source),
      ((_, text)) =>
      switch (
        Test_MenhirFuzz.menhir_parse(text),
        FastParse.of_text(~root=Exp, text),
      ) {
      | (None, _)
      | (_, None) =>
        QuickAndSlow.reach(skipped);
        QCheck.assume(false);
        true;
      | (Some(_), Some(_)) => reads_as_in_a_file(enter, text)
      }
    );
  };
  law(
    "paste reads complete compact code as a file",
    enter(Pasted, Zipper.init()),
  )
  @ law("typing reads complete compact code as a file", text =>
      Zipper.unzip(read_whole(text))
    );
};

/* Programs whose symbols touch, and their values. */
let touching_symbols = [
  ("let x=-1 in x", "-1"),
  ("[1,-1]", "[1, -1]"),
  ("(1,-2)", "(1, -2)"),
  ("(a=-1)", "(a= -1)"),
  ("1+-1", "0"),
  ("1*-1", "-1"),
  ("4/-1", "-4"),
  ("1--5", "6"),
  ("1<-2", "false"),
  ("let x=1 in x>-1", "true"),
  ("let x=1 in x==-1", "false"),
  ("let x=1 in x!=-1", "true"),
  ("-1::[]", "[-1]"),
  ("true&&!false", "true"),
  ("let x=!true in x", "false"),
  ("!!!true", "false"),
  ("let f=fun x->-x in f(-1)", "1"),
  ("case 1|a=>-a end", "-1"),
  ("type T=+A+B in (A:T)", "A"),
  ("let x:+A+B=B in x", "B"),
  ("let f:Int->+A+B=fun x->A in f(-1)", "A"),
  ("let (x,y):(Int,+A)=(1,A) in x", "1"),
  /* No operator: one token, which is marked. */
  ("1===2", "1 === 2"),
];

/* Strings with a line break in them, and their values. */
let strings_over_lines = [
  ("\"a\nb\"", "\"a\nb\""),
  ("let x = \"a\nb\" in x", "\"a\nb\""),
  ("let x=\"a\n   b\"in\nx++\"c\"", "\"a\n   bc\""),
  ("let m = {let x = \"\n\"} in m.x", "\"\n\""),
  ("case \"a\nb\" | \"a\nb\" => 1 | _ => 2 end", "1"),
  /* A quote after a backslash ends the string, as everywhere. */
  ("\"a\\\"++\"\nb\"", "\"a\\\nb\""),
];

let value_of = z => {
  let (_, elaborated) =
    Statics.mk(
      settings,
      Builtins.ctx_init(Some(Int)),
      MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
    );
  Test_MenhirFuzz.print_core(Test_Evaluator_Prelude.evaluate(elaborated));
};

/* Pasted, loaded, and saved and loaded again, and `typed` too if it can be, the
   text stays as it is and has the value. */
let has_value = (~typed, (text, value)) =>
  Alcotest.test_case(
    String.escaped(text) ++ " is " ++ String.escaped(value),
    `Quick,
    () => {
      let check = (entry, z) => {
        Alcotest.(check(string))(
          entry ++ ", its text",
          text,
          print(Zipper.zip(z)),
        );
        Alcotest.(check(string))(entry, value, value_of(z));
      };
      let load = text =>
        PersistentZipper.parse_text(~source="test", ~root=Exp, text)
        |> Option.value_exn;
      if (typed) {
        check("typed", enter(Typed, Zipper.init(), text));
      };
      check("read by the typing parser", Zipper.unzip(read_whole(text)));
      check("pasted", enter(Pasted, Zipper.init(), text));
      let loaded = load(text);
      check("loaded", loaded);
      check("saved and loaded", load(PersistentZipper.to_string(loaded)));
    },
  );

/* A space makes a word a `case`, and the bars and arrows after it its rules
   (#1955). */
let space_after_case = {
  let text = "let xs = 1 in casexs | 1 => 2 | _ => 3 end";
  let edit = Type(18, " ");
  [
    edit_case(`Quick, (text, edit)),
    Alcotest.test_case(show_edit((text, edit)) ++ " is 2", `Quick, () =>
      Alcotest.(check(string))(
        "value",
        "2",
        value_of(snd(List.last_exn(steps(text, edit)))),
      )
    ),
  ];
};

/* What is cut from between the two, and pasted back, reads whole. The `)` that
   it leaves closes the bracket of the type while it is pasted (#2308). */
let cut_and_pasted_back = ((left, cut, right)) =>
  Alcotest.test_case(
    left ++ "[" ++ cut ++ "]" ++ right,
    `Quick,
    () => {
      let text = left ++ cut ++ right;
      let from = String.length(left);
      let until = from + String.length(cut);
      let selected =
        Zipper.unzip(read_whole(text))
        |> move_to(from)
        |> select_until(from, until);
      let copied =
        Printer.copied(~shown=false, ~holes="", ~concave_holes="", selected).
          text;
      Alcotest.(check(string))("copied", cut, copied);
      let rest = perform(selected, Cut);
      Alcotest.(check(string))(
        "left by the cut",
        left ++ right,
        print(Zipper.zip(rest)),
      );
      Alcotest.(check(option(string)))(
        "pasted back",
        None,
        difference(text, read_whole(text), perform(rest, Paste(copied))),
      );
    },
  );

let cut_across_a_type =
  List.map(
    ~f=cut_and_pasted_back,
    [
      ("", "let f: (Int) = g(x", ") in f"),
      ("", "let f: (Int) = fun x -> (x", ") in f"),
      ("", "let f: (Int) = if a then b else (c", ") in f"),
      ("", "let f: (Int) = case a | b => (c", ") end in f"),
      ("", "let f: (Int) = fix g -> (g", ") in f"),
      ("", "let f: (Int) = fun a -> if b then c else (d", ") in f"),
      ("", "let f: (Int) = if a then if b then c else d else (e", ") in f"),
      ("", "let f: (Int) = fun a -> fun b -> fun c -> (d", ") in f"),
      ("", "let f: (Int) = let b = f(a", ") in b in f"),
      ("", "let f: (Int) = let (x) = f(tl", ") in x in f"),
      (
        "",
        "let partition_at : ([Int], Int) -> ([Int], [Int]) = fun (xs, x) -> case xs | [] => ([], []) | hd::tl => let (s, b) = partition_at(tl",
        ", x) in (s, b) end in partition_at",
      ),
    ],
  );

/* The parser of finished programs refuses these. */
let strings_over_lines_in_unfinished_code =
  List.map(
    [
      "let x = \"a\n  b\" in let y = ",
      "(1 + \"a\nb\"",
      "let x = `a\n  b` in let y = ",
    ],
    ~f=text =>
    Alcotest.test_case(String.escaped(text) ++ " stays", `Quick, () =>
      List.iter(
        [
          PersistentZipper.parse_text(~source="test", ~root=Exp, text)
          |> Option.value_exn,
          enter(Pasted, Zipper.init(), text),
        ],
        ~f=z =>
        Alcotest.(check(string))("text", text, print(Zipper.zip(z)))
      )
    )
  );

/* 2888/F47: strings that Menhir has and typing does not. */
let pasted_strings = {
  let pasted_case = (name, text, expected) =>
    Alcotest.test_case(
      name,
      `Quick,
      () => {
        let z = enter(Pasted, Zipper.init(), text);
        Alcotest.(check(EditingPrelude.segment))(
          expected,
          holes_first(read_whole(expected)),
          holes_first(Zipper.unselect_and_zip(~erase_buffer=true, z)),
        );
      },
    );
  [
    pasted_case("with an escaped quote: as typed", {|"a\"b"|}, {|"a\"b"|}),
    /* 2888/F55 */
    pasted_case(
      "over two lines, from Windows",
      "let s = \"a\r\nb\" in s",
      "let s = \"a\nb\" in s",
    ),
    pasted_case(
      "over two lines, from an old Mac",
      "let s = \"a\rb\" in s",
      "let s = \"a\nb\" in s",
    ),
    pasted_case(
      "with an escaped line break, as the editor writes it",
      {|let s = "a\nb" in s|},
      {|let s = "a\nb" in s|},
    ),
    Alcotest.test_case("read alike when loaded", `Quick, () =>
      List.iter(
        [
          "let s = \"a\nb\" in s",
          {|let s = "a\nb" in s|},
          "test true end; \"a; test false end\n\"; test true end",
          {|"a\"b"|},
          {|"a\"|},
        ],
        ~f=text => {
          let z =
            PersistentZipper.parse_text(~source="test", ~root=Exp, text)
            |> Option.value_exn;
          Alcotest.(check(EditingPrelude.segment))(
            text,
            holes_first(read_whole(text)),
            holes_first(Zipper.unselect_and_zip(z)),
          );
        },
      )
    ),
  ];
};

/* Read whole, the inside of a string, a comment or a quoted label is typed at
   once (Parser.next_keys); so also one never closed, with all that follows. */
let read_at_once = text =>
  Alcotest.test_case(
    "read at once, as key by key: " ++ String.escaped(text),
    `Quick,
    () => {
      let keys =
        Token.to_list(text) |> List.filter(~f=c => !String.equal(c, "\r"));
      let z =
        Settle.type_text(~auto_indent=false, keys, Zipper.init(), ~root=Exp);
      Alcotest.(check(EditingPrelude.segment))(
        text,
        holes_first(
          Zipper.unselect_and_zip(~erase_buffer=true, Option.value_exn(z)),
        ),
        holes_first(read_whole(text)),
      );
    },
  );

/* Inserting a combining mark inside a string, comment or quoted label merges
   it into the preceding grapheme cluster, so the inner caret must stay before
   the closing delimiter. */
let combining_in_text =
  Alcotest.test_case("combining mark pasted inside text token", `Quick, () =>
    List.iter(
      [
        ("\"e\"", "\"e\xcc\x81xy\"", "\"e\xcc\x81\""),
        ("#e#", "#e\xcc\x81xy#", "#e\xcc\x81#"),
        ("`e`", "`e\xcc\x81xy`", "`e\xcc\x81`"),
      ],
      ~f=((init_text, after_y, after_bs)) => {
        let z0 = enter(Typed, Zipper.init(), init_text) |> move_to(2);
        let zp = perform(z0, Paste("\xcc\x81x"));
        let z_kbk =
          Settle.type_text(
            ~auto_indent=false,
            Token.to_list("\xcc\x81x"),
            z0,
            ~root=Exp,
          )
          |> Option.value_exn;
        Alcotest.(check(EditingPrelude.segment))(
          init_text ++ " paste vs key by key",
          holes_first(Zipper.unselect_and_zip(~erase_buffer=true, z_kbk)),
          holes_first(Zipper.unselect_and_zip(~erase_buffer=true, zp)),
        );
        Alcotest.(check(string))(
          init_text ++ " insert after paste",
          after_y,
          perform(zp, Insert("y"))
          |> Zipper.unselect_and_zip(~erase_buffer=true)
          |> print,
        );
        Alcotest.(check(string))(
          init_text ++ " backspace after paste",
          after_bs,
          perform(zp, Destruct(Local(Left, ByChar)))
          |> Zipper.unselect_and_zip(~erase_buffer=true)
          |> print,
        );
      },
    )
  );

/* 2888/F56: what the agent writes is read as if typed. */
let agent_wrote = text =>
  Alcotest.test_case(
    "the agent: " ++ text,
    `Quick,
    () => {
      let z =
        CompositionGo.Local.PerformUtils.introduce(
          ~fast=true,
          Zipper.init(),
          text,
        )
        |> Result.ok
        |> Option.value_exn;
      let text = Util.StringUtil.unix_linebreaks(text);
      Alcotest.(check(EditingPrelude.segment))(
        text,
        holes_first(read_whole(text)),
        holes_first(Zipper.unselect_and_zip(~erase_buffer=true, z)),
      );
    },
  );

/* A binding can be inserted on either side of a member. Make its value
   longer than the recovery limit so a silent fallback cannot pass. */
let agent_members = {
  open QCheck.Gen;
  let cases = lists => {
    let gen = triple(oneof_list(["a", "b"]), bool, lists);
    QCheck.make(gen, ~print=QCheck.Print.(triple(string, bool, bool)));
  };
  QuickAndSlow.law(
    ~quick=3,
    ~count=12,
    ~slow_cases=cases(bool),
    "a large member goes on either side of another",
    cases(return(false)),
    ((target, before, list)) => {
      let size = CompositionGo.Local.PerformUtils.max_chunk_chars;
      let value =
        list
          ? "["
            ++ String.concat(
                 ~sep=",",
                 List.init(size / 5 + 1, ~f=i => Int.to_string((-100) - i)),
               )
            ++ "]"
          : "\"" ++ String.make(size, 'x') ++ "\"";
      let member = "let c = " ++ value;
      let code =
        Test_AgentTools.apply_and_render(
          "let M = { let a = 1; let b = 2 } in M.a",
          Insert(before ? Before : After, "M/" ++ target, member),
        );
      let compact = String.filter(~f=c => !Char.is_whitespace(c));
      let at = part =>
        String.substr_index_exn(compact(code), ~pattern=compact(part));
      let c = at(member);
      let a = at("let a");
      let b = at("let b");
      a < b
      && (
        String.equal(target, "a")
          ? before ? c < a : a < c && c < b : before ? a < c && c < b : b < c
      );
    },
  );
};

/* Form an expression with a junction between two operators. Menhir reads
   each operator on its own even with no space there. */
let agent_expression = {
  open QCheck.Gen;
  let* i = int_bound(99);
  let* j = int_bound(99);
  let* op = oneof_list(["+", "-", "==", "*", ",", "!"]);
  let+ flag = bool;
  let left = Int.to_string(i);
  let right = "-" ++ Int.to_string(j);
  switch (op) {
  | "," => "[" ++ left ++ "," ++ right ++ "]"
  | "!" => "!!" ++ Bool.to_string(flag)
  | _ => left ++ op ++ right
  };
};

let agent_expressions =
  QuickAndSlow.law(
    ~quick=5,
    ~count=100,
    "the agent's tokens survive typing the edited program",
    QCheck.make(agent_expression, ~print=Fn.id),
    text => {
      let z =
        switch (
          Test_AgentTools.run_agent_action(
            "let a = 1 in a",
            Update(Definition, "a", text),
          )
        ) {
        | Error(err) =>
          QCheck.Test.fail_reportf("%s", Action.Failure.show(err))
        | Ok(z) => z
        };
      let written = Test_AgentTools.render_zipper(z);
      let expected =
        Test_MenhirFuzz.menhir_parse("let a = " ++ text ++ " in a")
        |> Option.value_exn;
      let typed = read_whole(written);
      Option.is_none(difference(written, typed, z))
      && Test_MenhirFuzz.equal_terms(
           expected,
           MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
         )
      || QCheck.Test.fail_reportf("written as %s", written);
    },
  );

let agent_previews = {
  open QCheck.Gen;
  let gen = {
    let* text = agent_expression;
    oneof_list([
      (Sort.Mod, "let x = " ++ text),
      (Exp, "let x = " ++ text ++ " in"),
      (Exp, "type T = Int in let a = (1 : T + ?) in a"),
    ]);
  };
  QuickAndSlow.law(
    ~quick=8,
    ~count=100,
    "the preview shows exactly the submitted fragment",
    QCheck.make(gen, ~print=snd),
    ((root, text)) => {
      let preview = AgentToolResult.segment_of_diff_text(text);
      let shown =
        preview
        |> Indentation.shallow_complete_segment
        |> CompositionView.Public.print_segment;
      String.equal(text, shown)
      && Poly.equal(
           Reading.reads_alike(
             reading(Segment.remold_deep(preview, root)),
             reading(preview),
           ),
           Reading.Alike,
         )
      || QCheck.Test.fail_reportf(
           "shown as %s with different text or sorts",
           shown,
         );
    },
  );
};

/* A closing quote supplied by the editor is still to the right of the
   caret. Continue typing to distinguish that from a closed token. */
let open_quotes = {
  open QCheck.Gen;
  let gen = {
    let* quote = oneof_list(["\"", "`", "#"]);
    let* bracket = oneof_list(["", "(", "[", "{", ")", "]", "}"]);
    let* word = oneof_list(leaves(DE));
    let* reopen = bool;
    let+ newline = bool;
    let start =
      newline && !Token.is_comment_delim(quote)
        ? quote ++ "a\n" ++ (reopen ? bracket ++ quote : "1")
        : quote ++ bracket;
    (start, word ++ quote);
  };
  QuickAndSlow.law(
    ~quick=6,
    ~count=100,
    "typing continues inside a pasted open quote",
    QCheck.make(gen, ~print=QCheck.Print.(pair(string, string))),
    ((start, rest)) => {
      let z = enter(Typed, Zipper.init(), "1 + ");
      let pasted = enter(Pasted, z, start) |> enter(Typed, _, rest);
      let read = read_whole("1 + " ++ start ++ rest);
      Option.is_none(difference(print(read), read, pasted))
      || QCheck.Test.fail_reportf("got %s", Test_Editing.printer(pasted));
    },
  );
};

/* A probe's closing bracket goes away. Its argument still ends there. */
let before_token = (name, prefix) => {
  open QCheck.Gen;
  let atom = oneof_list(List.filter(leaves(E), ~f=Token.is_wordish));
  let gen = {
    let* trigger = oneof_list(probe_triggers);
    let* argument = atom;
    let+ neighbor = atom;
    (prefix ++ trigger ++ "(" ++ argument ++ ")", neighbor);
  };
  QuickAndSlow.law(
    ~quick=4,
    ~count=60,
    "the probe stays on its own argument in a pasted " ++ name,
    QCheck.make(gen, ~print=QCheck.Print.(pair(string, string))),
    ((clipboard, neighbor)) => {
      let z = enter(Typed, Zipper.init(), "1 + " ++ neighbor) |> move_to(4);
      let pasted = enter(Pasted, z, clipboard);
      let shown = Printer.of_zipper(~holes="?", ~concave_holes="~", pasted);
      String.equal(shown, "1 + " ++ clipboard ++ "~" ++ neighbor)
      || QCheck.Test.fail_reportf("got %s", shown);
    },
  );
};

/* Paste a signature item, two types or a test, then type the rest.
   Both paste paths must agree with typing the fragment at its destination. */
let cached_copy = {
  open QCheck.Gen;
  let typ = oneof_list(Token.base_typs);
  let gen = {
    let* t = typ;
    let* u = typ;
    oneof_list([
      (Sort.Sig, "let x : " ++ t, "", 0, " = 1 in x"),
      (Sort.Typ, t ++ " -> " ++ u, "fun  -> 1", 4, ""),
      (Sort.Typ, "(rec t -> " ++ t ++ ")", "(a = 1)", 2, ""),
      (Sort.Exp, "test b end", "hint a ", 7, ""),
    ]);
  };
  QuickAndSlow.law(
    ~quick=5,
    ~count=100,
    "four copied fragments paste as typed with and without the cache",
    QCheck.make(gen, ~print=((_, text, _, _, _)) => text),
    ((root, text, target, at, rest)) => {
      let z = enter(Typed, Zipper.init(), target) |> move_to(at);
      let finish = entry => enter(entry, z, text) |> enter(Typed, _, rest);
      let typed = Zipper.unselect_and_zip(finish(Typed));
      Parser.segment_cache := None;
      let cold = finish(Pasted);
      Parser.set_segment_cache(Parser.to_segment(~root, text), text);
      let warm =
        Exn.protect(
          ~finally=() => Parser.segment_cache := None,
          ~f=
            () => {
              ignore(Option.value_exn(Parser.segment_cache^));
              finish(Pasted);
            },
        );
      let result =
        String.prefix(target, at)
        ++ text
        ++ rest
        ++ String.drop_prefix(target, at);
      Option.is_none(difference(result, typed, cold))
      && Option.is_none(difference(result, typed, warm))
      || QCheck.Test.fail_reportf(
           "cold %s, warm %s",
           Test_Editing.printer(cold),
           Test_Editing.printer(warm),
         );
    },
  );
};

let retyped = [
  "let m = {let a = 1; case a | b => c end; let d = 2} in m",
  "let m = {let f = if a then b else c; type t = Int} in m",
  "let m = {let f = fun x -> x; test f end; let d = 2} in m",
  "let m = {let u = typfun t -> fix f -> a; type u = Int} in m",
  "let m = {module M = {let x = 1}; let f = (a; let x = 1 in x)} in m",
  "let m : {let (a, c) : t; type t = Int -> t} = c in m",
  "case x | (a, b) => {let y = a; b} | c => d end",
  "type t = + A(Int) + B in let (a, b) : (t, t) = c in [a, b]",
  "of_alfa_exp let x = 1 in x end",
  "of_alfa_exp if a then b else c end",
  "let f = fun x -> case x | (a, b) => {let y = a; b} | c => d end in f",
];

let typed_last = [
  ["1 : [a", " > b", "]"],
  ["1 : (a", " : b", ")"],
  ["fun (a", " + b", ")"],
  ["", "typfun (a > b) ", "-> 1"],
  /* Only modules have these two sorts: a binder and a signature. */
  ["", "module M > ", "N = 1 in 2"],
  ["", "1 : { x >", " y }"],
  ["{ ", "let ", "x = 1; x }"],
  ["1 : { ", "type ", "T = Int; type U = Int }"],
  ["case 1 ", "| ", "x => f(x) end"],
  ["", "let ", "x = f(1) in x"],
  ["(1 : a", ")", " -> (b)"],
  ["case (1 : a", ")", " -> (b) end"],
  /* The run of a derivation's type goes on past an unknown token. */
  ["", "of_alfa_exp", " x : ^w^ -> b end"],
  /* A form typed where another's delimiter is still missing. */
  ["fun x ", "-> ", "if x > 1 then x - 1 else 2"],
  ["typfun a ", "-> ", "fun x : a -> x"],
  ["let x ", "= 5 in ", "let y = - 2 in y"],
  ["type T ", "= Int in ", "let y : T = 2 in y"],
  /* The insertion itself completes the tile around the caret. */
  ["let x : ", "[", "Int, a] = 1 in x"],
  ["case 1 | x => ", "f(", "x) end"],
  ["f @< Int >", " (", "1)"],
  ["of_alfa_typ ", "rec ", "a -> a + 1 end"],
  /* A form typed where a derivation's `end` is still missing. */
  ["of_alfa_typ a ", "end ", "; let y = - 2 in y"],
  ["of_alfa_exp a ", "end ", "; type t = Int in 1"],
  /* The insertion completes a form beside the caret, and what is inside it
     now was read for the place it had before. */
  ["1 + ", "l", "et x = f(1) in x"],
  ["1 + ", "l", "et x = (1, 2) in x"],
  ["1 + ", "l", "et x = 1 : Int - 2 in x"],
  ["1 + ", "t", "ype T = [Int] in 1"],
  ["fun (", "a)", "x -> 1"],
  ["1 : [", "Int]", "x"],
  ["fun (a, ", "b)", "x -> a"],
  /* An operator with no form in a derivation's brackets. */
  ["of_alfa_typ (a", " > b", ") end"],
  ["of_alfa_exp (a", " != b", ") end"],
  ["of_alfa_pat (a", " > b", ") end"],
  ["of_alfa_typ (1", " - 2", ") end"],
  /* An expression between a signature's braces. */
  ["1 : { ", "(9; 8)", " }"],
  ["1 : { ", "if a then b else c", " }"],
  /* A bracket's last half does not hide the form around it. */
  ["", "test f(", "1) end"],
  ["", "if a ", "then a else 1"],
  /* Typed into a delimiter, whose form gets a later one instead. */
  ["let x = 1 i", "(", "n )= 1 in 2"],
  ["let x=1 i", "(", "n )=1 in"],
  ["let x = 1 i", "[", "n ]= 1 in 2"],
  ["if a the", "(", "n ) then b else c"],
  /* A tuple's label is one by the `=` after it, or the dot before it. */
  ["(a ", "=", " 1)"],
  ["(1, `a-b` ", "=", " 1)"],
  ["(_ ", "=", " 1)"],
  ["(", "a", " = 1)"],
  ["(1, ", "`a-b`", " = 1)"],
  ["(b = 1, ", "a", " = 1)"],
  ["(1 ", "+", " a = 1)"],
  ["(a = 1", ", ", "b = 2)"],
  ["(a ", "=", "= 1)"],
  ["fun (a ", "=", " x) -> x"],
  ["let (", "a", " = x) = (a = 1) in x"],
  ["1 : (a ", "=", " Int)"],
  ["1 : (", "a", " = Int, b = Int)"],
  ["f(", "a", " = 1)"],
  ["{ (a ", "=", " 1); 2 }"],
  ["e", ".", "a"],
  ["e.", "a", " - 1"],
  ["(e.", "`a-b`", " = 1)"],
  ["1 : (e", ".", "a)"],
  ["case x | A =", ">", " 1 end"],
];

/* A prefix and suffix can be in place before the last part of an
   invocation. The trigger must be gone and its actual target still live. */
let gen_trigger = {
  open QCheck.Gen;
  let* name = oneof_list(["^^probe", "^^statics", "^^fold"]);
  let* arg = oneof_list(["x", "1", "1 + 2"]);
  let* tail = oneof_list(["b", "2", ""]);
  let* hole = bool;
  let arg = hole && !String.equal(name, "^^fold") ? "" : arg;
  let whole = name ++ "(" ++ arg ++ ")";
  let keys = Test_Editing.string_to_ltr_actions;
  let* missing = int_range(2, String.length(name) - 1);
  let prefix = String.prefix(name, missing);
  let suffix = String.drop_prefix(name, missing);
  let+ (left, right, actions) =
    oneof_list([
      ("", tail, keys(whole)),
      ("", "(" ++ arg ++ ")", keys(name)),
      (prefix, "(" ++ arg ++ ")", keys(suffix)),
      (
        prefix,
        String.drop_prefix(suffix, 1) ++ "(" ++ arg ++ ")",
        keys(String.prefix(suffix, 1)),
      ),
      (name ++ "q", "(" ++ arg ++ ")", [Destruct(Local(Left, ByChar))]),
      ("", arg ++ ")", keys(name ++ "(")),
      ("(", " + 3", keys(name ++ "(" ++ arg) @ [Put_down]),
      ("", "", keys(name ++ "(" ++ arg) @ [ApplyCompletion(All)]),
      ("", "", [Paste(whole)]),
      ("let a = ", "", keys(whole ++ " in a")),
      ("f(", "", keys(whole ++ ")")),
    ]);
  (left, right, actions, name, arg);
};

let finish_invocation = (left, right, actions) => {
  let z =
    enter(Typed, Zipper.init(), left ++ right)
    |> move_to(String.length(left));
  List.fold(
    actions,
    ~init=z,
    ~f=(z, a) => {
      let after = perform(z, a);
      let seg = Zipper.unselect_and_zip(after);
      check_ids(seg);
      ignore(MakeTerm.from_zip_for_sem(after, ~root=Exp));
      List.iter(after.refractors.manuals, ~f=((id, _)) =>
        if (!List.mem(Segment.ids(seg), id, ~equal=Id.equal)) {
          QCheck.Test.fail_reportf("lost target after %s", Action.show(a));
        }
      );
      after;
    },
  );
};

/* Expansion removes the invocation name from the program's tokens. */
let name_is_gone = (name, z) =>
  !
    List.mem(
      tokens_in(Zipper.unselect_and_zip(z)),
      name,
      ~equal=String.equal,
    );

/* Saving must put the invocation back around the operand, including an empty hole. */
let saved_on_operand = (name, arg, z) => {
  let target =
    switch (arg) {
    | "" => Token.implicit_hole_marker
    | "1 + 2" when !String.equal(name, "^^fold") => "(" ++ arg ++ ")"
    | _ => arg
    };
  String.is_substring(
    MarkerParse.to_text(z),
    ~substring=name ++ "(" ++ target ++ ")",
  );
};

let has_one_probe = (z: Zipper.t) => List.length(z.refractors.manuals) == 1;

/* Finishing a probe or fold expands it once on its argument. */
let expands_completed_invocation = ((left, right, actions, name, arg)) => {
  let z = finish_invocation(left, right, actions);
  name_is_gone(name, z)
  && saved_on_operand(name, arg, z)
  && (String.equal(name, "^^fold") || has_one_probe(z))
  || QCheck.Test.fail_reportf(
       "expands_completed_invocation: %s",
       MarkerParse.to_text(z),
     );
};

/* An invocation decorates the same operand even beside a tighter
   operator. Compare the terms both while pinned and after removal. */
let probe_term = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
let load_probe = s =>
  PersistentZipper.parse_text(~source="probe", ~root=Exp, s)
  |> Option.value_exn;
/* Compare two copies of the very same edit, including intermediate
   states such as the unit left when the name in f() is deleted. */
let probe_edit = {
  open QCheck.Gen;
  let* tree = int_bound(2) >>= gen_tree(E);
  let arg = text_of(tree);
  let* atom = oneof_list(["x", "abc", "1", "12"]);
  let* target =
    oneof_list([
      atom,
      "",
      "f()",
      "[]",
      "{}",
      "f(" ++ arg ++ ")",
      "(" ++ arg ++ ")",
    ]);
  let* prefix = oneof_list(["let x = ", "if ", ""]);
  let* paste = bool;
  let keys = s =>
    paste ? [Action.Paste(s)] : Test_Editing.string_to_ltr_actions(s);
  let n = String.length(target);
  let replace = s => [Action.Destruct(Local(Left, ByChar)), ...keys(s)];
  let choices =
    n == 0
      ? [(0, keys("true")), (0, keys("idx"))]
      : [
        (0, keys("a")),
        (n, keys("3")),
        (n, replace(String.suffix(target, 1))),
        ...String.is_prefix(target, ~prefix="f(")
             ? [(1, replace("f")), (2, replace("("))]
             : n > 1 && String.mem("([{", target.[0])
                 ? [(1, replace(String.prefix(target, 1)))] : [],
      ];
  let+ (i, actions) = oneof_list(choices);
  (prefix, target, i, actions);
};

/* Exactly one live probe remains before the save and load comparison. */
let edited_probe_is_live = (z: Zipper.t) =>
  switch (z.refractors.manuals) {
  | [(id, _)] =>
    List.mem(Segment.ids(Zipper.unselect_and_zip(z)), id, ~equal=Id.equal)
  | _ => false
  };

/* The probe is on all that stands where the operand was, or still on the
   operand itself, if what was typed stands beside it. */
let probe_is_on_operand = (prefix, target, z) => {
  let now =
    String.strip(
      String.drop_prefix(print(Zipper.zip(z)), String.length(prefix)),
    );
  let saved =
    [Token.implicit_hole_marker, Token.concave_hole_marker]
    |> List.fold(~init=MarkerParse.to_text(z), ~f=(saved, marker) =>
         String.substr_replace_all(saved, ~pattern=marker, ~with_="")
       );
  let is_on = operand =>
    String.is_substring(saved, ~substring="^^probe(" ++ operand ++ ")");
  is_on(now)
  || is_on(target)
  || QCheck.Test.fail_reportf("probe_is_on_operand: %s in %s", now, saved);
};

let compare_probe_edit = (~saved, (prefix, target, i, actions)) => {
  let z = enter(Typed, Zipper.init(), prefix ++ target);
  let id =
    if (String.is_empty(target)) {
      List.last_exn(Segment.holes(Zipper.zip(z))).id;
    } else {
      Zipper.generalized_neighbor(Left, z) |> Option.value_exn |> Piece.id;
    };
  let z = move_to(String.length(prefix) + i, z);
  let (_, final) =
    List.fold(
      actions,
      ~init=(z, Zipper.add_manual(id, Probe, z)),
      ~f=((bare, pinned), action) => {
        let bare = perform(bare, action);
        let pinned = perform(pinned, action);
        if (!
              EditingPrelude.equal_segment(
                Zipper.zip(bare),
                Zipper.zip(pinned),
              )
            || !
                 Test_MenhirFuzz.equal_terms(
                   probe_term(bare),
                   probe_term(pinned),
                 )) {
          QCheck.Test.fail_reportf(
            "after %s, plain %s, probed %s",
            Action.show(action),
            Test_Editing.printer(bare),
            Test_Editing.printer(pinned),
          );
        };
        (bare, pinned);
      },
    );
  (
    edited_probe_is_live(final)
    || QCheck.Test.fail_reportf(
         "edited_probe_is_live: after %s",
         Test_RoundtripFuzz.show_actions(actions),
       )
  )
  && probe_is_on_operand(prefix, target, final)
  && saved(final);
};

let check_probe_save = (z: Zipper.t) => {
  let saved = MarkerParse.to_text(z);
  let loaded = load_probe(saved);
  List.length(z.refractors.manuals) == List.length(loaded.refractors.manuals)
  && String.equal(saved, MarkerParse.to_text(loaded))
  && EditingPrelude.equal_segment(
       holes_first(Zipper.zip(z)),
       holes_first(Zipper.zip(loaded)),
     )
  && Test_MenhirFuzz.equal_terms(probe_term(z), probe_term(loaded))
  || QCheck.Test.fail_reportf(
       "saved %s (%d), reloaded %s (%d)",
       saved,
       List.length(z.refractors.manuals),
       MarkerParse.to_text(loaded),
       List.length(loaded.refractors.manuals),
     );
};

let probe_edits = {
  let cases =
    QCheck.make(probe_edit, ~print=((prefix, target, i, actions)) =>
      Printf.sprintf(
        "%s[%s] at %d %s",
        prefix,
        target,
        i,
        Test_RoundtripFuzz.show_actions(actions),
      )
    );
  QuickAndSlow.law(
    ~quick=10,
    ~count=250,
    "a probe leaves the same code after every key",
    cases,
    compare_probe_edit(~saved=_ => true),
  )
  @ QuickAndSlow.law(
      ~quick=6,
      ~count=150,
      "save and load preserve the edited code and its probes",
      cases,
      compare_probe_edit(~saved=check_probe_save),
    );
};

/* Files with invocations, and their code without the probes: brackets stay only
   where the argument would come apart, and the tokens beside stay apart. */
let probe_files = [
  ("[^^probe(1, 2)]", "[(1, 2)]"),
  ("[^^probe(a=1, b=2)]", "[(a=1, b=2)]"),
  ("1 : ^^probe(A + B)", "1 : (A + B)"),
  (
    "let g = fun f : ^^probe(Int -> Int) -> f(1) in g(fun x -> x)",
    "let g = fun f : (Int -> Int) -> f(1) in g(fun x -> x)",
  ),
  ("let ^^probe(a=x, b=y) = 1 in 2", "let (a=x, b=y) = 1 in 2"),
  ("let x = 1 in^^probe(x + 1)", "let x = 1 inx + 1"),
  ("if^^probe(a && b)then 1 else 2", "ifa && bthen 1 else 2"),
  ("-^^probe(1 + 2)", "-(1 + 2)"),
  ("2*^^probe(1+2)", "2*(1+2)"),
  ("^^probe(1+2)*3", "(1+2)*3"),
  ("a - ^^probe(b - c)", "a - (b - c)"),
  ("^^probe(a - b) - c", "a - b - c"),
  ("let x = ^^probe(1 + 2) in x", "let x = 1 + 2 in x"),
  ("f(^^probe(1, 2))", "f(1, 2)"),
  ("f(^^probe(_, 2))", "f((_, 2))"),
  ("x@<^^statics(Int, Bool)>", "x@<(Int, Bool)>"),
  ("2 * ^^statics(^^probe(1 + 2) + 3)", "2 * (1 + 2 + 3)"),
  ("^^statics(^^probe(1 + 2) * 3)", "(1 + 2) * 3"),
  ("let a = 1 in (a) * ^^probe(a + a)", "let a = 1 in (a) * (a + a)"),
  ("^^fold(^^probe(1 + 2))", "^^fold(1 + 2)"),
  ("^^fold(-^^probe(1 + 2))", "^^fold(-(1 + 2))"),
  ("(a : I + A)", "(a : I + A)"),
];

let probe_examples = {
  let read = text => enter(Typed, Zipper.init(), text);
  /* Surroundings, invocation and the plain operand on entry. */
  let sum = "^^probe(a + b)";
  let inner = "^^probe(a + ^^probe(b * c))";
  let outer = "^^statics(^^probe(1 + 2) + 3)";
  let entries = [
    ("[", "^^probe(1, 2)", "]", "(1, 2)"),
    ("[", "^^probe(a=1, b=2)", "]", "(a=1, b=2)"),
    ("1 : ", "^^probe(A + B)", "", "(A + B)"),
    (
      "let g = fun f : ",
      "^^probe(Int -> Int)",
      " -> f(1) in g(fun x -> x)",
      "(Int -> Int)",
    ),
    ("let ", "^^probe(a=x, b=y)", " = 1 in 2", "(a=x, b=y)"),
    ("", "^^probe(a=1, b=2)", ".a", "(a=1, b=2)"),
    ("", "^^probe(fun x -> x + 1)", "(3)", "(fun x -> x + 1)"),
    ("", sum, "(3)", "(a + b)"),
    ("", sum, " (3)", "(a + b)"),
    ("let g = ", "^^probe(fun x -> x + 1)", "(3) in g", "(fun x -> x + 1)"),
    ("", sum, " * 3", "(a + b)"),
    ("", sum, ".x", "(a + b)"),
    ("", sum, "**3", "(a + b)"),
    ("", sum, ": Int", "(a + b)"),
    ("", sum, "@<Int>", "(a + b)"),
    ("", "^^probe(1 + 2)", " * 3", "(1 + 2)"),
    ("let x = ", "^^probe(1 + 2)", "in x", "(1 + 2)"),
    ("if ", "^^probe(a == b)", "then 1 else 2", "(a == b)"),
    ("case x | _ => ", "^^probe(x + 1)", "end", "(x + 1)"),
    ("", "^^probe(1 + 2)", "4", "(1 + 2)"),
    ("", sum, " && c", "(a + b)"),
    ("", sum, " |> c", "(a + b)"),
    ("", sum, " :: c", "(a + b)"),
    ("", "^^probe(a :: b)", " ++ c", "(a :: b)"),
    ("let x = ", "^^probe(-a)", "", "(-a)"),
    ("", inner, ".y", "(a + (b * c))"),
    ("", inner, "(3)", "(a + (b * c))"),
    ("", inner, "**d", "(a + (b * c))"),
    ("1 + ", "^^probe(2 * 3)", "", "(2 * 3)"),
    ("", "^^probe(1 + 2)", "(y)", "(1 + 2)"),
    ("", "^^probe(fun x -> x)", "(y)", "(fun x -> x)"),
    ("", "^^probe(1 + 2)", ".x", "(1 + 2)"),
    ("", "^^probe(1 + 2)", "()", "(1 + 2)"),
    ("let f : ", "^^probe(A -> B)", "(C) = 1 in f", "(A -> B)"),
    ("1, ", "^^probe(2, 3)", " ", "(2, 3)"),
    ("2 * ", outer, "", "((1 + 2) + 3)"),
    ("5 - ", outer, "", "((1 + 2) + 3)"),
    ("g ", "^^probe(())", "", "()"),
    ("f ", "^^probe(())", "", "()"),
    ("", "^^probe(f(2))", "(3)", "f(2)"),
    ("", "^^probe(f())", " * 3", "f()"),
    ("", "^^probe(a + f(2))", "(3)", "(a + f(2))"),
    ("(", "^^probe(p=[8])", ", q=2)", "p=[8]"),
    ("f ", "^^probe((1))", "", "(1)"),
    ("f ", "^^probe(23 + 4)", "", "(23 + 4)"),
    ("", "^^probe((1 + 2))", "", "(1 + 2)"),
    ("let y = f ", "^^probe(1 + 2)", " in let ", "(1 + 2)"),
    ("[f ", "^^probe(1 + 2)", ", ", "(1 + 2)"),
  ];
  List.map(
    entries,
    ~f=((before, probe, after, written)) => {
      let text = before ++ probe ++ after;
      Alcotest.test_case(
        text,
        `Quick,
        () => {
          let typed = read(text);
          let check = (via, z) => {
            if (String.equal(after, "4")
                || List.mem(["f ", "g "], before, ~equal=String.equal)) {
              Alcotest.(check(bool))(
                "missing operator",
                true,
                String.is_substring(
                  MarkerParse.to_text(z),
                  ~substring=Token.concave_hole_marker,
                ),
              );
            };
            Alcotest.(check(bool))(
              via ++ " pinned " ++ MarkerParse.to_text(z),
              true,
              !List.is_empty(z.refractors.manuals),
            );
            let removed = perform(z, Probe(RemoveAll));
            Alcotest.(check(string))(
              via,
              MarkerParse.to_text(typed),
              MarkerParse.to_text(z),
            );
            Alcotest.(check(string))(
              via,
              before ++ written ++ after,
              print(Zipper.zip(removed)),
            );
            Alcotest.(check(bool))(
              "same term",
              true,
              Test_MenhirFuzz.equal_terms(probe_term(typed), probe_term(z)),
            );
            Alcotest.(check(bool))(
              "removal",
              true,
              Exp.fast_equal(probe_term(z), probe_term(removed)),
            );
          };
          check("type", typed);
          check("paste", enter(Pasted, Zipper.init(), text));
          check(
            "paste suffix",
            enter(Pasted, read(before ++ probe), after),
          );
          check("reload", load_probe(MarkerParse.to_text(typed)));
          if (String.equal(text, "g ^^probe(())")) {
            check(
              "delete +",
              read("g + ^^probe(())")
              |> move_to(2)
              |> select_until(2, 4)
              |> perform(_, Destruct(Local(Left, ByChar))),
            );
          };
          if (String.equal(text, "f ^^probe(23 + 4)")) {
            check(
              "reclose",
              perform(typed, Destruct(Local(Left, ByChar)))
              |> perform(_, Insert(")")),
            );
          };
          if (String.equal(text, "^^probe(1 + 2) * 3")) {
            check(
              "over +",
              read("^^probe(1 + 2) + 3")
              |> move_to(8)
              |> select_until(8, 9)
              |> enter(Pasted, _, "*"),
            );
          };
          if (String.equal(text, "let x = ^^probe(-a)")) {
            check(
              "before",
              read(probe) |> move_to(0) |> enter(Typed, _, before),
            );
          };
        },
      );
    },
  );
};

/* A lone name needs no grouping. Beside f the group is a separate operand. */
let grouped_operand = ((prefix, arg, suffix)) => {
  let read = text => enter(Typed, Zipper.init(), text);
  let group = "(" ++ arg ++ ")";
  switch (prefix, arg) {
  | (_, "a") => read(prefix ++ arg ++ suffix)
  | ("f ", _) =>
    Zipper.unzip(
      Zipper.zip(read(prefix))
      @ [Piece.mk_grout(Concave)]
      @ Zipper.zip(read(group)),
    )
  | _ => read(prefix ++ group ++ suffix)
  };
};

let same_code = (a, b) =>
  EditingPrelude.equal_segment(Zipper.zip(a), Zipper.zip(b));

/* Adding and removing one probe preserve the grouped operand's code and term. */
let probe_preserves_operand = ((operand, invoked, l, r, actions)) => {
  let expected = grouped_operand(operand);
  let z = enter(Typed, Zipper.init(), l ++ r) |> move_to(String.length(l));
  let z = List.fold(actions, ~init=z, ~f=perform);
  let removed = perform(z, Probe(RemoveAll));
  has_one_probe(z)
  && check_probe_save(z)
  && same_code(expected, z)
  && List.is_empty(removed.refractors.manuals)
  && same_code(expected, removed)
  && Test_MenhirFuzz.equal_terms(probe_term(expected), probe_term(z))
  && Exp.fast_equal(probe_term(z), probe_term(removed))
  && Option.is_none(unsettled(~root=Exp, ~z, Zipper.zip(z)))
  || QCheck.Test.fail_reportf(
       "probe_preserves_operand: expected %s in %s, got %s, removed %s",
       MarkerParse.to_text(expected),
       invoked,
       MarkerParse.to_text(z),
       MarkerParse.to_text(removed),
     );
};

let probe_operands = {
  open QCheck.Gen;
  let gen = {
    let* name = oneof_list(["^^probe", "^^statics"]);
    let* (l, arg, r) =
      oneof_weighted([
        (
          3,
          {
            let* arg = oneof_list(["1 + 2", "1 - 2", "1 * 2"]);
            let+ (l, r) =
              oneof_list([
                ("-", ""),
                ("2 * ", ""),
                ("", "*3"),
                ("5 - ", ""),
                ("1 + ", ""),
                ("f ", ""),
                ("", ""),
                ("", " + 3"),
                ("", "(3)"),
                ("", " (3)"),
                ("", ".x"),
                ("", "**3"),
                ("", " && c"),
                ("", " |> c"),
                ("", " :: c"),
                ("", " ++ c"),
                ("", "word"),
                ("let x = ", "in x"),
                ("if ", "then 1 else 2"),
              ]);
            (l, arg, r);
          },
        ),
        (
          1,
          oneof_list([
            ("let x = ", "a", " in x"),
            ("let f = fun ", "a : Int", " -> a in f(2)"),
            ("case [1] | ", "a::b", " => a | _ => 0 end"),
            ("let ", "x :: y", " = [1] in x"),
            ("let x : ", "Int -> Int", " = fun a -> a in x(3)"),
          ]),
        ),
      ]);
    let text = l ++ name ++ "(" ++ arg;
    let keys = Test_Editing.string_to_ltr_actions;
    let+ (before, after, actions) =
      oneof_list([
        ("", "", keys(text ++ ")" ++ r)),
        ("", "", [Action.Paste(text ++ ")" ++ r)]),
        (text ++ ")", "", String.is_empty(r) ? [] : [Action.Paste(r)]),
        (l, r, [Action.Paste(name ++ "(" ++ arg ++ ")")]),
        (l, "(" ++ arg ++ ")" ++ r, keys(name)),
        (text, "", [Action.Put_down] @ keys(r)),
      ]);
    ((l, arg, r), text ++ ")" ++ r, before, after, actions);
  };
  let show = ((_, _, l, r, actions)) =>
    l ++ "¦" ++ r ++ " " ++ Test_RoundtripFuzz.show_actions(actions);
  QuickAndSlow.law(
    ~quick=5,
    ~count=100,
    "a probe preserves its operand",
    QCheck.make(gen, ~print=show),
    probe_preserves_operand,
  );
};

/* A text with invocations in it, and the same with only their brackets */
type invoked = {
  text: string,
  grouped: string,
};

/* An invocation can stand wherever an expression, a pattern or a type can, and
   often holds an operator: a sum beside another, a pair in a list. A fold in a
   fold of a pattern or type reads some atoms as an expression's. */
let invoked: QCheck.arbitrary(invoked) = {
  let names = ["^^probe", "^^statics", "^^probe_table", "^^fold"];
  let forms = kind =>
    switch (kind) {
    | E
    | P
    | T =>
      let (_, _, any) =
        List.find_exn(kinds, ~f=((k, _, _)) => Poly.equal(k, kind));
      let operators =
        List.filter(forms(kind), ~f=form =>
          String.is_prefix(form, ~prefix=any)
          || String.is_suffix(form, ~suffix=any)
        );
      let names =
        Poly.equal(kind, E)
          ? names
          : List.filter(names, ~f=name => !String.equal(name, "^^fold"));
      let invocations =
        List.concat_map([any, any ++ ", " ++ any, ...operators], ~f=argument =>
          List.map(names, ~f=name => name ++ "(" ++ argument ++ ")")
        );
      invocations @ operators @ operators @ forms(kind);
    | TP
    | M
    | S
    | DE
    | DT
    | DP => forms(kind)
    };
  let gen =
    QCheck.Gen.(
      let* size = int_range(2, 6);
      let+ tree = gen_tree(~forms, E, size);
      let text = text_of(tree);
      let grouped =
        List.fold(names, ~init=text, ~f=(text, name) =>
          String.substr_replace_all(text, ~pattern=name ++ "(", ~with_="(")
        );
      {
        text,
        grouped,
      }
    );
  QCheck.make(gen, ~print=({ text, _ }) => text);
};

/* The brackets of an invocation hold its argument together: the program is that
   of the text with only the brackets. */
let is_as_with_brackets = (~via, { grouped, text }, z) =>
  Test_MenhirFuzz.equal_terms(
    probe_term(Zipper.unzip(read_whole(grouped))),
    probe_term(z),
  )
  || QCheck.Test.fail_reportf(
       "is_as_with_brackets: %s, %s is %s, and not %s",
       via,
       text,
       MarkerParse.to_text(z),
       grouped,
     );

/* A fold does not take every argument, as `()` for a type. Then the invocation is
   still there. */
let has_invocation = z =>
  String.is_substring(print(Zipper.zip(z)), ~substring="^^");

let invocations_hold_together = {
  let apart =
    QuickAndSlow.aim(~minimum=100, "with brackets that have to stay");
  let refused = QuickAndSlow.aim("with an invocation that a fold refuses");
  QuickAndSlow.law(
    ~quick=3,
    ~count=600,
    ~aims=[apart, refused],
    "typed, pasted or loaded, an invocation is its argument in brackets",
    invoked,
    ({ text, _ } as case) => {
      let file = load_probe(text);
      if (String.is_substring(MarkerParse.to_text(file), ~substring="((")) {
        QuickAndSlow.reach(apart);
      };
      let expanded = !has_invocation(file);
      if (!expanded) {
        QuickAndSlow.reach(refused);
      };
      !expanded
      || is_as_with_brackets(~via="loaded", case, file)
      && is_as_with_brackets(
           ~via="typed",
           case,
           enter(Typed, Zipper.init(), text),
         )
      && is_as_with_brackets(
           ~via="pasted",
           case,
           enter(Pasted, Zipper.init(), text),
         );
    },
  );
};

let triggers = {
  let show = ((l, r, actions, _, _)) =>
    Printf.sprintf(
      "%s¦%s %s",
      l,
      r,
      Test_RoundtripFuzz.show_actions(actions),
    );
  QuickAndSlow.law(
    ~quick=5,
    ~count=150,
    "expand completed invocations",
    QCheck.make(~print=show, gen_trigger),
    expands_completed_invocation,
  );
};

/* Select across the same two lines of a declaration in either direction.
   Layout keeps the nonblank characters and commenting selects both lines. */
let layout = {
  open QCheck.Gen;
  let gen = {
    let* decl = oneof_list(["let", "type"]);
    let* name = oneof_list(["x", "foo", "a"]);
    let* backwards = bool;
    let+ action =
      oneof_list([
        Action.Format(Indent),
        Format(Spacing),
        Format(Pretty),
        AdjustIndent(Right, Always),
        AdjustIndent(Left, Always),
        ToggleLineComment,
      ]);
    let (a, b) = backwards ? ("¦", "§") : ("§", "¦");
    (decl ++ a ++ " " ++ name ++ " =\n  1 in" ++ b ++ "\n" ++ name, action);
  };
  let check = ((initial, a)) => {
    let before = Test_Editing.parse_zipper(initial);
    let z = Test_Editing.perform(before, [a]);
    check_selection(before, a, z);
    check_ids(Zipper.unselect_and_zip(z));
    let text = print(Zipper.unselect_and_zip(z));
    switch (a) {
    | ToggleLineComment =>
      let lines = List.take(String.split(text, ~on='\n'), 2);
      String.equal(selected(z), String.concat(~sep="\n", lines))
      && List.for_all(lines, ~f=s =>
           String.is_prefix(s, ~prefix="#")
           && String.is_suffix(s, ~suffix="#")
         );
    | _ => Option.is_none(difference(text, read_whole(text), z))
    };
  };
  let show = ((s, a)) => s ++ " " ++ Action.show(a);
  QuickAndSlow.law(
    ~quick=3,
    ~count=60,
    "layout keeps the range in a let or type definition and commenting selects both lines",
    QCheck.make(~print=show, gen),
    check,
  );
};

let range_tests = {
  let check = (initial, actions, expected) =>
    Alcotest.test_case(
      initial,
      `Quick,
      () => {
        let z = Test_Editing.parse_zipper(initial);
        let after =
          List.fold(
            actions,
            ~init=z,
            ~f=(z, action) => {
              let after = Test_Editing.perform(z, [action]);
              check_ids(Zipper.unselect_and_zip(after));
              check_selection(z, action, after);
              after;
            },
          );
        Alcotest.(check(string))("selection", expected, selected(after));
      },
    );
  [
    Alcotest.test_case(
      "extend a delimiter across its hole",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "let x =")
          |> perform(_, Move(End))
          |> perform(_, Insert("="));
        Alcotest.(check(EditingPrelude.segment))(
          "equals",
          read_whole("let x =="),
          Zipper.unselect_and_zip(z),
        );
      },
    ),
    Alcotest.test_case(
      "the nearer closer replaces the old one",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "f((a b))")
          |> move_to(4)
          |> perform(_, Insert(")"))
          |> perform(_, Move(End))
          |> perform(_, Destruct(Local(Left, ByChar)));
        Alcotest.(check(EditingPrelude.segment))(
          "balanced",
          read_whole("f((a) b)"),
          Zipper.unselect_and_zip(z),
        );
      },
    ),
    Alcotest.test_case(
      "free two different delimiters from the same form",
      `Quick,
      () => {
        let text = "let x = 1 in a";
        let last =
          List.fold(
            [Cut(0, 3), Type(0, " y ="), Type(0, "let"), Cut(0, 3)],
            ~init=(text, enter(Typed, Zipper.init(), text)),
            ~f=((text, z), edit) => {
              let (text, z) = List.last_exn(steps_from(z, text, edit));
              check_ids(Zipper.unselect_and_zip(z));
              (text, z);
            },
          );
        ignore(MakeTerm.from_zip_for_sem(snd(last), ~root=Exp));
      },
    ),
    Alcotest.test_case(
      "a loose in does not own a label's equals",
      `Quick,
      () => {
        let (_, z) =
          List.last_exn(steps("(a = 2, let x = 1 in z)", Cut(8, 17)));
        let seg = Zipper.unselect_and_zip(z);
        Alcotest.(check(string))("text", "(a = 2,  in z)", print(seg));
        let labels =
          EditingPrelude.find_tiles(
            Tile.is_tuple_label_eq,
            CanonicalCompletion.for_make_term(seg).completed_seg,
          );
        Alcotest.(check(int))("label preserved", 1, List.length(labels));
      },
    ),
    Alcotest.test_case(
      "the next key inside the new in",
      `Quick,
      () => {
        let z =
          enter(Typed, Zipper.init(), "let a = 1 in n")
          |> move_to(8)
          |> enter(Typed, _, "let b = ")
          |> move_to(21)
          |> enter(Typed, _, "iz");
        Alcotest.(check(string))(
          "key",
          "let a = let b = 1 in izn",
          print(Zipper.unselect_and_zip(z)),
        );
      },
    ),
    Alcotest.test_case(
      "comment pasted over part of a token",
      `Quick,
      () => {
        let z = Test_Editing.parse_zipper("let abcdef§gh¦");
        let z = perform(z, Paste("#p\n q#\n1"));
        let line =
          List.nth_exn(
            String.split(print(Zipper.unselect_and_zip(z)), ~on='\n'),
            1,
          );
        Alcotest.(check(int))(
          "continuation",
          11,
          Token.leading_spaces(line),
        );
      },
    ),
    check("iz§n¦", [AdjustIndent(Left, Always), Format(Spacing)], "n"),
    check("let x §=¦ 1 in x", [Insert("(")], "="),
    check(
      "let§ x =\n  1 in¦\nx",
      [AdjustIndent(Right, Always), AdjustIndent(Left, Always)],
      " x =\n  1 in",
    ),
    check("let§ x =\n  1 in¦\nx", [Format(Indent)], " x =\n  1 in"),
    check(
      "let x =\n§1 in\nx¦",
      [ToggleLineComment, ToggleLineComment],
      "1 in\nx",
    ),
    Alcotest.test_case(
      "refuse a nested comment across lines",
      `Quick,
      () => {
        let z = Test_Editing.parse_zipper("§let x = \"#\" in\nx¦");
        switch (Test_Editing.perform_one(ToggleLineComment, z)) {
        | Error(Cant_destruct) => ()
        | _ => Alcotest.fail("comment contains a delimiter")
        };
      },
    ),
    check(
      "case x§\n| 1 =¦> 2\n| y => 3\nend",
      [ToggleLineComment],
      "#case x#\n#| 1 => 2#",
    ),
    check("ab¦c +\n§x", [ToggleLineComment], "#abc +#\n#x#"),
    Alcotest.test_case(
      "wrap a displaced closer, then remove the wrapper",
      `Quick,
      () => {
        let (_, z) =
          List.last_exn(
            steps("let x = a in x", Over(Typed, 8, 9, "1 in 2")),
          );
        let z = z |> move_to(13) |> select_until(13, 17);
        Alcotest.(check(string))("before", "2 in", selected(z));
        let z = perform(z, Insert("("));
        check_ids(Zipper.unselect_and_zip(z));
        Alcotest.(check(string))("after", "2 in", selected(z));
        let z = perform(z, Move(Local(Left, ByChar)));
        let z = perform(z, Destruct(Local(Left, ByChar)));
        ignore(Test_Editing.statics_of(~settings, z));
      },
    ),
  ];
};

let suggestions = {
  let suggest = (start, text) => {
    let z =
      Test_Editing.parse_zipper(start)
      |> perform(_, Buffer(Set(LLM(text))));
    ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp));
    z;
  };
  let resize = d => Action.Select(Resize(Local(d, ByToken)));
  let after = (z, actions) =>
    List.fold(
      actions,
      ~init=z,
      ~f=(z, a) => {
        let z = perform_at(~root=Exp, ~syntax=CachedSyntax.init(z), z, a);
        ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp));
        z;
      },
    );
  [
    Alcotest.test_case(
      "accept part of a suggestion",
      `Quick,
      () => {
        let z =
          after(suggest("f¦", "(1, 2)"), [resize(Right), Buffer(Clear)]);
        Alcotest.(check(string))("accepted", "f(", print(Zipper.zip(z)));
        Alcotest.(check(bool))(
          "settled",
          true,
          Option.is_none(unsettled(~root=Exp, ~z, Zipper.zip(z))),
        );
        ignore(after(z, [Move(Local(Left, ByChar))]));
      },
    ),
    Alcotest.test_case(
      "suggestion is separate from the program",
      `Quick,
      () => {
        let z =
          after(suggest("1 + a¦", " * 2"), [resize(Left), Buffer(Clear)]);
        Alcotest.(check(string))("kept", "1 + a", print(Zipper.zip(z)));
        let z =
          after(
            suggest("1 + ¦", "foo"),
            [
              Select(Resize(Local(Right, ByChar))),
              Buffer(Clear),
              Insert("x"),
            ],
          );
        Alcotest.(check(string))(
          "caret after dismissal",
          "1 + x",
          print(Zipper.zip(z)),
        );
        let z = after(suggest("(¦", "1)"), [Buffer(Accept)]);
        Alcotest.(check(string))("accepted", "(1)", print(Zipper.zip(z)));
        let compound = "^^probe(1 + 2) * 3";
        let z = after(suggest("¦", compound), [Buffer(Accept)]);
        Alcotest.(check(string))(
          "accepted group",
          "(1 + 2) * 3",
          print(Zipper.zip(z)),
        );
        Alcotest.(check(string))(
          "accepted probe",
          "^^probe((1 + 2)) * 3",
          MarkerParse.to_text(z),
        );
        let z = after(suggest("¦", "^^probe(1) + 2"), [Buffer(Accept)]);
        Alcotest.(check(string))(
          "probe",
          "^^probe(1) + 2",
          MarkerParse.to_text(z),
        );
      },
    ),
  ];
};

let tests = [
  (
    "Typing Order: Probe Edits",
    probe_edits
    @ [
      Alcotest.test_case(
        "a symbol before a type application keeps its delimiters and probe",
        `Quick,
        () => {
          let prefix = "let id = typfun a -> fun x : a -> x in ";
          let z = load_probe(prefix ++ "^^probe(id@<Int>)(3)");
          let application = z =>
            EditingPrelude.find_tiles(
              Tile.has_label(_, ["@<", ">"]),
              Zipper.zip(z),
            )
            |> List.find_exn(~f=Tile.is_complete);
          let plain = "id@<Int>";
          let before = enter(Typed, Zipper.init(), plain);
          let (_, after) =
            List.last_exn(steps_from(before, plain, Type(2, "+")));
          Alcotest.(check(bool))(
            "unprobed",
            true,
            Id.equal(application(before).id, application(after).id),
          );
          let id = application(z).id;
          let check = (z: Zipper.t) => {
            Alcotest.(check(bool))(
              "same application",
              true,
              Id.equal(id, application(z).id),
            );
            Alcotest.(check(bool))(
              "same probe target",
              true,
              List.Assoc.mem(z.refractors.manuals, id, ~equal=Id.equal),
            );
          };
          check(z);
          let text = print(Zipper.zip(z));
          steps_from(z, text, Type(String.length(prefix ++ "id"), "+ id"))
          |> List.iter(~f=((expected, z)) => {
               Alcotest.(check(string))(
                 "text",
                 expected,
                 print(Zipper.zip(z)),
               );
               check(z);
             });
        },
      ),
      Alcotest.test_case(
        "what is pasted fills a probed hole, as if typed",
        `Quick,
        () => {
          let z =
            enter(Typed, Zipper.init(), "let x = ^^probe() in x")
            |> move_to(8);
          let fill = (entry, text) =>
            enter(entry, z, text) |> MarkerParse.to_text;
          List.iter(
            [
              "idx",
              "1 + 2",
              "f(2)",
              "(1, 2)",
              "[1]",
              "- 1",
              "+ 2",
              "let y = 1 in y",
              "let y = 1 in",
            ],
            ~f=text =>
            Alcotest.(check(string))(
              text,
              fill(Typed, text),
              fill(Pasted, text),
            )
          );
        },
      ),
    ]
    @ QuickAndSlow.law(
        ~quick=5,
        ~count=60,
        "Reparse preserves saved probe syntax",
        QCheck.make(
          ~print=Fn.id,
          QCheck.Gen.(
            let* op = oneof_list(["+", ";", "*", ","]);
            let* n = int_bound(100);
            let probe = "^^probe(" ++ Int.to_string(n) ++ op ++ " 3)";
            oneof_list(["1; " ++ probe, "f(" ++ probe ++ ")", probe])
          ),
        ),
        text => {
          let z = load_probe(text);
          let saved = MarkerParse.to_text(z);
          let parsed =
            Test_Editing.perform_one(~settings, Reparse, z)
            |> Result.ok
            |> Option.value_exn
            |> MarkerParse.to_text;
          String.equal(saved, parsed)
          || QCheck.Test.fail_reportf("%s became %s", saved, parsed);
        },
      ),
  ),
  (
    "Typing Order: Probe Files",
    List.map(probe_files, ~f=((text, plain)) =>
      Alcotest.test_case(
        text,
        `Quick,
        () => {
          let z = load_probe(text) |> perform(_, Probe(RemoveAll));
          Alcotest.(check(string))(
            "the code",
            plain,
            Printer.of_zipper(~holes="", ~concave_holes="", z),
          );
        },
      )
    )
    @ [
      Alcotest.test_case(
        "a late token needing recovery keeps a probe in an earlier piece",
        `Quick,
        () => {
          let text =
            "let first = ^^probe(4) in "
            ++ EditorWork.let_chain(20)
            ++ " + 1.2.3";
          let z = load_probe(text);
          Alcotest.(check(bool))("probe", true, has_one_probe(z));
          Alcotest.(check(string))("file", text, MarkerParse.to_text(z));
          Alcotest.(check(bool))(
            "tokens and term",
            true,
            reads_as_typed(text),
          );
        },
      ),
      Alcotest.test_case(
        "a probe stays on an annotated fold",
        `Quick,
        () => {
          let text = "^^probe(^^fold(1 : A + B))";
          let file = load_probe(text);
          Alcotest.(check(bool))("one probe", true, has_one_probe(file));
          Alcotest.(check(string))("pin", text, MarkerParse.to_text(file));
          Alcotest.(check(bool))(
            "same code",
            true,
            same_code(enter(Typed, Zipper.init(), text), file),
          );
        },
      ),
      /* A lexical prefix such as if^^probe is a single name when typed.
         The file parser can separate the trigger when pasting. */
      Alcotest.test_case("paste a probe beside a keyword", `Quick, () =>
        List.iter(
          [
            ("let x = 1 in^^probe(x + 1)", "let x = 1 in(x + 1)"),
            ("if^^probe(a && b)then 1 else 2", "if(a && b)then 1 else 2"),
          ],
          ~f=((text, expected)) => {
            let z = enter(Pasted, Zipper.init(), text);
            Alcotest.(check(string))(
              "plain",
              expected,
              print(Zipper.zip(z)),
            );
            Alcotest.(check(bool))("reload", true, check_probe_save(z));
          },
        )
      ),
      Alcotest.test_case(
        "an update keeps old probes on reused code and new probes on new code",
        `Quick,
        () => {
        List.iter(
          [
            ("let f = a in f", "^^probe(a)", "let f = a in f", 0),
            ("let f = a in f", "^^probe(b)", "let f = ^^probe(b) in f", 1),
            (
              "let f = fun x -> x + 1 in f",
              "fun x -> ^^probe(x) + 2",
              "let f = fun x -> x + 2 in f",
              0,
            ),
            (
              "let f = ^^probe(a) + b in f",
              "a + ^^probe(b)",
              "let f = ^^probe(a) + b in f",
              1,
            ),
          ],
          ~f=((text, code, expected, count)) => {
            let z =
              Test_AgentTools.run_agent_action(
                text,
                Update(Definition, "f", code),
              )
              |> Result.ok
              |> Option.value_exn;
            Alcotest.(check(string))(
              "probes on the intended code",
              expected,
              MarkerParse.to_text(z),
            );
            Alcotest.(check(int))(
              "no stale pins",
              count,
              List.length(z.refractors.manuals),
            );
          },
        )
      }),
    ],
  ),
  ("Typing Order: Histories", histories),
  ("Typing Order: Cut And Pasted Back", cut_across_a_type),
  ("Typing Order: Suggestions", suggestions),
  ("Typing Order: Ranges", range_tests @ layout),
  (
    "Typing Order: Triggers",
    triggers
    @ probe_operands
    @ invocations_hold_together
    @ probe_examples
    @ [
      Alcotest.test_case(
        "a module probe sees its whole expression", `Quick, () =>
        List.iter(
          [("let x = 2 * ", ""), ("let x = ", " * 5")],
          ~f=((l, r)) => {
            let probe = "^^probe(1 + 3)";
            let source = l ++ probe ++ r;
            let read = text =>
              Parser.to_zipper(~root=Mod, text) |> Option.value_exn;
            let start = read(l ++ r) |> move_to(String.length(l));
            let paste = (z, s) =>
              perform_at(
                ~root=Mod,
                ~syntax=CachedSyntax.init(z),
                z,
                Paste(s),
              );
            let loaded =
              PersistentZipper.parse_text(
                ~root=Mod,
                ~source="module",
                MarkerParse.to_text(read(source)),
              )
              |> Option.value_exn;
            List.iter(
              [
                read(source),
                paste(Zipper.init(), source),
                paste(start, probe),
                loaded,
              ],
              ~f=z => {
                Alcotest.(check(string))(
                  "target",
                  l ++ "^^probe((1 + 3))" ++ r,
                  MarkerParse.to_text(z),
                );
                Alcotest.(check(string))(
                  "pair",
                  l ++ "(1 + 3)" ++ r,
                  print(Zipper.zip(z)),
                );
              },
            );
          },
        )
      ),
      Alcotest.test_case(
        "the assistant reads saved probe syntax on both paths",
        `Quick,
        () => {
          let code = "^^probe(1 + 2)";
          let slow =
            CompositionGo.Local.PerformUtils.introduce(
              ~fast=false,
              Zipper.init(),
              code,
            )
            |> Result.ok
            |> Option.value_exn;
          Alcotest.(check(string))("slow", code, MarkerParse.to_text(slow));
          let text = "let f = " ++ code ++ " in f";
          let z =
            Test_Editing.perform_one(
              ~settings,
              Structural(Update(Definition, "f", code)),
              load_probe(text),
            )
            |> Result.ok
            |> Option.value_exn;
          Alcotest.(check(string))("update", text, MarkerParse.to_text(z));
          Alcotest.(check(int))(
            "one probe",
            1,
            List.length(z.refractors.manuals),
          );
        },
      ),
      Alcotest.test_case(
        "a changed operator keeps its group",
        `Quick,
        () => {
          let z =
            enter(Typed, Zipper.init(), "^^probe(1 + 2)")
            |> move_to(3)
            |> select_until(3, 4)
            |> enter(Pasted, _, "*");
          Alcotest.(check(string))(
            "saved",
            "^^probe((1 * 2))",
            MarkerParse.to_text(z),
          );
        },
      ),
      Alcotest.test_case(
        "a copy of a probed group prints the same text",
        `Quick,
        () => {
          let z = enter(Typed, Zipper.init(), "^^probe(1 + 2)");
          Alcotest.(check(string))(
            "copy",
            MarkerParse.to_text(z),
            MarkerParse.to_text(Zipper.refresh_ids(z)),
          );
        },
      ),
      Alcotest.test_case(
        "a single labeled entry keeps its group on reload",
        `Quick,
        () => {
          let z =
            enter(Typed, Zipper.init(), "^^probe(a=1, b=2).a")
            |> move_to(4)
            |> select_until(4, 9)
            |> perform(_, Destruct(Local(Left, ByChar)));
          let saved = MarkerParse.to_text(z);
          Alcotest.(check(string))("group", "^^probe((a=1)).a", saved);
          Alcotest.(check(bool))(
            "reload",
            true,
            Test_MenhirFuzz.equal_terms(
              probe_term(z),
              probe_term(load_probe(saved)),
            ),
          );
        },
      ),
      Alcotest.test_case("holes and nested probe arguments", `Quick, () =>
        List.iter(
          [
            ("^^probe(1 + ¿)*3", "^^probe((1+¿))*3", "(1+¿)*3"),
            ("^^probe(1 + )*3", "^^probe((1+¿))*3", "(1+¿)*3"),
            ("^^probe(1 ⧖ 2)*3", "^^probe((1⧖2))*3", "(1⧖2)*3"),
            ("^^probe(^^statics(1+2))*3", "^^probe((1+2))*3", "(1+2)*3"),
            ("^^statics(^^probe(x))", "^^statics(x)", "x"),
            ("^^probe(^^statics(x))", "^^probe(x)", "x"),
          ],
          ~f=((text, pinned, plain)) => {
            let check = (via, z) => {
              let compare = (expected, z) =>
                Alcotest.(check(string))(
                  text ++ via,
                  expected,
                  String.filter(MarkerParse.to_text(z), ~f=c =>
                    !Char.equal(c, ' ')
                  ),
                );
              compare(pinned, z);
              compare(plain, perform(z, Probe(RemoveAll)));
            };
            check(" typed", enter(Typed, Zipper.init(), text));
            check(" pasted", enter(Pasted, Zipper.init(), text));
            check(
              " loaded",
              load_probe(
                MarkerParse.to_text(enter(Typed, Zipper.init(), text)),
              ),
            );
          },
        )
      ),
      Alcotest.test_case(
        "a probe after a deleted operator stays an operand",
        `Quick,
        () => {
          let z =
            enter(Typed, Zipper.init(), "g + ^^probe(23 + 4)")
            |> move_to(2)
            |> select_until(2, 4)
            |> perform(_, Destruct(Local(Left, ByChar)));
          Alcotest.(check(string))(
            "group",
            "g ^^probe((23 + 4))",
            Printer.of_zipper(~concave_holes="", z),
          );
          Alcotest.(check(int))(
            "missing operator",
            1,
            List.length(Segment.holes(Zipper.zip(z))),
          );
        },
      ),
      Alcotest.test_case(
        "the name precedes an empty argument and another application",
        `Quick,
        () =>
        List.iter(
          ["^^probe", "^^fold"],
          ~f=name => {
            let z =
              enter(Typed, Zipper.init(), name ++ ")(1)")
              |> move_to(String.length(name))
              |> perform(_, Insert("("));
            Alcotest.(check(bool))(
              "expanded",
              false,
              List.mem(tokens_in(Zipper.zip(z)), name, ~equal=String.equal),
            );
            Alcotest.(check(int))(
              "one probe or fold",
              1,
              List.length(z.refractors.manuals)
              + Id.Map.length(
                  MakeTerm.from_zip_for_sem(z, ~root=Exp).projectors,
                ),
            );
          },
        )
      ),
      Alcotest.test_case(
        "the operator after a hole does not take its probe", `Quick, () =>
        List.iter(
          [
            "(^^probe(), 1)",
            "^^probe()+ 1",
            "let x = ^^probe()in x",
            "if ^^probe()then 1 else 2",
            "fun ^^probe()-> 1",
          ],
          ~f=text => {
            let z = enter(Typed, Zipper.init(), text);
            Alcotest.(check(string))(
              text,
              String.substr_replace_all(text, ~pattern="()", ~with_="(¿)"),
              MarkerParse.to_text(z),
            );
          },
        )
      ),
      Alcotest.test_case(
        "a probe releases its hole",
        `Quick,
        () => {
          let z = enter(Typed, Zipper.init(), "1 + ^^probe(x)");
          Alcotest.(check(int))(
            "probed",
            1,
            List.length(z.refractors.manuals),
          );
          let z =
            Test_Editing.perform(
              z,
              List.init(4, ~f=_ => Action.Destruct(Local(Left, ByChar)))
              @ [Probe(RemoveAll)],
            );
          Alcotest.(check(EditingPrelude.segment))(
            "unprobed",
            read_whole("1"),
            Zipper.zip(z),
          );
        },
      ),
      Alcotest.test_case(
        "a probe that would lose its target stays visible", `Quick, () =>
        List.iter(
          [
            ("fun x ^^probe(-> 2)", "fun x ^^probe((-> 2))"),
            ("let x ^^probe(= 1) in 2", "let x ^^probe(= 1) in 2"),
          ],
          ~f=((text, saved)) => {
            let z = enter(Typed, Zipper.init(), text);
            Alcotest.(check(string))(
              "invocation",
              saved,
              Printer.of_zipper(~holes="", ~concave_holes="", z),
            );
          },
        )
      ),
      Alcotest.test_case(
        "a livelit before an operand",
        `Quick,
        () => {
          let z =
            Test_Editing.perform(
              Test_Editing.parse_zipper("¦2"),
              Test_Editing.string_to_ltr_actions("^slider "),
            );
          Alcotest.(check(bool))(
            "slider",
            true,
            String.is_prefix(MarkerParse.to_text(z), ~prefix="^^livelit("),
          );
        },
      ),
      Alcotest.test_case("a probe stays on its hole", `Quick, () =>
        List.iter(
          [
            "let x = ^^probe() in x",
            "f(^^probe())",
            "if ^^statics() then 1 else 2",
          ],
          ~f=text =>
          List.iter(
            [Typed, Pasted],
            ~f=entry => {
              let z = enter(entry, Zipper.init(), text);
              let expected =
                String.substr_replace_all(text, ~pattern="()", ~with_="(¿)");
              Alcotest.(check(string))(
                text,
                expected,
                MarkerParse.to_text(z),
              );
            },
          )
        )
      ),
      Alcotest.test_case(
        "unfolding leaves one probe on the root",
        `Quick,
        () => {
          let z =
            enter(Typed, Zipper.init(), "^^statics(^^fold(^^probe(x)))")
            |> perform(_, Destruct(Local(Left, ByChar)));
          Alcotest.(check(int))(
            "one probe",
            1,
            List.length(z.refractors.manuals),
          );
          Alcotest.(check(string))(
            "outer probe",
            "^^statics(x)",
            MarkerParse.to_text(z),
          );
        },
      ),
    ],
  ),
  (
    "Typing Order: Edits",
    [
      Alcotest.test_case(
        "reading an operator waits for its settled sort", `Quick, () =>
        List.iter(
          [
            "x : () -> Int",
            "{type T(a) = () -> a}",
            "module N : () -> Int = {} in 1",
            "1 : Int : Int -> Int",
            "of_alfa_exp [] |- _ / 1 |- true end",
            "1:a:[{let x : }]",
            "of_jdmt 1/val 1 end end",
          ],
          ~f=text => {
            Alcotest.(check(bool))(
              text,
              true,
              Reading.is_finished(reading(read_whole(text))),
            );
            ignore(tokens_read_as_typed(text));
          },
        )
      ),
      Alcotest.test_case(
        "a synthesis arrow is a standalone operator only in a derivation",
        `Quick,
        () =>
        List.iter(
          [("x => x", false), ("of_alfa_exp x => Int end", true)],
          ~f=((text, finished)) => {
            let code = read_whole(text);
            Alcotest.(check(bool))(
              text,
              finished,
              Reading.is_finished(reading(code)),
            );
            Alcotest.(check(bool))(
              text,
              finished,
              Option.is_some(Reassociate.read(~root=Exp, code)),
            );
          },
        )
      ),
      Alcotest.test_case(
        "typing a symbol before a rule keeps its bar, arrow and id",
        `Quick,
        () => {
          let check = text =>
            String.iteri(text, ~f=(i, c) =>
              if (Char.equal(c, '|')) {
                String.iter("+-*/=<|&@!:.%", ~f=c =>
                  check_no_fault(text, Type(i, String.of_char(c)))
                );
              }
            );
          check("case 1 | x => x + 1 end");
          check("case 1 | 0 => 1 | x => x end");
          check("of_alfa_exp case 1 | x => x + 1 end end");
        },
      ),
      no_fault_case(
        ~speed=`Quick,
        "case c|??=>_|x=>b end",
        Over(Pasted, 9, 12, "="),
      ),
      no_fault_case(
        ~speed=`Quick,
        "?=1 >=. [] <=. 1@<a>)",
        Copied(3, 10, 18),
      ),
      no_fault_case(
        ~speed=`Quick,
        "case 1.2 | _ end _ | x => true =>",
        Copied(1, 6, 1),
      ),
      no_fault_case(
        ~speed=`Quick,
        "A@<_>**undefinedfix ->.{}",
        Wrap(4, 16, "["),
      ),
      no_fault_case(~speed=`Quick, ". 1forall2 -> b", Copied(3, 11, 11)),
      no_fault_case(
        ~speed=`Quick,
        "(fix A()) -> (a = {}, b = ()))",
        Type(6, "-"),
      ),
      no_fault_case(
        ~speed=`Quick,
        "(?? = fix AA) -> A ; 1)",
        Copied(18, 20, 12),
      ),
      no_fault_case(~speed=`Quick, "1^2.>x", Wrap(2, 6, "[")),
      no_fault_case(~speed=`Quick, "of_alfa_pat (x) end", Wrap(14, 16, "(")),
      no_fault_case(
        ~speed=`Quick,
        "}module M:c={let x = 1- in 1.2",
        Type(20, ">"),
      ),
      no_fault_case(
        ~speed=`Quick,
        "module M : + ? = {module M : {} = {let x = 1}} in 1.2 *. true",
        Copied(11, 42, 9),
      ),
      no_fault_case(
        ~speed=`Quick,
        "_b + f(a = case ^x | 1.2 => c end)",
        Copied(11, 29, 16),
      ),
      no_fault_case(
        ~speed=`Quick,
        "A>.?of_jdmt ** ? 1 end",
        Copied(0, 4, 4),
      ),
      no_fault_case(~speed=`Quick, "f(a={type t=)})", Copied(6, 11, 12)),
      no_fault_case(~speed=`Quick, "_ ==. 1.2??...^x", Cut(5, 9)),
      no_fault_case(
        ~speed=`Quick,
        "hint a test 1.2 end",
        Over(Pasted, 4, 5, "/"),
      ),
      no_fault_case(
        ~speed=`Quick,
        "test (_proof_object undefined end,eval {} in {}) end",
        Folded(9, 25, Unfold),
      ),
      no_fault_case(
        ~speed=`Quick,
        "case ??|??=>?|[]=>[] end",
        Key(13, Left),
      ),
      no_fault_case(
        ~speed=`Quick,
        "of_prop case []|L(x)(true|R(y)=>=>) end<=rec a->a end",
        Over(Typed, 8, 20, "="),
      ),
      no_fault_case(
        ~speed=`Quick,
        "of_alfa_exp case a()|L(x)=>|- true|R(y)=>|-a end end",
        Type(26, "-"),
      ),
      no_fault_case(~speed=`Quick, "1@<()>==\\?b", Cut(2, 4)),
      no_fault_case(~speed=`Quick, "??@<(). <=. _>.?", Wrap(2, 5, "[")),
      no_fault_case(~speed=`Quick, "fix c::()->/A", Type(1, "[")),
      no_fault_case(~speed=`Quick, "][", Wrap(0, 1, "[")),
      no_fault_case(~speed=`Quick, "f(a = _@<>=.{}){}", Wrap(0, 9, "(")),
      no_fault_case(~speed=`Quick, "fun x.->b", Type(7, ">")),
      no_fault_case(
        ~speed=`Quick,
        "forall []!^x->=.[[ test] end]",
        Wrap(0, 5, "{"),
      ),
      no_fault_case(
        ~speed=`Quick,
        "f(of_ctx fix (x,x)->|-[] end)",
        Wrap(18, 22, "{"),
      ),
      no_fault_case(
        ~speed=`Quick,
        "of_prop case a - a | L(x) => a==() | R(y) => !_ end end",
        Copied(34, 44, 30),
      ),
      no_fault_case(
        ~speed=`Quick,
        "case _|1undefined=>|b=>a end",
        Wrap(15, 21, "{"),
      ),
      no_fault_case(
        ~speed=`Quick,
        "{let x  1} <=. of_alfa_tpat a end",
        Over(Pasted, 7, 12, "1"),
      ),
      no_fault_case(
        ~speed=`Quick,
        "1:?  c+Int",
        Folded(2, 3, Key_beside(Right, Right)),
      ),
      no_fault_case(
        ~speed=`Quick,
        ")(::^x",
        Folded(2, 5, Key_beside(Left, Left)),
      ),
      no_fault_case(
        ~speed=`Quick,
        "?..undefined1 >. . }/ {\\",
        Folded(3, 12, Key_beside(Left, Left)),
      ),
      {
        /* The operator changes the place of the following `let`. */

        let text = "1 : {type t = Int; let x : Int} -> A";
        let i = String.index_exn(text, ';');
        edit_case(`Quick, (text, Over(Pasted, i, i + 1, "/\\")));
      },
      edit_case(`Slow, ("1 + llet x = f(1) in x", Key(5, Left))),
      /* The text read whole attaches else to if and leaves the
         derivation open. A later end must not tear the if in two. */
      edit_case(`Quick, ("if 1 a else a end", Type(5, "of_alfa_exp "))),
      edit_case(`Quick, ("let a in a)", Type(4, "("))),
      edit_case(`Quick, ("(test (if 1 then) else a) end)", Type(16, " 2"))),
      edit_case(`Quick, ("(test (if 1 then) else a) end)", Type(16, "="))),
      edit_case(`Quick, ("let x = (1 in x)", Over(Pasted, 11, 11, "+ 2 "))),
      edit_case(
        `Quick,
        ("if (a then b) else c", Over(Pasted, 6, 6, "+ d ")),
      ),
      edit_case(
        `Quick,
        ("if a then (b else c)", Over(Pasted, 13, 13, "+ d ")),
      ),
      edit_case(`Quick, ("x", Over(Pasted, 0, 0, "a\r\nb"))),
      edit_case(`Quick, ("x", Over(Pasted, 0, 0, "a #c# b"))),
      edit_case(`Quick, ("ax", Type(1, "\n"))),
      edit_case(`Quick, ("casex || 1 => 2 end", Cut(4, 7))),
      edit_case(`Quick, ("x : M.fun T -> 1", Cut(6, 10))),
      edit_case(`Quick, ("^x", Wrap(0, 1, "{"))),
      edit_case(`Quick, ("&&", Wrap(0, 1, "{"))),
    ]
    @ List.map(finished_by, ~f=finished_by_case)
    @ [
      /* What is offered for these lines ends the first with a `)`, but the one that
         is typed goes to the `(` across them. */
      finished_by_case(
        ~is_finished=false,
        ("let a = (1 + 2\nlet b = 3 in\na + b", [Type(33, ")")]),
      ),
    ]
    @ List.map(
        edits_around
        @ edits_beside_decimals
        @ edits_into_a_run
        @ edits_of_delimiters
        @ edits_of_members,
        ~f=edit_case(`Quick, _),
      )
    @ List.map(edits, ~f=edit_case(`Slow, _))
    @ List.map(edits_out_of_order, ~f=((text, edit)) =>
        no_fault_case(text, edit)
      )
    @ [
      no_fault_case(
        ~speed=`Quick,
        "of_prop consistent ~ end",
        Copied(19, 20, 18),
      ),
      no_fault_case(
        ~speed=`Quick,
        "of_jdmt matched_sum with end",
        Copied(19, 24, 19),
      ),
      keyword_deleted,
      subtracts_in_a_derivation("of_alfa_exp 1 : Int - 2 end"),
      subtracts_in_a_derivation("of_alfa_exp 1 : a - 2 end"),
    ]
    @ [projected]
    @ owed_spaces
    @ kept
    @ space_after_case
    @ single_edits
    @ tokens_as_typed
    @ [word_for_an_operator]
    @ members_with_in
    @ other_layouts
    @ action_sequences
    @ rules_outlive_their_case
    @ [wrapped_blank]
    @ digit_edits,
  ),
  (
    "Typing Order: Changed Words",
    [
      changed_case(~side=Right, `Quick, ("let x = 1 in x", "let", "le")),
      changed_case(
        `Quick,
        ("A == 1...use `a-b` in true", "1...use", "letter"),
      ),
      ...List.map(changed_words, ~f=changed_case(`Slow, _)),
    ]
    @ changed_word
    @ List.map(["matched_sum", "matched_prod", "matched_arrow"], ~f=name =>
        changed_case(
          `Quick,
          ("of_jdmt a:a+" ++ name ++ " with end", name, name ++ "s"),
        )
      )
    @ List.map(["matched_prod", "matched_arrow", "matched_sum"], ~f=name =>
        changed_case(
          `Quick,
          (
            "of_jdmt matched_prod with == " ++ name ++ " with end",
            "with",
            "types",
          ),
        )
      ),
  ),
  (
    "Typing Order: Retyping",
    List.map(retyped, ~f=text =>
      Alcotest.test_case(text, `Slow, () =>
        String.iteri(text, ~f=(i, _) => {
          List.iter(
            Util.Direction.[Left, Right],
            ~f=side => {
              let case =
                example(~side, ~retyped=i, leaf(E, text), [text], [1]);
              switch (first_disagreement(case)) {
              | None => ()
              | Some(failure) =>
                Alcotest.failf("%s: %s", show_case(case), failure)
              };
            },
          )
        })
      )
    ),
  ),
  (
    "Typing Order: Typed Last",
    List.map(typed_last, ~f=pieces => entered_case(pieces, [1, 3, 2])),
  ),
  (
    "Typing Order: Pieces In Any Order",
    QuickAndSlow.law(
      ~quick=4,
      ~count=200,
      "an annotation inside a form or projector loads and pastes as typed",
      QCheck.make(~print=snd, annotated_child),
      annotated_child_reads_as_typed,
    )
    @ List.map(
        [
          "(1 : + ?)",
          "(1 : A + B)",
          "(a:A ... b)",
          "f(1 : A + B)",
          "let x = (1 : A + B) in x",
          "^^fold(1 : A + B)",
          "(^^fold(a:A ... b))",
          "(^^fold(1 : + A))",
          "(^^table([(x = a:A ... b, y = 2)]))",
          "type A = Int in let B = 2 in let x = ^^fold(1 : A + B) in x",
        ],
        ~f=text =>
        Alcotest.test_case(
          text,
          `Quick,
          () => {
            Alcotest.(check(bool))(
              "fast reader",
              true,
              fast_reader_accepts(text),
            );
            Alcotest.(check(bool))(
              "reads_as_typed",
              true,
              reads_as_typed(text),
            );
          },
        )
      )
    @ List.map(["1.2.3", "(1.2.3, ^^probe(4))", "^^fold(1.2.3)"], ~f=text =>
        Alcotest.test_case("load and paste " ++ text, `Quick, () =>
          Alcotest.(check(bool))(
            "reads as typed",
            true,
            reads_as_typed(text),
          )
        )
      )
    @ QuickAndSlow.law(
        ~quick=6,
        ~count=120,
        "a decoration anywhere preserves the tokens on load and paste",
        QCheck.make(~print=Fn.id, decorated_numbers),
        reads_as_typed,
      )
    @ [every_operator_after_a_type]
    @ in_any_order
    @ compact_code
    @ pasted_strings
    @ List.map(
        ~f=read_at_once,
        [
          "let s = \"a (\nb\" in let x = 1 in\nlet y = 2 in s",
          {|{ let s = "a\"b"; let x = 1 }|},
          "let s = # 1 \"a\" ` in\nlet y = 2 in s",
          "1 # a \"b\n c # + \"# d\" # e",
          "(`a b` = 1, `c\n = 2) + `d",
          "\"é ^^ ⟦1⟧ \\n\" ++ \"\"",
          "# step #\xef\xb8\x8f\xe2\x83\xa31 #",
          "\"a\"\xcc\x81b\"",
          "`a`\xcc\x81b`",
          "\"a\r\xcc\x81b\" + 1",
          "#a\r\xcc\x81b# + 1",
        ],
      )
    @ [combining_in_text]
    @ List.map(
        ~f=agent_wrote,
        [
          "(1 : A + B)",
          {|"a\"b"|},
          "1 : proof_of",
          "let s = \"a\r\nb\" in s",
        ],
      ),
  ),
  ("Typing Order: Agent", agent_members @ agent_expressions @ agent_previews),
  (
    "Typing Order: Paste",
    open_quotes
    @ before_token("term", "")
    @ before_token("fragment", "let y = 2 + ")
    @ cached_copy,
  ),
  (
    "Typing Order: Touching Symbols",
    List.map(touching_symbols, ~f=has_value(~typed=true)),
  ),
  (
    "Typing Order: Strings Over Lines",
    List.map(strings_over_lines, ~f=has_value(~typed=false))
    @ strings_over_lines_in_unfinished_code,
  ),
  (
    "Typing Order: Any Order",
    any_order
    @ any_order_of_symbols
    @ [
      Alcotest.test_case("a leaf for every atomic form", `Quick, check_atoms),
    ],
  ),
  (
    "Typing Order: Known Exceptions",
    List.map(kept_partners, ~f=kept_partners_case),
  ),
];

open Haz3lcore;
open Language;
open Poly;

/* Printing puts in the parentheses that reading needs, and no others. */

let print = (e: Exp.t): Segment.t =>
  ExpToSegment.exp_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings=ExpToSegment.Settings.editable(~inline=true),
    e,
  );
let text =
  Printer.of_segment(~holes="?", ~concave_holes=Token.concave_hole_marker);

let same = (a: Exp.t, b: Exp.t): bool =>
  Test_Printed.Law.(overlooking_parens.exp(a, b));

/* Menhir gives up on some programs, which the editor's parser then reads. */
let menhir = (text: string): option(Exp.t) =>
  switch (
    Haz3lcore.FastParse.parse_program(text)
    |> MenhirParser.Conversion.Exp.of_menhir_ast
    |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh())
  ) {
  | e => Some(e)
  | exception _ => None
  };

/* A pair of parentheses in a print, with the tiles beside it, the one it stands
   in, and that one's first, which may be the `let` of an item. */
type pair = {
  inside: Segment.t,
  left: option(Tile.t),
  right: option(Tile.t),
  around: option(Tile.t),
  first: option(Tile.t),
};

/* Each pair of parentheses in a print, with the print without it. */
let rec pairs = (~around=None, seg: Segment.t): list((pair, Segment.t)) =>
  List.concat_mapi(seg, ~f=(i, piece) =>
    switch (piece) {
    | Piece.Tile(tile) =>
      let before = List.take(seg, i);
      let after = List.drop(seg, i + 1);
      let deeper =
        List.concat_mapi(tile.children, ~f=(j, child) =>
          pairs(~around=Some(tile), child)
          |> List.map(~f=((pair, without)) => {
               let children =
                 List.mapi(tile.children, ~f=(k, c) => k == j ? without : c);
               (
                 pair,
                 before
                 @ [
                   Piece.Tile({
                     ...tile,
                     children,
                   }),
                 ]
                 @ after,
               );
             })
        );
      let beside =
        List.find_map(
          ~f=
            fun
            | Piece.Tile(t) => Some(t)
            | Piece.Secondary(_)
            | Piece.Grout(_)
            | Piece.Projector(_) => None,
        );
      switch (tile.form, tile.children) {
      | (Compound(Parens), [inside]) =>
        let left = beside(List.rev(before));
        /* `test(1)`: the keyword and what follows it stay two tokens. */
        let space =
          Option.is_none(left)
            ? [Piece.Secondary(Haz3lcore.Secondary.mk_space(Id.mk()))] : [];
        [
          (
            {
              inside,
              left,
              right: beside(after),
              around,
              first: beside(seg),
            },
            before @ space @ inside @ after,
          ),
          ...deeper,
        ];
      /* No other tile is a pair of parentheses. */
      | _ => deeper
      };
    | Piece.Secondary(_)
    | Piece.Grout(_)
    | Piece.Projector(_) => []
    }
  );

module Exceptions = {
  type t = {
    name: string,
    /* A print with a pair that both parsers can do without. */
    example: string,
    excuses: pair => bool,
  };

  let is = (families: list(Form.family), sorts, tile: Tile.t): bool =>
    List.exists(families, ~f=family => tile.form == Compound(family))
    && List.mem(sorts, tile.sort, ~equal=Sort.equal);

  let has = (families, sorts, seg: Segment.t): bool =>
    List.exists(
      seg,
      ~f=
        fun
        | Piece.Tile(t) => is(families, sorts, t)
        | Piece.Secondary(_)
        | Piece.Grout(_)
        | Piece.Projector(_) => false,
    );

  let beside = (families, sorts, { left, right, _ }: pair): bool =>
    List.exists([left, right], ~f=Option.exists(~f=is(families, sorts)));

  let precedence = ({ shape, _ }: Nib.t): option(Precedence.t) =>
    switch (shape) {
    | Convex => None
    | Concave(p) => Some(p)
    };

  /* By the editor's own forms, an operand of what stands inside would go to
     the form beside it: an operator of the same precedence is met as its
     associativity says. */
  let is_looser = ({ inside, left, right, around, _ }: pair): bool => {
    let loosest =
      List.concat_map(
        inside,
        ~f=
          fun
          | Piece.Tile(t) => {
              let (l, r) = Tile.nibs(t);
              List.filter_map([l, r], ~f=precedence);
            }
          | Piece.Secondary(_)
          | Piece.Grout(_)
          | Piece.Projector(_) => [],
      )
      |> List.fold(~init=Precedence.max, ~f=Int.max);
    let before = Option.bind(left, ~f=t => precedence(snd(Tile.nibs(t))));
    let after =
      switch (right) {
      | Some(t) => precedence(fst(Tile.nibs(t)))
      /* A list's last element stands where others would before a comma. */
      | None =>
        Option.some_if(
          Option.exists(around, ~f=is([ListLit], [Exp])),
          Precedence.comma,
        )
      };
    let takes = Precedence.right_takes_operand;
    Option.exists(before, ~f=p => !takes(~left=p, ~right=loosest))
    || Option.exists(after, ~f=p => takes(~left=loosest, ~right=p));
  };

  /* As everybody writes them. */
  let tuple = {
    name: "a tuple or a labeled entry",
    example: "let (x, y) = p in x",
    excuses: ({ inside, _ }) =>
      has([Comma, TupleLabeled], [Exp, Pat, Typ], inside),
  };

  /* The printer compares a form with the one around it. It does not look at
     whether anything follows that the looser form would take in. */
  let looser = {
    name: "a looser form in a tighter one",
    example: "1 + (fun x -> x)",
    excuses: is_looser,
  };

  /* `fun f:(Int -> Int) -> f` needs them, and the printer does not know which
     binder a pattern belongs to. At the end of a signature's item it does:
     `{ let f:Int -> Int }`. */
  let annotation = {
    name: "the type of a pattern",
    example: "let f:(Int -> Int) = g in f",
    excuses: ({ left, right, first, _ }) => {
      let ends_item =
        Option.exists(first, ~f=is([SigLet], [Sig]))
        && Option.for_all(right, ~f=is([CellJoin], [Sig]));
      Option.exists(left, ~f=is([TypeAsc], [Pat])) && !ends_item;
    },
  };

  /* `A + B -> C` reads as `(A + B) -> C`, which few people would guess. */
  let sum = {
    name: "a sum type in another type",
    example: "type t = (A + B) -> C in 1",
    excuses: pair =>
      has([Plus, SumSingle], [Typ], pair.inside)
      || beside([Plus, SumSingle], [Typ], pair),
  };

  /* `x:A ... y` reads as an ascription of `A ... y`, so the printer keeps the
     parentheses of every operand. */
  let extension = {
    name: "an operand of `...`",
    example: "(x * y) ... z",
    excuses: beside([TupleExtension], [Exp]),
  };

  let all = [tuple, looser, annotation, sum, extension];

  let of_pair = (pair: pair): option(t) =>
    List.find(all, ~f=({ excuses, _ }) => excuses(pair));
};

/* The editor reads the print as the program, and so does Menhir, unless it
   gives up. */
let reads_back = (program: Exp.t): bool => {
  let printed = text(print(program));
  same(program, Test_Printed.read(printed))
  && Option.for_all(menhir(printed), ~f=same(program));
};

/* The print, read and printed again, is the same text. */
let second_print_is_the_same = (program: Exp.t): bool => {
  let printed = text(print(program));
  String.equal(printed, text(print(Test_Printed.read(printed))));
};

/* The pairs of parentheses that a print can do without: without that one pair,
   both the editor and Menhir still read it as the program. */
let needless = (program: Exp.t): list(pair) =>
  List.filter_map(
    pairs(print(program)),
    ~f=((pair, without)) => {
      let printed = text(without);
      Option.exists(menhir(printed), ~f=same(program))
      && same(program, Test_Printed.read(printed))
        ? Some(pair) : None;
    },
  );

/* A print can do without none of its parentheses, but for the exceptions. */
let each_pair_is_needed = (program: Exp.t): bool =>
  List.for_all(needless(program), ~f=pair =>
    Option.is_some(Exceptions.of_pair(pair))
  );

/* If Menhir agrees with the editor on the source, it must also read the print as that program. */
let menhir_still_reads = (source: string, program: Exp.t): bool =>
  !Option.exists(menhir(source), ~f=same(program))
  || Option.exists(menhir(text(print(program))), ~f=same(program));

let holds = (source: string, program: Exp.t): bool =>
  List.for_all(
    [
      ("reads back", reads_back),
      ("the second print is the same", second_print_is_the_same),
      ("each pair is needed", each_pair_is_needed),
      ("Menhir still reads it", menhir_still_reads(source)),
    ],
    ~f=((name, property)) =>
    property(program)
    || QCheck.Test.fail_reportf(
         "not so: %s: %s",
         name,
         text(print(program)),
       )
  );

/* Programs made of the editor's forms, each operand in parentheses, which are
   taken out of the term: the printer has to put them in. */
module Programs = {
  let sorts: list(Sort.t) = [
    Exp,
    Pat,
    Typ,
    MPat,
    Hyp,
    TPat,
    Mod,
    Sig,
    Rul,
    Label,
  ];

  let atom = (sort: Sort.t): string =>
    switch (sort) {
    | MPat => "M"
    | Rul => "x | x => y"
    | Mod => "let x = y"
    | Sig => "let x"
    | Typ => "A"
    | TPat => "a"
    /* A name, which any sort left has: here labels and expressions. */
    | _ => "x"
    };

  type form = (Form.family, Form.def);

  let forms: list(form) =
    List.filter(Form.forms, ~f=((family, { mold, _ }): form) =>
      family != Parens
      && List.for_all(
           [mold.out, ...mold.in_],
           ~f=List.mem(sorts, ~equal=Sort.equal),
         )
    );

  let of_sort = (sort: Sort.t) =>
    List.filter(forms, ~f=((_, { mold, _ })) =>
      Sort.equal(mold.out, sort)
    );

  let operands = ({ mold, _ }: Form.def): list(Sort.t) => {
    let (l, r) = mold.nibs;
    let beside = (nib: Nib.t) => nib.shape == Convex ? [] : [nib.sort];
    beside(l) @ mold.in_ @ beside(r);
  };

  /* The form with a text for each operand. */
  let fill = ({ label, mold, _ }: Form.def, texts: list(string)): string => {
    let (before, rest) =
      List.split_n(texts, fst(mold.nibs).shape == Convex ? 0 : 1);
    let (inside, after) = List.split_n(rest, List.length(mold.in_));
    before
    @ Util.Aba.join(Fn.id, Fn.id, Util.Aba.mk(label, inside))
    @ after
    |> String.concat(~sep=" ");
  };

  /* The forms that can stand as the [i]th operand. */
  let inner = ((family, _): form, i, sort: Sort.t) =>
    switch (sort) {
    /* A pattern is applied only if it is a constructor. */
    | Pat when (family == Ap || family == ApEmpty) && i == 0 => []
    /* Only an unapplied or already parameterized module name takes a
       parameter. In M:A(x) it is A that takes x, as in appliedMPat. */
    | MPat when family == Ap || family == ApEmpty || family == ApExpTyp =>
      of_sort(MPat) |> List.filter(~f=((g, _): form) => g != TypeAsc)
    /* As an entry of a sum, an application is a constructor with its
       argument, which has no parentheses around it. */
    | Typ when family == Plus || family == SumSingle =>
      of_sort(Typ) |> List.filter(~f=((g, _): form) => g != Ap)
    | Exp
    | Pat
    | Typ
    | MPat => of_sort(sort)
    /* No form of another sort holds one of these three. */
    | _ => []
    };

  /* The [i]th operand, if it is no form. */
  let plain = ((family, { mold, _ }): form, i, sort: Sort.t): string =>
    Sort.equal(mold.out, Pat) && (family == Ap || family == ApEmpty) && i == 0
      ? "C" : atom(sort);

  /* Whole programs with a text of the sort in them. */
  let around = (sort: Sort.t, t: string): list(string) =>
    switch (sort) {
    | Exp => [t]
    | Pat => [
        "let (" ++ t ++ ") = x in x",
        "fun (" ++ t ++ ") -> x",
        "type t = { let (" ++ t ++ ") } in x",
      ]
    | Typ => ["type t = (" ++ t ++ ") in x"]
    | MPat => ["module " ++ t ++ " = x in x"]
    | TPat => ["type " ++ t ++ " = A in x"]
    | Mod => ["{ " ++ t ++ " }"]
    | Sig => ["type t = { " ++ t ++ " } in x"]
    | Rul => ["case " ++ t ++ " end"]
    /* No form of [forms] is of another sort. */
    | _ => []
    };

  /* A module's name takes no parentheses: `M : A : B`. */
  let enclosed = (sort: Sort.t, text: string): string =>
    Sort.equal(sort, MPat) ? text : "(" ++ text ++ ")";

  /* An expression can also be an item of a module. */
  let item = (t: string): string => "{ (" ++ t ++ ") }";

  let atoms = ((_, def) as form: form): list(string) =>
    List.mapi(operands(def), ~f=plain(form));

  let items = (): list(string) =>
    List.map(of_sort(Exp), ~f=((_, def) as form) =>
      item(fill(def, atoms(form)))
    );

  /* Each form as each operand of each form. */
  let form_in_form = (): list(string) =>
    List.concat_map(forms, ~f=((_, def) as form) => {
      List.concat_mapi(operands(def), ~f=(i, sort) =>
        List.concat_map(
          inner(form, i, sort),
          ~f=((_, inside) as operand) => {
            let operand = enclosed(sort, fill(inside, atoms(operand)));
            atoms(form)
            |> List.mapi(~f=(j, atom) => j == i ? operand : atom)
            |> fill(def)
            |> around(def.mold.out);
          },
        )
      )
    });

  /* Put a sequence in each expression slot, also under a binding in an
     item's definition. The source brackets protect it until we print. */
  let sequence_among_items: list(string) =
    List.concat_map(forms, ~f=((_, def) as form) =>
      List.concat_mapi(operands(def), ~f=(i, sort) =>
        if (Sort.equal(sort, Exp)) {
          let text =
            atoms(form)
            |> List.mapi(~f=(j, atom) => j == i ? "(x ; x)" : atom)
            |> fill(def);
          let programs = around(def.mold.out, text);
          let expressions =
            Sort.equal(def.mold.out, Typ)
              ? [
                "let x : " ++ text ++ " = y in x",
                "module M : " ++ text ++ " = N in M",
                ...programs,
              ]
              : programs;
          List.concat_map(expressions, ~f=e =>
            [
              item(e),
              "{ let x = (" ++ e ++ ") }",
              "{ let y = (let x = () in " ++ e ++ ") }",
              "{ module M = (" ++ e ++ ") }",
            ]
          );
        } else {
          [];
        }
      )
    );

  /* Forms in forms in forms. */
  let nested: QCheck.Gen.t(string) = {
    open QCheck.Gen;
    let rec nest = (depth, (_, def) as form) =>
      List.mapi(operands(def), ~f=(i, sort) =>
        switch (inner(form, i, sort)) {
        | [_, ..._] as forms when depth > 0 =>
          oneof_weighted([
            (1, return(plain(form, i, sort))),
            (
              2,
              map(enclosed(sort), oneof_list(forms) >>= nest(depth - 1)),
            ),
          ])
        | _ => return(plain(form, i, sort))
        }
      )
      |> flatten_list
      |> map(fill(def));
    oneof_list(forms)
    >>= (
      ((_, def) as form: form) =>
        nest(3, form)
        >>= (
          t =>
            oneof_list(
              around(def.mold.out, t)
              @ (Sort.equal(def.mold.out, Exp) ? [item(t)] : []),
            )
        )
    );
  };

  let sample =
    QCheck.Gen.oneof_weighted([
      (9, nested),
      (1, QCheck.Gen.oneof_list(sequence_among_items)),
    ]);

  let read = (text: string): Exp.t =>
    Test_Menhir.strip_wrap(AtOnce.exp(text));
};

let prints_as = ((source, printed)) =>
  Alcotest.(
    check(string, source, printed, text(print(Programs.read(source))))
  );

/* Prints that were wrong, and one for each way of grouping: by precedence, to
   the left, to the right. */
let examples = [
  ("type t = ((A .. x) . x) in x", "type t = A..x.x in x"),
  ("type t = ((rec a -> A) . x) in x", "type t = (rec a -> A).x in x"),
  ("type t = ((+ A) @< (A, A) >) in x", "type t = (+ A)@<(A, A)> in x"),
  ("type t = ((A -> B)@<T>) in x", "type t = (A -> B)@<T> in x"),
  ("type t = (F@<A>)@<B> in x", "type t = F@<A>@<B> in x"),
  ("(x * y) + z", "x * y + z"),
  ("x * (y + z)", "x * (y + z)"),
  ("(x - y) - z", "x - y - z"),
  ("x - (y - z)", "x - (y - z)"),
  ("x :: (y :: z)", "x:: y:: z"),
  ("(x :: y) :: z", "(x:: y):: z"),
  ("(x @ y) ++ z", "(x @ y) ++ z"),
  ("! (x * y)", "! (x * y)"),
  ("fun x -> (fun y -> x)", "fun x -> fun y -> x"),
  ("type t = A -> (B -> C) in 1", "type t = A -> B -> C in 1"),
  ("type t = (A -> B) -> C in 1", "type t = (A -> B) -> C in 1"),
  ("type t = A ... (B ... C) in 1", "type t = A ... B ... C in 1"),
  ("type t = (A ... B) ... C in 1", "type t = (A ... B) ... C in 1"),
  (
    "type t = ((poly a -> a), (rec b -> b)) in 1",
    "type t = (poly a -> a, rec b -> b) in 1",
  ),
  ("module M : { let x : Int } = N in M", "module M:{ let x:Int } = N in M"),
  ("module M : N.T = N in M", "module M:N.T = N in M"),
  ("module M : A -> B = N in M", "module M:A -> B = N in M"),
  ("module M : (+ A + B) = N in M", "module M:(+ A + B) = N in M"),
  (
    "module M : (rec a -> a) : B = N in M",
    "module M:(rec a -> a):B = N in M",
  ),
  ("{ module M : T(Int) = N }", "{ module M:T(Int) = N }"),
  (
    "type t = { let (x :: (xs : (A -> B))) } in x",
    "type t = { let x:: xs:A -> B } in x",
  ),
  (
    "type t = { let (x :: (y :: (xs : (rec a -> A)))); let z } in x",
    "type t = { let x:: y:: (xs:rec a -> A); let z } in x",
  ),
  (
    "type t = { let (x :: (xs : (poly u -> A))) } in x",
    "type t = { let x:: (xs:poly u -> A) } in x",
  ),
  /* A further ascription ends the preceding one, also in a signature. */
  (
    "type t = { module M : A : (abs a -> A) : A } in x",
    "type t = { module M:A:(abs a -> A):A } in x",
  ),
  (
    "type t = { module M : A : (A + A) : (rec a -> (+ A)) } in x",
    "type t = { module M:A:(A + A):rec a -> (+ A) } in x",
  ),
  (
    "type t = { let f : (A -> B); module M : N.T } in 1",
    "type t = { let f:A -> B; module M:N.T } in 1",
  ),
  (
    "type t = { let x : (A ⧖ B); module M : (A ⧖ B) } in 1",
    "type t = { let x:(A ⧖B); module M:(A ⧖B) } in 1",
  ),
  ("hint x test true end", "hint x test true end"),
  ({|hint "a" ++ "b" test true end|}, {|hint "a" ++ "b" test true end|}),
  (
    "hint (1 + test true end) test true end",
    "hint (1 + test true end) test true end",
  ),
  (
    "hint [test true end] test true end",
    "hint [test true end] test true end",
  ),
  ("fun x : (M.T) -> x", "fun x:M.T -> x"),
  ("fun x : (A -> B) -> x", "fun x:(A -> B) -> x"),
  ("{ type t = (A + B) }", "{ type t = A + B }"),
  ("{ let x = (let y = 1 in y) }", "{ let x = let y = 1 in y }"),
  ("{ let y = (f(test x; true end)) }", "{ let y = f(test x; true end) }"),
  (
    "{ let y = (test x; true end + x) }",
    "{ let y = (test x; true end + x) }",
  ),
  ("{ (x:A) }", "{ x:A }"),
  (
    "{ let y = (let x = () in test x; true end) }",
    "{ let y = (let x = () in test x; true end) }",
  ),
  (
    "{ let y = (let x = () in if x then x; true else x) }",
    "{ let y = (let x = () in if x then x; true else x) }",
  ),
  ("{ (let y = 1 in y) }", "{ (let y = 1 in y) }"),
  ("{ let y = (let x = (1; 2) in x) }", "{ let y = (let x = 1; 2 in x) }"),
  (
    "{ module M = (let x = (1; 2) in x) }",
    "{ module M = (let x = 1; 2 in x) }",
  ),
  (
    "{ let y = (module M = (x; y) in x) }",
    "{ let y = (module M = x; y in x) }",
  ),
  ("type t = (A -> B) ... C in 1", "type t = A -> B ... C in 1"),
  ("(x.a).b", "x.a.b"),
  ("- (- x)", "- - x"),
  ("case x | y => (let z = 1 in z) end", "case x | y => let z = 1 in z end"),
];

let is_read_by_menhir = program =>
  Option.is_some(menhir(text(print(program))));

/* Of the prints that Menhir reads too: how many pairs are needed, and how many
   each exception excuses. */
let counts = (programs: list(Exp.t)): list((string, int)) => {
  let (compared, not_compared) =
    List.partition_tf(programs, ~f=is_read_by_menhir);
  let all_pairs = List.concat_map(compared, ~f=p => pairs(print(p)));
  let not_needed = List.concat_map(compared, ~f=needless);
  let used = List.filter_map(not_needed, ~f=Exceptions.of_pair);
  [
    ("prints compared", List.length(compared)),
    ("prints that Menhir gives up on", List.length(not_compared)),
    ("pairs needed", List.length(all_pairs) - List.length(not_needed)),
    ...List.map(Exceptions.all, ~f=({ name, _ }) =>
         (
           name,
           List.count(used, ~f=(e: Exceptions.t) =>
             String.equal(e.name, name)
           ),
         )
       ),
  ];
};

let read_by_menhir =
  QuickAndSlow.aim(~minimum=700, "programs that Menhir reads too");

let tests = (
  "ExpToSegment: Parentheses",
  [
    Alcotest.test_case("a unit after a module annotation", `Quick, () =>
      List.iter(
        [
          "module M:A () = x in x",
          "{ module M:(A -> A) () = x }",
          "type t = { module M:A ()(x) } in x",
        ],
        ~f=src =>
        ignore(holds(src, Programs.read(src)))
      )
    ),
    Alcotest.test_case("examples", `Quick, () =>
      List.iter(examples, ~f=prints_as)
    ),
    Alcotest.test_case(
      "Only a visible sequence needs a pair around the item",
      `Quick,
      () => {
        let program = Programs.read("{ let y = (case x | x => x; y end) }");
        let settings = ExpToSegment.Settings.editable(~inline=true);
        let render = settings =>
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings,
            program,
          );
        let folded =
          render({
            ...settings,
            fold_case_clauses: true,
          });
        let structural =
          render({
            ...settings,
            parenthesization: Structural,
          });
        let shown = print(program);
        Alcotest.(
          check(int, "open clause", 1, List.length(pairs(shown)));
          check(int, "folded clause", 0, List.length(pairs(folded)));
          check(int, "structural print", 0, List.length(pairs(structural)));
          check(
            list(string),
            "stable tile ids",
            Test_ExpToSegment.tile_ids(shown),
            Test_ExpToSegment.tile_ids(print(program)),
          );
        );
      },
    ),
    Alcotest.test_case("each exception's example needs it", `Quick, () =>
      List.iter(
        Exceptions.all,
        ~f=({ name, example, _ }) => {
          let program = Programs.read(example);
          Alcotest.(check(string, name, example, text(print(program))));
          Alcotest.(
            check(
              list(string),
              example,
              [name],
              List.filter_map(needless(program), ~f=Exceptions.of_pair)
              |> List.map(~f=({ name, _ }: Exceptions.t) => name),
            )
          );
        },
      )
    ),
    Alcotest.test_case("a sequence in each form among items", `Slow, () =>
      List.iter(Programs.sequence_among_items, ~f=source =>
        ignore(holds(source, Programs.read(source)))
      )
    ),
    Alcotest.test_case(
      "each form as each operand of each form",
      `Slow,
      () => {
        let programs =
          List.map(Programs.(items() @ form_in_form()), ~f=source =>
            (source, Programs.read(source))
          );
        List.iter(programs, ~f=((source, program)) =>
          ignore(holds(source, program))
        );
        /* A change here is a print with more or fewer needless parentheses. */
        Alcotest.(
          check(
            list(pair(string, int)),
            "counts",
            [
              ("prints compared", 6775),
              ("prints that Menhir gives up on", 449),
              /* Both readers now keep the inner sum in + + A, so the pair
                 in + (+ A) counts under the sum exception. */
              ("pairs needed", 2233),
              ("a tuple or a labeled entry", 95),
              ("a looser form in a tighter one", 558),
              ("the type of a pattern", 3),
              ("a sum type in another type", 19),
              ("an operand of `...`", 29),
            ],
            counts(List.map(programs, ~f=snd)),
          )
        );
      },
    ),
    ...QuickAndSlow.law(
         ~quick=20,
         ~count=1000,
         ~aims=[read_by_menhir],
         "Printing adds the parentheses that reading needs, and no others",
         QCheck.make(~print=Fn.id, Programs.sample),
         source => {
           let program = Programs.read(source);
           if (is_read_by_menhir(program)) {
             QuickAndSlow.reach(read_by_menhir);
           };
           holds(source, program);
         },
       ),
  ],
);

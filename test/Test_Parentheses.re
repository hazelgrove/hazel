open Haz3lcore;
open Language;
open Poly;

/* Printing puts in the parentheses that reading needs, and no others. */

let print = (e: Exp.t): Segment.t =>
  ExpToSegment.exp_to_segment(
    ~settings=ExpToSegment.Settings.editable(~inline=true),
    e,
  );
let text = Printer.of_segment(~holes="?");

let same = (a: Exp.t, b: Exp.t): bool =>
  Test_Printed.Law.(
    overlooking_parens.exp(entries_in_order(a), entries_in_order(b))
  );

/* Menhir gives up on some programs, which the editor's parser then reads. */
let menhir = (text: string): option(Exp.t) =>
  switch (
    MenhirParser.Interface.parse_program(text)
    |> MenhirParser.Conversion.Exp.of_menhir_ast
    |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh())
  ) {
  | e => Some(e)
  | exception _ => None
  };

/* A pair of parentheses in a print, with the tiles beside it and the one it
   stands in. */
type pair = {
  inside: Segment.t,
  left: option(Tile.t),
  right: option(Tile.t),
  around: option(Tile.t),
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
        /* `proof_of(1)`: the keyword and what follows it stay two tokens. */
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
  let is_looser = ({ inside, left, right, around }: pair): bool => {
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

  let all = [
    {
      /* As everybody writes them. */

      name: "a tuple or a labeled entry",
      example: "let (x, y) = p in x",
      excuses: ({ inside, _ }) =>
        has([Comma, TupleLabeled], [Exp, Pat, Typ], inside),
    },
    {
      /* The printer compares a form with the one around it. It does not look at
         whether anything follows that the looser form would take in. */

      name: "a looser form in a tighter one",
      example: "1 + (fun x -> x)",
      excuses: is_looser,
    },
    {
      /* `fun f:(Int -> Int) -> f` needs them, and the printer does not know which
         binder a pattern belongs to. */

      name: "the type of a pattern",
      example: "let f:(Int -> Int) = g in f",
      excuses: ({ left, _ }) =>
        Option.exists(left, ~f=is([TypeAsc], [Pat])),
    },
    {
      /* `A + B -> C` reads as `(A + B) -> C`, which few people would guess. */

      name: "a sum type in another type",
      example: "type t = (A + B) -> C in 1",
      excuses: pair =>
        has([Plus, SumSingle], [Typ], pair.inside)
        || beside([Plus, SumSingle], [Typ], pair),
    },
    {
      /* `x:A ... y` reads as an ascription of `A ... y`. */

      name: "an operand of `...`",
      example: "(x * y) ... z",
      excuses: beside([TupleExtension], [Exp]),
    },
  ];

  let of_pair = (pair: pair): option(t) =>
    List.find(all, ~f=({ excuses, _ }) => excuses(pair));
};

/* The editor reads the print as the program, and so does Menhir, unless it
   gives up. */
let reads_back = (program: Exp.t): bool => {
  let printed = text(print(program));
  same(program, AtOnce.exp(printed))
  && Option.for_all(menhir(printed), ~f=same(program));
};

/* The print, read and printed again, is the same text. */
let second_print_is_the_same = (program: Exp.t): bool => {
  let printed = text(print(program));
  String.equal(printed, text(print(AtOnce.exp(printed))));
};

/* The pairs of parentheses that a print can do without: without that one pair,
   both the editor and Menhir still read it as the program. */
let needless = (program: Exp.t): list(pair) =>
  List.filter_map(
    pairs(print(program)),
    ~f=((pair, without)) => {
      let printed = text(without);
      Option.exists(menhir(printed), ~f=same(program))
      && same(program, AtOnce.exp(printed))
        ? Some(pair) : None;
    },
  );

/* A print can do without none of its parentheses, but for the exceptions. */
let each_pair_is_needed = (program: Exp.t): bool =>
  List.for_all(needless(program), ~f=pair =>
    Option.is_some(Exceptions.of_pair(pair))
  );

let holds = (program: Exp.t): bool =>
  List.for_all(
    [
      ("reads back", reads_back),
      ("the second print is the same", second_print_is_the_same),
      ("each pair is needed", each_pair_is_needed),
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

  /* What can stand as the [i]th operand, in parentheses. */
  let inner = ((family, _): form, i, sort: Sort.t) =>
    switch (sort) {
    /* A pattern is applied only if it is a constructor. */
    | Pat when (family == Ap || family == ApEmpty) && i == 0 => []
    /* As an entry of a sum, an application is a constructor with its
       argument, which has no parentheses around it. */
    | Typ when family == Plus || family == SumSingle =>
      of_sort(Typ) |> List.filter(~f=((g, _): form) => g != Ap)
    | Exp
    | Pat
    | Typ => of_sort(sort)
    /* No parentheses at the other sorts. */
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
    | Pat => ["let (" ++ t ++ ") = x in x", "fun (" ++ t ++ ") -> x"]
    | Typ => ["type t = (" ++ t ++ ") in x"]
    | MPat => ["module " ++ t ++ " = x in x"]
    | TPat => ["type " ++ t ++ " = A in x"]
    | Mod => ["{ " ++ t ++ " }"]
    | Sig => ["type t = { " ++ t ++ " } in x"]
    | Rul => ["case " ++ t ++ " end"]
    | _ => []
    };

  let parens = text => "(" ++ text ++ ")";

  /* Each form as each operand of each form. */
  let form_in_form = (): list(string) =>
    List.concat_map(
      forms,
      ~f=((_, def) as form) => {
        let atoms = ((_, def) as form) =>
          List.mapi(operands(def), ~f=plain(form));
        List.concat_mapi(operands(def), ~f=(i, sort) =>
          List.concat_map(
            inner(form, i, sort),
            ~f=((_, inside) as operand) => {
              let operand = parens(fill(inside, atoms(operand)));
              atoms(form)
              |> List.mapi(~f=(j, atom) => j == i ? operand : atom)
              |> fill(def)
              |> around(def.mold.out);
            },
          )
        );
      },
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
            (2, map(parens, oneof_list(forms) >>= nest(depth - 1))),
          ])
        | _ => return(plain(form, i, sort))
        }
      )
      |> flatten_list
      |> map(fill(def));
    oneof_list(forms)
    >>= (
      ((_, def) as form: form) =>
        nest(3, form) >>= (t => oneof_list(around(def.mold.out, t)))
    );
  };

  let read = (text: string): Exp.t =>
    Test_Menhir.strip_wrap(AtOnce.exp(text));
};

let prints_as = ((source, printed)) =>
  Alcotest.(
    check(string, source, printed, text(print(Programs.read(source))))
  );

/* What this law found, or was reported. */
let found = [
  ("module M : { let x : Int } = N in M", "module M:{ let x:Int } = N in M"),
  ("module M : N.T = N in M", "module M:N.T = N in M"),
  ("module M : A -> B = N in M", "module M:A -> B = N in M"),
  ("module M : (+ A + B) = N in M", "module M:(+ A + B) = N in M"),
  (
    "module M : (rec a -> a) : B = N in M",
    "module M:(rec a -> a):B = N in M",
  ),
  ("{ module M : T(Int) = N }", "{ module M:T(Int) = N }"),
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
  ("{ (let y = 1 in y) }", "{ (let y = 1 in y) }"),
  ("type t = (A -> B) ... C in 1", "type t = A -> B ... C in 1"),
  ("(x.a).b", "x.a.b"),
  ("- (- x)", "- - x"),
  ("case x | y => (let z = 1 in z) end", "case x | y => let z = 1 in z end"),
];

let excused_in = (programs: list(Exp.t)): list((string, int)) => {
  let names =
    List.concat_map(programs, ~f=needless)
    |> List.filter_map(~f=Exceptions.of_pair)
    |> List.map(~f=({ name, _ }: Exceptions.t) => name);
  List.map(Exceptions.all, ~f=({ name, _ }) =>
    (name, List.count(names, ~f=String.equal(name)))
  );
};

let read_by_menhir =
  QuickAndSlow.aim(~minimum=700, "programs that Menhir reads too");

let tests = (
  "ExpToSegment: Parentheses",
  [
    Alcotest.test_case("prints that had too many or too few", `Quick, () =>
      List.iter(found, ~f=prints_as)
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
    Alcotest.test_case(
      "each form as each operand of each form",
      `Slow,
      () => {
        let programs = List.map(Programs.form_in_form(), ~f=Programs.read);
        List.iter(programs, ~f=program => ignore(holds(program)));
        /* A change here is a print with more or fewer needless parentheses. */
        Alcotest.(
          check(
            list(pair(string, int)),
            "excused",
            [
              ("a tuple or a labeled entry", 50),
              ("a looser form in a tighter one", 555),
              ("the type of a pattern", 3),
              ("a sum type in another type", 17),
              ("an operand of `...`", 29),
            ],
            excused_in(programs),
          )
        );
      },
    ),
    ...QuickAndSlow.law(
         ~quick=20,
         ~count=1000,
         ~aims=[read_by_menhir],
         "Printing adds the parentheses that reading needs, and no others",
         QCheck.make(~print=Fn.id, Programs.nested),
         source => {
           let program = Programs.read(source);
           if (Option.is_some(menhir(text(print(program))))) {
             QuickAndSlow.reach(read_by_menhir);
           };
           holds(program);
         },
       ),
  ],
);

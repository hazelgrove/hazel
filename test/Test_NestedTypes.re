/* Types that use themselves at a larger argument, `type Nest(T) = + End(T) +
   More(Nest((T, T)))`. Checking and running a program with one takes time by its
   length, but the type at the end of 20 `More`s is a graph of 20 objects that
   written out has a million parts. So whatever shows such a type cuts it first
   (Typ.cut_to_show), and whatever else goes through it takes each object once. */
open Alcotest;
open Haz3lcore;
open Language;

type family = {
  name: string,
  def: string,
  /* A value of the type [n] levels deep around an expression. */
  annotation: string,
  value: (int, string) => string,
};

let around = (n, before, after, inner) =>
  String.concat(List.init(n, ~f=_ => before))
  ++ inner
  ++ String.concat(List.init(n, ~f=_ => after));

let nest = {
  name: "Nest",
  def: "type Nest(T) = + End(T) + More(Nest((T, T))) in ",
  annotation: "Nest(Int)",
  value: (n, inner) => around(n, "More(", ")", inner),
};
/* Which constructor is written first is to change no answer and no time. */
let nest_last = {
  ...nest,
  name: "Nest, End last",
  def: "type Nest(T) = + More(Nest((T, T))) + End(T) in ",
};
let families = [
  nest,
  nest_last,
  {
    name: "Stuff",
    def: "type Stuff(T) = + Value(T) + Nested(Stuff(Stuff(T))) in ",
    annotation: "Stuff(Int)",
    value: (n, inner) => around(n, "Nested(", ")", inner),
  },
  {
    name: "A and B",
    def:
      "type A(T) = + A1((rec B -> abs U -> + B1(U) + B2(A(B(U))))(T)) "
      ++ "+ A2((rec B -> abs U -> + B1(U) + B2(A(B(U))))(Option(T))) in ",
    annotation: "A(Int)",
    value: (n, inner) => around(n, "A1(B2(", "))", inner),
  },
  {
    name: "Labeled",
    def: "type Lab(T) = + End(T) + More(Lab((a=T, ?=T))) in ",
    annotation: "Lab(Int)",
    value: (n, inner) => around(n, "More(", ")", inner),
  },
  {
    /* Each argument holds both of the level before, so no tuple does. */

    name: "Two",
    def:
      "type P(A, B) = + L(A) + R(B) + S(P(A, B)) in "
      ++ "type Two(A, B) = + E(A) + M(Two(P(A, B), P(A, B))) in ",
    annotation: "Two(Int, Bool)",
    value: (n, inner) => around(n, "M(", ")", inner),
  },
];
/* As Two, with one of the two arguments under a binder or in a signature: each
   level is in two scopes, and it means the same in both. Statics names a binder
   apart each time it reads a type, so what has the statics of a value is only for
   the signature. */
let (under_binders, in_a_signature) =
  List.map(
    [
      ("under a poly", "poly c -> B"),
      ("under a rec", "rec c -> + N + C(c, B)"),
      ("in a signature", "{ type U = Int; let y : (U, B) }"),
      ("in a signature's type", "{ type U = (Int, B); let y : U }"),
      ("in a signature's module", "{ module N : { let y : B } }"),
    ],
    ~f=((where, right)) =>
    {
      name: "Two, one " ++ where,
      def:
        "type P(A, B) = + L(A) + R("
        ++ right
        ++ ") in type Two(A, B) = + E(A) + M(Two(P(A, B), P(A, B))) in ",
      annotation: "Two(Int, Bool)",
      value: (n, inner) => around(n, "M(", ")", inner),
    }
  )
  |> List.split_n(_, 2);

let program = (~body="x", { def, annotation, value, _ }, inner, n) =>
  def
  ++ "let x : "
  ++ annotation
  ++ " = "
  ++ value(n, inner)
  ++ " in "
  ++ body;

let parse = Test_Statics_ParameterizedTypes.parse_menhir_exp;
let statics = src => StandaloneProgram.statics_and_elab(parse(src));
let evaluate = elab => fst(Evaluator.evaluate(~env=Builtins.env_init, elab));

let hole_in = (infos: Statics.Map.t): Info.exp =>
  Id.Map.data(infos)
  |> List.find_map(
       ~f=
         fun
         | Info.InfoExp({ user_term: { term: EmptyHole, _ }, _ } as info) =>
           Some(info)
         | InfoExp(_)
         | InfoDrv(_)
         | InfoPat(_)
         | InfoTyp(_)
         | InfoTPat(_)
         | InfoMod(_)
         | InfoSig(_)
         | InfoHyp(_)
         | InfoMPat(_)
         | InfoLabel(_)
         | Secondary(_) => None,
     )
  |> Option.value_exn;
/* What the hole in the program is expected to be. */
let hole = (family, n): Info.exp =>
  hole_in(fst(statics(program(family, "?", n))));
let hole_type = (family, n) => hole(family, n).ana;

let text = Printer.of_segment(~holes="?");
let inline =
  ProjectorInfo.seg_settings(~show_implicit_quantifiers=true, ~inline=true);

let result = (~cut_types=true, family, n) => {
  let (_, elab) = statics(program(family, "?", n));
  ExpToSegment.exp_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings={
      ...ExpToSegment.Settings.editable(~inline=true),
      cut_types,
    },
    evaluate(elab),
  )
  |> text;
};

/* Each place that did not end at 20 levels, and what it shows. */
let places: list((string, (family, int) => string)) = [
  ("the result of a program", (family, n) => result(family, n)),
  (
    "a name for a type",
    (family, n) => Typ.pretty_print(hole_type(family, n)),
  ),
  (
    "the inspector",
    (family, n) => {
      let { ana, ctx, _ }: Info.exp = hole(family, n);
      TypToSegment.typ_to_segment_shown(
        ~settings=inline,
        ~show=Typ.show_vars_in(~ctx, [ana]),
        ana,
      )
      |> fst
      |> text;
    },
  ),
  (
    "an error message",
    (family, n) =>
      ErrorPrint.all(fst(statics(program(family, "fun y -> y", n))))
      |> String.concat(~sep="\n"),
  ),
  (
    "the type of a probe's samples",
    (family, n) => {
      let (samples, ctx) =
        Test_DynamicTypInfer.first_probe_samples_and_ctx(
          program(~body="^^probe(x)", family, "?", n),
        );
      DynamicTypInfer.dynamic_typ_of_samples(~ctx, samples)
      |> Option.value_map(~default="", ~f=Typ.pretty_print);
    },
  ),
  (
    "what of a type another does not account for",
    (family, n) => {
      let { ana, ctx, _ }: Info.exp = hole(family, n);
      let (segment, ids) =
        Test_TypToSegment.shown_diff(
          ~settings=inline,
          ~ctx,
          ~against=ana,
          Typ.all_ids_temp(ana),
        );
      check(int, "nothing", 0, List.length(Id.Set.to_list(ids)));
      text(segment);
    },
  ),
];

/* 30 levels written out are a billion parts, so a place that does not cut the
   type, or goes through all it is, does not end. */
let deep = {
  let at = (family, (place, show)) =>
    test_case(
      "30 levels of " ++ family.name ++ ": " ++ place,
      `Quick,
      () => {
        let length = String.length(show(family, 30));
        check(
          bool,
          Printf.sprintf("%d characters", length),
          true,
          0 < length && length < 3000,
        );
      },
    );
  List.map(places, ~f=at(nest)) @ [at(nest_last, List.hd_exn(places))];
};

/* A meet of two such types looks into `End` before `More`, whichever is written
   first: `End` tells two types apart at once, and `More` only after as many
   calls as a meet follows. */
let orders =
  test_case(
    "a meet takes as long with the constructors in either order",
    `Quick,
    () => {
      let def = (~end_last, name, end_, more) => {
        let entries = [
          Printf.sprintf("+ End(%s)", end_),
          Printf.sprintf("+ More(%s(%s))", name, more),
        ];
        Printf.sprintf(
          "type %s(T) = %s in ",
          name,
          String.concat(~sep=" ", end_last ? List.rev(entries) : entries),
        );
      };
      let arg = around(20, "D(", ")", "Int");
      /* Whether Nest and Other meet, and the types looked at for it. */
      let meets = (~end_last, ~other_last, end_, more) => {
        let src =
          "type D(T) = (T, T) in "
          ++ def(~end_last, "Nest", "T", "(T, T)")
          ++ def(~end_last=other_last, "Other", end_, more)
          ++ Printf.sprintf(
               "let x : Nest(%s) -> Other(%s) = ? in x",
               arg,
               arg,
             );
        let { ana, ctx, _ }: Info.exp = hole_in(fst(statics(src)));
        switch (Typ.written_term(ana)) {
        | Arrow(nest, other) =>
          let before = TypWalk.work^;
          let met = Option.is_some(Typ.meet(ctx, nest, other));
          (met, TypWalk.work^ - before);
        /* The program annotates a function. */
        | _ => fail("no function")
        };
      };
      List.iter(
        [
          ("the same", "T", "(T, T)", true),
          ("another End", "[T]", "(T, T)", false),
          ("another More", "T", "(T, Int)", false),
        ],
        ~f=((name, end_, more, expected)) => {
          let (met, work) =
            meets(~end_last=false, ~other_last=false, end_, more);
          check(bool, name, expected, met);
          List.iter(
            [(true, true), (true, false), (false, true)],
            ~f=((end_last, other_last)) => {
              let (met, work') = meets(~end_last, ~other_last, end_, more);
              check(bool, name ++ ", in another order", expected, met);
              check(
                bool,
                Printf.sprintf("%s: %d types, then %d", name, work, work'),
                true,
                work' <= 2 * work && work <= 2 * work',
              );
            },
          );
        },
      );
    },
  );

/* Each type names the one before twice, and of the two innermost each says what the
   other leaves open. So their meet is made of the parts, down to the last. */
let doubled_names =
  test_case(
    "the meet of two types that name others twice has each part once",
    `Quick,
    () => {
      let objects = n => {
        let level = i =>
          List.map(["A", "B"], ~f=x =>
            Printf.sprintf(
              "type %s%d = + L(%s%d) + R(%s%d) in ",
              x,
              i,
              x,
              i - 1,
              x,
              i - 1,
            )
          );
        let { ana, ctx, _ }: Info.exp =
          hole_in(
            fst(
              statics(
                "type A0 = + X(?) + Y(Int) in type B0 = + X(Int) + Y(?) in "
                ++ String.concat(
                     List.concat_map(List.init(n, ~f=Int.succ), ~f=level),
                   )
                ++ Printf.sprintf("let x : A%d -> B%d = ? in x", n, n),
              ),
            ),
          );
        switch (Typ.written_term(ana)) {
        | Arrow(a, b) =>
          let met = Typ.meet(ctx, a, b) |> Option.value_exn;
          let count = ref(0);
          TypWalk.each(_ => incr(count), met);
          count^;
        /* The program annotates a function. */
        | _ => fail("no function")
        };
      };
      let (once, twice) = (objects(6), objects(12));
      check(
        bool,
        Printf.sprintf("objects: %d, then %d", once, twice),
        true,
        twice <= 3 * once,
      );
    },
  );

/* The nodes built, the types looked at and the characters written, at [n] levels
   and at twice as many. Place by place, 16 levels are 256 times 8. */
let growth = {
  let at = (places, family) =>
    List.map(places, ~f=((place, show)) =>
      test_case(
        family.name ++ ": " ++ place,
        `Slow,
        () => {
          let work = n => {
            let before = IdTagged.built^ + TypWalk.work^;
            let shown = show(family, n);
            check(bool, "shows something", false, String.is_empty(shown));
            (
              IdTagged.built^ + TypWalk.work^ - before + String.length(shown),
              String.length(shown),
            );
          };
          let (once, shown_once) = work(8);
          let (twice, shown_twice) = work(16);
          check(
            bool,
            Printf.sprintf("work: %d, then %d", once, twice),
            true,
            twice <= 5 * once,
          );
          check(
            bool,
            Printf.sprintf("text: %d, then %d", shown_once, shown_twice),
            true,
            shown_twice <= 3 * shown_once + 1000,
          );
        },
      )
    );
  List.concat_map(families, ~f=at(places))
  @ List.concat_map(under_binders, ~f=at([List.hd_exn(places)]))
  @ List.concat_map(in_a_signature, ~f=at(places));
};

let t: Typ.term => Typ.t = Typ.fresh;
let int_ty = () => t(Atom(Int));
let bool_ty = () => t(Atom(Bool));

let tuple = tys => t(Prod(List.map(tys, ~f=ty => Grammar.Unlabeled(ty))));
let labeled = (label: Label.term, ty): TupleEntry.t(Typ.t) =>
  Labeled(IdTagged.IdTag.fresh(), IdTagged.fresh(label), ty);

/* `((Int, Int), (Int, Int))`, of [n] objects. */
let doubled_by = (tuple, n, leaf) =>
  List.fold(List.init(n, ~f=Fn.id), ~init=leaf, ~f=(ty, level) =>
    tuple(level, ty)
  );
let doubled = (~tuple=(_, ty) => tuple([ty, ty]), n, leaf) =>
  doubled_by(tuple, n, leaf);
/* The same with labels, `(a=…, ?=…)`, where [label] gives the first one of each
   level, from the inside. */
let doubled_labeled = (~label=_ => "a", n, leaf) =>
  doubled(
    ~tuple=
      (level, ty) =>
        t(
          Prod([
            labeled(Label(label(level)), ty),
            labeled(EmptyHole, ty),
          ]),
        ),
    n,
    leaf,
  );

let written = n =>
  "("
  ++ String.concat(
       ~sep=", ",
       List.init(n, ~f=_ => "[Int] -> [String] -> Bool"),
     )
  ++ ")";
let is_cut = String.is_substring(~substring="…");

let cuts = [
  test_case("what is cut is `…`, at one depth", `Quick, () =>
    check(
      string,
      "6 levels are 127 parts",
      Typ.pretty_print(doubled(6, t(Var(TyVar.of_written("…"))))),
      Typ.pretty_print(doubled(10, int_ty())),
    )
  ),
  test_case(
    "a labeled tuple is cut as one without labels, and keeps those it shows",
    `Quick,
    () => {
      let shown =
        Typ.pretty_print(
          doubled_labeled(6, t(Var(TyVar.of_written("…")))),
        );
      check(
        string,
        "6 levels",
        shown,
        Typ.pretty_print(doubled_labeled(10, int_ty())),
      );
      check(
        string,
        "as a segment",
        shown,
        text(
          TypToSegment.typ_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=inline,
            doubled_labeled(10, int_ty()),
          ),
        ),
      );
    },
  ),
  /* 100 functions of 7 parts each. */
  test_case(
    "a long written type loads and is shown whole",
    `Quick,
    () => {
      let ty = written(100);
      let src = "let f : " ++ ty ++ " = ? in f";
      let segment =
        FastParse.of_text(~root=Exp, src)
        |> Option.value_exn(~message="load");
      check(string, "loaded", src, text(segment));
      let (info_map, elab) = statics(src);
      let info = hole_in(info_map);
      check(string, "printed", ty, Typ.pretty_print(info.ana));
      check(
        string,
        "as a segment",
        ty,
        text(
          TypToSegment.typ_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=inline,
            info.ana,
          ),
        ),
      );
      check(
        bool,
        "in a result",
        true,
        String.is_substring(
          ~substring=ty,
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings={
              ...ExpToSegment.Settings.editable(~inline=true),
              cut_types: true,
            },
            evaluate(elab),
          )
          |> text,
        ),
      );
      check(
        bool,
        "with one object in two places",
        false,
        is_cut(Typ.pretty_print(t(Arrow(info.ana, info.ana)))),
      );
    },
  ),
  /* 41 parts, and 320 parens around one object. */
  test_case(
    "parens are no part of a type's length",
    `Quick,
    () => {
      let in_parens =
        List.fold(List.init(8, ~f=Fn.id), ~init=int_ty(), ~f=(ty, _) =>
          t(Parens(ty))
        );
      check(
        bool,
        "shown whole",
        false,
        is_cut(Typ.pretty_print(tuple(List.init(40, ~f=_ => in_parens)))),
      );
    },
  ),
  test_case(
    "what goes into a program is never cut",
    `Quick,
    () => {
      let ty = doubled(9, int_ty());
      let exp = Exp.fresh(Asc(Exp.fresh(EmptyHole), ty));
      let settings = ExpToSegment.Settings.editable(~inline=true);
      let whole =
        text(
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings,
            exp,
          ),
        );
      check(
        int,
        "every Int",
        512,
        {
          String.substr_index_all(~may_overlap=false, ~pattern="Int", whole)
          |> List.length;
        },
      );
      check(
        bool,
        "shown, it is cut",
        true,
        is_cut(
          text(
            ExpToSegment.exp_to_segment(
              ~ctx=ExpToSegment.in_scope_everywhere,
              ~settings={
                ...settings,
                cut_types: true,
              },
              exp,
            ),
          ),
        ),
      );
      /* A projector that rewrites its syntax */
      let syntax =
        ProjectorInfo.utility_shown.lift_syntax(
          ~inline=true,
          _ => Exp(exp),
          Parser.to_segment(~root=Exp, "1") |> Option.value_exn,
        )
        |> Option.value_exn;
      check(bool, "set by a projector", false, is_cut(text(syntax)));
    },
  ),
  test_case(
    "a cut type differs only where the types do",
    `Quick,
    () => {
      let differing = (~ctx=ExpToSegment.in_scope_everywhere, against, ty) => {
        let (segment, ids) =
          Test_TypToSegment.shown_diff(~settings=inline, ~ctx, ~against, ty);
        Test_TypToSegment.segment_fragments(
          id => Id.Set.mem(ids, id) ? ["differs"] : [],
          segment,
        )
        |> List.filter(~f=((_, classes)) => !List.is_empty(classes))
        |> List.map(~f=((text, _)) => String.strip(text))
        |> List.filter(~f=text => !String.is_empty(text));
      };
      /* On its own, the one with the long tuple is cut at a level less. */
      let deep = () => doubled(12, int_ty());
      let long = tuple(List.init(100, ~f=_ => int_ty()));
      let (one, other) = (
        tuple([bool_ty(), deep()]),
        tuple([long, t(Parens(deep()))]),
      );
      check(list(string), "one name", ["Bool"], differing(other, one));
      check(
        bool,
        "one tuple",
        false,
        List.exists(differing(one, other), ~f=is_cut),
      );
      check(list(string), "nothing", [], differing(one, one));
      /* One label of 12 levels, counted from the inside. */
      let with_b = at =>
        doubled_labeled(
          ~label=level => level == at ? "b" : "a",
          12,
          int_ty(),
        );
      let same = with_b(-1);
      check(
        list(string),
        "a label below the cut",
        [],
        differing(same, with_b(0)),
      );
      check(
        string,
        "so both are one text",
        Typ.pretty_print(same),
        Typ.pretty_print(with_b(0)),
      );
      check(
        list(string),
        "a label above it",
        ["b"],
        differing(same, with_b(11)),
      );
      /* A name at the level where what it stands for is cut. */
      let ctx =
        Ctx.extend_alias(
          Ctx.empty,
          TyVar.of_written("T"),
          Id.mk(),
          tuple([int_ty(), bool_ty()]),
        );
      let beside_deep = leaf => tuple([doubled(5, leaf), deep()]);
      let named = beside_deep(t(Var(TyVar.of_written("T"))));
      let written = beside_deep(tuple([int_ty(), bool_ty()]));
      check(list(string), "a name", [], differing(~ctx, written, named));
      check(
        list(string),
        "what it stands for",
        [],
        differing(~ctx, named, written),
      );
      /* A name above that level, for a type that goes on below it. */
      let ctx =
        Ctx.extend_alias(
          Ctx.empty,
          TyVar.of_written("D"),
          Id.mk(),
          doubled(8, int_ty()),
        );
      let named = tuple([t(Var(TyVar.of_written("D"))), deep()]);
      let written = tuple([doubled(8, int_ty()), deep()]);
      check(
        list(string),
        "a name for a deep type",
        [],
        differing(~ctx, written, named),
      );
      check(
        list(string),
        "the deep type itself",
        [],
        differing(~ctx, named, written),
      );
      /* The same even when `…` is bound as an abstract type variable in ctx. */
      let ctx_cut =
        Ctx.extend_tvar(
          ctx,
          {
            name: Typ.cut_mark,
            in_term: Typ.cut_mark,
            id: Id.mk(),
            written_at: None,
            kind: Abstract,
            typ_kind: TypKind.Type,
          },
        );
      check(
        list(string),
        "the deep type itself with abstract cut_mark in ctx",
        [],
        differing(~ctx=ctx_cut, named, written),
      );
      /* An alias for an atom has no parts and differs from a cut compound type. */
      let ctx_atom =
        Ctx.extend_alias(
          Ctx.empty,
          TyVar.of_written("I"),
          Id.mk(),
          int_ty(),
        );
      let atom_named = beside_deep(t(Var(TyVar.of_written("I"))));
      let deep_other = tuple([doubled(8, int_ty()), deep()]);
      check(
        bool,
        "alias for atom differs from cut compound type",
        true,
        List.exists(
          differing(~ctx=ctx_atom, deep_other, atom_named),
          ~f=String.equal("I"),
        ),
      );
      check(
        bool,
        "cut compound type differs from alias for atom",
        true,
        List.exists(
          differing(~ctx=ctx_atom, atom_named, deep_other),
          ~f=is_cut,
        ),
      );
      /* An abstract type variable could stand for a compound type, in either order. */
      let ctx_abs =
        Ctx.extend_tvar(
          Ctx.empty,
          {
            name: TyVar.of_written("A"),
            in_term: TyVar.of_written("A"),
            id: Id.mk(),
            written_at: None,
            kind: Abstract,
            typ_kind: TypKind.Type,
          },
        );
      let abs_named = beside_deep(t(Var(TyVar.of_written("A"))));
      check(
        list(string),
        "abstract var against cut",
        [],
        differing(~ctx=ctx_abs, deep_other, abs_named),
      );
      check(
        list(string),
        "cut against abstract var",
        [],
        differing(~ctx=ctx_abs, abs_named, deep_other),
      );
    },
  ),
];

/* `j` alone is cut a level later than beside itself. */
let cut_together =
  test_case(
    "types in one message are cut at one level",
    `Quick,
    () => {
      let src =
        nest.def
        ++ "fun (x : Nest(Int)) -> case x | "
        ++ nest.value(12, "End(j)")
        ++ " => if true then (true, j) else (j, j) | _ => ? end";
      let message =
        ErrorPrint.all(fst(statics(src))) |> String.concat(~sep="\n");
      let types = "got types: ";
      let shown =
        String.drop_prefix(
          message,
          String.substr_index_exn(message, ~pattern=types)
          + String.length(types),
        );
      /* `(Bool, j), (j, j)`, with 14 characters besides the three `j`s. */
      let j =
        String.sub(shown, ~pos=7, ~len=(String.length(shown) - 14) / 3);
      check(bool, "j is cut", true, is_cut(j));
      check(
        string,
        "each j is shown alike",
        Printf.sprintf("(Bool, %s), (%s, %s)", j, j, j),
        shown,
      );
    },
  );

/* Whether [cut] is [whole] down to each `…`, which stands for a type made of
   parts, and not for the arguments of an application together: `P(…, …)`. Goes
   no further through [whole] than [cut] does. */
let rec is_whole_down_to_cuts = (cut: Typ.t, whole: Typ.t): bool =>
  switch (Typ.written_term(cut)) {
  | Var(name) when TyVar.equal(name, Typ.cut_mark) =>
    switch (Typ.written_term(whole)) {
    | TypTuple(_) => false
    /* Any other form is a type. */
    | _ => !List.is_empty(TypWalk.parts(whole))
    }
  /* Any other form is that of the whole. */
  | _ =>
    let hole = t(Unknown(Internal));
    let form = TypWalk.map_parts(_ => hole);
    Typ.equal_with_annotations(form(cut), form(whole))
    && (
      switch (
        List.for_all2(
          TypWalk.parts(cut),
          TypWalk.parts(whole),
          ~f=is_whole_down_to_cuts,
        )
      ) {
      | Ok(agree) => agree
      | Unequal_lengths => false
      }
    );
  };

/* Of a few dozen objects, that written out can be a billion parts. */
let is_short = (ty: Typ.t): bool => {
  let written = ref(0);
  let rec go = ty => {
    incr(written);
    written^ <= 1000 && List.for_all(TypWalk.parts(ty), ~f=go);
  };
  go(ty);
};

let cut_law =
  QuickAndSlow.law(
    ~quick=50,
    ~count=1000,
    "A type shown is the type down to each `…`, short, cut once, and no different from itself",
    QCheck_Util.arb_shared_typ(~steps=30),
    steps => {
      let ty = QCheck_Util.shared_typ(steps);
      let cut = Typ.cut_to_show(ty);
      let holds = (what, held) =>
        held || QCheck.Test.fail_report("not " ++ what);
      /* Only of what is known to be short. */
      let differing = () =>
        Test_TypToSegment.shown_diff(
          ~settings=inline,
          ~against=QCheck_Util.shared_typ(steps),
          ty,
        )
        |> snd;
      holds("short", is_short(cut))
      && holds("the type", is_whole_down_to_cuts(cut, ty))
      && holds(
           "the same when cut again",
           Typ.equal_with_annotations(cut, Typ.cut_to_show(cut)),
         )
      && holds("equal to itself", Id.Set.is_empty(differing()));
    },
  );

let programs =
  lazy(
    List.find_exn(
      ~f=Stdlib.Sys.file_exists,
      ["hazel-programs", "../../../hazel-programs"],
    )
    |> ParsedCorpus.find_hz
    |> List.filter_map(~f=file =>
         PersistentZipper.parse_text(
           ~source=file,
           ~root=Exp,
           In_channel.read_all(file),
         )
         |> Option.map(~f=z =>
              (file, MakeTerm.from_zip_for_sem(z, ~root=Exp).term)
            )
       )
  );

/* Exp.each_tag finds each tag the walk that rebuilds an expression does. How
   many there are. */
let compare_tags = (name, exp) => {
  let tags = walk => {
    let found = Hash_set.Poly.create();
    walk((tag: IdTagged.IdTag.t) => Hash_set.add(found, tag.ids), exp);
    found;
  };
  let expected =
    tags((note, exp) => ignore(Grammar.map_exp_annotation(note, exp)));
  let found = tags(Exp.each_tag);
  check(
    list(list(string)),
    name ++ ", missed",
    [],
    Hash_set.to_list(Hash_set.diff(expected, found))
    |> List.map(~f=List.map(~f=Id.to_string)),
  );
  Hash_set.length(expected);
};

/* A probe can recheck the last of a chain of pairs (x, x). The type
   and what is known about the value both share the previous pair. */
let shared_entry = (~id=Id.invalid, n, z) => {
  let path = Test_TypWalk.t(Path(Literal(Float(z))));
  Ctx.VarEntry({
    id,
    name: TyVar.of_written("x"),
    typ: Test_TypWalk.doubled(n, Test_TypWalk.t(Atom(Float))),
    custom_statics: None,
    known: doubled_by((_, k) => Known.entries([k, k]), n, Known.at(path)),
  });
};

let walks = [
  test_case(
    "every tag of the shipped programs is found",
    `Slow,
    () => {
      let programs = Lazy.force(programs);
      let count =
        List.sum(
          (module Int),
          programs,
          ~f=((file, exp)) => {
            let (_, elab) = StandaloneProgram.statics_and_elab(exp);
            compare_tags(file, exp)
            + compare_tags(file ++ ", elaborated", elab);
          },
        );
      check(bool, "there are programs", true, count > 10_000);
    },
  ),
  test_case(
    "every tag of an expression is found",
    `Quick,
    () => {
      let derivation =
        Exp.fresh(
          DrvQuote(
            Exp(Test_Derivation.parse_drv_exp("[] |- A /\\ B")),
            Jdmt,
          ),
        );
      check(
        bool,
        "a derivation",
        true,
        compare_tags("[] |- A /\\ B", derivation) > 3,
      );
      let of_source = src =>
        compare_tags(
          src,
          Parser.to_term(~root=Exp, src) |> Option.value_exn(~message=src),
        );
      List.iter(
        [
          "case ? | (Some(x) : + Some(Int)) => (x : {let a : Int}) end",
          "type T = + A(Int) + B in fun (x : T, (y : [test 1 == 1 end])) -> theorem h = true in x",
          "fun (a=x : (b=Int, ?=(c=Bool, _=Int)), ?=y) -> (a=x.b, ?=`l`, _=y)",
          "fun (f : (a=Int, b=Bool) -> Int, x : (a=Int)..a) -> f(b=_, a=1)",
        ],
        ~f=src =>
        ignore(of_source(src): int)
      );
      let closure =
        Exp.fresh(
          Closure(
            Environment.of_list([("a", parse("Some(1)"))]),
            parse("a"),
          ),
        );
      check(bool, "a closure", true, compare_tags("a closure", closure) > 3);
    },
  ),
  test_case(
    "a copy gives fresh ids to fact names even inside holes",
    `Quick,
    () => {
      let inside = Hyp.fresh(Var("t"));
      let name = Hyp.fresh(MultiHole([Hyp(inside)]));
      let ids = (h: Hyp.t) =>
        switch (h.term) {
        | MultiHole([Hyp(inner)]) => [Hyp.rep_id(h), Hyp.rep_id(inner)]
        | _ => fail("lost the nested fact name")
        };
      let check_copy = h =>
        List.iter(ids(h), ~f=id =>
          check(
            bool,
            "new id",
            false,
            List.mem(ids(name), id, ~equal=Id.equal),
          )
        );
      let e =
        Exp.fresh(
          Theorem(name, Exp.fresh(EmptyHole), Exp.fresh(EmptyHole)),
        );
      switch (Exp.replace_all_ids(e).term) {
      | Theorem(h, _, _) => check_copy(h)
      | _ => fail("lost the theorem")
      };
      let ty = Typ.fresh(Unknown(Hole(MultiHole([Hyp(name)]))));
      let name_in = (ty: Typ.t) =>
        switch (Typ.written_term(ty)) {
        | Unknown(Hole(MultiHole([Hyp(h)]))) => h
        | _ => fail("lost the type hole")
        };
      check_copy(name_in(Exp.replace_all_ids_typ(ty)));
      let temp = Typ.all_ids_temp(ty);
      check(
        bool,
        "temporary ids",
        true,
        List.for_all(ids(name_in(temp)), ~f=Id.equal(Id.invalid)),
      );
      check(
        bool,
        "repeated fact ids in a type get distinct names too",
        false,
        List.contains_dup(
          ids(name_in(fst(Typ.uniquify_ids(temp)))),
          ~compare=Id.compare,
        ),
      );
      let fresh = ids(name_in(Typ.replace_temp(temp)));
      check(
        bool,
        "ids again",
        false,
        List.mem(fresh, Id.invalid, ~equal=Id.equal)
        || List.contains_dup(fresh, ~compare=Id.compare),
      );
    },
  ),
  /* So statics keeping the info of an object says nothing new of a program. */
  test_case("no type object is in two places of a shipped program", `Slow, () =>
    List.iter(
      Lazy.force(programs),
      ~f=((file, exp)) => {
        let seen = ObjectTable.create();
        let twice = ref(0);
        let f_typ = (continue, ty: Typ.t) => {
          /* Not a type somebody wrote, and statics does not go to it: every
             list literal has it until statics settles one. */
          if (!phys_equal(ty, Typ.unsettled)) {
            Option.is_some(ObjectTable.find(seen, ty))
              ? incr(twice) : ObjectTable.set(seen, ty, ());
          };
          continue(ty);
        };
        ignore(Exp.map_term(~f_typ, exp));
        check(int, file, 0, twice^);
      },
    )
  ),
  /* Of an object in two places, statics has what it has of two objects. */
  test_case(
    "a type object in two places has the info of either",
    `Quick,
    () => {
      let var = x => t(Var(TyVar.of_written(x)));
      let part =
        tuple(
          List.concat(
            List.init(6, ~f=_ =>
              [
                t(List(int_ty())),
                t(TypParamAp(var("Option"), var("Unbound"))),
                t(TypParamAp(int_ty(), var("Option"))),
                t(
                  Prod([
                    labeled(Label("a"), var("Unbound")),
                    labeled(Label("a"), int_ty()),
                    labeled(EmptyHole, var("Option")),
                  ]),
                ),
              ]
            ),
          ),
        );
      let copy = Exp.replace_all_ids_typ(part);
      let infos = ty =>
        Statics.utyp_to_info_map(
          ~ctx=Builtins.ctx_init(Some(Int)),
          ~ancestors=[],
          ty,
          Id.Map.empty,
        )
        |> snd;
      let ids = ty => {
        let ids = ref([]);
        TypWalk.each(ty => ids := [Typ.rep_id(ty), ...ids^], ty);
        ids^;
      };
      let said = (infos, id) =>
        switch (Id.Map.find(infos, id)) {
        | Some(Info.InfoTyp(info)) =>
          Info.show_typ({
            ...info,
            user_term: Typ.temp(Unknown(Internal)),
            ancestors: [],
            ctx: Ctx.empty,
          })
        | Some(
            InfoDrv(_) | InfoExp(_) | InfoPat(_) | InfoTPat(_) | InfoMod(_) |
            InfoSig(_) |
            InfoHyp(_) |
            InfoMPat(_) |
            InfoLabel(_) |
            Secondary(_),
          )
        | None => fail("no info")
        };
      /* The shared object is gone through a second time, and there under another
         expectation than the copy is: as a part, as an argument. */
      let once = infos(t(Arrow(part, copy)));
      let shared = infos(t(Arrow(part, tuple([part, part]))));
      List.iter2_exn(
        ids(part),
        ids(copy),
        ~f=(id, copied) => {
          check(string, "alone", said(once, copied), said(once, id));
          check(string, "shared", said(once, id), said(shared, id));
        },
      );
    },
  ),
  /* Comparing equal entries takes work proportional to their shared parts. */
  Test_TypWalk.at_once(
    ~count=Test_TypWalk.looks,
    ~n=6,
    ~growth=3,
    "shared entries are compared as graphs",
    n => {
      let a = shared_entry(n, 0.0);
      let b = shared_entry(n, 0.0);
      check(bool, "equal copies", true, FloatLitBits.same_entry(a, b));
    },
  ),
  /* Neither an id nor a sign can be discarded at a shared leaf. */
  test_case(
    "shared entries keep sites and signed zeros",
    `Quick,
    () => {
      let n = 8;
      let entry = shared_entry(n, 0.0);
      let differs = (name, b) =>
        check(bool, name, false, FloatLitBits.same_entry(entry, b));
      differs("binding site", shared_entry(~id=Id.mk(), n, 0.0));
      differs("sign of zero", shared_entry(n, -0.0));
      let x = Typ.temp(Atom(Int));
      let pair = (a, b) => Typ.temp(Prod([Unlabeled(a), Unlabeled(b)]));
      check(
        bool,
        "only the second copy has a new site",
        false,
        FloatLitBits.same_type(
          pair(x, x),
          pair(Typ.temp(Atom(Int)), int_ty()),
        ),
      );
      let key =
        FloatLitBits.of_key(
          ~ctx=Ctx.of_entries([entry]),
          ~ana=Typ.unsettled,
          Exp.temp(EmptyHole),
        );
      check(int, "one literal", 1, List.length(key.bits));
      check(
        bool,
        "bounded sharing trace",
        true,
        List.length(key.envs) <= 2 * n + 1,
      );
    },
  ),
  /* A DAG type whose leaves hold expressions in holes is walked once per
     object by FloatLitBits, while still distinguishing 0.0 from -0.0. */
  test_case(
    "FloatLitBits walks a DAG type with holes once per object",
    `Quick,
    () => {
      let bits_of = z =>
        FloatLitBits.of_key(
          ~ana=
            doubled(
              30,
              t(
                Unknown(
                  Hole(MultiHole([Exp(Exp.fresh(Atom(Float(z))))])),
                ),
              ),
            ),
          ~ctx=Ctx.empty,
          Exp.fresh(EmptyHole),
        );
      let b0 = bits_of(0.0);
      let b1 = bits_of(-0.0);
      check(int, "one float literal", 1, List.length(b0.bits));
      check(
        bool,
        "0.0 vs -0.0 in type holes",
        false,
        List.equal(Int64.equal, b0.bits, b1.bits),
      );
    },
  ),
  /* ErrorPrint.Print.term formats the failing term itself (e.g. an InfoTyp
     error or an evaluated term with a shared DAG type) and must cut shared
     types before Any.written_apart. */
  test_case(
    "ErrorPrint cuts shared DAG types inside failing terms",
    `Quick,
    () => {
      let ty_err = t(TypParamAp(int_ty(), doubled(25, int_ty())));
      let (_, m) =
        Statics.utyp_to_info_map(
          ~ctx=Builtins.ctx_init(Some(Int)),
          ~ancestors=[],
          ty_err,
          Id.Map.empty,
        );
      let errs = ErrorPrint.all(m) |> String.concat(~sep="\n");
      check(bool, "InfoTyp error is cut", true, is_cut(errs));
      check(
        bool,
        "InfoTyp error stays short",
        true,
        String.length(errs) < 3000,
      );
      let (samples, ctx) =
        Test_DynamicTypInfer.first_probe_samples_and_ctx(
          program(~body="^^probe((x : Int))", nest, "?", 25),
        );
      let sample = List.hd_exn(samples);
      let (sample_info, _) = Statics.mk(CoreSettings.on, ctx, sample.value);
      let sample_errs =
        ErrorPrint.all(sample_info) |> String.concat(~sep="\n");
      check(bool, "sample error is cut", true, is_cut(sample_errs));
      check(
        bool,
        "sample error stays short",
        true,
        String.length(sample_errs) < 3000,
      );
    },
  ),
  /* Types nested inside Sig or MultiHole must be cut too, while a
     DAG whose leaves are Sig is cut on the outside. */
  test_case(
    "cut_to_show cuts shared DAG types inside Sig and MultiHole",
    `Quick,
    () => {
      let deep = doubled(25, int_ty());
      let sig_with_deep =
        t(
          Sig(
            Open([
              Sig.fresh(
                SigLet(Pat.fresh(Asc(Pat.fresh(Var("a")), deep))),
              ),
            ]),
          ),
        );
      let cut_settings = {
        ...inline,
        cut_types: true,
        show_ascriptions: true,
      };
      let pp = Typ.pretty_print(sig_with_deep);
      check(bool, "Typ.pretty_print Sig is cut", true, is_cut(pp));
      check(
        bool,
        "Typ.pretty_print Sig short",
        true,
        String.length(pp) < 3000,
      );
      let seg =
        text(
          TypToSegment.typ_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=inline,
            sig_with_deep,
          ),
        );
      check(bool, "TypToSegment Sig is cut", true, is_cut(seg));
      check(bool, "TypToSegment Sig short", true, String.length(seg) < 3000);
      let (shown_seg, _) =
        TypToSegment.typ_to_segment_shown(
          ~settings=inline,
          ~show=Typ.show_vars_in([sig_with_deep]),
          sig_with_deep,
        );
      let shown_s = text(shown_seg);
      check(bool, "TypToSegment shown Sig is cut", true, is_cut(shown_s));
      let any_s =
        text(
          ExpToSegment.any_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=cut_settings,
            Typ(sig_with_deep),
          ),
        );
      check(bool, "ExpToSegment any Sig is cut", true, is_cut(any_s));
      let hole_exp =
        Exp.fresh(
          Asc(
            Exp.fresh(EmptyHole),
            t(
              Unknown(
                Hole(
                  MultiHole([
                    Exp(Exp.fresh(Asc(Exp.fresh(EmptyHole), deep))),
                  ]),
                ),
              ),
            ),
          ),
        );
      let hole_s =
        text(
          ExpToSegment.exp_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=cut_settings,
            hole_exp,
          ),
        );
      check(bool, "ExpToSegment MultiHole is cut", true, is_cut(hole_s));
      check(
        bool,
        "ExpToSegment MultiHole short",
        true,
        String.length(hole_s) < 3000,
      );
      let deep_of_sig =
        doubled(
          25,
          t(
            Sig(
              Open([
                Sig.fresh(
                  SigLet(Pat.fresh(Asc(Pat.fresh(Var("a")), int_ty()))),
                ),
              ]),
            ),
          ),
        );
      let deep_sig_s =
        text(
          TypToSegment.typ_to_segment(
            ~ctx=ExpToSegment.in_scope_everywhere,
            ~settings=inline,
            deep_of_sig,
          ),
        );
      check(bool, "DAG of Sig is cut", true, is_cut(deep_sig_s));
      check(
        bool,
        "DAG of Sig short",
        true,
        String.length(deep_sig_s) < 3000,
      );
    },
  ),
];

/* What is copied can go into a program, where a `…` for a type is a type variable
   that nothing binds. */
let copy = (~shown, segment) => {
  let z = Test_Editing.perform(Zipper.unzip(segment), [Select(All)]);
  let copied = Printer.copied(~shown, z).segment;
  (copied, text(copied));
};

/* What the program `src` comes to, as the result shows it. */
let shown_result = src => {
  let (_, elab) = statics(src);
  ExpToSegment.exp_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings={
      ...ExpToSegment.Settings.of_core(~inline=true, CoreSettings.on),
      show_ascriptions: true,
    },
    evaluate(elab),
  );
};

let errors_pasted = (~cache=?, text) => {
  Parser.set_segment_cache(cache, text);
  let z = Test_Editing.perform(Zipper.init(), [Paste(text)]);
  Parser.segment_cache := None;
  let exp = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  ErrorPrint.all(fst(StandaloneProgram.statics_and_elab(exp)));
};

/* A result with a type that is cut, and a `…` of its own in a string. */
let with_cut_type =
  lazy(
    shown_result(
      "type Both(T) = (a=T, ?=T) in let x : "
      ++ around(10, "Both(", ")", "Int")
      ++ " = ? in (x, \"…\")",
    )
  );

let copied = [
  test_case(
    "what is seen of a cut type would be an error",
    `Quick,
    () => {
      let (_, seen) = copy(~shown=false, Lazy.force(with_cut_type));
      check(bool, seen, false, List.is_empty(errors_pasted(seen)));
    },
  ),
  test_case(
    "a copied result has `?` where a type is cut, and pastes with no error",
    `Quick,
    () => {
      let (segment, text) = copy(~shown=true, Lazy.force(with_cut_type));
      check(
        string,
        "only the string has a `…`",
        "\"…\")",
        String.drop_prefix(
          text,
          String.substr_index_exn(text, ~pattern="…") - 1,
        ),
      );
      check(list(string), "as text", [], errors_pasted(text));
      check(
        list(string),
        "as the segment",
        [],
        errors_pasted(~cache=segment, text),
      );
    },
  ),
  test_case(
    "a type of two arguments keeps both when cut and copied",
    `Quick,
    () => {
      /* The type alone: a program that comes to one is mostly pasting. */
      let pair = (_, ty) =>
        t(
          TypParamAp(
            t(Var(TyVar.of_written("P"))),
            t(TypTuple([ty, ty])),
          ),
        );
      let settings = {
        ...ExpToSegment.Settings.editable(~inline=true),
        cut_types: true,
      };
      let (_, text) =
        Exp.fresh(
          Asc(Exp.fresh(EmptyHole), doubled(~tuple=pair, 9, int_ty())),
        )
        |> ExpToSegment.exp_to_segment(
             ~ctx=ExpToSegment.in_scope_everywhere,
             ~settings,
           )
        |> copy(~shown=true);
      check(bool, "cut", false, String.is_substring(text, ~substring="Int"));
      check(
        list(string),
        text,
        [],
        errors_pasted("type P(A, B) = (A, B) in " ++ text),
      );
    },
  ),
  test_case(
    "a program is copied as written",
    `Quick,
    () => {
      let program = "let x : … = 1 in x";
      check(
        string,
        "a program",
        program,
        Parser.to_segment(~root=Exp, program)
        |> Option.value_exn
        |> copy(~shown=false)
        |> snd,
      );
    },
  ),
];

/* The editor sends a program to its worker, and gets back what it came to, with
   Marshal, which writes an object once and keeps it one. */
let objects = (exp: Exp.t): int => {
  let seen = ObjectTable.create();
  let count = ref(0);
  let rec go = ty =>
    ObjectTable.find_or_add(
      seen,
      ty,
      () => {
        incr(count);
        List.iter(TypWalk.parts(ty), ~f=go);
      },
    );
  ignore(
    Exp.map_term(
      ~f_typ=
        (_, ty) => {
          go(ty);
          ty;
        },
      exp,
    ),
  );
  count^;
};
let messages =
  test_case(
    "messages to the worker and back",
    `Quick,
    () => {
      module Encoding = WorkerServer.Active;
      let bytes = Byte_units.bytes_int_exn;
      let sizes = n => {
        let (expr, eval_info_map) =
          StandaloneProgram.prepare(parse(program(nest, "?", n)));
        let request =
          Encoding.encode_request(
            Evaluate({
              request_id: 1,
              batch: [
                (
                  "cell",
                  {
                    expr,
                    eval_info_map,
                    prev: IncrEval.empty,
                  },
                ),
              ],
            }),
          );
        let WorkerServer.ClientMessage.Evaluate({ batch, _ }) =
          Encoding.decode_request(request);
        let sent = snd(List.hd_exn(batch));
        check(int, "sent as shared", objects(expr), objects(sent.expr));
        let value = WorkerServer.evaluate_sync(sent);
        let result = (value: WorkerServer.Response.value) =>
          switch (value) {
          | Ok((exp, _)) => exp
          | Error(_) => fail("no result")
          };
        let response =
          Encoding.encode_response(
            Result({
              request_id: 1,
              response: [("cell", value)],
              eval_time: Time_ns.Span.zero,
            }),
          );
        switch (Encoding.decode_response(response)) {
        | Result({ response: [(_, back)], _ }) =>
          check(
            int,
            "back as shared",
            objects(result(value)),
            objects(result(back)),
          )
        | Result({ response: [] | [_, _, ..._], _ })
        | Ack(_)
        | Stream(_)
        | Coverage(_) => fail("no response")
        };
        (
          bytes(Encoding.size_request(request)),
          bytes(Encoding.size_response(response)),
        );
      };
      let (sent, back) = sizes(10);
      let (sent', back') = sizes(20);
      let grows = Printf.sprintf("%s: %d bytes, then %d");
      check(bool, grows("sent", sent, sent'), true, sent' <= 3 * sent);
      check(bool, grows("back", back, back'), true, back' <= 3 * back);
    },
  );

let tests = (
  "NestedTypes",
  deep
  @ [orders, doubled_names]
  @ growth
  @ cuts
  @ [cut_together]
  @ cut_law
  @ walks
  @ copied
  @ [messages],
);

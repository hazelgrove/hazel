/* Printing a type as a segment, and the ids naming the tokens it printed as.

   Code.re colours a tile when its id is in the set, so the ids have to line
   up with the tiles the printer actually emits. Two ways that can fail,
   neither caught by checking the padding alone: an id in the set but never
   emitted colours nothing, and a tile emitted for a runtime-derived part but
   left out stays the static colour. Parens are where both bite -- preparing
   for printing inserts them as real nodes that the printer emits. */

open Alcotest;
open Util;
open Haz3lcore;
open Language;

/* The settings the projector prints with. Testing any other configuration
   would test something the projector never runs. */
let settings = Web.CodeViewable.code_view_settings;

let shown_diff = (~settings, ~ctx=Ctx.empty, ~against, typ) => {
  let (segment, _, ids) =
    TypToSegment.shown_with_diff_ids(
      ~settings,
      ~show=Typ.show_vars_in(~ctx, [typ]),
      ~against=Some((ctx, against)),
      typ,
    );
  (segment, ids);
};

let typ = (src: string): Typ.t =>
  switch (
    Parser.to_segment(src, ~root=Typ)
    |> Option.map(~f=MakeTerm.for_projection)
  ) {
  | Some(Some(Typ(t))) => t
  | _ => Alcotest.failf("could not parse the type `%s`", src)
  };

/* The three places that turn a signature into a labeled tuple type
   (desugar_sig, normalize and the type printer) agree on what its type
   members stand for (2955/F16). The names are as written: no
   resolution has named them apart. */
let signature_tests = [
  test_case(
    "a signature's type members are replaced by their definitions", `Quick, () =>
    List.iter(
      [
        ("{ type T = Int; let x : T }", "(x=Int)"),
        (
          "{ type T = U; type U = Int; let x : T; let y : U }",
          "(x=U, y=Int)",
        ),
        (
          "{ type T = Int; type T = (T, T); let x : T }",
          "(x=rec T -> (T, T))",
        ),
        ("{ let x : T; type T = Int; let y : T }", "(x=T, y=Int)"),
        (
          "{ type T = Int; let n : { type U = T; type T = Bool; let y : U; let z : T }; let w : T }",
          "(n=(y=Int, z=Bool), w=Int)",
        ),
        ("{ type T = ?; let x : T }", "(x=?)"),
        ("{ type T = Int; let x : poly T -> T }", "(x=poly T -> T)"),
        ("{ type T = Int; let x }", "(x=?)"),
        ("{ type T = Int }", "()"),
        /* wherever in a type the signature is */
        ("abs a -> { type T = a; let x : T }", "abs a -> (x=a)"),
        ("rec t -> [{ type T = t; let x : T }]", "rec t -> [(x=t)]"),
        ("poly a -> a -> { type T = a; let x : T }", "poly a -> a -> (x=a)"),
        ("(+ A({ type T = Int; let x : T }) + B)", "A((x=Int)) + B"),
      ],
      ~f=((src, expected)) => {
        let ty =
          switch (Test_Statics_Prelude.parse_exp("? : " ++ src).term) {
          | Asc(_, ty) => ty
          /* the program is an ascription; any other parse is a failure */
          | _ => failf("not an ascription: %s", src)
          };
        check(
          string,
          "desugar_sig " ++ src,
          expected,
          Typ.pretty_print(Typ.desugar_sig(Ctx.empty, ty)),
        );
        check(
          string,
          "normalize " ++ src,
          expected,
          Typ.pretty_print(Typ.normalize(~expand=_ => false, Ctx.empty, ty)),
        );
        let printed = ty =>
          Printer.of_segment(
            ~holes="?",
            TypToSegment.typ_to_segment(~settings, ty),
          );
        check(
          string,
          "printed " ++ src,
          printed(Typ.desugar_sig(Ctx.empty, ty)),
          printed(ty),
        );
      },
    )
  ),
  test_case(
    "a signature inside a form that is not written as a type is replaced, too",
    `Quick,
    () => {
      let sig_ = typ("{ type T = Int; let x : T }");
      let record = Typ.desugar_sig(Ctx.empty, sig_);
      check(string, "alone", "(x=Int)", Typ.pretty_print(record));
      let label: Label.t = Label.temp(Label("x"));
      List.iter(
        [
          ("a projection", ty => Typ.fresh(ProdProjection(ty, label))),
          ("an extension", ty => Typ.fresh(ProdExtension(ty, ty))),
          ("type arguments", ty => Typ.fresh(TypTuple([ty, ty]))),
        ],
        ~f=((name, form: Typ.t => Typ.t)) =>
        check(
          bool,
          name,
          true,
          Typ.equal(form(record), Typ.desugar_sig(Ctx.empty, form(sig_))),
        )
      );
    },
  ),
  test_case(
    "a member with parameters is applied, or kept applied, as any type is",
    `Quick,
    () => {
      let sig_ =
        typ(
          "{ type F(a) = [a]; let x : F(Int); let y : F(F(Int)); let f : F }",
        );
      let normalized = (~apply) =>
        Typ.pretty_print(Typ.normalize(~apply, Ctx.empty, sig_));
      check(
        string,
        "applied",
        "(x=[Int], y=[[Int]], f=abs a -> [a])",
        normalized(~apply=true),
      );
      /* Only the outermost application is kept. */
      check(
        string,
        "kept",
        "(x=(abs a -> [a])(Int), y=(abs a -> [a])([Int]), f=abs a -> [a])",
        normalized(~apply=false),
      );
    },
  ),
  test_case(
    "a member's definition is not captured by a binder at its use",
    `Quick,
    () => {
      let ty =
        switch (
          Test_Statics_Prelude.parse_exp(
            "? : { type T = a; let x : poly a -> (T, a) }",
          ).
            term
        ) {
        | Asc(_, ty) => Typ.desugar_sig(Ctx.empty, ty)
        /* the program is an ascription; any other parse is a failure */
        | _ => fail("not an ascription")
        };
      check(
        list(string),
        "free",
        ["a"],
        List.map(~f=TyVar.written, Typ.free_vars(ty)),
      );
    },
  ),
];

/* The ids of the tiles alone. Code.re classes tiles and ignores Grout and
   Secondary, so this is the set of ids a decoration can actually colour. */
let rec tile_ids = (s: Segment.t): list(Id.t) =>
  List.concat_map(~f=tile_ids_of_piece, s)
and tile_ids_of_piece = (p: Piece.t): list(Id.t) =>
  switch (p) {
  | Tile(t) => [Piece.id(p), ...tile_ids(List.concat(t.children))]
  | Grout(_)
  | Secondary(_)
  | Projector(_) => []
  };

/* Walk a segment producing (text, classes) fragments for each atomic part */
let rec segment_fragments =
        (classes: Id.t => list(string), seg: Segment.t)
        : list((string, list(string))) =>
  List.concat_map(~f=piece_fragments(classes), seg)
and piece_fragments =
    (classes: Id.t => list(string), p: Piece.t)
    : list((string, list(string))) =>
  switch (p) {
  | Tile(t) => tile_fragments(classes, t)
  | Grout(g) => [("?", classes(g.id))]
  | Secondary(w) =>
    let text =
      switch (w.content) {
      | Whitespace(s)
      | Comment(s) => s
      };
    [(text, [])];
  | Projector(_) => []
  }
and tile_fragments =
    (classes: Id.t => list(string), t: Tile.t)
    : list((string, list(string))) => {
  let clss = classes(t.id);
  Aba.mk(t.shards, t.children)
  |> Aba.join(
       shard => [(Tile.token(t, shard), clss)],
       segment_fragments(classes),
     )
  |> List.concat;
};

/* Group contiguous fragments with the same class status, concatenating text.
   Whitespace-only fragments are absorbed into their neighbor's group. */
let group_regions =
    (fragments: list((string, list(string))))
    : list((string, list(string))) => {
  let rec go =
    fun
    | [] => []
    | [(text, status), ...rest] => {
        let (group_text, remaining) = collect(status, text, rest);
        [(String.strip(group_text), status), ...go(remaining)];
      }
  and collect = (status, acc, rest) =>
    switch (rest) {
    | [(text, s), ...rest'] when List.equal(String.equal, s, status) =>
      collect(status, acc ++ text, rest')
    /* Absorb whitespace-only fragments into current group */
    | [(text, _), ...rest'] when String.is_empty(String.strip(text)) =>
      collect(status, acc ++ text, rest')
    | _ => (acc, rest)
    };
  go(fragments) |> List.filter(~f=((text, _)) => !String.is_empty(text));
};

/* A type written as source, so a test reads as the type it is about. Not for
   types whose construction carries something the parser cannot express --
   constructor annotations, ids shared with a context. */
/* The regions of the printed type, each tagged with the classes Code.re
   would give it. */
let classify_regions =
    (~ctx: option(Ctx.t)=?, static_typ: Typ.t, dynamic_typ: Typ.t)
    : list((string, list(string))) => {
  let (segment, dynamic_ids) =
    shown_diff(~settings, ~ctx?, ~against=static_typ, dynamic_typ);
  let classes = id => Id.Set.mem(dynamic_ids, id) ? ["dynamic"] : [];
  segment_fragments(classes, segment) |> group_regions;
};

let region =
  testable(
    Fmt.using(
      ((text, clss)) => {
        let label =
          switch (clss) {
          | [] => "static"
          | _ => String.concat(~sep=" ", clss)
          };
        label ++ "(\"" ++ text ++ "\")";
      },
      Fmt.string,
    ),
    ((t1, c1), (t2, c2)) =>
    String.equal(t1, t2) && List.equal(String.equal, c1, c2)
  );

let s = text => (text, []);
let d = text => (text, ["dynamic"]);

let ann = ConstructorMap.empty_variant_ann;

let mk_sum_none_some_unknown = () =>
  Typ.fresh(
    Sum([
      ConstructorMap.Variant("None", ann, None),
      ConstructorMap.Variant(
        "Some",
        ann,
        Some(Typ.fresh(Unknown(Internal))),
      ),
    ]),
  );

let mk_sum_none_some_int = () =>
  Typ.fresh(
    Sum([
      ConstructorMap.Variant("None", ann, None),
      ConstructorMap.Variant("Some", ann, Some(Typ.fresh(Atom(Atom.Int)))),
    ]),
  );

let sum_partial_diff_test =
  test_case(
    "Sum type — partially different (+None +Some(?) vs +None +Some(Int))",
    `Quick,
    () => {
      let result =
        classify_regions(mk_sum_none_some_unknown(), mk_sum_none_some_int());
      check(
        list(region),
        "None static, Int dynamic",
        [s("+ None + Some("), d("Int"), s(")")],
        result,
      );
    },
  );

let sum_fully_diff_test =
  test_case(
    "Sum type — fully different (? vs +None +Some(Int))",
    `Quick,
    () => {
      let result =
        classify_regions(
          Typ.fresh(Unknown(Internal)),
          mk_sum_none_some_int(),
        );
      check(
        list(region),
        "all dynamic",
        [d("+ None + Some(Int)")],
        result,
      );
    },
  );

let sum_same_test =
  test_case(
    "Sum type — same constructors, same types",
    `Quick,
    () => {
      let result =
        classify_regions(mk_sum_none_some_int(), mk_sum_none_some_int());
      check(list(region), "all static", [s("+ None + Some(Int)")], result);
    },
  );

let prod_partial_diff_test =
  test_case(
    "Product type — partially different ((Int, ?) vs (Int, String))",
    `Quick,
    () => {
      let result = classify_regions(typ("(Int, ?)"), typ("(Int, String)"));
      check(
        list(region),
        "Int static, String dynamic",
        [s("(Int,"), d("String"), s(")")],
        result,
      );
    },
  );

let arrow_diff_codomain_test =
  test_case(
    "Arrow type — different codomain (Int -> ? vs Int -> String)",
    `Quick,
    () => {
      let result = classify_regions(typ("Int -> ?"), typ("Int -> String"));
      check(
        list(region),
        "Int and -> static, String dynamic",
        [s("Int ->"), d("String")],
        result,
      );
    },
  );

let alias_exact_match_test =
  test_case(
    "Type alias — Var(MyList) vs [Int] with alias MyList = [Int]",
    `Quick,
    () => {
      let ctx =
        Ctx.extend_tvar(
          Ctx.empty,
          {
            name: TyVar.of_written("MyList"),
            in_term: TyVar.of_written("MyList"),
            id: Id.mk(),
            written_at: None,
            kind: Singleton(typ("[Int]")),
            typ_kind: TypKind.Type,
          },
        );
      let result = classify_regions(~ctx, typ("MyList"), typ("[Int]"));
      check(list(region), "all static", [s("[Int]")], result);
    },
  );

let alias_partial_diff_test =
  test_case(
    "Type alias — Var(Pair) expands to (Int, ?) vs (Int, String)",
    `Quick,
    () => {
      let ctx =
        Ctx.extend_tvar(
          Ctx.empty,
          {
            name: TyVar.of_written("Pair"),
            in_term: TyVar.of_written("Pair"),
            id: Id.mk(),
            written_at: None,
            typ_kind: TypKind.Type,
            kind: Singleton(typ("(Int, ?)")),
          },
        );
      let result =
        classify_regions(~ctx, typ("Pair"), typ("(Int, String)"));
      check(
        list(region),
        "Int static, String dynamic",
        [s("(Int,"), d("String"), s(")")],
        result,
      );
    },
  );

let sum_missing_constructor_test =
  test_case(
    "Sum type — dynamic missing constructor (+None +Some(Int) vs +Some(Int))",
    `Quick,
    () => {
      let result =
        classify_regions(
          mk_sum_none_some_int(),
          Typ.fresh(
            Sum([
              ConstructorMap.Variant(
                "Some",
                ann,
                Some(Typ.fresh(Atom(Atom.Int))),
              ),
            ]),
          ),
        );
      /* Dynamic is missing None, so entire dynamic Sum is highlighted */
      check(list(region), "all dynamic", [d("+ Some(Int)")], result);
    },
  );

let alias_on_dynamic_side_test =
  test_case(
    "Type alias — [Int] vs Var(MyList) with alias MyList = [Int]",
    `Quick,
    () => {
      let ctx =
        Ctx.extend_tvar(
          Ctx.empty,
          {
            name: TyVar.of_written("MyList"),
            in_term: TyVar.of_written("MyList"),
            id: Id.mk(),
            written_at: None,
            kind: Singleton(typ("[Int]")),
            typ_kind: TypKind.Type,
          },
        );
      let result = classify_regions(~ctx, typ("[Int]"), typ("MyList"));
      /* Printed as the alias name, but no dynamic highlighting since
         the alias expands to the same type */
      check(list(region), "all static", [s("MyList")], result);
    },
  );

/* A single tuple type argument keeps its own parens even after
   normalization drops the written ones: `T(Int, Bool)` would be two
   arguments. */
let tuple_argument_test =
  test_case(
    "Single tuple type argument prints doubly parenthesized",
    `Quick,
    () => {
      let ty =
        Typ.fresh(
          TypParamAp(
            Typ.fresh(Var(TyVar.of_written("List"))),
            Typ.normalize(Ctx.empty, typ("(Int, Bool)")),
          ),
        );
      let result = classify_regions(ty, ty);
      check(
        list(region),
        "List((Int, Bool))",
        [s("List((Int, Bool))")],
        result,
      );
    },
  );

/* Several type arguments print as one comma-separated list. */
let type_arguments_test =
  test_case(
    "Type arguments print as a list",
    `Quick,
    () => {
      let result =
        classify_regions(typ("Either(Int, ?)"), typ("Either(Int, Bool)"));
      check(
        list(region),
        "Bool dynamic",
        [s("Either(Int,"), d("Bool"), s(")")],
        result,
      );
    },
  );

let region_tests = [
  tuple_argument_test,
  type_arguments_test,
  sum_partial_diff_test,
  sum_fully_diff_test,
  sum_same_test,
  sum_missing_constructor_test,
  prod_partial_diff_test,
  arrow_diff_codomain_test,
  alias_exact_match_test,
  alias_partial_diff_test,
  alias_on_dynamic_side_test,
];

/* The dynamic ids, and the one segment they describe, reported two ways.
   The id sets are deliberately different: `emitted` includes Grout and
   Secondary, because a runtime-derived node can legitimately print as Grout
   -- an Unknown does, with show_unknown_as_hole off -- and including it is
   harmless. `tiles` is what Code.re actually colours, so it is the right set
   to require full coverage of. */
type printed = {
  dynamic_ids: Id.Set.t,
  emitted: Id.Set.t,
  tiles: Id.Set.t,
};

let dynamic_ids_and_printed =
    (~static_typ: Typ.t, ~dynamic_typ: Typ.t): printed => {
  let (seg, dynamic_ids) =
    shown_diff(~settings, ~against=static_typ, dynamic_typ);
  {
    dynamic_ids,
    emitted: Segment.ids(seg) |> Id.Set.of_list,
    tiles: tile_ids(seg) |> Id.Set.of_list,
  };
};

/* The ids of the holes that print as their one piece, with nothing of their
   own: the malformed label of `x. (?)` is one. */
let unprinted_ids = (ty: Typ.t): Id.Set.t => {
  let ids = ref([]);
  let _: Typ.t =
    Typ.map_term(
      ~f_label=
        (continue, l: Label.t) => {
          switch (l.term) {
          | MultiHole([_]) => ids := Label.ids(l) @ ids^
          /* Anything else prints with its ids. */
          | _ => ()
          };
          continue(l);
        },
      ty,
    );
  Id.Set.of_list(ids^);
};

/* The full grammar reaches more forms but often draws a leaf. Mix in the
   nested types that exercise parentheses and ids below the root. */
let printed_types = depth =>
  QCheck.oneof([
    QCheck_Util.arb_typ(~minimal_idents=false, depth),
    QCheck_Util.arb_typ_full(),
  ]);

let quick_types =
  QCheck.oneof([
    QCheck_Util.arb_typ(~minimal_idents=false, 5),
    QCheck_Util.arb_typ_full(~fuel=2, ~size=5, ()),
  ]);

/* SOUNDNESS. Every id in the set must appear somewhere in the segment. An id that
   appears nowhere describes nothing, and means the dynamic_ids and the segment were
   computed from different types. */
let qcheck_dynamic_ids_are_emitted =
  QuickAndSlow.law(
    ~quick=20,
    ~count=300,
    ~slow_cases=QCheck.pair(printed_types(12), printed_types(12)),
    "every dynamic id appears in the printed segment",
    QCheck.pair(quick_types, quick_types),
    ((static_typ, dynamic_typ)) => {
      let { dynamic_ids, emitted, _ } =
        dynamic_ids_and_printed(~static_typ, ~dynamic_typ);
      let unprinted = unprinted_ids(dynamic_typ);
      Id.Set.to_list(dynamic_ids)
      |> List.for_all(~f=id =>
           Id.Set.mem(emitted, id) || Id.Set.mem(unprinted, id)
         );
    },
  );

/* COMPLETENESS, in the case that needs no oracle. If statics knew nothing, the
   whole type came from runtime, and every tile of its print is green. */
let every_tile_is_green = (dynamic_typ: Typ.t): bool => {
  let { dynamic_ids, tiles, _ } =
    dynamic_ids_and_printed(
      ~static_typ=Typ.fresh(Unknown(Internal)),
      ~dynamic_typ,
    );
  Id.Set.is_subset(tiles, ~of_=dynamic_ids);
};

/* Runtime learned nothing from an unknown type, nor from an application that is
   one, `(abs t -> ?)(Int)`: nothing there should be green. */
let rec says_nothing = (typ: Typ.t): bool => {
  let is_unknown = (typ: Typ.t) =>
    switch (Typ.term_of(typ)) {
    | Unknown(_) => true
    /* A name or a projection says something, whatever it stands for. */
    | _ => false
    };
  switch (Typ.term_of(typ)) {
  | TypParamAp(_) => is_unknown(Typ.weak_head_normalize(Ctx.empty, typ))
  | Parens(typ) => says_nothing(typ)
  /* As above. */
  | _ => is_unknown(typ)
  };
};

let qcheck_fully_dynamic_colours_everything =
  QuickAndSlow.law(
    ~quick=20,
    ~count=300,
    ~slow_cases=printed_types(12),
    "a wholly runtime-derived type has every tile green",
    quick_types,
    dynamic_typ => {
      QCheck.assume(!says_nothing(dynamic_typ));
      every_tile_is_green(dynamic_typ);
    },
  );

/* A type runtime merely confirmed has nothing to colour. */
let qcheck_identical_colours_nothing =
  QuickAndSlow.law(
    ~quick=20,
    ~count=300,
    ~slow_cases=printed_types(12),
    "a type identical to the static one dynamic_ids nothing",
    quick_types,
    typ => {
      let { dynamic_ids, _ } =
        dynamic_ids_and_printed(~static_typ=typ, ~dynamic_typ=typ);
      Id.Set.is_empty(dynamic_ids);
    },
  );

/* A type in a malformed label is part of the type too. */
let malformed_label_test =
  test_case("a sum in a malformed label is coloured", `Quick, () =>
    List.iter(
      ["Int. (+ B)", "Int. (+ B(Int) + C)"],
      ~f=text => {
        let { dynamic_ids, tiles, _ } =
          dynamic_ids_and_printed(
            ~static_typ=Typ.fresh(Unknown(Internal)),
            ~dynamic_typ=typ(text),
          );
        check(bool, text, true, Id.Set.is_subset(tiles, ~of_=dynamic_ids));
      },
    )
  );

/* The invariant the whole scheme rests on: a prepared type already carries
   every id printing it consumes, so the printer never mints one. An id
   minted while printing is in the DOM but in no type, so nothing can name
   it and the token it labels can never be coloured. */
let qcheck_prepared_ids_are_sufficient =
  QuickAndSlow.law(
    ~quick=30,
    ~count=500,
    ~slow_cases=printed_types(20),
    "a prepared type carries every id printing it consumes",
    quick_types,
    typ =>
    TypToSegment.ids_sufficient(~settings, typ)
  );

/* Unit pins for the id counts typ_to_pretty pads from. */
let count_tests =
  IdTagged.FreshGrammar.Typ.[
    test_case(
      "A constructor inside a type hole has ids for name and argument",
      `Quick,
      () => {
        let variant =
          ConstructorMap.Variant(
            "A",
            ConstructorMap.empty_variant_ann,
            Some(int()),
          );
        let hole = unknown(Hole(MultiHole([Typ(sum([variant]))])));
        switch (PadIds.pad_typ_ids(hole).term) {
        | Unknown(
            Hole(
              MultiHole([Typ({ term: Sum([Variant(_, ann, _)]), _ })]),
            ),
          ) =>
          check(Alcotest.int, "name and argument", 2, List.length(ann.ids))
        | _ => fail("lost the sum inside the hole")
        };
      },
    ),
    test_case(
      "necessary_ids matches what each form consumes",
      `Quick,
      () => {
        let check_count = (name, expected, typ) =>
          check(Alcotest.int, name, expected, PadIds.necessary_ids(typ));
        check_count("unit prints from rep_id", 1, Prod([]) |> Typ.temp);
        check_count(
          "a pair needs one separator",
          1,
          Prod([Unlabeled(int()), Unlabeled(bool())]) |> Typ.temp,
        );
        check_count(
          "a triple needs two separators",
          2,
          Prod([Unlabeled(int()), Unlabeled(bool()), Unlabeled(string())])
          |> Typ.temp,
        );
        check_count("Void prints from rep_id", 1, Sum([]) |> Typ.temp);
        check_count("Int prints from rep_id", 1, int());
        check_count(
          "an empty sig prints from rep_id",
          1,
          Sig([]) |> Typ.temp,
        );
        let sig_item = (): Sig.t => Sig.temp(EmptyHole);
        check_count(
          "a one-item sig prints from rep_id",
          1,
          Sig([sig_item()]) |> Typ.temp,
        );
        check_count(
          "a three-item sig needs two separators plus rep_id",
          3,
          Sig([sig_item(), sig_item(), sig_item()]) |> Typ.temp,
        );
      },
    ),
  ];
/* The tiles of a segment that print one token, by id, with that token. */
let rec token_tiles = (s: Segment.t): list((Id.t, string)) =>
  List.concat_map(
    s,
    ~f=
      fun
      | Piece.Tile(t) =>
        (
          switch (Tile.label(t)) {
          | [token] => [(t.id, token)]
          | _ => []
          }
        )
        @ token_tiles(List.concat(t.children))
      | Grout(_)
      | Secondary(_)
      | Projector(_) => [],
  );

/* Each token [typ], shown where [ctx] is in scope, prints for a type
   variable, with the name it shows and then its tag, by
   typ_to_segment_shown. */
let printed_vars = (~ctx=?, typ: Typ.t): list((string, string)) => {
  let (segment, shown) =
    TypToSegment.typ_to_segment_shown(
      ~settings,
      ~show=Typ.show_vars_in(~ctx?, [typ]),
      typ,
    );
  List.filter_map(token_tiles(segment), ~f=((id, token)) =>
    Id.Map.find(shown, id)
    |> Option.map(~f=({ written, tag, _ }: Typ.shown_var) =>
         (token, written ++ Option.value(tag, ~default=""))
       )
  );
};

/* An implicit `poly a -> body`. */
let implicit_poly = (body: Typ.t): Typ.t =>
  IdTagged.mk_internal(
    [Id.mk_implicit()],
    Poly(
      IdTagged.mk_internal(
        [Id.mk_implicit()],
        Var(TyVar.of_written("a")): TPat.term,
      ),
      body,
    ): Typ.term,
  );

let applied_tests = [
  test_case(
    "written type functions are applied around and under an implicit poly",
    `Quick,
    () => {
      let print = (~show_implicit_quantifiers, ty) => {
        let segment =
          TypToSegment.typ_to_segment(
            ~settings=
              ProjectorInfo.seg_settings(
                ~inline=true,
                ~show_implicit_quantifiers,
              ),
            ~ctx=Ctx.empty,
            ty,
          );
        check(
          bool,
          "an id names two tiles",
          false,
          List.contains_dup(tile_ids(segment), ~compare=Id.compare),
        );
        Printer.of_segment(~holes="?", segment);
      };
      List.iter(
        [
          (
            implicit_poly(typ("(abs b -> (b, b))([a])")),
            "([a], [a])",
            "poly a -> ([a], [a])",
          ),
          (
            implicit_poly(
              typ("{ type F(b) = (b, b); let x : F(a); let y : F(a) }"),
            ),
            "(x=(a, a), y=(a, a))",
            "poly a -> (x=(a, a), y=(a, a))",
          ),
          /* What a type prints as decides what is outermost in it. */
          (
            Typ.temp(
              TypParamAp(typ("abs b -> b"), implicit_poly(typ("a -> a"))),
            ),
            "a -> a",
            "poly a -> a -> a",
          ),
          (
            Typ.temp(
              TypParamAp(
                typ("abs b -> (b, b)"),
                implicit_poly(typ("a -> a")),
              ),
            ),
            "(poly a -> a -> a, poly a -> a -> a)",
            "(poly a -> a -> a, poly a -> a -> a)",
          ),
        ],
        ~f=((ty, hidden, shown)) => {
          check(
            string,
            "hidden",
            hidden,
            print(~show_implicit_quantifiers=false, ty),
          );
          check(
            string,
            "shown",
            shown,
            print(~show_implicit_quantifiers=true, ty),
          );
        },
      );
    },
  ),
];

let shown_text = ty => {
  let show = Typ.show_vars_in([ty]);
  let (seg, _) = TypToSegment.typ_to_segment_shown(~settings, ~show, ty);
  Printer.of_segment(~holes="?", seg);
};

/* Omit the closer inside a list, so the unfinished type has the same
   precedence alone and as a tuple entry. */
let unfinished_types = {
  open QCheck.Gen;
  let gen = {
    let* opener = oneof_list(["+ A(", "+ A + B(", "(", "(x=", "["]);
    let+ ty = quick_types.gen;
    "[" ++ opener ++ QCheck_Util.show_core_typ(ty) ++ "]";
  };
  QCheck.make(~print=Fn.id, gen);
};

let shown_twice =
  QuickAndSlow.law(
    ~quick=6,
    ~count=500,
    "an unfinished type prints the same in both copies",
    unfinished_types,
    text => {
      let parse_ty = () =>
        switch (AtOnce.exp("1 : " ++ text).term) {
        | Asc(_, t) => t
        | _ => QCheck.Test.fail_report("expected an ascription")
        };
      let ty1 = parse_ty();
      let ty2 = parse_ty();
      let unfinished = ref(false);
      TermTags.iter(
        ~types=Fn.id,
        tag =>
          if (!List.is_empty(tag.incomplete)) {
            unfinished := true;
          },
        Typ(ty1),
      );
      if (! unfinished^) {
        QCheck.Test.fail_report("no missing delimiter");
      };
      let distinct = Typ.fresh(Prod([Unlabeled(ty1), Unlabeled(ty2)]));
      let shared = Typ.fresh(Prod([Unlabeled(ty1), Unlabeled(ty1)]));
      let expected = shown_text(distinct);
      let actual = shown_text(shared);
      String.equal(expected, actual)
      || QCheck.Test.fail_reportf("Expected %s, got %s", expected, actual);
    },
  );

let shown_var_tests = [
  test_case("Unfinished types keep their missing delimiters", `Quick, () =>
    List.iter(
      [
        (
          "let p : proof_of (1 == 1 end = ? in (p, p)",
          "(proof_of(1 == 1 end, proof_of(1 == 1 end)",
        ),
        (
          "let p : proof_of if true then 1 end = ? in (p, p)",
          "(proof_of if true then 1 end, proof_of if true then 1 end)",
        ),
        (
          "theorem t = (1 == 1 in (t, t)",
          "(proof_of(1 == 1 end, proof_of(1 == 1 end)",
        ),
        ("1 : [test a -> b]", "[test a -> b]"),
        ("let p : proof_of x.(a end = ? in p", "proof_of x. (a end"),
        ("let p : [(Int] = ? in (p, p)", "([(Int], [(Int])"),
        ("let p : [+ A(Int] = ? in (p, p)", "([+ A(Int], [+ A(Int])"),
        ("let p : [+A(Int] = ? in (p, p) + 1", "([+ A(Int], [+ A(Int])"),
        (
          "let p : proof_of (type T = + A(Int) + B(Bool in 1) end = ? in (p, p)",
          "(proof_of(type T = + A(Int) + B(Bool in 1) end, proof_of(type T = + A(Int) + B(Bool in 1) end)",
        ),
        (
          "let p : proof_of (module M = { type T = + A(Int } in 1) end = ? in (p, p)",
          "(proof_of(module M = { type T = + A(Int } in 1) end, proof_of(module M = { type T = + A(Int } in 1) end)",
        ),
      ],
      ~f=((src, expected)) => {
        let e = AtOnce.exp(src);
        /* In the addition error the inspector shows the left operand. */
        let ty =
          switch (e.term) {
          | Let(_, _, { term: BinOp(_, pair, _), _ }) =>
            let info =
              Statics.Map.lookup_exp(
                Exp.rep_id(pair),
                Test_Statics_Prelude.statics(e),
              )
              |> Option.value_exn;
            info.syn_ty;
          | _ => Test_Statics_Prelude.type_of(e) |> Option.value_exn
          };
        check(string, src, expected, shown_text(ty));
      },
    )
  ),
  test_case(
    "a signature's member is tagged at each of its uses",
    `Quick,
    () => {
      /* `X` bound twice, both written `X`; the signature's items mean the
         first. */
      let x = TyVar.of_written("X");
      let ctx =
        List.fold(
          [
            (x, "5b7a0000-0000-4000-8000-000000000000"),
            (
              TyVar_Util.renamed("X", 1),
              "077c0000-0000-4000-8000-000000000000",
            ),
          ],
          ~init=Ctx.empty,
          ~f=(ctx, (name, id)) =>
          Ctx.extend_tvar(
            ctx,
            {
              name,
              in_term: x,
              id: Id.v(id),
              written_at: IdTagged.place_of_id(Id.v(id)),
              kind: Abstract,
              typ_kind: TypKind.Type,
            },
          )
        );
      let shown = src => printed_vars(~ctx, typ(src));
      check(
        list(pair(string, string)),
        "a member",
        [("X", "X~5b7"), ("X", "X~5b7")],
        shown("{ type T = X; let p : T; let q : T }"),
      );
      check(
        list(pair(string, string)),
        "a member with a parameter",
        [("X", "X~5b7"), ("X", "X~5b7"), ("X", "X~5b7")],
        shown("{ type F(a) = (a, X); let p : F(X); let q : F(Int) }"),
      );
    },
  ),
  test_case(
    "of two variables, the one that its written name finds has no tag (2955/F14)",
    `Quick,
    () => {
      /* `x : X`, and `y` of a variable that nobody can name. */
      let x = TyVar.of_written("X");
      let hidden = TyVar_Util.renamed("X", 1);
      let ctx =
        List.fold(
          [
            (x, "5b7a0000-0000-4000-8000-000000000000"),
            (hidden, "077c0000-0000-4000-8000-000000000000"),
          ],
          ~init=Ctx.empty,
          ~f=(ctx, (name, id)) =>
          Ctx.extend_tvar(
            ctx,
            {
              name,
              in_term: name,
              id: Id.v(id),
              written_at: IdTagged.place_of_id(Id.v(id)),
              kind: Abstract,
              typ_kind: TypKind.Type,
            },
          )
        );
      let var = x => Typ.temp(Var(x));
      check(
        list(pair(string, string)),
        "both",
        [("X", "X"), ("X", "X~077")],
        printed_vars(
          ~ctx,
          Typ.temp(Prod([Unlabeled(var(x)), Unlabeled(var(hidden))])),
        ),
      );
    },
  ),
  test_case(
    "each binder shown is the tile printing it, even when the type repeats it",
    `Quick,
    () => {
      /* An alias expanded twice repeats its rec binder node, ids and all. */
      let rec_e =
        IdTagged.mk_internal(
          [Id.mk()],
          Rec(
            IdTagged.mk_internal(
              [Id.mk()],
              Var(TyVar.of_written("E")): TPat.term,
            ),
            IdTagged.mk_internal(
              [Id.mk()],
              Var(TyVar.of_written("E")): Typ.term,
            ),
          ): Typ.term,
        );
      check(
        list(pair(string, string)),
        "each token printed for a type variable, and the name it shows",
        List.init(4, ~f=_ => ("E", "E")),
        printed_vars(
          Prod([Unlabeled(rec_e), Unlabeled(rec_e)]) |> Typ.temp,
        ),
      );
    },
  ),
  test_case(
    "a binder the type repeats shows by where each copy is",
    `Quick,
    () => {
      /* `poly A -> poly X -> (A, X)` applied to an `X` in scope and to
         `Int`: both instances keep the ids of the type they instantiate,
         and the first's binder is renamed apart from its argument. */
      let (outer, binder, use) = (Id.mk(), Id.mk(), Id.mk());
      let x = TyVar.of_written("X");
      let instance = (bound, arg) =>
        Poly(
          IdTagged.mk_internal([binder], Var(bound): TPat.term),
          Prod([
            Unlabeled(arg),
            Unlabeled(IdTagged.mk_internal([use], Var(bound): Typ.term)),
          ])
          |> Typ.temp,
        )
        |> Typ.temp;
      check(
        list(pair(string, string)),
        "each token printed for a type variable, and how it shows",
        [
          ("X", "X"),
          ("X", "X~" ++ Id.str3(outer)),
          ("X", "X"),
          ("X", "X"),
          ("X", "X"),
        ],
        printed_vars(
          ~ctx=
            Ctx.extend_tvar(
              Ctx.empty,
              {
                name: x,
                in_term: x,
                id: outer,
                written_at: IdTagged.place_of_id(outer),
                kind: Abstract,
                typ_kind: TypKind.Type,
              },
            ),
          Prod([
            Unlabeled(
              instance(TyVar_Util.renamed("X", 1), Var(x) |> Typ.temp),
            ),
            Unlabeled(instance(x, Atom(Int) |> Typ.temp)),
          ])
          |> Typ.temp,
        ),
      );
    },
  ),
  test_case(
    "each type variable shown is the tile printing it",
    `Quick,
    () => {
      let var = x => Var(TyVar.of_written(x)) |> Typ.temp;
      check(
        list(pair(string, string)),
        "each token printed for a type variable, and the name it shows",
        [("T", "T"), ("U", "U"), ("T", "T")],
        printed_vars(
          Arrow(
            var("T"),
            Prod([
              Unlabeled(var("U")),
              Unlabeled(List(var("T")) |> Typ.temp),
            ])
            |> Typ.temp,
          )
          |> Typ.temp,
        ),
      );
    },
  ),
  test_case(
    "types a type function's binder shadows are tagged apart once applied",
    `Quick,
    () => {
      /* `X` bound twice, at sites whose ids start alike. Only the first is
         shadowed until the `poly` binds an `X` around both. */
      let x = TyVar.of_written("X");
      let later = TyVar_Util.renamed("X", 1);
      let ctx =
        List.fold(
          [
            (x, "5b7a0000-0000-4000-8000-000000000000"),
            (later, "5b7c0000-0000-4000-8000-000000000000"),
          ],
          ~init=Ctx.empty,
          ~f=(ctx, (name, id)) =>
          Ctx.extend_tvar(
            ctx,
            {
              name,
              in_term: name,
              id: Id.v(id),
              written_at: IdTagged.place_of_id(Id.v(id)),
              kind: Abstract,
              typ_kind: TypKind.Type,
            },
          )
        );
      let var = x => Var(x) |> Typ.temp;
      let (a, b) = (TyVar.of_written("a"), TyVar.of_written("b"));
      let binder = x => Var(x) |> TPat.temp;
      /* (abs a, b -> poly X -> (a, b))(X, X) */
      let applied =
        TypParamAp(
          TypAbs(
            Tuple([binder(a), binder(b)]) |> TPat.temp,
            Poly(
              binder(x),
              Prod([Unlabeled(var(a)), Unlabeled(var(b))]) |> Typ.temp,
            )
            |> Typ.temp,
          )
          |> Typ.temp,
          TypTuple([var(x), var(later)]) |> Typ.temp,
        )
        |> Typ.temp;
      check(
        list(pair(string, string)),
        "each token printed for a type variable, and how it shows",
        [("X", "X"), ("X", "X~5b7a"), ("X", "X~5b7c")],
        printed_vars(~ctx, applied),
      );
    },
  ),
];

/* A labeled singleton prints as its field, so the Prod's ids have to land
   on the parens the printer adds around it, or they colour nothing. */
let labeled_singleton_ids_emitted =
  test_case(
    "labeled singleton's ids are emitted",
    `Quick,
    () => {
      let { dynamic_ids, emitted, _ } =
        dynamic_ids_and_printed(
          ~static_typ=IdTagged.FreshGrammar.Typ.prod([]),
          ~dynamic_typ=
            IdTagged.FreshGrammar.Typ.(
              prod_entries([
                labeled'(
                  IdTagged.FreshGrammar.Label.explicit_non_label(),
                  string(),
                ),
              ])
            ),
        );
      check(
        bool,
        "subset",
        true,
        Id.Set.is_subset(dynamic_ids, ~of_=emitted),
      );
    },
  );

/* A bad sum entry `+ (_=T)` keeps its parens, and they carry the singleton
   Prod's ids. */
let labeled_singleton_sum_entry_ids_emitted =
  test_case(
    "labeled singleton sum entry's ids are emitted",
    `Quick,
    () => {
      let { dynamic_ids, emitted, _ } =
        dynamic_ids_and_printed(
          ~static_typ=IdTagged.FreshGrammar.Typ.prod([]),
          ~dynamic_typ=
            Typ.fresh(
              Sum([
                ConstructorMap.BadEntry(
                  IdTagged.FreshGrammar.Typ.(
                    prod_entries([
                      labeled'(
                        IdTagged.FreshGrammar.Label.explicit_non_label(),
                        var("t"),
                      ),
                    ])
                  ),
                ),
              ]),
            ),
        );
      check(
        bool,
        "subset",
        true,
        Id.Set.is_subset(dynamic_ids, ~of_=emitted),
      );
    },
  );

let repeated_written_parens_kept =
  test_case(
    "repeated written parens keep their parentheses when an incomplete tile is present",
    `Quick,
    () => {
      let parse_ty = src =>
        switch (Test_Statics_Prelude.parse_exp("? : " ++ src).term) {
        | Asc(_, t) => t
        /* the program is an ascription; any other parse is a failure */
        | _ => failf("not an ascription: %s", src)
        };
      let p1 = parse_ty("(Int)");
      let p2 = parse_ty("(Int)");
      let incomplete = parse_ty("[Int");
      let mk = (a, b) =>
        IdTagged.FreshGrammar.Typ.unknown(
          Hole(MultiHole([Typ(a), Typ(b), Typ(incomplete)])),
        );
      let print = ty =>
        Printer.of_segment(
          ~holes="?",
          TypToSegment.typ_to_segment(~settings, ty),
        );
      check(
        string,
        "shared id prints like distinct ids",
        print(mk(p1, p2)),
        print(mk(p1, p1)),
      );
    },
  );

let tests = [
  ("TypToSegment.Signatures", signature_tests),
  ("TypToSegment.Regions", region_tests),
  ("TypToSegment.Applied", applied_tests),
  ("TypToSegment.ShownVars", shown_var_tests @ shown_twice),
  (
    "TypToSegment.Ids",
    count_tests
    @ [
      labeled_singleton_ids_emitted,
      malformed_label_test,
      labeled_singleton_sum_entry_ids_emitted,
      repeated_written_parens_kept,
    ]
    @ qcheck_dynamic_ids_are_emitted
    @ qcheck_fully_dynamic_colours_everything
    @ qcheck_identical_colours_nothing
    @ qcheck_prepared_ids_are_sufficient,
  ),
];

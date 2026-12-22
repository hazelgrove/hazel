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
let settings = ProjectorInfo.seg_settings(~inline=true);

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
let typ = (src: string): Typ.t =>
  switch (
    Parser.to_segment(src, ~root=Typ)
    |> Option.map(~f=MakeTerm.for_projection)
  ) {
  | Some(Some(Typ(t))) => t
  | _ => Alcotest.failf("could not parse the type `%s`", src)
  };

/* The regions of the printed type, each tagged with the classes Code.re
   would give it. */
let classify_regions =
    (~ctx: option(Ctx.t)=?, static_typ: Typ.t, dynamic_typ: Typ.t)
    : list((string, list(string))) => {
  let (segment, dynamic_ids) =
    TypToSegment.typ_to_segment_with_diff_ids(
      ~settings,
      ~ctx?,
      ~against=static_typ,
      dynamic_typ,
    );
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
            id: Id.mk(),
            kind: Singleton(typ("[Int]")),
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
            id: Id.mk(),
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
            id: Id.mk(),
            kind: Singleton(typ("[Int]")),
          },
        );
      let result = classify_regions(~ctx, typ("[Int]"), typ("MyList"));
      /* Printed as the alias name, but no dynamic highlighting since
         the alias expands to the same type */
      check(list(region), "all static", [s("MyList")], result);
    },
  );

let region_tests = [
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
    TypToSegment.typ_to_segment_with_diff_ids(
      ~settings,
      ~against=static_typ,
      dynamic_typ,
    );
  {
    dynamic_ids,
    emitted: Segment.ids(seg) |> Id.Set.of_list,
    tiles: tile_ids(seg) |> Id.Set.of_list,
  };
};

/* SOUNDNESS. Every id in the set must appear somewhere in the segment. An id that
   appears nowhere describes nothing, and means the dynamic_ids and the segment were
   computed from different types. */
let qcheck_dynamic_ids_are_emitted =
  QCheck.Test.make(
    ~name="every dynamic id appears in the printed segment",
    ~count=300,
    QCheck.pair(
      QCheck_Util.arb_typ(~minimal_idents=false, 12),
      QCheck_Util.arb_typ(~minimal_idents=false, 12),
    ),
    ((static_typ, dynamic_typ)) => {
      let { dynamic_ids, emitted, _ } =
        dynamic_ids_and_printed(~static_typ, ~dynamic_typ);
      Id.Set.is_subset(dynamic_ids, ~of_=emitted);
    },
  );

/* COMPLETENESS, in the case that needs no oracle: if statics knew nothing
   then the whole type came from runtime, so every tile must be green. */
let qcheck_fully_dynamic_colours_everything =
  QCheck.Test.make(
    ~name="a wholly runtime-derived type has every tile green",
    ~count=300,
    QCheck_Util.arb_typ(~minimal_idents=false, 12),
    dynamic_typ => {
      /* Only meaningful when runtime refined something: if the dynamic type
         is itself unknown, nothing was learned and nothing should be green. */
      QCheck.assume(
        switch (Typ.term_of(dynamic_typ)) {
        | Unknown(_) => false
        | _ => true
        },
      );
      let { dynamic_ids, tiles, _ } =
        dynamic_ids_and_printed(
          ~static_typ=Typ.fresh(Unknown(Internal)),
          ~dynamic_typ,
        );
      Id.Set.is_subset(tiles, ~of_=dynamic_ids);
    },
  );

/* A type runtime merely confirmed has nothing to colour. */
let qcheck_identical_colours_nothing =
  QCheck.Test.make(
    ~name="a type identical to the static one dynamic_ids nothing",
    ~count=300,
    QCheck_Util.arb_typ(~minimal_idents=false, 12),
    typ => {
      let { dynamic_ids, _ } =
        dynamic_ids_and_printed(~static_typ=typ, ~dynamic_typ=typ);
      Id.Set.is_empty(dynamic_ids);
    },
  );

/* The invariant the whole scheme rests on: a prepared type already carries
   every id printing it consumes, so the printer never mints one. An id
   minted while printing is in the DOM but in no type, so nothing can name
   it and the token it labels can never be coloured. */
let qcheck_prepared_ids_are_sufficient =
  QCheck.Test.make(
    ~name="a prepared type carries every id printing it consumes",
    ~count=500,
    QCheck_Util.arb_typ(~minimal_idents=false, 20),
    typ =>
    TypToSegment.ids_sufficient(~settings, typ)
  );

/* Unit pins for the id counts typ_to_pretty pads from. */
let count_tests =
  IdTagged.FreshGrammar.Typ.[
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
          Prod([int(), bool()]) |> Typ.temp,
        );
        check_count(
          "a triple needs two separators",
          2,
          Prod([int(), bool(), string()]) |> Typ.temp,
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
    TypToSegment.typ_to_segment_shown(~settings, ~ctx?, typ);
  List.filter_map(token_tiles(segment), ~f=((id, token)) =>
    Id.Map.find(shown, id)
    |> Option.map(~f=({ written, tag, _ }: Typ.shown_var) =>
         (token, written ++ Option.value(tag, ~default=""))
       )
  );
};

let shown_var_tests = [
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
        printed_vars(Prod([rec_e, rec_e]) |> Typ.temp),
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
          Prod([arg, IdTagged.mk_internal([use], Var(bound): Typ.term)])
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
                id: outer,
                kind: Abstract,
              },
            ),
          Prod([
            instance(TyVar_Util.renamed("X", 1), Var(x) |> Typ.temp),
            instance(x, Atom(Int) |> Typ.temp),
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
            Prod([var("U"), List(var("T")) |> Typ.temp]) |> Typ.temp,
          )
          |> Typ.temp,
        ),
      );
    },
  ),
];

let abstract_rec_tests = {
  let typ_testable = testable(Typ.pp, Typ.fast_equal);
  let inspector_settings: ExpToSegment.Settings.t = {
    secondary: AutoFormat,
    parenthesization: Defensive,
    label_format: QuoteWhenNecessary,
    inline: true,
    fold_case_clauses: false,
    fold_fn_bodies: `NoFold,
    hide_fixpoints: false,
    show_ascriptions: true,
    show_filters: false,
    show_unknown_as_hole: true,
    use_literal_lexemes: false,
    hole_tiles: false,
    project_tables: false,
  };
  let print_shown_typ = (~ctx: Ctx.t, ~keep_outer_rec=false, t: Typ.t): string =>
    TypToSegment.typ_to_segment_shown(
      ~settings=inspector_settings,
      ~ctx,
      ~keep_outer_rec,
      t,
    )
    |> fst
    |> Printer.of_segment(~holes="?", ~refractors=[]);
  let print_abstracted =
      (~ctx: Ctx.t=Ctx.empty, ~keep_outer_rec=false, src: string): string =>
    typ(src) |> print_shown_typ(~ctx, ~keep_outer_rec);
  let info_map = (src: string): Statics.Map.t =>
    switch (Parser.to_term(src, ~root=Exp)) {
    | Some(e) =>
      fst(
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Operators.default_mode)),
          e,
        ),
      )
    | None => Alcotest.failf("could not parse `%s`", src)
    };
  let exp_types = (~is_target: Exp.term => bool, src: string): list(string) =>
    Id.Map.fold(
      info_map(src), ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
      switch (info) {
      | InfoExp({ user_term, elab_syn_ty: ty, ctx, _ })
          when Id.equal(id, Info.id_of(info)) && is_target(user_term.term) => [
          print_shown_typ(~ctx, ty),
          ...acc,
        ]
      | _ => acc
      }
    );
  let exp_ana_types =
      (~is_target: Exp.term => bool, src: string): list(string) =>
    Id.Map.fold(
      info_map(src), ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
      switch (info) {
      | InfoExp({ user_term, ana, ctx, _ })
          when Id.equal(id, Info.id_of(info)) && is_target(user_term.term) => [
          print_shown_typ(~ctx, ana),
          ...acc,
        ]
      | _ => acc
      }
    );
  let alias_definitions = (name: string, src: string): list(string) =>
    Id.Map.fold(
      info_map(src), ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
      switch (info) {
      | InfoTyp({ message: Some(TypOk(TypeAlias(n, ty))), ctx, _ })
          when
            Id.equal(id, Info.id_of(info))
            && String.equal(TyVar.written(n), name) => [
          print_shown_typ(~ctx, ~keep_outer_rec=true, ty),
          ...acc,
        ]
      | _ => acc
      }
    );
  let list_rec = () =>
    Typ.fresh(
      Rec(
        TPat.fresh(Var(TyVar.of_written("List"))),
        Typ.fresh(
          Prod([
            Typ.fresh(Atom(Int)),
            Typ.fresh(Var(TyVar.of_written("List"))),
          ]),
        ),
      ),
    );
  let ctx_with_alias = (name: string, def: Typ.t): Ctx.t =>
    Ctx.extend_alias(Ctx.empty, TyVar.of_written(name), Id.mk(), def);
  let ctx_list = ctx_with_alias("List", list_rec());
  (
    "TypToSegment.AbstractRec",
    [
      test_case("an in-scope rec alias prints as its alias name", `Quick, () =>
        check(
          typ_testable,
          "abstracted",
          Typ.fresh(Var(TyVar.of_written("List"))),
          TypToSegment.abstract_rec_types(ctx_list, list_rec()),
        )
      ),
      test_case(
        "an out-of-scope rec type is kept in full",
        `Quick,
        () => {
          let t = list_rec();
          check(
            typ_testable,
            "unchanged",
            t,
            TypToSegment.abstract_rec_types(Ctx.empty, t),
          );
        },
      ),
      test_case(
        "an in-scope alias matches an alpha-equivalent rec type", `Quick, () =>
        check(
          string,
          "alpha-equivalent",
          "List",
          print_abstracted(~ctx=ctx_list, "rec A -> (Int, A)"),
        )
      ),
      test_case(
        "rec types inside an arrow are abstracted when in scope", `Quick, () =>
        check(
          typ_testable,
          "abstracted",
          Typ.fresh(
            Arrow(
              Typ.fresh(Var(TyVar.of_written("List"))),
              Typ.fresh(Var(TyVar.of_written("List"))),
            ),
          ),
          TypToSegment.abstract_rec_types(
            ctx_list,
            Typ.fresh(Arrow(list_rec(), list_rec())),
          ),
        )
      ),
      test_case(
        "types without rec are unchanged",
        `Quick,
        () => {
          let t =
            Typ.fresh(
              Arrow(Typ.fresh(Atom(Int)), Typ.fresh(Atom(Bool))),
            );
          check(
            typ_testable,
            "unchanged",
            t,
            TypToSegment.abstract_rec_types(ctx_list, t),
          );
        },
      ),
      test_case(
        "a rec with a hole binder is kept",
        `Quick,
        () => {
          let t =
            Typ.fresh(Rec(TPat.fresh(EmptyHole), Typ.fresh(Atom(Int))));
          check(
            typ_testable,
            "unchanged",
            t,
            TypToSegment.abstract_rec_types(ctx_list, t),
          );
        },
      ),
      test_case(
        "in-scope rec aliases are abstracted wherever they occur",
        `Quick,
        () => {
          let ctx_l = ctx_with_alias("L", typ("rec L -> (Int, L)"));
          List.iter(
            ~f=
              ((src, expected)) =>
                check(
                  string,
                  src,
                  expected,
                  print_abstracted(~ctx=ctx_l, src),
                ),
            [
              ("[rec L -> (Int, L)]", "[L]"),
              ("+ C(rec L -> (Int, L)) + D", "+ C(L) + D"),
              ("poly A -> rec L -> (Int, L)", "poly A -> L"),
            ],
          );
        },
      ),
      test_case(
        "two different hand-written rec T types print in full, not both as T",
        `Quick,
        () =>
        check(
          string,
          "same-name collision",
          "((rec T -> (Int, T)), (rec T -> (Bool, T)))",
          print_abstracted("(rec T -> (Int, T), rec T -> (Bool, T))"),
        )
      ),
      test_case(
        "a rec whose binder shadows an alias is not abbreviated to that alias inside its body",
        `Quick,
        () =>
        check(
          string,
          "shadowed by enclosing rec binder",
          "rec List -> (List, (rec A -> (Int, A)))",
          print_abstracted(
            ~ctx=ctx_list,
            "rec List -> (List, rec A -> (Int, A))",
          ),
        )
      ),
      test_case("a tuple payload keeps one pair of parentheses", `Quick, () =>
        check(
          string,
          "printed",
          "+ A(Int, Bool) + B",
          print_abstracted("+ A(Int, Bool) + B"),
        )
      ),
      test_case(
        "abstract_inner_rec_types keeps the outermost rec while abbreviating in-scope inner aliases",
        `Quick,
        () => {
          let ctx_ab =
            Ctx.extend_alias(
              ctx_with_alias("A", typ("rec A -> (Int, A)")),
              TyVar.of_written("B"),
              Id.mk(),
              typ("rec B -> (Bool, B)"),
            );
          List.iter(
            ~f=
              ((src, expected)) =>
                check(
                  string,
                  src,
                  expected,
                  print_abstracted(~ctx=ctx_ab, ~keep_outer_rec=true, src),
                ),
            [
              ("rec A -> (Int, A)", "rec A -> (Int, A)"),
              ("(rec A -> (Int, A))", "(rec A -> (Int, A))"),
              ("rec A -> (Int, rec B -> (Bool, B))", "rec A -> (Int, B)"),
              ("Int -> rec A -> (Int, A)", "Int -> A"),
            ],
          );
        },
      ),
      test_case(
        "typ_to_segment abbreviates in-scope rec aliases (TypeProj path)",
        `Quick,
        () => {
          let printed =
            ProjectorInfo.utility.typ_to_seg(
              ~inline=true,
              ~ctx=ctx_list,
              Typ.fresh(Arrow(Typ.fresh(Atom(Int)), list_rec())),
            )
            |> Printer.of_segment(~holes="?", ~refractors=[]);
          check(string, "abbreviated", "Int -> List", printed);
        },
      ),
      test_case(
        "typ_to_segment_with_diff_ids abbreviates in-scope rec aliases",
        `Quick,
        () => {
          check(
            list(region),
            "? vs rec List -> ... highlights List as dynamic",
            [d("List")],
            classify_regions(
              ~ctx=ctx_list,
              Typ.fresh(Unknown(Internal)),
              list_rec(),
            ),
          );
          check(
            list(region),
            "List vs rec List -> ... keeps List static",
            [s("List")],
            classify_regions(~ctx=ctx_list, typ("List"), list_rec()),
          );
        },
      ),
      test_case(
        "Sig types abbreviate in-scope rec aliases and respect SigType shadowing",
        `Quick,
        () => {
          let sig_ty =
            Typ.fresh(
              Sig([
                Sig.fresh(
                  SigLet(
                    Pat.fresh(Asc(Pat.fresh(Var("xs")), list_rec())),
                  ),
                ),
              ]),
            );
          check(
            string,
            "SigLet containing in-scope rec abbreviates",
            "(xs=List)",
            print_shown_typ(~ctx=ctx_list, sig_ty),
          );
          let shadowed_sig =
            Typ.fresh(
              Sig([
                Sig.fresh(
                  SigType(
                    TPat.fresh(Var(TyVar.of_written("List"))),
                    Typ.fresh(Atom(Bool)),
                  ),
                ),
                Sig.fresh(
                  SigLet(
                    Pat.fresh(
                      Asc(Pat.fresh(Var("xs")), typ("rec A -> (Int, A)")),
                    ),
                  ),
                ),
              ]),
            );
          check(
            string,
            "SigType shadowing outer List keeps alpha-equivalent rec expanded",
            "(xs=(rec A -> (Int, A)))",
            print_shown_typ(~ctx=ctx_list, shadowed_sig),
          );
        },
      ),
      test_case(
        "typ_to_segment and typ_to_segment_with_diff_ids skip shadowed aliases when matching by fallback",
        `Quick,
        () => {
          let src = "type List = (Int, List) in type List = Int in let p : rec A -> (Int, A) = ? in p";
          let (ctx, ana) =
            Id.Map.fold(
              info_map(src),
              ~init=None,
              ~f=(~key as id, ~data as info: Info.t, acc) =>
              switch (info) {
              | InfoExp({ user_term: { term: EmptyHole, _ }, ana, ctx, _ })
                  when Id.equal(id, Info.id_of(info)) =>
                Some((ctx, ana))
              | _ => acc
              }
            )
            |> Option.value_exn;
          let printed =
            ProjectorInfo.utility.typ_to_seg(~inline=true, ~ctx, ana)
            |> Printer.of_segment(~holes="?", ~refractors=[]);
          check(
            string,
            "TypeProj does not abbreviate to shadowed List",
            "rec A -> (Int, A)",
            printed,
          );
          check(
            list(region),
            "TypeProj diff_ids keeps rec expanded and dynamic against ?",
            [d("rec A -> (Int, A)")],
            classify_regions(~ctx, Typ.fresh(Unknown(Internal)), ana),
          );
          check(
            list(region),
            "TypeProj diff_ids keeps identical rec static",
            [s("rec A -> (Int, A)")],
            classify_regions(~ctx, ana, ana),
          );
        },
      ),
      /* Messages from statics */
      test_case("a constructor's type names its recursive alias", `Quick, () =>
        check(
          list(string),
          "types of Cons",
          ["(Int, List) -> List"],
          exp_types(
            ~is_target=
              fun
              | Constructor("Cons", _) => true
              | _ => false,
            "type List = + Nil + Cons(Int, List) in Cons(1, Nil)",
          ),
        )
      ),
      test_case("a case-bound tail names its recursive alias", `Quick, () =>
        check(
          list(string),
          "type of xs",
          ["List"],
          exp_types(
            ~is_target=
              fun
              | Var("xs") => true
              | _ => false,
            "type List = + Nil + Cons(Int, List) in case Cons(1, Nil) | Cons(x, xs) => xs end",
          ),
        )
      ),
      test_case(
        "a recursive alias is equal to its definition, not to itself",
        `Quick,
        () =>
        check(
          list(string),
          "List is equal to",
          /* The List in Cons's payload, and the one in the annotation */
          [
            "rec List -> (+ Nil + Cons(Int, List))",
            "rec List -> (+ Nil + Cons(Int, List))",
          ],
          alias_definitions(
            "List",
            "type List = + Nil + Cons(Int, List) in let t : List = Cons(1, Nil) in t",
          ),
        )
      ),
      test_case(
        "a hole with an anonymous rec expected type prints the full rec",
        `Quick,
        () =>
        check(
          list(string),
          "expected type on ?",
          ["rec A -> (Int, A)"],
          exp_ana_types(
            ~is_target=
              fun
              | EmptyHole => true
              | _ => false,
            "let p : rec A -> (Int, A) = ? in p",
          ),
        )
      ),
      test_case(
        "an out-of-scope recursive alias prints the rec in full",
        `Quick,
        () => {
          let prog_x = "let x = (type List = + Nil + Cons(Int, List) in Cons(1, Nil)) in x";
          let prog_list = "let x = (type List = + Nil + Cons(Int, List) in Cons(1, Nil)) in [x]";
          check(
            list(string),
            "type of x",
            ["rec List -> (+ Nil + Cons(Int, List))"],
            exp_types(
              ~is_target=
                fun
                | Var("x") => true
                | _ => false,
              prog_x,
            ),
          );
          check(
            list(string),
            "type of [x]",
            ["[rec List -> (+ Nil + Cons(Int, List))]"],
            exp_types(
              ~is_target=
                fun
                | ListLit(_) => true
                | _ => false,
              prog_list,
            ),
          );
        },
      ),
      test_case(
        "a hand-written rec whose binder collides with an unrelated alias in scope prints in full",
        `Quick,
        () =>
        check(
          list(string),
          "expected type on ?",
          ["rec T -> (Int, T)"],
          exp_ana_types(
            ~is_target=
              fun
              | EmptyHole => true
              | _ => false,
            "type T = + A + B(T) in let p : rec T -> (Int, T) = ? in p",
          ),
        )
      ),
    ],
  );
};

let tests = [
  ("TypToSegment.Regions", region_tests),
  ("TypToSegment.ShownVars", shown_var_tests),
  abstract_rec_tests,
  (
    "TypToSegment.Ids",
    count_tests
    @ [
      QCheck_alcotest.to_alcotest(qcheck_dynamic_ids_are_emitted),
      QCheck_alcotest.to_alcotest(qcheck_fully_dynamic_colours_everything),
      QCheck_alcotest.to_alcotest(qcheck_identical_colours_nothing),
      QCheck_alcotest.to_alcotest(qcheck_prepared_ids_are_sufficient),
    ],
  ),
];

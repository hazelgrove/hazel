open Alcotest;
open Haz3lcore;
open Language;
open Poly;

module P = Test_DefStaticsParity;

/* the world tree's document: the library's items, then a slide as its
   sealed module (World) */

let library_text = () =>
  Option.value_exn(
    ModHarness.read_any([
      "_build/default/src/stdlib/stdlib.hz",
      "../src/stdlib/stdlib.hz",
    ]),
  );

let library = () => CorpusUtil.seg_of(~root=Mod, library_text());

let assembled = (~root=Sort.Exp, ~library, ~name, seg) =>
  Option.bind(World.members_of(~root, seg), ~f=members =>
    World.assemble(~library, ~name, members)
  );

/* a test's id, as tests_of shows it, is one of [seg]'s */
let in_seg = (seg: Segment.t) => {
  let ids = Stdlib.Hashtbl.create(256);
  List.iter(
    ~f=id => Stdlib.Hashtbl.replace(ids, Id.show(id), ()),
    Segment.ids(seg),
  );
  shown => Stdlib.Hashtbl.mem(ids, shown);
};

let round_trip = () => {
  let library = library();
  let members =
    Option.value_exn(
      MemberForm.of_exp_root(
        CorpusUtil.seg_of(~root=Exp, "let x = List.length([1]) in\nx"),
      ),
    );
  let doc =
    Option.value_exn(
      World.assemble(~library, ~name="Scratchpad 1", members),
    );
  let slide = Option.value_exn(World.slide_id("Scratchpad 1"));
  switch (World.split(~slide, doc)) {
  | None => fail("the slide's module is lost")
  | Some(parts) =>
    check(
      bool,
      "the library's pieces, as they were",
      true,
      List.length(parts.library) == List.length(library)
      && List.for_all2_exn(~f=phys_equal, parts.library, library),
    );
    check(
      bool,
      "the slide's members, as they were",
      true,
      List.length(parts.members) == List.length(members)
      && List.for_all2_exn(~f=phys_equal, parts.members, members),
    );
  };
  check(
    bool,
    "a new library in place, the slide's module as it was",
    true,
    switch (
      Option.bind(
        World.with_library(~slide, ~library, doc),
        ~f=World.split(~slide),
      )
    ) {
    | Some(parts) =>
      let same = (a, b) =>
        List.length(a) == List.length(b)
        && List.for_all2_exn(~f=phys_equal, a, b);
      same(parts.library, library) && same(parts.members, members);
    | None => false
    },
  );
  check(
    option(string),
    "another slide's module isn't this one",
    None,
    Option.map(
      ~f=_ => "split",
      World.split(~slide=Option.value_exn(World.slide_id("Other")), doc),
    ),
  );
};

/* the tests [doc] (a world for the slide "Slide") has when only the
   slide's item runs, the library's definitions coming from the bake */
let run_alone = (doc: Segment.t) => {
  let term = MakeTerm.Incr.term_of_root(~root=Mod, doc);
  let (map, elab) =
    Statics.mk_unmemoized(
      P.settings,
      Builtins.ctx_base(Some(Operators.default_mode)),
      term,
    );
  let elab =
    World.run_elab(~slide=Option.value_exn(World.slide_id("Slide")), elab);
  switch (
    Evaluator.evaluate(
      ~eval_info=
        EvalInfo.of_info_map(
          ~probe_all=P.settings.probe_all,
          ~targets=Id.Map.empty,
          map,
        ),
      ~env=Builtins.env_for(~scope=Source, elab),
      elab,
    )
  ) {
  | (_, state) => P.tests_of(state)
  | exception _ => [("evaluation", "raised")]
  };
};

/* a corpus slide in the library's world: its own errors and tests, as on
   its own against the baked library */
let corpus = () => {
  let library = library();
  let n = ref(0);
  List.iter(
    ~f=
      ((path, root, src)) => {
        /* one parse: a parse's ids are fresh */
        let seg = CorpusUtil.seg_of(~root, src);
        switch (assembled(~root, ~library, ~name="Slide", seg)) {
        | None => fail(path ++ ": no world document")
        | Some(doc) =>
          incr(n);
          let mine = in_seg(seg);
          let (e0, t0) = Test_MemberForm.checked(~root, seg);
          /* as the app checks a world: its library reaches $prim */
          let (e1, t1) =
            Test_MemberForm.checked(
              ~ctx=Builtins.ctx_base(Some(Operators.default_mode)),
              ~root=Mod,
              doc,
            );
          check(int, path ++ ": type errors", e0, e1);
          check(
            list(pair(string, string)),
            path ++ ": the slide's tests",
            t0,
            List.filter(~f=((id, _)) => mine(id), t1),
          );
          check(
            list(pair(string, string)),
            path ++ ": the slide's tests, run against the bake",
            t0,
            run_alone(doc),
          );
        };
      },
    CorpusUtil.slide_corpus(),
  );
  print_endline(Printf.sprintf("%d slides in the world", n^));
};

/* the world folder's order files: a name, a display name, the exp flag */
let order = () =>
  check(
    list(triple(string, string, bool)),
    "parsed",
    [
      ("a", "a", false),
      ("b", "Bee", false),
      ("c", "c", true),
      ("d", "Dee", true),
      ("e", "E e", false),
    ],
    WorldFolder.parse_order(
      "# a comment\na\nb  Bee\nc  exp\nd\tDee\texp\n\ne   E e\n",
    ),
  );

/* the top folders the World code names (WorldSlide.tree_heads,
   WorldDeck.legacy, Init's decks): renamed in the order file, library
   edits in the World would stop applying */
let top_folders = () =>
  check(
    list(string),
    "Documentation and Scratch",
    ["Documentation", "Scratch"],
    List.filter_map(
      ~f=
        (s: WorldSlides.slide) =>
          switch (s.path) {
          | [top, _, ..._] => Some(top)
          | [_]
          | [] => None
          },
      WorldSlides.slides,
    )
    |> Util.ListUtil.dedup,
  );

let tests = (
  "World",
  [
    test_case(
      "module names",
      `Quick,
      () => {
        check(
          string,
          "spaces",
          "Scratchpad1",
          World.module_name("Scratchpad 1"),
        );
        check(string, "lower", "Basics", World.module_name("basics"));
        check(string, "digit", "Slide2d", World.module_name("2d"));
        check(string, "empty", "Slide", World.module_name("+"));
      },
    ),
    test_case("assemble and split", `Quick, round_trip),
    test_case("order files", `Quick, order),
    test_case("the top folders", `Quick, top_folders),
    test_case("corpus slides in the library's world", `Slow, corpus),
  ],
);

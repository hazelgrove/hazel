open Alcotest;
open Haz3lcore;
open Language;
open Poly;

module P = Test_DefStaticsParity;

/* the world tree: the library, then folders of sealed slides, unloaded
   ones folded empty (WorldTree) */

let mod_seg = src => CorpusUtil.seg_of(~root=Mod, src);

let text = (seg: Segment.t): string =>
  Printer.of_segment(~holes="?", seg) |> String.strip;

let ms = f => {
  let t0 = Stdlib.Sys.time();
  let r = f();
  (r, (Stdlib.Sys.time() -. t0) *. 1000.);
};

let small = () =>
  WorldTree.assemble(
    ~library=mod_seg("let a = 1"),
    [
      (
        ["Documentation", "Basics", "Holes"],
        Some(mod_seg("let x = 1;\ntest x == 1 end;\nx")),
      ),
      (["Documentation", "Basics", "Lists"], None),
      (["Documentation", "Intro"], Some(mod_seg("test true end;\n2"))),
      (["Scratch", "Scratchpad 1"], Some(mod_seg("a + 1"))),
    ],
  )
  |> Option.value_exn;

let holes = ["Documentation", "Basics", "Holes"];
let lists = ["Documentation", "Basics", "Lists"];

let body_text = (path, seg) =>
  switch (WorldTree.body(~slide=WorldTree.slide_id(path), seg)) {
  | Loaded(m) => text(m)
  | Unloaded => "<unloaded>"
  | Gone => "<gone>"
  };

/* the type errors in the slide at [path], and the tests it has when it
   alone runs */
let checked = (~path, seg) => {
  let term = MakeTerm.Incr.term_of_root(~root=Mod, seg);
  let ds =
    DefStatics.calc(
      ~settings=P.settings,
      ~ctx_in=Builtins.ctx_base(Some(Operators.default_mode)),
      ~hide_prim_at=[
        WorldTree.folder_id(["Documentation"]),
        WorldTree.folder_id(["Scratch"]),
      ],
      term,
    );
  let folders =
    List.init(List.length(path) - 1, ~f=i =>
      WorldTree.folder_id(Util.ListUtil.take(i + 1, path))
    );
  let trail = folders @ [WorldTree.slide_id(path)];
  let elab =
    WorldTree.run_elab(
      ~cached=Builtins.is_library_name,
      ~trail,
      Option.value_exn(DefStatics.whole_elab(ds)),
    );
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=
        EvalInfo.of_info_map(
          ~probe_all=false,
          ~targets=Id.Map.empty,
          ds.merged,
        ),
      ~env=Builtins.env_for(~scope=Source, elab),
      elab,
    );
  (
    {
      /* the slide's own: other slides' errors are theirs */

      let mine =
        switch (WorldTree.body(~slide=WorldTree.slide_id(path), seg)) {
        | Loaded(members) => Segment.ids(members)
        | Unloaded
        | Gone => []
        };
      List.length(
        List.filter(
          ~f=id => List.mem(mine, id, ~equal=Poly.equal),
          DefStatics.all_error_ids(ds),
        ),
      );
    },
    /* by result: ids differ between parses */
    List.sort(~compare, List.map(~f=snd, P.tests_of(state))),
  );
};

let shape = () => {
  let w = small();
  let t = text(w);
  let has = sub => check(bool, sub, true, Test_WorldSlide.contains(t, sub));
  has("module Documentation = {");
  has("module Basics = {");
  has("module Holes : {} = {");
  has("module Scratch = {");
  has("module Scratchpad1 : {} = {");
  check(
    string,
    "a loaded slide's members",
    "let x = 1;\ntest x == 1 end;\nx",
    body_text(holes, w),
  );
  check(string, "an unloaded slide", "<unloaded>", body_text(lists, w));
  check(string, "no such slide", "<gone>", body_text(["Nowhere"], w));
};

let loads = () => {
  let w = small();
  let w' =
    WorldTree.load(
      ~slide=WorldTree.slide_id(lists),
      mod_seg("let l = [a];\nl"),
      w,
    );
  check(string, "loaded", "let l = [a];\nl", body_text(lists, w'));
  check(
    string,
    "the others as they were",
    body_text(holes, w),
    body_text(holes, w'),
  );
};

let runs = () => {
  let w = small();
  check(
    pair(int, list(string)),
    "a slide deep in its folders: its tests alone",
    (0, ["Pass"]),
    checked(~path=holes, w),
  );
  check(
    pair(int, list(string)),
    "another",
    (0, ["Pass"]),
    checked(~path=["Documentation", "Intro"], w),
  );
};

/* a slide using a folder's definition and naming an earlier slide: its
   run keeps them (the sealed one empty: its value has no members) and
   drops what nothing mentions */
let on_demand = () => {
  let src = "let a = 1;
module Documentation = {
  let helper = a + 1;
  let unused = 0;
  module Holes : {} = {
    test false end;
    1
  };
  module Intro : {} = {
    let y = helper;
    test y == 2 end;
    Holes;
    y
  }
};
module Scratch = {
  let z = 0
}";
  let term = MakeTerm.Incr.term_of_root(~root=Mod, mod_seg(src));
  let ds =
    DefStatics.calc(
      ~settings=P.settings,
      ~ctx_in=Builtins.ctx_base(Some(Operators.default_mode)),
      term,
    );
  check(
    int,
    "no type errors",
    0,
    List.length(DefStatics.all_error_ids(ds)),
  );
  let whole = Option.value_exn(DefStatics.whole_elab(ds));
  let items = (e: Exp.t) =>
    switch (e.term) {
    | Module(items) => items
    | _ => fail("not a module")
    };
  let named = (name, e) =>
    List.find_exn(
      ~f=i => List.mem(WorldTree.binds(i), name, ~equal=Poly.equal),
      items(e),
    );
  let names = e => List.concat_map(~f=WorldTree.binds, items(e));
  let body = i => Option.value_exn(WorldTree.def_of(i));
  let doc = named("Documentation", whole);
  let trail = [Mod.rep_id(doc), Mod.rep_id(named("Intro", body(doc)))];
  let elab =
    WorldTree.run_elab(~cached=Builtins.is_library_name, ~trail, whole);
  check(
    list(string),
    "the top level",
    ["a", "Documentation"],
    names(elab),
  );
  let doc = body(named("Documentation", elab));
  check(
    list(string),
    "the folder: the slide, what it mentions",
    ["helper", "Holes", "Intro"],
    names(doc),
  );
  check(
    int,
    "the sealed one, empty",
    0,
    List.length(items(body(named("Holes", doc)))),
  );
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=
        EvalInfo.of_info_map(
          ~probe_all=false,
          ~targets=Id.Map.empty,
          ds.merged,
        ),
      ~env=Builtins.env_for(~scope=Source, elab),
      elab,
    );
  check(
    list(string),
    "the slide's tests alone, passing",
    ["Pass"],
    List.map(~f=snd, P.tests_of(state)),
  );
  /* zoomed out: all the folder shows, or all but the library */
  let doc = named("Documentation", whole);
  let at = trail =>
    WorldTree.run_elab(~cached=Builtins.is_library_name, ~trail, whole);
  check(
    list(string),
    "the folder zoomed: all of it",
    ["helper", "unused", "Holes", "Intro"],
    names(body(named("Documentation", at([Mod.rep_id(doc)])))),
  );
  check(
    list(string),
    "the whole program",
    ["a", "Documentation", "Scratch"],
    names(at([])),
  );
};

/* what a slide is, known without opening it: its errors, what it defines
   and what it uses, in the library's context */
let summary = () => {
  let s =
    WorldSummary.of_members(
      ~settings=P.settings,
      ~ctx_in=Builtins.ctx_init(Some(Operators.default_mode)),
      mod_seg(
        "let x = 1;\nlet f = fun y -> y + x;\ntest f(1) == 2 end;\nlet bad = 1 + true;\nf(List.length([1]))",
      ),
    );
  check(int, "one error", 1, s.errors);
  check(
    list(string),
    "what it defines",
    ["bad", "f", "x"],
    List.sort(~compare, s.defines),
  );
  check(list(string), "what it uses", ["List"], s.uses);
};

/* every corpus slide in one document with the standard library, a few
   loaded: assembling it costs little, and a loaded slide checks and runs
   as it does alone */
let corpus = () => {
  let library = Test_World.library();
  let slides = CorpusUtil.slide_corpus();
  let doc = CorpusUtil.programs_dir() ++ "/world/documentation/";
  let loaded = [doc ++ "basic-reference.hz", doc ++ "tables.hz"];
  let place = path => {
    let name = Stdlib.Filename.remove_extension(Filename.basename(path));
    let dir = Filename.basename(Filename.dirname(path));
    ["Documentation", dir, name];
  };
  let entries =
    List.map(
      ~f=
        ((path, root, src)) =>
          (
            place(path),
            List.mem(loaded, path, ~equal=Poly.equal)
              ? World.members_of(~root, CorpusUtil.seg_of(~root, src)) : None,
          ),
      slides,
    );
  let (w, t_assemble) =
    ms(() => Option.value_exn(WorldTree.assemble(~library, entries)));
  let (_, t_check) = ms(() => checked(~path=place(doc ++ "tables.hz"), w));
  print_endline(
    Printf.sprintf(
      "%d slides: assembled in %.0f ms; checked and ran Tables in %.0f ms",
      List.length(entries),
      t_assemble,
      t_check,
    ),
  );
  List.iter(
    ~f=
      path => {
        let (_, root, src) =
          List.find_exn(~f=((p, _, _)) => p == path, slides);
        let (e, t) =
          Test_MemberForm.checked(~root, CorpusUtil.seg_of(~root, src));
        check(
          pair(int, list(string)),
          path,
          (e, List.sort(~compare, List.map(~f=snd, t))),
          checked(~path=place(path), w),
        );
      },
    loaded,
  );
};

/* `$prim` is visible in library items before the top folders, and
   stripped at the boundary so slides get Free("$prim") and stay stuck
   while clean downstream items keep phys_equal hits across edits */
let prim_boundary = () => {
  let heads = [
    WorldTree.folder_id(["Documentation"]),
    WorldTree.folder_id(["Scratch"]),
  ];
  let doc_path = ["Documentation", "User"];
  let scratch_path = ["Scratch", "Clean"];
  let w =
    WorldTree.assemble(
      ~library=
        mod_seg(
          {|let lib_len = $prim.string_length;
module String = { let length = $prim.string_length }|},
        ),
      [
        (
          doc_path,
          Some(
            mod_seg(
              {|let ok = lib_len("abcd");
test ok == 4 end;
let bad = $prim.string_length("abcd");
bad|},
            ),
          ),
        ),
        (
          scratch_path,
          Some(
            mod_seg(
              {|let ok = String.length("abcd");
test ok == 4 end;
let bad = $prim.string_length("abcd");
test bad == 4 end;
bad|},
            ),
          ),
        ),
      ],
    )
    |> Option.value_exn;
  let ctx_in = Builtins.ctx_base(Some(Operators.default_mode));
  let term = MakeTerm.Incr.term_of_root(~root=Mod, w);
  let ds =
    DefStatics.calc(~settings=P.settings, ~ctx_in, ~hide_prim_at=heads, term);
  let ids_of = path =>
    switch (WorldTree.body(~slide=WorldTree.slide_id(path), w)) {
    | Loaded(m) => Segment.ids(m)
    | Unloaded
    | Gone => fail("missing slide")
    };
  let doc_ids = ids_of(doc_path);
  let scratch_ids = ids_of(scratch_path);
  let lib_errors =
    List.filter(
      ~f=
        id =>
          !List.mem(doc_ids, id, ~equal=Id.equal)
          && !List.mem(scratch_ids, id, ~equal=Id.equal),
      DefStatics.all_error_ids(ds),
    );
  check(int, "library item has no errors", 0, List.length(lib_errors));
  let has_free_prim = ids =>
    List.exists(
      ~f=
        id =>
          switch (Statics.Map.lookup_exp(id, ds.merged)) {
          | Some(info) =>
            List.mem(info.marks, Mark.Free("$prim"), ~equal=Poly.equal)
          | None => false
          },
      ids,
    );
  check(
    bool,
    "Documentation slide gets Free(\"$prim\")",
    true,
    has_free_prim(doc_ids),
  );
  check(
    bool,
    "Scratch slide gets Free(\"$prim\")",
    true,
    has_free_prim(scratch_ids),
  );
  /* incremental edit in Scratch keeps the stripped ctx cached so clean
     Documentation item stays phys_equal */
  let (w2, edited) =
    CorpusUtil.edit_token(
      ~at=`Last,
      ~keep_id=true,
      ~needle="4",
      ~repl="5",
      w,
    );
  check(bool, "edited Scratch slide", true, edited);
  let ds2 =
    DefStatics.calc(
      ~settings=P.settings,
      ~ctx_in,
      ~hide_prim_at=heads,
      ~prev=ds,
      MakeTerm.Incr.term_of_root(~root=Mod, w2),
    );
  let item_by_id = (id, t: DefStatics.t) =>
    List.find_exn(
      ~f=(it: DefStatics.item) => Id.equal(it.d_id, id),
      t.items,
    );
  let doc_id = WorldTree.folder_id(["Documentation"]);
  check(
    bool,
    "clean post-boundary Documentation folder keeps phys_equal hit",
    true,
    phys_equal(item_by_id(doc_id, ds), item_by_id(doc_id, ds2)),
  );
  /* running Scratch cut (which drops unbaked lib_len) under Edited keeps
     $prim stuck while baked String.length passes */
  let whole = Option.value_exn(DefStatics.whole_elab(ds));
  let scratch_trail = [
    WorldTree.folder_id(["Scratch"]),
    WorldTree.slide_id(scratch_path),
  ];
  let cut =
    Option.value_exn(
      WorldTree.run_cut(
        ~cached=Builtins.is_library_name,
        ~trail=scratch_trail,
        whole,
      ),
    );
  let elab = WorldTree.apply(cut, whole);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=
        EvalInfo.of_info_map(
          ~probe_all=false,
          ~targets=Id.Map.empty,
          ds.merged,
        ),
      ~env=Builtins.env_for(~scope=Edited, elab),
      elab,
    );
  check(
    list(string),
    "baked String.length passes while $prim stays stuck",
    ["Indet", "Pass"],
    List.sort(~compare, List.map(~f=snd, P.tests_of(state))),
  );
  /* running Documentation cut (which retains lib_len) under Source lets
     lib_len run */
  let doc_trail = [
    WorldTree.folder_id(["Documentation"]),
    WorldTree.slide_id(doc_path),
  ];
  let doc_elab =
    WorldTree.run_elab(
      ~cached=Builtins.is_library_name,
      ~trail=doc_trail,
      whole,
    );
  let (_, doc_state) =
    Evaluator.evaluate(
      ~eval_info=
        EvalInfo.of_info_map(
          ~probe_all=false,
          ~targets=Id.Map.empty,
          ds.merged,
        ),
      ~env=Builtins.env_for(~scope=Source, doc_elab),
      doc_elab,
    );
  check(
    list(string),
    "library item above boundary runs under Source",
    ["Pass"],
    List.map(~f=snd, P.tests_of(doc_state)),
  );
};

let tests = (
  "WorldTree",
  [
    test_case("shape", `Quick, shape),
    test_case("loading a slide", `Quick, loads),
    test_case("a slide runs alone", `Quick, runs),
    test_case("a slide runs with what it needs", `Quick, on_demand),
    test_case("a slide's summary", `Quick, summary),
    test_case("$prim hidden at library/user boundary", `Quick, prim_boundary),
    test_case("the corpus in one document", `Slow, corpus),
  ],
);

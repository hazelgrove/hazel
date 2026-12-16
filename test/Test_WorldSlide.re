open Alcotest;
open Haz3lcore;
open Poly;
module Persist = Web.ScratchPersist;
module Model = Web.ScratchModel.Model;
module LibraryDoc = Web.LibraryDoc;
module WorldSlide = Web.WorldSlide;

/* a slide in the library's world (WorldSlide): opened as the library's
   items then its module, stored as its members */

let settings = Language.CoreSettings.on;

/* [f] with the standard library shipped, as the app ships it at boot */
let shipped = (f: unit => unit): unit => {
  let (shipped, source, running) = (
    LibraryDoc.shipped^,
    LibraryDoc.source^,
    LibraryDoc.running_parse^,
  );
  LibraryDoc.ship(Some(Test_World.library_text()));
  Fun.protect(
    ~finally=
      () => {
        LibraryDoc.shipped := shipped;
        LibraryDoc.source := source;
        LibraryDoc.running_parse := running;
      },
    f,
  );
};

let load = (prefix: string): Model.t =>
  Persist.load_all(
    prefix,
    ~settings,
    ~default_names=
      List.map(~f=fst, snd(Lazy.force(Web.Init.startup).documentation)),
    ~default_current=0,
  );

let current = (m: Model.t): (string, Web.ScratchModel.Scratchpad.code) =>
  switch (List.nth_exn(m.scratchpads, m.current)) {
  | {name, kind: Code(code), _} => (name, code)
  | _ => fail("expected a code slide")
  };

let parts = (code: Web.ScratchModel.Scratchpad.code): World.parts =>
  switch (code.world) {
  | Some(slide) =>
    switch (World.split(~slide, Web.Program.document(code.program))) {
    | Some(parts) => parts
    | None => fail("the slide's module is lost")
    }
  | None => fail("not in the library's world")
  };

let text = (seg: Segment.t): string =>
  Printer.of_segment(~holes="?", seg) |> String.strip;

let contains = (s: string, sub: string): bool => {
  let (n, k) = (String.length(s), String.length(sub));
  let rec go = i =>
    i + k <= n && (String.sub(s, ~pos=i, ~len=k) == sub || go(i + 1));
  go(0);
};

let opens_and_stores = () =>
  shipped(() => {
    let m = load("worldtest");
    let (name, code) = current(m);
    let members = text(parts(code).members);
    check(
      int,
      "the library's items come first",
      List.length(WorldSlide.library()),
      List.length(parts(code).library),
    );
    check(
      bool,
      "a definition is a member",
      true,
      contains(members, "let empty_hole = ?;"),
    );
    Persist.save_current("worldtest", m);
    let stored =
      switch (Persist.load_slide_kind("worldtest", name)) {
      | Some(CodePersist({editor: Some(e), _})) => e.editor
      | _ => fail("nothing stored")
      };
    check(bool, "stored at a module root", true, stored.root == Sort.Mod);
    check(
      bool,
      "stored without the library",
      false,
      contains(
        PersistentZipper.to_string(
          PersistentZipper.unpersist(stored.zipper, ~root=Mod),
        ),
        "$prim.fst",
      ),
    );
    let (_, reloaded) =
      current({
        scratchpads: [Persist.load_scratchpad(~settings, "worldtest", name)],
        current: 0,
      });
    check(
      string,
      "reloads as the same members",
      members,
      text(parts(reloaded).members),
    );
  });

/* zipping rebuilds the tiles around the caret: the library is still the
   one that runs. An edit to it is not */
let library_edits = () =>
  shipped(() => {
    let (_, code) = current(load("worldedit"));
    let slide = Option.value_exn(code.world);
    let doc = Web.Program.document(code.program);
    check(
      bool,
      "as loaded",
      true,
      Option.is_none(WorldSlide.library_edit(~slide, doc)),
    );
    let rebuilt =
      List.map(
        ~f=
          (p: Piece.t) =>
            switch (p) {
            | Tile(t) =>
              Piece.Tile({
                ...t,
                children:
                  List.map(~f=kid => List.map(~f=Fun.id, kid), t.children),
              })
            | p => p
            },
        doc,
      );
    check(
      bool,
      "its tiles rebuilt as they were",
      true,
      Option.is_none(WorldSlide.library_edit(~slide, rebuilt)),
    );
    let (edited, found) =
      CorpusUtil.edit_token(
        ~at=`First,
        ~keep_id=true,
        ~needle="fst",
        ~repl="fst2",
        doc,
      );
    check(bool, "the library binds fst", true, found);
    check(
      bool,
      "a renamed definition",
      true,
      Option.is_some(WorldSlide.library_edit(~slide, edited)),
    );
  });

/* no library shipped (as in the other tests): slides stay as they are */
let unshipped = () => {
  let (_, code) = current(load("worldnone"));
  check(bool, "no world", true, Option.is_none(code.world));
};

let has_free_prim = (ids: list(Id.t), info_map: Language.Statics.Map.t): bool =>
  List.exists(
    ~f=
      id =>
        switch (Language.Statics.Map.lookup_exp(id, info_map)) {
        | Some(info) =>
          List.mem(
            info.marks,
            Language.Mark.Free("$prim"),
            ~equal=Poly.equal,
          )
        | None => false
        },
    ids,
  );

/* `$prim` is stripped at the library/user boundary: library items above
   the boundary keep it, user slides get Free("$prim") and stay stuck
   unless the cut retains a library item */
let prim_boundary = () =>
  shipped(() => {
    let slide_seg =
      CorpusUtil.seg_of(
        ~root=Mod,
        {|let ok = String.length("abcd");
test ok == 4 end;
let bad = $prim.string_length("abcd");
test bad == 4 end;
bad|},
      );
    let (doc, slide) =
      Option.value_exn(
        WorldSlide.enter(~name="PrimSlide", ~root=Mod, slide_seg),
      );
    check(
      list(string),
      "single-slide boundary is [slide]",
      [Id.show(slide)],
      List.map(~f=Id.show, WorldSlide.boundary(~slide, doc)),
    );
    let term = MakeTerm.Incr.term_of_root(~root=Mod, doc);
    let statics =
      CachedStatics.init_compositional_term(
        ~settings,
        ~ctx_in=WorldSlide.ctx(),
        ~hide_prim_at=WorldSlide.boundary(~slide, doc),
        ~probe_ids=Id.Map.empty,
        term,
      );
    let slide_ids =
      switch (World.split(~slide, doc)) {
      | Some(parts) => Segment.ids(parts.members)
      | None => fail("missing slide")
      };
    let lib_errors =
      List.filter(
        ~f=id => !List.mem(slide_ids, id, ~equal=Id.equal),
        statics.error_ids,
      );
    check(
      int,
      "library items above boundary have no errors",
      0,
      List.length(lib_errors),
    );
    let slide_errors =
      List.filter(
        ~f=id => List.mem(slide_ids, id, ~equal=Id.equal),
        statics.error_ids,
      );
    check(
      bool,
      "user slide gets Free(\"$prim\")",
      true,
      has_free_prim(slide_errors, statics.info_map),
    );
    let (run_st, run_opt) = WorldSlide.run_statics(~zoom=[slide], statics);
    let run = Option.value_exn(run_opt);
    check(
      bool,
      "baked-only slide cut does not use library source",
      false,
      WorldSlide.cut_uses_library(~slide, ~cut=run.cut, run.whole),
    );
    let (_, state) =
      Language.Evaluator.evaluate(
        ~eval_info=
          Language.EvalInfo.of_info_map(
            ~probe_all=false,
            ~targets=Id.Map.empty,
            run_st.info_map,
          ),
        ~env=Language.Builtins.env_for(~scope=Edited, run_st.elaborated),
        run_st.elaborated,
      );
    check(
      list(string),
      "String.length passes while $prim stays stuck",
      ["Indet", "Pass"],
      List.sort(
        ~compare,
        List.map(~f=snd, Test_DefStaticsParity.tests_of(state)),
      ),
    );
    /* an unbaked library definition retained in the cut flips
       cut_uses_library to true so the library item can execute `$prim` */
    let custom_lib =
      CorpusUtil.seg_of(~root=Mod, {|let my_len = $prim.string_length|});
    let custom_slide =
      CorpusUtil.seg_of(
        ~root=Mod,
        {|let ok = my_len("abcd");
test ok == 4 end;
ok|},
      );
    let custom_slide_id = Option.value_exn(World.slide_id("CustomLib"));
    let custom_doc =
      Option.value_exn(
        World.assemble(~library=custom_lib, ~name="CustomLib", custom_slide),
      );
    let custom_term = MakeTerm.Incr.term_of_root(~root=Mod, custom_doc);
    let custom_statics =
      CachedStatics.init_compositional_term(
        ~settings,
        ~ctx_in=WorldSlide.ctx(),
        ~hide_prim_at=WorldSlide.boundary(~slide=custom_slide_id, custom_doc),
        ~probe_ids=Id.Map.empty,
        custom_term,
      );
    check(
      int,
      "custom library item with $prim and slide using it have no errors",
      0,
      List.length(custom_statics.error_ids),
    );
    let (custom_run_st, custom_run_opt) =
      WorldSlide.run_statics(~zoom=[custom_slide_id], custom_statics);
    let custom_run = Option.value_exn(custom_run_opt);
    check(
      bool,
      "cut retaining unbaked library item uses library source",
      true,
      WorldSlide.cut_uses_library(
        ~slide=custom_slide_id,
        ~cut=custom_run.cut,
        custom_run.whole,
      ),
    );
    let (_, custom_state) =
      Language.Evaluator.evaluate(
        ~eval_info=
          Language.EvalInfo.of_info_map(
            ~probe_all=false,
            ~targets=Id.Map.empty,
            custom_run_st.info_map,
          ),
        ~env=
          Language.Builtins.env_for(~scope=Source, custom_run_st.elaborated),
        custom_run_st.elaborated,
      );
    check(
      list(string),
      "library item using $prim runs to Pass under Source",
      ["Pass"],
      List.map(~f=snd, Test_DefStaticsParity.tests_of(custom_state)),
    );
    /* world-tree boundary is tree_heads */
    let tree_doc =
      Option.value_exn(
        WorldTree.assemble(
          ~library=custom_lib,
          [(["Documentation", "Intro"], Some(custom_slide))],
        ),
      );
    check(
      list(string),
      "world-tree boundary is tree_heads",
      List.map(~f=Id.show, WorldSlide.tree_heads),
      List.map(
        ~f=Id.show,
        WorldSlide.boundary(
          ~slide=WorldTree.slide_id(["Documentation", "Intro"]),
          tree_doc,
        ),
      ),
    );
  });

let tests = (
  "WorldSlide",
  [
    test_case(
      "opens in the world, stores its members",
      `Quick,
      opens_and_stores,
    ),
    test_case("library edits", `Quick, library_edits),
    test_case("no library, no world", `Quick, unshipped),
    test_case("$prim hidden at library/user boundary", `Quick, prim_boundary),
  ],
);

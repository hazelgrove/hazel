open Alcotest;
open Haz3lcore;
open Poly;
module Deck = Web.WorldDeck;
module Model = Web.ScratchModel.Model;

/* the world tree's deck: every slide in one program, the current one
   loaded, switching carrying the program, saves per slide (WorldDeck) */

let settings = Language.CoreSettings.on;

let current = (m: Model.t) =>
  switch (List.nth_exn(m.scratchpads, m.current)) {
  | {name, kind: Code(code), dormant: false} => (name, code)
  | _ => fail("the current slide isn't live code")
  };

let index = (m: Model.t, name) =>
  switch (
    Util.ListUtil.findi_opt(
      (sp: Web.ScratchModel.Scratchpad.t) => sp.name == name,
      m.scratchpads,
    )
  ) {
  | Some((i, _)) => i
  | None => fail("no slide " ++ name)
  };

let body = (code: Web.ScratchModel.Scratchpad.code, name) =>
  switch (
    WorldTree.body(
      ~slide=Deck.slide_id(name),
      Web.Program.document(code.program),
    )
  ) {
  | Loaded(_) => "loaded"
  | Unloaded => "unloaded"
  | Gone => "gone"
  };

let tables = "Documentation / Tables";

let deck = () =>
  Test_WorldSlide.shipped(() => {
    Web.HazelDB.kv_clear();
    let m = Deck.load(~settings);
    let (name, code) = current(m);
    check(
      bool,
      "Documentation's and Scratch's slides",
      true,
      List.mem(Model.scratchpad_names(m), tables, ~equal=Poly.equal)
      && List.mem(
           Model.scratchpad_names(m),
           "Scratch / Scratchpad 1",
           ~equal=Poly.equal,
         ),
    );
    check(string, "the current slide, loaded", "loaded", body(code, name));
    check(string, "another, not", "unloaded", body(code, tables));
    check(
      bool,
      "its module is the program's world",
      true,
      code.world == Some(Deck.slide_id(name)),
    );
    let m =
      Deck.hydrate_current(
        ~settings,
        {
          ...m,
          current: index(m, tables),
        },
      );
    let (name', code') = current(m);
    check(string, "switched to", tables, name');
    check(string, "loaded on the way", "loaded", body(code', tables));
    check(string, "the first still loaded", "loaded", body(code', name));
    check(
      bool,
      "the first slide holds no program",
      true,
      List.nth_exn(m.scratchpads, index(m, name)).dormant,
    );
    Deck.save(m);
    check(
      bool,
      "stored under Documentation's key",
      true,
      Option.is_some(Web.ScratchPersist.stored("doc", "Tables")),
    );
    check(
      bool,
      "and nowhere else",
      true,
      Option.is_none(Web.HazelDB.kv_get("world:" ++ tables)),
    );
    let (name'', _) = current(Deck.load(~settings));
    check(string, "reloads at the slide it was on", tables, name'');
  });

let add_delete = () =>
  Test_WorldSlide.shipped(() => {
    Web.HazelDB.kv_clear();
    let m = Deck.add_scratch(~settings, Deck.load(~settings));
    let (name, code) = current(m);
    check(
      string,
      "a new Scratch slide, current",
      "Scratch / Scratchpad 2",
      name,
    );
    check(string, "loaded, empty", "loaded", body(code, name));
    check(
      bool,
      "in Scratch's deck too",
      true,
      List.mem(
        Deck.deck_names("scratch"),
        "Scratchpad 2",
        ~equal=Poly.equal,
      ),
    );
    let m = Deck.delete_current(~settings, m);
    let (name', code') = current(m);
    check(
      string,
      "the slide before it, current",
      "Scratch / Scratchpad 1",
      name',
    );
    check(string, "gone from the program", "gone", body(code', name));
    check(
      bool,
      "and from Scratch's deck",
      false,
      List.mem(
        Deck.deck_names("scratch"),
        "Scratchpad 2",
        ~equal=Poly.equal,
      ),
    );
  });

let rename = () =>
  Test_WorldSlide.shipped(() => {
    Web.HazelDB.kv_clear();
    let m = Deck.add_scratch(~settings, Deck.load(~settings));
    let m = Deck.rename_current(~settings, "Scratch / Notes", m);
    let (name, code) = current(m);
    check(string, "renamed, current", "Scratch / Notes", name);
    check(string, "its body there", "loaded", body(code, name));
    check(
      string,
      "nothing left at the old name",
      "gone",
      body(code, "Scratch / Scratchpad 2"),
    );
    check(
      list(string),
      "Scratch's deck",
      ["Scratchpad 1", "Notes"],
      Deck.deck_names("scratch"),
    );
  });

/* zoomed into another slide's module, that slide is current, loaded */
let zoom_follows = () =>
  Test_WorldSlide.shipped(() => {
    Web.HazelDB.kv_clear();
    let m = Deck.load(~settings);
    let (_, code) = current(m);
    let m =
      Model.with_current_kind(
        Code({
          ...code,
          view: {
            ...code.view,
            zoom: [
              WorldTree.folder_id(["Documentation"]),
              Deck.slide_id(tables),
            ],
          },
        }),
        m,
      );
    let (name, code) = current(Deck.follow_zoom(~settings, m));
    check(string, "Tables, current", tables, name);
    check(string, "and loaded", "loaded", body(code, tables));
  });

/* the fold right after the tile [id] undone, at whatever depth */
let rec unfold_after = (~id, seg: Segment.t): Segment.t => {
  let rec level = (ps: Segment.t, armed) =>
    switch (ps) {
    | [] => []
    | [Piece.Tile(t) as p, ...rest] when t.id == id => [
        p,
        ...level(rest, true),
      ]
    | [Piece.Projector(pr), ...rest] when armed => [pr.syntax, ...rest]
    | [Piece.Secondary(_) as p, ...rest] => [p, ...level(rest, armed)]
    | [Piece.Tile(t), ...rest] => [
        Piece.Tile({
          ...t,
          children: List.map(~f=unfold_after(~id), t.children),
        }),
        ...level(rest, false),
      ]
    | [p, ...rest] => [p, ...level(rest, false)]
    };
  level(seg, false);
};

/* a slide's `⋯` opened in the code: it loads where it is */
let unfold_loads = () =>
  Test_WorldSlide.shipped(() => {
    Web.HazelDB.kv_clear();
    let web = Web.Settings.Model.init;
    let m = Deck.load(~settings);
    let (name, code) = current(m);
    let slide = Deck.slide_id(tables);
    let doc = Web.Program.document(code.program);
    check(bool, "Tables folded", false, WorldTree.opened(~slide, doc));
    let doc = unfold_after(~id=slide, doc);
    check(bool, "Tables opened", true, WorldTree.opened(~slide, doc));
    let m =
      Deck.load_unfolded(
        ~settings=web,
        Model.with_current_kind(
          Code(Web.Workspace.with_segment(~settings=web, code, doc)),
          m,
        ),
      );
    let (name', code) = current(m);
    check(string, "still on its slide", name, name');
    check(string, "Tables loaded", "loaded", body(code, tables));
    check(
      string,
      "with its members",
      Printer.of_segment(~holes="?", fst(Deck.members(tables))),
      switch (WorldTree.body(~slide, Web.Program.document(code.program))) {
      | Loaded(members) => Printer.of_segment(~holes="?", members)
      | _ => "?"
      },
    );
  });

/* the unloaded slides summarized one a step: all but the perf corpora,
   errors where a slide shows them, their rows marked in the outline */
let summaries = () =>
  Test_WorldSlide.shipped(() => {
    Web.HazelDB.kv_clear();
    Stdlib.Hashtbl.reset(Web.WorldSummaries.table);
    let m = Deck.load(~settings);
    let (_, code) = current(m);
    let doc = Web.Program.document(code.program);
    let rec go = n =>
      if (n > 0 && !List.is_empty(Web.WorldSummaries.missing(doc))) {
        ignore(Web.WorldSummaries.step(~settings, doc));
        go(n - 1);
      } else {
        n;
      };
    let left = go(200);
    check(bool, "done in bounded steps", true, left > 0);
    check(
      list(string),
      "none missing",
      [],
      Web.WorldSummaries.missing(doc),
    );
    let errs = "Documentation / B2T2 / Errors / Malformed Tables";
    check(
      bool,
      "a slide showing errors has some",
      true,
      switch (Web.WorldSummaries.find(errs)) {
      | Some(s) => s.errors > 0
      | None => false
      },
    );
    check(
      bool,
      "the perf corpora skipped",
      true,
      Option.is_none(
        Web.WorldSummaries.find("Documentation / Perf / Mega 4k"),
      ),
    );
    let rows = Web.WorldSummaries.error_rows();
    check(
      bool,
      "its row and folders marked",
      true,
      List.mem(rows, Deck.slide_id(errs), ~equal=Poly.equal)
      && List.mem(
           rows,
           WorldTree.folder_id(["Documentation", "B2T2"]),
           ~equal=Poly.equal,
         ),
    );
    /* the slide fixed and saved (as an edit in the World saves it): its
       summary is stale, and the next is made from what is stored */
    let z = Zipper.unzip(CorpusUtil.seg_of(~root=Mod, "let fixed = 1"));
    Web.ScratchPersist.save_items(Deck.prefix, errs, z);
    Web.ScratchPersist.save_slide_kind(
      Deck.prefix,
      errs,
      CodePersist({
        editor:
          Some({
            editor:
              Editor.Model.mk_persistent(
                PersistentZipper.of_text("let fixed = 1\n"),
                ~root=Mod,
              ),
            result: Web.EvalResult.Model.init |> Web.EvalResult.Model.persist,
          }),
        agent: Web.Agent.Persistent.persist(Web.Agent.Utils.init()),
      }),
    );
    check(
      bool,
      "stale once saved",
      true,
      Option.is_none(Web.WorldSummaries.find(errs)),
    );
    check(bool, "summaries due again", true, Web.WorldSummaries.due());
    check(
      bool,
      "missing again",
      true,
      List.mem(Web.WorldSummaries.missing(doc), errs, ~equal=Poly.equal),
    );
    ignore(go(10));
    check(
      option(int),
      "without errors",
      Some(0),
      Option.map(
        ~f=(s: WorldSummary.t) => s.errors,
        Web.WorldSummaries.find(errs),
      ),
    );
    check(
      bool,
      "its row unmarked",
      false,
      List.mem(
        Web.WorldSummaries.error_rows(),
        Deck.slide_id(errs),
        ~equal=Poly.equal,
      ),
    );
  });

/* a World slide kept apart before one store: its copy replaces the
   deck's, once */
let adopt_world_copies = () => {
  Web.HazelDB.kv_clear();
  let kv = Web.HazelDB.kv_save;
  kv("doc:Tables", "deck");
  kv("doc:Tables:items:a", "deck item");
  kv("world:" ++ tables, "world");
  kv("world:" ++ tables ++ ":side", "world side");
  kv("world:Documentation / Gone", "an old name");
  kv("world:_meta", "meta");
  Deck.forget_names();
  Deck.adopt_world_copies();
  let get = Web.HazelDB.kv_get;
  check(
    option(string),
    "the World's copy",
    Some("world"),
    get("doc:Tables"),
  );
  check(
    option(string),
    "its side",
    Some("world side"),
    get("doc:Tables:side"),
  );
  check(
    option(string),
    "the deck's items gone",
    None,
    get("doc:Tables:items:a"),
  );
  check(option(string), "no world copy", None, get("world:" ++ tables));
  check(
    option(string),
    "nor any other",
    None,
    get("world:Documentation / Gone"),
  );
  check(
    option(string),
    "the World's place kept",
    Some("meta"),
    get("world:_meta"),
  );
  Web.HazelDB.kv_clear();
};

/* a slide shipped after a deck was stored joins it once, after the
   shipped slide before it; one deleted since stays deleted */
let shipped_slides = () => {
  module P = Web.ScratchPersist;
  Web.HazelDB.kv_clear();
  let load = shipped =>
    Option.value_exn(P.load_meta_with_shipped("shiptest", ~shipped)).names;
  P.save_meta(
    "shiptest",
    {
      current: 0,
      names: ["a", "mine", "c"],
    },
  );
  check(
    list(string),
    "joins",
    ["a", "b", "mine", "c"],
    load(["a", "b", "c"]),
  );
  check(
    list(string),
    "stored so",
    ["a", "b", "mine", "c"],
    Option.value_exn(P.load_meta("shiptest")).names,
  );
  P.save_meta(
    "shiptest",
    {
      current: 0,
      names: ["a", "mine", "c"],
    },
  );
  check(
    list(string),
    "deleted, stays so",
    ["a", "mine", "c"],
    load(["a", "b", "c"]),
  );
  check(
    list(string),
    "a newer one",
    ["a", "mine", "c", "d"],
    load(["a", "b", "c", "d"]),
  );
  /* a new user's deck: stored on its first save, once a slide is gone */
  Web.HazelDB.kv_clear();
  check(
    bool,
    "nothing stored",
    true,
    Option.is_none(
      P.load_meta_with_shipped("shiptest", ~shipped=["a", "b"]),
    ),
  );
  P.save_meta(
    "shiptest",
    {
      current: 0,
      names: ["a"],
    },
  );
  check(
    list(string),
    "deleted in the first session, stays so",
    ["a"],
    load(["a", "b"]),
  );
};

let tests = (
  "WorldDeck",
  [
    test_case("load, switch, save, reload", `Quick, deck),
    test_case("adding and deleting a slide", `Quick, add_delete),
    test_case("renaming a slide", `Quick, rename),
    test_case("zooming into a slide follows it", `Quick, zoom_follows),
    test_case("opening a slide's ⋯ loads it", `Quick, unfold_loads),
    test_case("unloaded slides summarized", `Slow, summaries),
    test_case(
      "slides shipped since join a stored deck",
      `Quick,
      shipped_slides,
    ),
    test_case(
      "the World's old copies replace their decks' once",
      `Quick,
      adopt_world_copies,
    ),
  ],
);

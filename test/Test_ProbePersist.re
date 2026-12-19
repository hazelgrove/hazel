open Alcotest;
open Haz3lcore;
open Poly;
module Persist = Web.ScratchPersist;
module Model = Web.ScratchModel.Model;

/* Manual probes live in the zipper, not the segment, so per-item
   autosave stores them under their own key. */

let probe: Refractors.entry =
  Refractors.mk_entry(Language.ProjectorKind.Probe);

let settings = Language.CoreSettings.on;

/* the default slides, as a first load under [prefix] finds them */
let load = (prefix: string): Model.t =>
  Persist.load_all(
    prefix,
    ~settings,
    ~default_names=
      List.map(~f=fst, snd(Lazy.force(Web.Init.startup).documentation)),
    ~default_current=0,
  );

let current_code = (m: Model.t): Web.ScratchModel.Scratchpad.code =>
  switch (Model.current_code(m)) {
  | Some(code) => code
  | None => fail("expected a code slide")
  };

let current_name = (m: Model.t): string =>
  List.nth_exn(m.scratchpads, m.current).name;

/* [m] with [e] whole as its current slide's program */
let with_whole = (e: Web.CellEditor.Model.t, m: Model.t): Model.t =>
  Model.with_current_kind(
    Code({
      ...current_code(m),
      program: Whole(e),
    }),
    m,
  );

let key_roundtrip = () => {
  let seg = CorpusUtil.seg_of("let x = 1 in\nx + 2");
  let probes = [(List.hd_exn(Segment.ids(seg)), probe)];
  Persist.write_side("probetest", "keys", side =>
    {
      ...side,
      probes,
    }
  );
  check(
    bool,
    "read back while the anchor exists",
    true,
    Persist.read_probes("probetest", "keys", seg) == probes,
  );
  check(
    int,
    "dropped once the anchor is gone",
    0,
    List.length(
      Persist.read_probes("probetest", "keys", CorpusUtil.seg_of("1")),
    ),
  );
};

let save_then_load = () => {
  let m = load("probetest");
  let editor = Web.Program.whole(current_code(m).program);
  let z = editor.editor.editor.state.zipper;
  let anchor = List.hd_exn(Segment.ids(Zipper.unselect_and_zip(z)));
  let z =
    ZipperBase.update_refractors(z, r =>
      Refractors.{
        ...r,
        manuals: [(anchor, probe)],
      }
    );
  let editor =
    Web.CellEditor.Model.mk(
      Editor.Model.mk(z, ~root=editor.editor.editor.root),
    );
  Persist.save_current("probetest", with_whole(editor, m));
  switch (
    Persist.load_scratchpad(~settings, "probetest", current_name(m)).kind
  ) {
  | Code({program, _}) =>
    let editor = Web.Program.whole(program);
    check(
      bool,
      "the probe comes back on the per-item load",
      true,
      List.Assoc.mem(
        editor.editor.editor.state.zipper.refractors.manuals,
        anchor,
        ~equal=Poly.equal,
      ),
    );
  | Drv(_) => fail("loaded a derivation slide")
  };
};

/* a bad roster falls back to the text copy, which re-mints ids: the
   stored slices can never be read again, so the load drops them */
let bad_roster_drops_items = () => {
  let m = load("rostertest");
  Persist.save_current("rostertest", m);
  let name = current_name(m);
  let ns = Persist.items_ns("rostertest", name);
  let items = () =>
    Util.Maps.StringMap.bindings(Web.HazelDB.cache^)
    |> List.filter(~f=((k, _)) => String.is_prefix(~prefix=ns, k));
  check(bool, "the save wrote items", true, !List.is_empty(items()));
  Web.HazelDB.kv_save(ns ++ ItemPersist.roster_key, "(not a roster");
  let _ = Persist.load_scratchpad(~settings, "rostertest", name);
  check(int, "no item keys left", 0, List.length(items()));
};

/* probe passes rebuild the zipper on every calculate; an idle autosave
   still writes nothing */
let idle_save_writes_nothing = () => {
  let m = load("idletest");
  let recalc = (e: Web.CellEditor.Model.t) =>
    Web.CellEditor.Update.calculate(
      ~settings,
      ~is_edited=false,
      ~statics_mode=Force,
      ~queue_worker=None,
      ~stitch=x => x,
      e,
    );
  let e1 = recalc(Web.Program.whole(current_code(m).program));
  let e2 = recalc(e1);
  let zip = (e: Web.CellEditor.Model.t) => e.editor.editor.state.zipper;
  check(
    bool,
    "a recalculate keeps the content",
    true,
    Zipper.same_content(zip(e1), zip(e2)),
  );
  let caret = Persist.side_key("idletest", current_name(m));
  Persist.save_current("idletest", with_whole(e1, m));
  check(
    bool,
    "the first save wrote the caret",
    true,
    Option.is_some(Web.HazelDB.kv_get(caret)),
  );
  Web.HazelDB.kv_remove(caret);
  Persist.save_current("idletest", with_whole(e2, m));
  check(
    bool,
    "the idle save skipped",
    true,
    Option.is_none(Web.HazelDB.kv_get(caret)),
  );
};

/* a save, and a rename, each land in one storage transaction */
let one_transaction = () => {
  let m = load("txtest");
  let before = Web.HazelDB.write_transactions^;
  Persist.save_current("txtest", m);
  check(int, "a save", 1, Web.HazelDB.write_transactions^ - before);
  let name = current_name(m);
  let before = Web.HazelDB.write_transactions^;
  Persist.rename_slide("txtest", name, name ++ " renamed");
  check(int, "a rename", 1, Web.HazelDB.write_transactions^ - before);
};

/* a batch whose body raises writes nothing, and its cache writes are
   undone */
let failed_batch_writes_nothing = () => {
  let key = "batchtest:k";
  Web.HazelDB.kv_save(key, "before");
  let before = Web.HazelDB.write_transactions^;
  switch (
    Web.HazelDB.kv_batch(() => {
      Web.HazelDB.kv_save(key, "after");
      Web.HazelDB.kv_save(key ++ "2", "new");
      failwith("interrupted");
    })
  ) {
  | () => fail("the batch's body raised")
  | exception (Failure(_)) => ()
  };
  check(int, "no transaction", 0, Web.HazelDB.write_transactions^ - before);
  check(
    option(string),
    "the old value",
    Some("before"),
    Web.HazelDB.kv_get(key),
  );
  check(option(string), "no new key", None, Web.HazelDB.kv_get(key ++ "2"));
  Web.HazelDB.kv_remove(key);
};

let slide_namespaces = rename => {
  let prefix = rename ? "renametest" : "deletetest";
  let others = [
    "Example:items:backup",
    "Example:side",
    "Example:agent",
    "_meta",
  ];
  let names = ["Example", ...others];
  let scratchpads =
    List.mapi(names, ~f=(i, name) =>
      Web.ScratchModel.Scratchpad.mk_code(
        ~name,
        ~editor=
          Web.ScratchFocus.cell_of_seg(CorpusUtil.seg_of(string_of_int(i))),
        (),
      )
    );
  let save = current =>
    Persist.save_current(
      prefix,
      Model.{
        current,
        scratchpads,
      },
    );
  let records = name => {
    let key = Persist.content_key(prefix, name);
    Util.Maps.StringMap.bindings(Web.HazelDB.cache^)
    |> List.filter_map(~f=((k, v)) =>
         Option.map(Persist.slide_suffix(key, k), ~f=suffix => (suffix, v))
       );
  };
  save(0);
  let original = records("Example");
  let saved =
    List.mapi(
      others,
      ~f=(i, name) => {
        save(i + 1);
        let data = records(name);
        check(
          bool,
          name ++ " has content, side, agent and items",
          true,
          List.length(data) >= 5,
        );
        (name, data);
      },
    );
  let compare = (name, expected) =>
    check(list(pair(string, string)), name, expected, records(name));
  compare("Example", original);
  if (rename) {
    Persist.rename_slide(prefix, "Example", "New:items:slide");
    compare("New:items:slide", original);
  } else {
    Persist.forget_slide(prefix, "Example");
  };
  compare("Example", []);
  List.iter(saved, ~f=((name, data)) => compare(name, data));
  check(
    list(string),
    "deck index",
    names,
    Option.value_exn(Persist.load_meta(prefix)).names,
  );
};

let legacy_namespace = () => {
  let prefix = "legacytest";
  let name = "Example:side";
  let meta: Persist.slide_meta = {
    current: 0,
    names: ["Example", name],
  };
  Web.HazelDB.kv_save_sexp(
    prefix ++ ":_meta",
    Persist.sexp_of_slide_meta,
    meta,
  );
  Persist.write_side(prefix, "Example", s =>
    {
      ...s,
      parked: true,
    }
  );
  Web.HazelDB.kv_save(prefix ++ ":" ++ name ++ ":items:roster", "saved");
  ignore(Persist.load_meta(prefix));
  check(
    bool,
    "shared key held the parent's side",
    true,
    Persist.read_side(prefix, "Example").parked,
  );
  Persist.forget_slide(prefix, "Example");
  check(
    option(string),
    "migrated roster",
    Some("saved"),
    Persist.item_store(prefix, name).get("roster"),
  );
};

let tests = (
  "ProbePersist",
  [
    test_case("delete preserves sibling records", `Quick, () =>
      slide_namespaces(false)
    ),
    test_case("rename preserves sibling records", `Quick, () =>
      slide_namespaces(true)
    ),
    test_case("legacy slide namespace", `Quick, legacy_namespace),
    test_case("probes key round trip", `Quick, key_roundtrip),
    test_case("save then load keeps probes", `Quick, save_then_load),
    test_case(
      "a bad roster drops the item keys",
      `Quick,
      bad_roster_drops_items,
    ),
    test_case(
      "an idle save writes nothing",
      `Quick,
      idle_save_writes_nothing,
    ),
    test_case("a save is one transaction", `Quick, one_transaction),
    test_case(
      "a failed batch writes nothing",
      `Quick,
      failed_batch_writes_nothing,
    ),
  ],
);

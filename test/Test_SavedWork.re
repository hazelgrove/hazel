open Alcotest;
open Web;
module P = ScratchMode.Persist;
module Seen = Test_SaveLeft.Law;
let settings = Language.CoreSettings.on;

let save = (prefix, current, slides) => {
  P.save_meta(prefix, {current, names: List.map(slides, ~f=fst)});
  List.iter(slides, ~f=((name, text)) =>
    TestStore.save_code_slide(prefix, name, text)
  );
};

let import = (~import_log=_ => (), file) =>
  Export.import_all(
    ~import_log,
    file |> Export.yojson_of_all |> Yojson.Safe.to_string,
    ~exercise_specs=ExerciseSettings.exercises,
    ~tutorial_lessons=TutorialSettings.lessons,
  );

let damaged_import = () => {
  let file = Test_LivePage.small_export(Off);
  save("scratch", 0, [("A", "1")]);
  let before = HazelDB.cache^;
  import(~import_log=_ => fail("imported log"), {...file, tutorial: "("});
  check(bool, "no writes", true, phys_equal(before, HazelDB.cache^));
};

let truncated = () => {
  save("scratch", 0, [("A", "2"), ("B", "1")]);
  HazelDB.kv_save(P.slide_key("scratch", "A"), "(");
};

let read = (prefix, name) =>
  P.load_scratchpad(~settings, prefix, name) |> Seen.slide_text;

let open_b = () => {
  let deck = Editors.Store.load_scratch(~settings);
  let current =
    List.findi(deck.scratchpads, ~f=(_, s: ScratchMode.Scratchpad.t) =>
      String.equal(s.name, "B")
    ) |> Option.value_exn |> fst;
  let opened = P.hydrate_current(~settings, "scratch", {...deck, current});
  check(string, "open B", "1", Seen.slide_text(List.nth_exn(opened.scratchpads, current)));
};

let export = prefix =>
  P.export_all(prefix, ~default_names=[], ~default_current=0);

let reimport = () => {
  let data = export("scratch");
  HazelDB.kv_clear();
  P.import_all("scratch", data);
  open_b();
};

let bad_index = () => {
  save("scratch", 1, [("A", "1")]);
  let deck = Editors.Store.load_scratch(~settings)
    |> P.hydrate_current(~settings, "scratch");
  check(int, "current", 0, deck.current);
  check(string, "A", "1", Seen.slide_text(List.hd_exn(deck.scratchpads)));
};

let empty_config = () => {
  ConfigurationMode.StoreConfig.save((0, []));
  let deck = Editors.Store.load_config(~settings);
  check(int, "first", 0, deck.current);
  check(int, "built-ins", List.length(ConfigurationMode.Model.all_of_config_type), List.length(deck.configs));
  ignore(ConfigurationMode.Model.get_current_config(deck));
};

let retired_lesson = () => {
  let id = Util.Id.mk_str("retired lesson");
  let data = TutorialsMode.Model.{cur_exercise: id, exercise_data: [(id, [])]}
    |> TutorialsMode.Store.sexp_of_exercise_export
    |> Sexplib.Sexp.to_string;
  TutorialsMode.Store.import(~settings, data, ~tutorial_lessons=TutorialSettings.lessons, ~instructor_mode=false);
  check(bool, "known lesson", true,
    List.exists(TutorialSettings.lessons, ~f=l =>
      Util.Id.equal(l.id, TutorialsMode.StoreTutorialKey.load())));
};

module Law = {
  let slides = [("scratch", "A", "1"), ("scratch", "B", "2"), ("doc", "C", "3")];
  let keys = List.map(slides, ~f=((p,n,_)) => P.slide_key(p,n))
    @ [P.meta_key("scratch"), P.meta_key("doc"), Settings.Store.key_string];
  let cases = {
    open QCheck.Gen;
    QCheck.make(~print=QCheck.Print.list(QCheck.Print.int),
      list_size(return(List.length(keys)), int_range(0, 4)));
  };
  let damage = (key, code) =>
    switch (code) {
    | 1 => HazelDB.kv_save(key, "")
    | 2 => HazelDB.kv_save(key, HazelDB.kv_get(key) |> Option.value_exn |> String.drop_suffix(_, 1))
    | 3 when String.is_suffix(key, ~suffix=":_meta") =>
      let prefix = String.drop_suffix(key, 6);
      P.save_meta(prefix, {...P.load_meta(prefix) |> Option.value_exn, current: -1});
    /* The other draws leave the key alone. */
    | _ => ()
    };

  /* Every undamaged slide is still listed and opens with its own text. */
  let readable = damaged =>
    List.iter(slides, ~f=((prefix, name, text)) =>
      if (!damaged(P.slide_key(prefix, name))) {
        let deck = String.equal(prefix,"doc")
          ? Editors.Store.load_documentation(~settings)
          : Editors.Store.load_scratch(~settings);
        let names = ScratchMode.Model.scratchpad_names(deck);
        check(bool, name, true, List.mem(names,name,~equal=String.equal));
        check(string, name, text, read(prefix, name));
      }
    );

  /* A fresh browser importing the export sees the same surviving work. */
  let round_trip = (file: Export.all, damaged) => {
    let file = {...file, scratch: export("scratch"), documentation: export("doc"), settings: Settings.Store.export()};
    HazelDB.kv_clear();
    let done_ = ref(false);
    import(~import_log=_ => done_ := true, file);
    check(bool, "import completed", true, done_^);
    readable(damaged);
    if (!damaged(Settings.Store.key_string)) {
      check(bool, "setting", true, Settings.Store.load().instructor_mode);
    };
  };

  let holds = codes => {
    let file = Test_LivePage.small_export(Off);
    save("scratch", 0, [("A","1"),("B","2")]);
    save("doc", 0, [("C","3")]);
    Settings.Store.save({...Settings.Model.init, instructor_mode: true});
    List.iter2_exn(keys,codes,~f=damage);
    let damaged = key => {
      let code = List.Assoc.find_exn(List.zip_exn(keys,codes),key,~equal=String.equal);
      code == 1 || code == 2;
    };
    readable(damaged);
    round_trip(file, damaged);
    HazelDB.kv_clear();
    true;
  };

  let tests = QuickAndSlow.law(~quick=4, ~count=80,
    "damaging any subset preserves readable work through export and import", cases, holds);
};

let row = (~speed=`Quick, name, f) =>
  test_case(name, speed, TestStore.with_clean_store(f));
let tests = ("Saved work", [
  row("#3935 damaged tutorial leaves every key alone", damaged_import),
  row("#3936 open B beside a truncated A", () => {truncated(); open_b();}),
  row("#3936 export B beside a truncated A", () => {truncated(); reimport();}),
  row("#3937 recover current slide", bad_index),
  row(~speed=`Slow, "#3938 empty configuration", empty_config),
  row("#3940 retired lesson", retired_lesson),
] @ Law.tests);

open Alcotest;
open Web;
open Poly;

/* Boot builds a full editor only for the CURRENT slide; the rest are
   dormant placeholders hydrated on first switch. */

let zip_len = (sp: ScratchMode.Scratchpad.t): int =>
  switch (sp.kind) {
  | Code({ editor, _ }) =>
    List.length(Haz3lcore.Zipper.zip(editor.editor.editor.state.zipper))
  | Drv(_) => (-1)
  };

let dormant_count = (m: ScratchMode.Model.t): int =>
  m.scratchpads
  |> List.filter(~f=(sp: ScratchMode.Scratchpad.t) => sp.dormant)
  |> List.length;

/* An editor that loads inside a code slide cannot stand alone as a slide. */
let tagged_slide = () => {
  module Store = ScratchMode.Persist;
  TestStore.save_code_slide("scratch", "A", "7");
  let load = () => Store.load_slide_kind("scratch", "A");
  let editor =
    switch (load()) {
    | Some(CodePersist({ editor: Some(e), _ })) => e
    | _ => fail("the saved code slide did not load")
    };
  HazelDB.kv_save(
    Store.slide_key("scratch", "A"),
    CellEditor.Model.sexp_of_persistent(editor) |> Sexplib.Sexp.to_string,
  );
  check(bool, "bare editor rejected", true, Option.is_none(load()));
};

let tests = (
  "LazyHydration",
  [
    test_case(
      "boot hydrates only the current slide",
      `Quick,
      TestStore.with_clean_store(() => {
        let settings = Language.CoreSettings.on;
        let names =
          List.map(~f=fst, snd(Lazy.force(Init.startup).documentation));
        /* Only two slides are opened. Keep the list and switch the same,
           but unpersist short programs instead of two entire lessons. */
        let prefix = QuickAndSlow.is_quick_run ? "hydration" : "doc";
        if (QuickAndSlow.is_quick_run) {
          List.iter([0, 5], ~f=i =>
            TestStore.save_code_slide(
              prefix,
              List.nth_exn(names, i),
              "let a = 1 in a + 2 + 3",
            )
          );
        };
        let m =
          ScratchMode.Persist.load_all(
            prefix,
            ~settings,
            ~default_names=names,
            ~default_current=0,
          );
        check(
          int,
          "all but current are dormant",
          List.length(names) - 1,
          dormant_count(m),
        );
        check(
          bool,
          "current slide is hydrated",
          true,
          zip_len(List.nth_exn(m.scratchpads, 0)) > 10,
        );
        check(
          bool,
          "another slide is a placeholder",
          true,
          zip_len(List.nth_exn(m.scratchpads, 5)) <= 2,
        );
        let m2 =
          ScratchMode.Persist.hydrate_current(
            ~settings,
            prefix,
            {
              ...m,
              current: 5,
            },
          );
        check(
          int,
          "hydration consumes the dormant entry",
          List.length(names) - 2,
          dormant_count(m2),
        );
        check(
          bool,
          "switched slide is now hydrated",
          true,
          zip_len(List.nth_exn(m2.scratchpads, 5)) > 10,
        );
        /* idempotent: hydrating again is a no-op */
        let m3 = ScratchMode.Persist.hydrate_current(~settings, prefix, m2);
        check(bool, "second hydration is a no-op", true, m3 == m2);
      }),
    ),
    test_case(
      "a saved slide requires its tag",
      `Quick,
      TestStore.with_clean_store(tagged_slide),
    ),
  ],
);

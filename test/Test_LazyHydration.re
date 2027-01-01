open Alcotest;
open Web;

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
        check(
          bool,
          "loading slides leaves the outline to the view",
          true,
          List.for_all(m2.scratchpads, ~f=(sp: ScratchMode.Scratchpad.t) =>
            switch (sp.kind) {
            | Code({ outline, _ }) => !Lazy.is_val(outline)
            | Drv(_) => true
            }
          ),
        );
        /* A second hydration must return this very model. Its lazy
           outline can contain functions, so don't compare the fields. */
        let m3 = ScratchMode.Persist.hydrate_current(~settings, prefix, m2);
        check(bool, "second hydration is a no-op", true, phys_equal(m3, m2));
      }),
    ),
  ],
);

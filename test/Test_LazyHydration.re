open Alcotest;
open Web;
open Poly;

/* Boot builds a full editor only for the CURRENT slide; the rest are
   dormant placeholders hydrated on first switch. */

let zip_len = (sp: Slide.t): int =>
  switch (sp.kind) {
  | Code({ editor, _ }) =>
    List.length(Haz3lcore.Zipper.zip(editor.editor.editor.state.zipper))
  | Drv(_) => (-1)
  };

let dormant_count = (m: ScratchMode.Model.t): int =>
  m.slides |> List.filter(~f=(sp: Slide.t) => sp.dormant) |> List.length;

let tests = (
  "LazyHydration",
  [
    test_case(
      "boot hydrates only the current slide",
      `Quick,
      () => {
        let settings = Language.CoreSettings.on;
        let names =
          List.map(~f=fst, snd(Lazy.force(Init.startup).documentation));
        let m =
          SlideStore.load_all(
            Documentation,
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
          zip_len(List.nth_exn(m.slides, 0)) > 10,
        );
        check(
          bool,
          "another slide is a placeholder",
          true,
          zip_len(List.nth_exn(m.slides, 5)) <= 2,
        );
        let m2 =
          SlideStore.hydrate_current(
            ~settings,
            Documentation,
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
          zip_len(List.nth_exn(m2.slides, 5)) > 10,
        );
        /* idempotent: hydrating again is a no-op */
        let m3 = SlideStore.hydrate_current(~settings, Documentation, m2);
        check(bool, "second hydration is a no-op", true, m3 == m2);
      },
    ),
  ],
);

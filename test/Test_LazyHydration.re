open Alcotest;
open Web;
open Poly;

/* Boot builds a full editor only for the CURRENT slide; the rest are
   dormant placeholders hydrated on first switch. */

let zip_len = (sp: ScratchMode.Scratchpad.t): int =>
  switch (sp.kind) {
  | Code({editor, _}) =>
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
      () => {
        let settings = Language.CoreSettings.on;
        let names =
          List.map(~f=fst, snd(Lazy.force(Init.startup).documentation));
        let m =
          ScratchMode.Persist.load_all(
            "doc",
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
            "doc",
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
        let m3 = ScratchMode.Persist.hydrate_current(~settings, "doc", m2);
        check(bool, "second hydration is a no-op", true, m3 == m2);
        check(
          int,
          "hydration keeps the slide's uid",
          List.nth_exn(m.scratchpads, 5).uid,
          List.nth_exn(m2.scratchpads, 5).uid,
        );
      },
    ),
    test_case(
      "a slide keeps its uid (worker key) across reloads and renames",
      `Quick,
      () => {
        let settings = Language.CoreSettings.on;
        let names =
          List.map(~f=fst, snd(Lazy.force(Init.startup).documentation));
        let load = () =>
          ScratchMode.Persist.load_all(
            "doc",
            ~settings,
            ~default_names=names,
            ~default_current=0,
          );
        let uids = (m: ScratchMode.Model.t) =>
          List.map(
            ~f=(sp: ScratchMode.Scratchpad.t) => sp.uid,
            m.scratchpads,
          );
        let m = load();
        /* a mode switch reloads the mode from storage */
        check(
          list(int),
          "a reload keeps every uid",
          uids(m),
          uids(load()),
        );
        check(
          int,
          "uids are distinct",
          List.length(names),
          List.length(List.dedup_and_sort(~compare=Int.compare, uids(m))),
        );
        let sp = List.nth_exn(m.scratchpads, 1);
        let renamed = ScratchMode.Scratchpad.rename("Renamed Slide", sp);
        ScratchMode.Persist.forget_uid("doc", sp);
        ScratchMode.Persist.claim_uid("doc", renamed);
        check(
          int,
          "the new name loads as the same slide",
          sp.uid,
          ScratchMode.Persist.uid_for("doc", "Renamed Slide"),
        );
        check(
          bool,
          "the old name is another slide's",
          false,
          ScratchMode.Persist.uid_for("doc", sp.name) == sp.uid,
        );
        /* as it was, for the tests after */
        ScratchMode.Persist.forget_uid("doc", renamed);
        ScratchMode.Persist.claim_uid("doc", sp);
      },
    ),
  ],
);

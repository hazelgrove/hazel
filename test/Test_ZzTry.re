open Haz3lcore;
open Action;
open Test_EditSequence;
let tests = (
  "Zz Try",
  [
    Alcotest.test_case("clip", `Quick, () => {
      let select = (a, b) => Edit(Select(PointToPoint((at(a), at(b)))));
      let out = ref("");
      run(
        ~attempt=_ => (),
        ~observe=
          (_, key, clipboard, after) =>
            out :=
              out^
              ++ Printf.sprintf(
                   " || %s: %S clip %S manuals %d",
                   show_key(key),
                   Printer.of_zipper(~holes="", ~concave_holes="", zipper(after)),
                   clipboard,
                   List.length(zipper(after).refractors.manuals),
                 ),
        [
          Edit(Paste("^^fold")),
          Edit(Insert("x")),
          select(5, 4),
          Edit(Paste("=>")),
          Edit(Probe(ToggleManual)),
          select(7, 3),
          Edit(Cut),
          Edit(Move(Vertical(Down, ByChar))),
          PasteClipboard,
          Tab,
        ],
      );
      let n = String.length(out^);
      List.iter(List.init((n + 399) / 400, ~f=i => i), ~f=i =>
        print_endline("RESULT " ++ String.slice(out^, i * 400, min(n, (i + 1) * 400)))
      );
      Alcotest.fail("done");
    }),
  ],
);

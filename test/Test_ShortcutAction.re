open Alcotest;
module A = Web.ShortcutAction;

/* The registry makes action NAMES correct by construction — the config and
   the palette both fold over `all`. These pin the invariants that the
   type system still cannot enforce. */

/* The override table is keyed by label, and the config slide turns each
   label into a record field, so two actions sharing one would be ambiguous
   in both places. */
let labels_unique = () => {
  let labels = List.map(~f=A.label, A.all);
  let dupes =
    List.filter(
      ~f=l => List.count(labels, ~f=String.equal(l)) > 1,
      List.dedup_and_sort(~compare=String.compare, labels),
    );
  check(list(string), "no two actions share a label", [], dupes);
};

/* `all_sections` is a hand-written list; a section variant missing from it
   would silently drop every action in that section out of the config slide
   and its analyzed type, with nothing else to catch it. */
let every_action_reachable = () => {
  let reachable =
    List.concat_map(~f=A.in_section, A.populated_sections) |> List.length;
  check(
    int,
    "every action appears under some section in all_sections",
    List.length(A.all),
    reachable,
  );
};

/* The palette matches the title in JS, then passes the selected item
   back to its handler. Neither operation inspects an OCaml value. */
let palette_action = () => {
  open Js_of_ocaml;
  let select =
    Js.Unsafe.pure_js_expr(
      {|(function (item) {
        if (item.title.match(/Undo/)) item.handler(item);
      })|},
    );
  let chosen = ref(0);
  let item =
    Web.NinjaKeys.item(~id="undo", ~title="Undo", () => incr(chosen));
  ignore(Js.Unsafe.fun_call(select, [|Js.Unsafe.inject(item)|]));
  check(int, "one selection", 1, chosen^);
};

let tests = [
  (
    "ShortcutAction",
    [
      test_case(
        "The palette can find and run a command",
        `Quick,
        palette_action,
      ),
      test_case("labels are unique", `Quick, labels_unique),
      test_case(
        "all_sections reaches every action",
        `Quick,
        every_action_reachable,
      ),
    ],
  ),
];

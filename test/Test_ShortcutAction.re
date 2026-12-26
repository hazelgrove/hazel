open Alcotest;
module A = Web.ShortcutAction;

/* The registry makes action NAMES correct by construction — the config and
   the palette both fold over `all`. These pin the two invariants that the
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

let focus_outline = () => {
  let get = overrides => A.hotkey(~overrides, FocusOutline);
  check(
    list(string),
    "only Focus Outline owns Alt+O",
    ["Focus Outline"],
    List.filter_map(A.all, ~f=a =>
      Option.equal(String.equal, A.default_hotkey(a), Some("alt+o"))
        ? Some(A.label(a)) : None
    ),
  );
  check(option(string), "default", Some("alt+o"), get([]));
  check(
    option(string),
    "recorded",
    Some("alt+j"),
    get([("Focus Outline", Some("alt+j"))]),
  );
  check(option(string), "cleared", None, get([("Focus Outline", None)]));
};

let rename_menu = () => {
  open Web.ContextMenu;
  let hint = overrides => {
    let st = Haz3lcore.CachedStatics.empty;
    Web.ContextMenu.get_all_items(
      ~overrides,
      ~takes=Web.CellEditor.Update.takes(Editable),
      ~info_map=st.info_map,
      ~elaborated=st.elaborated,
      Haz3lcore.Zipper.init(),
    )
    |> List.find_map(
         ~f=
           fun
           | Util.Menu.Action({ action: RenameSymbol, label, decoration, _ }) =>
             Some((label, decoration))
           | Action({ action: Perform(_) | PasteFromClipboard, _ })
           | Submenu(_)
           | Divider => None,
       )
    |> Option.value_exn;
  };
  let label = "Rename definition";
  let expect = (name, overrides, key) =>
    check(
      pair(string, option(string)),
      name,
      (label, key),
      hint(overrides),
    );
  expect("default", [], Some("F2"));
  expect("recorded", [(label, Some("f9"))], Some("F9"));
  expect("cleared", [(label, None)], None);
};

let tests = [
  (
    "ShortcutAction",
    [
      test_case(
        "the rename menu follows the configured binding",
        `Quick,
        rename_menu,
      ),
      test_case(
        "the outline follows the configured binding",
        `Quick,
        focus_outline,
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

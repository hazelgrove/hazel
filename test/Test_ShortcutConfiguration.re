open Alcotest;
open Language;

/* The Shortcuts config slide is analyzed against
   ShortcutConfiguration.expected_type, wired up in
   ConfigurationMode.Model.expected_type and threaded to statics as ~ana.

   Two checks, because either alone is weak: the first pins that the built-in
   source actually satisfies the type it is checked against (so adding a
   shortcut to DefaultConfiguration without the type following along is a test
   failure, not a red config buffer); the second pins that the analysis is
   engaged at all, since a vacuous ~ana would pass the first on its own. */

let builtin_source_satisfies_expected_type = () =>
  check(
    int,
    "built-in Shortcuts source has no static errors under its expected type",
    0,
    ConfigSlideCheck.error_count(
      ~ana=Web.ShortcutConfiguration.expected_type,
      Web.ShortcutConfiguration.source,
    ),
  );

/* Negative control: the same source against a type it cannot have. */
let analysis_is_engaged = () =>
  check(
    bool,
    "analyzing the Shortcuts source against String reports an error",
    true,
    ConfigSlideCheck.error_count(
      ~ana=IdTagged.FreshGrammar.Typ.string(),
      Web.ShortcutConfiguration.source,
    )
    > 0,
  );

/* Leaf-level negative control: a slide with the exact expected section/action
   record shape whose action values are Ints instead of Shortcuts must fail
   against expected_type (catches an unresolved Shortcut alias). */
let expected_type_rejects_non_shortcut_leaf = () => {
  module A = Web.ShortcutAction;
  let bad_term =
    IdTagged.FreshGrammar.Exp.(
      tuple_entries(
        List.map(
          ~f=
            s =>
              labeled(
                A.section_label(s),
                tuple_entries(
                  List.map(
                    ~f=a => labeled(A.label(a), int(1)),
                    A.in_section(s),
                  ),
                ),
              ),
          A.populated_sections,
        ),
      )
    );
  let (info_map, _) =
    Statics.mk(
      ~ana=Web.ShortcutConfiguration.expected_type,
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      bad_term,
    );
  check(
    bool,
    "analyzing Int leaves against Shortcut expected_type reports an error",
    true,
    List.length(Statics.Map.error_ids(info_map)) > 0,
  );
};

/* The built-in slide after a user restores Probe to Meta+E and then makes one more
   edit, which leaves a type error. The error must not cost them their keys. */
let keys_survive = (~edit as (pattern, with_)) => {
  let replace = (text, (pattern, with_)) => {
    check(
      bool,
      "the slide has " ++ pattern,
      true,
      String.is_substring(text, ~substring=pattern),
    );
    String.substr_replace_first(text, ~pattern, ~with_);
  };
  let slide =
    Web.ShortcutConfiguration.source.backup_text
    |> replace(
         _,
         (
           {|Probe = ^^keybinding(Bound([Meta], "p"))|},
           {|Probe = ^^keybinding(Bound([Meta], "e"))|},
         ),
       )
    |> replace(_, (pattern, with_))
    |> Haz3lcore.Parser.to_zipper(~root=Exp)
    |> Option.value_exn
    |> Haz3lcore.PersistentZipper.persist;
  let ana = Web.ShortcutConfiguration.expected_type;
  check(
    bool,
    "the edit is a type error",
    true,
    ConfigSlideCheck.error_count(~ana, slide) > 0,
  );
  let overrides =
    ConfigSlideCheck.evaluate(~ana, slide)
    |> Web.ShortcutConfiguration.overrides_of_value;
  check(
    option(string),
    "saved Probe",
    Web.ShortcutAction.S.string_of_binding(Bound([Meta], "e")),
    Web.ShortcutAction.hotkey(~overrides, Probe),
  );
  List.iter(
    Web.ShortcutAction.all,
    ~f=a => {
      let label = Web.ShortcutAction.label(a);
      check(
        bool,
        "binding read for " ++ label,
        !String.equal(label, Web.ShortcutAction.label(Fold)),
        List.Assoc.mem(overrides, label, ~equal=String.equal),
      );
    },
  );
};

let misspelled_action = () => keys_survive(~edit=("Fold =", "Fodl ="));

let deleted_action = () =>
  keys_survive(~edit=({|Fold = ^^keybinding(Bound([Meta2], "f")),|}, ""));

/* An unknown modifier must not leave the bare key bound: F alone would fold. */
let misspelled_modifier = () =>
  keys_survive(
    ~edit=(
      {|Fold = ^^keybinding(Bound([Meta2]|},
      {|Fold = ^^keybinding(Bound([Mta2]|},
    ),
  );

/* Both formatting commands leave the built-in slide as it ships, with each
   description on the line above its action. */
let slide_is_formatted = () => {
  let zipper =
    Haz3lcore.PersistentZipper.unpersist(
      Web.ShortcutConfiguration.source,
      ~root=Exp,
    );
  let print = Haz3lcore.Printer.of_zipper(~holes="");
  let after = f =>
    Test_Editing.perform(zipper, [Haz3lcore.Action.Format(f)]) |> print;
  let slide = print(zipper);
  check(string, "Tidy Spacing", slide, after(TidySpacing));
  check(string, "Reformat", slide, after(Reformat));
  let lines = String.split_lines(slide) |> List.map(~f=String.strip);
  List.iter(Web.ShortcutAction.all, ~f=a =>
    Option.iter(Web.ShortcutAction.description(a), ~f=description =>
      check(
        bool,
        "described above its field: " ++ Web.ShortcutAction.label(a),
        true,
        List.findi(lines, ~f=(_, line) =>
          String.equal(line, "# " ++ description ++ " #")
        )
        |> Option.bind(~f=((i, _)) => List.nth(lines, i + 1))
        |> Option.exists(
             ~f=String.is_substring(~substring=Web.ShortcutAction.label(a)),
           ),
      )
    )
  );
};

let tests = [
  (
    "ShortcutConfiguration.expected_type",
    [
      test_case(
        "built-in source type-checks",
        `Quick,
        builtin_source_satisfies_expected_type,
      ),
      test_case("analysis is engaged", `Quick, analysis_is_engaged),
      test_case(
        "expected type rejects non-Shortcut leaves",
        `Quick,
        expected_type_rejects_non_shortcut_leaf,
      ),
      test_case(
        "misspelling an action keeps the other keys",
        `Slow,
        misspelled_action,
      ),
      test_case(
        "misspelling a modifier keeps the other keys",
        `Slow,
        misspelled_modifier,
      ),
      test_case(
        "the built-in slide is formatted, with its descriptions",
        `Slow,
        slide_is_formatted,
      ),
      test_case(
        "deleting an action keeps the other keys",
        `Slow,
        deleted_action,
      ),
    ],
  ),
];

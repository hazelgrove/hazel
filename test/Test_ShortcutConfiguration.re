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
      Lazy.force(Web.ShortcutConfiguration.source),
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
      Lazy.force(Web.ShortcutConfiguration.source),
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

/* An older Shortcuts slide lacks actions added since the user edited it.
   Those gaps must not erase its existing Probe binding. */
let saved_probe = () => {
  module C = Web.ShortcutConfiguration;
  let saved =
    Lazy.force(C.source).backup_text
    |> String.substr_replace_first(
         ~pattern={|Fold = ^^keybinding(Bound([Meta2], "f")),|},
         ~with_="",
       )
    |> String.substr_replace_first(
         ~pattern={|Probe = ^^keybinding(Bound([Meta], "p"))|},
         ~with_={|Probe = ^^keybinding(Bound([Meta], "e"))|},
       )
    |> Haz3lcore.Parser.to_zipper(~root=Exp)
    |> Option.value_exn
    |> Haz3lcore.PersistentZipper.persist;
  let ana = C.expected_type;
  check(
    bool,
    "a missing action",
    true,
    ConfigSlideCheck.error_count(~ana, saved) > 0,
  );
  let overrides =
    ConfigSlideCheck.evaluate(~ana, saved) |> C.overrides_of_value;
  check(
    option(string),
    "saved Probe",
    Web.ShortcutAction.S.string_of_binding(Bound([Meta], "e")),
    Web.ShortcutAction.hotkey(~overrides, Probe),
  );
};

let tests = [
  (
    "ShortcutConfiguration.expected_type",
    [
      test_case(
        "a saved Probe key survives a missing action",
        `Slow,
        saved_probe,
      ),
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
    ],
  ),
];

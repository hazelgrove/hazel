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

/* A slide saved when there were three formatting commands, by a user who also
   changed the key for Undo. The commands that are gone are type errors in it,
   which must not cost the user the bindings that remain. */
let slide_with_removed_actions = () => {
  let replace = (text, (pattern, with_)) => {
    check(
      bool,
      "the slide has " ++ pattern,
      true,
      String.is_substring(text, ~substring=pattern),
    );
    String.substr_replace_first(text, ~pattern, ~with_);
  };
  let old_text =
    List.fold(
      [
        (
          {|Undo = ^^keybinding(Bound([Meta], "z"))|},
          {|Undo = ^^keybinding(Bound([Meta], "u"))|},
        ),
        ("`Tidy Spacing` =", "`Re-indent` = Unbound, `Normalize Spacing` ="),
        ("Reformat =", "`Pretty Print` ="),
      ],
      ~init=Web.ShortcutConfiguration.source.backup_text,
      ~f=replace,
    );
  let old_slide =
    Haz3lcore.Parser.to_zipper(~root=Exp, old_text)
    |> Option.value_exn
    |> Haz3lcore.PersistentZipper.persist;
  let ana = Web.ShortcutConfiguration.expected_type;
  check(
    bool,
    "the slide does not have the expected type",
    true,
    ConfigSlideCheck.error_count(~ana, old_slide) > 0,
  );
  let overrides =
    ConfigSlideCheck.evaluate(~ana, old_slide)
    |> Web.ShortcutConfiguration.overrides_of_value;
  let hotkey = Web.ShortcutAction.hotkey(~overrides);
  check(option(string), "the changed key", Some("ctrl+u"), hotkey(Undo));
  check(
    option(string),
    "a key in a later section",
    Some("f7"),
    hotkey(RunBenchmark) |> Option.map(~f=String.lowercase),
  );
  check(
    option(string),
    "an action the slide does not name has its default",
    Some("ctrl+s"),
    hotkey(TidySpacing),
  );
  check(
    int,
    "every other binding was read",
    List.length(Web.ShortcutAction.all) - 2,
    List.count(Web.ShortcutAction.all, ~f=a =>
      List.Assoc.mem(
        overrides,
        Web.ShortcutAction.label(a),
        ~equal=String.equal,
      )
    ),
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
        "a slide with removed actions keeps its other bindings",
        `Quick,
        slide_with_removed_actions,
      ),
    ],
  ),
];

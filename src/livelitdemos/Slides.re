/* User-defined-livelit example slides, shipped as documentation.
 * The committed .hz files in hazel-programs/docs/livelits ARE the
 * slides (embedded at compile time, parsed at load) — the ^^livelit
 * triggers are written in the text itself. */
let all_slides: list((string, Haz3lcore.PersistentZipper.t)) =
  [
    ("Overview", [%blob "overview.hz"]),
    ("Define a Slider", [%blob "defined-slider.hz"]),
    ("Parameters", [%blob "parameters.hz"]),
    ("Emotion", [%blob "emotion.hz"]),
    ("Color Picker", [%blob "color-picker.hz"]),
    ("Higher-order, Functional Expansion", [%blob "expansion.hz"]),
    ("Lockable Cell", [%blob "lockable-cell.hz"]),
    ("Color (Figure 3)", [%blob "color-fig3.hz"]),
    ("Editable Parameters", [%blob "splices-mvp.hz"]),
    ("Timings", [%blob "timings.hz"]),
    ("Dynamic Row or Column", [%blob "splice-row.hz"]),
    ("Result View", [%blob "result-view.hz"]),
    ("Splices in Text", [%blob "splices-in-text.hz"]),
    /* A subfolder, Livelits / Hygiene: a slide per part, so each loads
       only the livelit it shows (hazel-programs/docs/livelits/hygiene). */
    ("Hygiene / About", [%blob "about.hz"]),
    ("Hygiene / 1. Capture Avoidance", [%blob "capture.hz"]),
    ("Hygiene / 2. Context Independence", [%blob "context.hz"]),
    ("Hygiene / 3. Generated Binders", [%blob "generated-binders.hz"]),
    ("Hygiene / 4. Abs", [%blob "abs.hz"]),
    /* Livelits / Expansion Type Errors: where a mismatch with
       Expansion is reported, and how, for each kind of expand
       (hazel-programs/docs/livelits/expansion-errors). */
    ("Expansion Type Errors / About", [%blob "errors-about.hz"]),
    (
      "Expansion Type Errors / Functional 1. The Result",
      [%blob "functional-result.hz"],
    ),
    (
      "Expansion Type Errors / Functional 2. Inside the Body",
      [%blob "functional-body.hz"],
    ),
    (
      "Expansion Type Errors / Functional 3. The Model",
      [%blob "functional-model.hz"],
    ),
    (
      "Expansion Type Errors / Macro 1. The Result",
      [%blob "macro-result.hz"],
    ),
    (
      "Expansion Type Errors / Macro 2. A Parameter",
      [%blob "macro-parameter.hz"],
    ),
    (
      "Expansion Type Errors / Macro 3. Not a Function of the Splices",
      [%blob "macro-not-a-function.hz"],
    ),
    /* Livelits / Either, Two Versions: one livelit whose expansion type
       varies by use, written with Expansion = ? and with a type
       parameter (hazel-programs/docs/livelits/either). */
    ("Either, Two Versions / About", [%blob "either-about.hz"]),
    (
      "Either, Two Versions / 1. Unknown Expansion",
      [%blob "either-unknown.hz"],
    ),
    ("Either, Two Versions / 2. Type Parameter", [%blob "either-typed.hz"]),
    /* Livelits / Advanced: the least typical livelits, at the end of
       the deck (hazel-programs/docs/livelits/advanced). */
    ("Advanced / JavaScript", [%blob "javascript.hz"]),
    /* (Cyrus, 2026-12-11: "aside" renamed "foreign") a minimal foreign use:
       its data a Hazel value beside the program, read by ordinary Hazel
       (a field, a component, nth, list functions) at checkpoints */
    ("Foreign: Data Beside the Program", [%blob "foreign.hz"]),
    /* (^ticket(994)) a game as a livelit: pinball's rules, its frame loop
       and keys (a `subs` member) and its table drawn as SVG */
    ("Pinball", [%blob "pinball.hz"]),
    /* the same livelit, its use's model kept foreign (a placeholder,
       aside(key), in the text; the state in LivelitProj's table) */
    ("Pinball, Foreign Model", [%blob "pinball-aside.hz"]),
    /* (^ticket(998)) Gnome Dig: its Hazel rules as a livelit, drawn on a
       <hazel-canvas>, its gnome by Gnome world's own drawing made pure */
    ("Gnome Dig", [%blob "gnome-dig.hz"]),
    /* the same, its use's model kept foreign */
    ("Gnome Dig, Foreign Model", [%blob "gnome-dig-aside.hz"]),
    /* (^ticket(1018)) Gnome World, bit by bit: its rules as a livelit, its
       model foreign; level 1's land, the gnome's step and a scrolling camera */
    ("Gnome World", [%blob "gnome-world.hz"]),
  ]
  |> List.map(((name, text)) =>
       (
         "Livelits / " ++ name,
         Haz3lcore.PersistentZipper.of_slide_text(text),
       )
     );

/* Livelit Playground: its own deck, after Livelits. Where Livelits
 * explains the idea a slide at a time, these are livelits made for the
 * fun of it -- advanced or creative, each one whole on its slide
 * (hazel-programs/docs/livelits/playground). */
let playground_slides: list((string, Haz3lcore.PersistentZipper.t)) =
  [
    ("Emotion: 1990s Face", [%blob "nineties-face.hz"]),
    ("Emotion: Kids' Choice", [%blob "emotion-kids.hz"]),
    ("Tree Care", [%blob "tree-care.hz"]),
    ("Polygons", [%blob "polygons.hz"]),
    ("Polygon Viewer", [%blob "polygon-viewer.hz"]),
    ("Shirt and Pants", [%blob "shirt-and-pants.hz"]),
    ("Hair", [%blob "hair.hz"]),
    ("Shoes", [%blob "shoes.hz"]),
    ("Arms", [%blob "arms.hz"]),
    ("Hands", [%blob "hands.hz"]),
    ("Eyes", [%blob "eyes.hz"]),
    ("Mouth", [%blob "mouth.hz"]),
    ("Full Body", [%blob "full-body.hz"]),
    ("Witch", [%blob "witch.hz"]),
    ("Scenes", [%blob "scenes.hz"]),
  ]
  |> List.map(((name, text)) =>
       (
         "Livelit Playground / " ++ name,
         Haz3lcore.PersistentZipper.of_slide_text(text),
       )
     );

open Language;

/* What a fold hides, in a word, and what becomes of it */
let hidden = (code: option(Any.t)): string => {
  let part = "is still part of the program";
  let (what, how) =
    switch (code) {
    | Some(Exp(e)) => (
        Exp.is_fun(e) ? "a function" : "an expression",
        "runs as usual",
      )
    | Some(Pat(_)) => ("a pattern", part)
    | Some(Typ(_)) => ("a type", part)
    | Some(TPat(_)) => ("a type pattern", part)
    | Some(Mod(_)) => ("a module item", part)
    | Some(Sig(_)) => ("a signature item", part)
    | Some(MPat(_)) => ("a module name", part)
    | Some(Label(_)) => ("a label", part)
    | Some(Drv(_)) => ("a derivation-mode term", part)
    | Some(Rul(_) | Hyp(_) | Any(_))
    | None => ("code", part)
    };
  what ++ ", which " ++ how;
};

/* Next to Fold, the only kind that can go on a pattern */
let card = (code: option(Any.t)): string =>
  switch (code) {
  | Some(Pat(_)) => "A playing card or a hand of cards, as a pattern. A card stands for a pattern of a suit and a rank, such as `(Spades, _)`, where `_` matches any suit or rank, and a hand for a list of such patterns."
  | Some(
      Exp(_) | Typ(_) | TPat(_) | Mod(_) | Sig(_) | MPat(_) | Label(_) | Drv(_) |
      Hyp(_) |
      Rul(_) |
      Any(_),
    )
  | None => "A playing card or a hand of cards. A card stands for a tuple of its suit and rank, such as `(Spades, Jack)`, and a hand for a list of cards."
  };

/* The text for each kind of projector, as markdown. Those of the refractors
   are not shown today: their code stays on screen and is explained itself. */
let explanation = (~code: option(Any.t), kind: ProjectorKind.t): string =>
  switch (kind) {
  | Fold =>
    "This fold hides "
    ++ hidden(code)
    ++ ". Remove the fold to see and edit it."
  | Checkbox => "A checkbox for a boolean literal. It stands for `true` when it is checked and for `false` when it is not."
  | Slider => "A slider for a number literal. It stands for the number that it is set to."
  | SliderF => "A slider for a floating-point literal. It stands for the number that it is set to."
  | Card => card(code)
  | Livelit => "A livelit is a live GUI widget. It stands for the value that is set with it."
  | TextArea => "A text box for a string literal. It stands for the string that is written in it, with its line breaks."
  | Table => "A table for a list of labeled tuples. Each row stands for a tuple, and the column headings are the labels."
  | Csv => "An import of a CSV file. It stands for a list with a tuple for each row of the file. Until a file is chosen, the list is empty."
  | Keybinding => "A recorder for a keyboard shortcut. It stands for the shortcut that it shows: `Bound` with its keys, or `Unbound` if there is none."
  | Color => "A color picker. It stands for the color that it shows, written as `Oklch(l, c, h)` or `Rgb(r, g, b)`."
  | Probe => "A probe shows the values that the code has while the program runs. It does not change the program."
  | Statics => "A type probe shows the type of the code. It does not change the program."
  };

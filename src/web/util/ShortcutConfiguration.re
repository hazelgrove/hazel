open Language;

/* Generates the Shortcuts config slide and reads it back. Every action name
   and default comes from ShortcutAction, and the shortcut encoding itself
   from Language.BuiltinsADT.Shortcut, so this file cannot disagree with
   either the palette or the keybinding projector. */
module A = ShortcutAction;
module S = Language.BuiltinsADT.Shortcut;

/* Each binding ships already wrapped in a keybinding projector, so the slide
   opens as a set of click-to-record widgets rather than raw constructor
   syntax. The underlying term is unchanged — removing a projector reveals the
   same `Bound([Meta], "z")` — so statics and the override read-back are
   unaffected. */
let projected_binding = (b: S.binding): Exp.t =>
  IdTagged.FreshGrammar.Exp.projector(
    {
      kind: ProjectorKind.Keybinding,
      model: Haz3lcore.KeybindingProj.model_string(b),
    },
    S.exp_of_binding(b),
  );

/* One labeled field per action, grouped into one labeled field per section —
   the same grouping the command palette displays. */
let exp_of_section = (s: A.section): Exp.t => {
  IdTagged.FreshGrammar.(
    Exp.tuple_entries(
      List.map(A.in_section(s), ~f=a =>
        Exp.labeled(
          LabelName.of_literal(A.label(a)),
          projected_binding(A.default_binding(a)),
        )
      ),
    )
  );
};

let shortcut_theme = (): Exp.t => {
  IdTagged.FreshGrammar.(
    Exp.tuple_entries(
      List.map(A.populated_sections, ~f=s =>
        Exp.labeled(
          LabelName.of_literal(A.section_label(s)),
          exp_of_section(s),
        )
      ),
    )
  );
};

let source = {
  open Haz3lcore;
  let exp =
    IdTagged.FreshGrammar.(
      Exp.(
        let_(
          Pat.var(Var.of_literal("shortcuts")),
          shortcut_theme(),
          var(Var.of_literal("shortcuts")),
        )
      )
    );

  ExpToSegment.exp_to_segment(
    ~settings=ExpToSegment.Settings.editable(~inline=false),
    exp,
  )
  |> PrettySegment.prettify
  |> Zipper.unzip(~direction=Left)
  |> PersistentZipper.persist;
};

/* The analyzed type, with the same shape: a labeled tuple of sections, each
   a labeled tuple of `Shortcut`. `Shortcut` and `KeyMod` live in the builtin
   context, so the slide needs no type declarations of its own. */
let expected_type = {
  IdTagged.FreshGrammar.Typ.(
    prod_entries(
      List.map(A.populated_sections, ~f=s =>
        labeled(
          LabelName.of_literal(A.section_label(s)),
          prod_entries(
            List.map(A.in_section(s), ~f=a =>
              labeled(
                LabelName.of_literal(A.label(a)),
                var(TypVar.of_literal("Shortcut")),
              )
            ),
          ),
        )
      ),
    )
  );
};

let entries_of = (v: Exp.t): list(TupleEntry.t(Exp.t)) =>
  switch (v.term) {
  | Tuple(es) => es
  | _ => []
  };

/* Read the evaluated slide back out as an override table, flattening the
   sections away — the palette keys off the action label alone. An action the
   program leaves `Unbound` maps to None, which CLEARS a default binding
   rather than falling back to it. */
let overrides_of_value = (value: Exp.t): list((string, option(string))) =>
  List.concat_map(entries_of(value), ~f=section =>
    switch (section) {
    | Language.Grammar.Labeled(_, _, group) =>
      List.filter_map(
        ~f=
          entry =>
            switch (
              TupleEntry.label_name(entry),
              S.binding_of_exp(TupleEntry.value(entry)),
            ) {
            | (Some(action_name), Some(b)) =>
              Some((
                LabelName.to_string(action_name),
                S.string_of_binding(b),
              ))
            | _ => None
            },
        entries_of(group),
      )
    | Unlabeled(_) => []
    }
  );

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
  IdTagged.FreshGrammar.Exp.(
    tuple(
      List.map(
        ~f=
          a =>
            tup_label(
              label(A.label(a)),
              projected_binding(A.default_binding(a)),
            ),
        A.in_section(s),
      ),
    )
  );
};

let shortcut_theme = (): Exp.t => {
  IdTagged.FreshGrammar.Exp.(
    tuple(
      List.map(
        ~f=s => tup_label(label(A.section_label(s)), exp_of_section(s)),
        A.populated_sections,
      ),
    )
  );
};

/* Puts the description of each action that has one in a comment on the line
   above its field. Done on the segment, as a term built here has no place for
   a comment, and before it is laid out, so that Reformat leaves the slide as
   it is. */
let with_descriptions: Haz3lcore.Segment.t => Haz3lcore.Segment.t = {
  open Haz3lcore;
  let described =
    List.filter_map(
      ~f=
        a =>
          Option.map(A.description(a), ~f=description =>
            (Token.quote_label_when_necessary(A.label(a)), description)
          ),
      A.all,
    );
  let description_of = (p: Piece.t): option(string) =>
    switch (p) {
    | Tile(t) =>
      List.Assoc.find(
        described,
        String.concat(Tile.label(t)),
        ~equal=String.equal,
      )
    | Grout(_)
    | Secondary(_)
    | Projector(_) => None
    };
  let newline = (): Piece.t => Secondary(Secondary.mk_newline(Id.mk()));
  let end_line = (seg: Segment.t): Segment.t =>
    Segment.trim_secondary(Right, seg) @ [newline()];
  let describe_fields = (seg: Segment.t): Segment.t =>
    List.exists(seg, ~f=p => Option.is_some(description_of(p)))
      ? List.fold(seg, ~init=[], ~f=(before, p) =>
          switch (description_of(p)) {
          | None => before @ [p]
          | Some(description) =>
            end_line(before)
            @ [
              Piece.Secondary(
                Secondary.mk(Id.mk(), "# " ++ description ++ " #"),
              ),
              newline(),
              p,
            ]
          }
        )
        |> end_line
      : seg;
  Segment.map_deep(describe_fields);
};

let source = {
  open Haz3lcore;
  let exp =
    IdTagged.FreshGrammar.(
      Exp.(let_(Pat.var("shortcuts"), shortcut_theme(), var("shortcuts")))
    );

  ExpToSegment.exp_to_segment(
    ~settings=ExpToSegment.Settings.editable(~inline=false),
    exp,
  )
  |> with_descriptions
  |> PrettySegment.prettify
  |> Zipper.unzip(~direction=Left)
  |> PersistentZipper.persist;
};

/* The analyzed type, with the same shape: a labeled tuple of sections, each
   a labeled tuple of `Shortcut`. `Shortcut` and `KeyMod` live in the builtin
   context, so the slide needs no type declarations of its own. */
let expected_type = {
  IdTagged.FreshGrammar.Typ.(
    prod(
      List.map(
        ~f=
          s =>
            tup_label(
              label(A.section_label(s)),
              prod(
                List.map(
                  ~f=a => tup_label(label(A.label(a)), var("Shortcut")),
                  A.in_section(s),
                ),
              ),
            ),
        A.populated_sections,
      ),
    )
  );
};

let entries_of = (v: Exp.t): list(Exp.t) =>
  switch (v.term) {
  | Tuple(es) => es
  | _ => []
  };

/* Read the evaluated slide back out as an override table, flattening the
   sections away — the palette keys off the action label alone. An action the
   program leaves `Unbound` maps to None, which CLEARS a default binding
   rather than falling back to it.

   While the slide has a type error, such as a misspelled or missing action,
   the values keep the ascriptions they were checked under. Without stripping
   them, one such error would drop every key the user has set. */
let overrides_of_value = (value: Exp.t): list((string, option(string))) =>
  List.concat_map(
    ~f=
      (section: Exp.t) =>
        switch (section.term) {
        | TupLabel(_, group) =>
          List.filter_map(
            ~f=
              (entry: Exp.t) =>
                switch (entry.term) {
                | TupLabel(l, v) =>
                  switch (l.term, S.binding_of_exp(v)) {
                  | (Label(action_name), Some(b)) =>
                    Some((action_name, S.string_of_binding(b)))
                  | _ => None
                  }
                | _ => None
                },
            entries_of(group),
          )
        | _ => []
        },
    entries_of(DHExp.strip_ascriptions(value)),
  );

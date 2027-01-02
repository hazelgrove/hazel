open Haz3lcore;
open Test_EditSequence;
module Order = Test_TypingOrder;

/* Put a template into a source expression so that the keystrokes meet
   the sort they are for, e.g. a signature inside an ascription. */
let enclose = (sort: Language.Sort.t, s) =>
  switch (sort) {
  | Exp => s
  | Typ => "x : " ++ s
  | Pat => "fun " ++ s ++ " -> x"
  | TPat => "type " ++ s ++ " = Int in x"
  | MPat => "module " ++ s ++ " = {} in x"
  | Label => "(" ++ s ++ " = 1)"
  | Mod => "{" ++ s ++ "}"
  | Sig => "x : {" ++ s ++ "}"
  | Rul => "case " ++ s ++ " end"
  | Drv(Exp) => "of_alfa_exp " ++ s ++ " end"
  | Drv(Pat) => "of_alfa_pat " ++ s ++ " end"
  | Drv(Typ) => "of_alfa_typ " ++ s ++ " end"
  | Any
  | Hyp
  | Drv(Jdmt | Ctx | Prop | TPat) =>
    failwith("missing typing context for " ++ Language.Sort.show(sort))
  };

/* Draw a spelling even for derivation delimiters that don't coalesce.
   The property asks what the editor does with the keys. */
let compound = family => {
  open QCheck.Gen;
  let def = List.hd_exn(Form.defs_of(family));
  let choices = Order.template(~spelling=true, (family, def));
  /* gen_tree would otherwise fall back to an unrelated leaf. */
  if (List.is_empty(choices)) {
    failwith("missing spelling for " ++ Form.show_family(family));
  };
  let forms = _ => choices;
  let+ tree = Order.gen_tree(~forms, E, 1);
  enclose(def.mold.out, Order.text_of(tree));
};

let atom = (a: Form.atomic_form) => {
  QCheck.Gen.(
    switch (a) {
    | ImplicitHoleMarker => return(Token.implicit_hole_marker)
    | ConcaveHoleMarker => return(Token.concave_hole_marker)
    | InfixDelimiterPrefix => oneof_list(Form.infix_delimiter_ops_prefixes)
    | ProjectorInvoke =>
      map(Token.mk_projector_invoke, oneof_list(ProjectorCore.Kind.all))
    | Var
    | DrvVar
    | ExplicitHole
    | LLMHole
    | Wild
    | String
    | QuotedLabel
    | IntLit
    | FloatLit
    | BoolLit
    | LivelitName
    | UndefinedLit
    | EmptyList
    | EmptyTuple
    | EmptyModule
    | Deferral
    | TyVar
    | TyVarP
    | Ctr
    | MPatName
    | LabelName
    | Type =>
      let (accepts, molds) = Form.get_atomic_form(a);
      let sort = List.hd_exn(molds).out;
      let words =
        List.Assoc.find_exn(Order.samples, sort, ~equal=Language.Sort.equal);
      map(enclose(sort), oneof_list(List.filter(words, ~f=accepts)));
    }
  );
};

let forms =
  List.map(Form.all_of_family, ~f=f => (Form.show_family(f), compound(f)))
  @ List.map(Form.all_of_atomic_form, ~f=a =>
      (Form.show_atomic_form(a), atom(a))
    )
  @ [
    ("Comment", QCheck.Gen.return("# note #")),
    ("Comment in module", QCheck.Gen.return(EditorKeys.commented_module)),
  ];

let actions = {
  let edits =
    EditorKeys.commands
    @ List.map(EditorKeys.pastes @ EditorKeys.projected, ~f=s =>
        Action.Paste(s)
      );
  [
    Undo,
    Redo,
    Tab,
    PasteClipboard,
    click(at(1)),
    shift(Point(at(0), Some(ByChar))),
    shift(Point(at(0), Some(ByToken))),
    shift(Point(at(0), Some(BySmart))),
    Edit(Select(PointToPoint((at(0), at(1))))),
    ...List.map(edits, ~f=a => Edit(a)),
  ];
};

/* Deal the shuffled commands among the programs. Each is followed by a
   random gesture, so a damaged caret or selection is used again. */
let round = {
  open QCheck.Gen;
  let* keys = shuffle_list(actions);
  let n = List.length(forms);
  let hands = List.chunks_of(keys, ~length=(List.length(keys) + n - 1) / n);
  let* order = shuffle_list(forms);
  List.mapi(
    order,
    ~f=(i, (name, text)) => {
      let* s = text;
      let+ extra = block(~slides=true, s);
      let hand = Option.value(List.nth(hands, i), ~default=[]);
      (name, s, hand @ extra);
    },
  )
  |> flatten_list;
};

let counts = names =>
  List.map(names, ~f=name => (name, QuickAndSlow.aim(~minimum=1, name)));
let typed = counts(List.map(forms, ~f=f => "Typed " ++ fst(f)));
/* Count a gesture wherever it lands. */
let describe =
  fun
  | Edit(Move(Goal(TileId(_)))) => "Go to tile"
  | Edit(Select(Tile(Id(_)))) => "Select tile by id"
  | Edit(Select(Term(Id(_)))) => "Select term by id"
  | Edit(ApplyCompletion(One(_))) => "Complete one tile"
  | Edit(Move(Point(_))) => "Click"
  | Edit(Select(PointToPoint(_))) => "Drag"
  | Edit(Select(Resize(Point(_, Some(style))))) =>
    "Extend " ++ Action.show_chunkiness(style)
  | Edit(Insert(c)) =>
    "Key "
    ++ (String.equal(c, "\n") ? "Enter" : String.equal(c, " ") ? "Space" : c)
  /* Preserve the full printed command for every other key. Only
     variable targets above need grouping across different programs. */
  | k => show_key(k);
/* Additional gestures can paste arbitrary text or type another grapheme.
   Keep the minimum for every dealt key and count the extras separately. */
let tried = counts(List.map(actions, ~f=describe));
let other_text = QuickAndSlow.aim("Other character");
let other_paste = QuickAndSlow.aim("Other paste");
let attempted = key =>
  switch (List.Assoc.find(tried, describe(key), ~equal=String.equal), key) {
  | (Some(aim), _) => QuickAndSlow.reach(aim)
  | (None, Edit(Insert(_))) => QuickAndSlow.reach(other_text)
  | (None, Edit(Paste(_))) => QuickAndSlow.reach(other_paste)
  | (None, _) =>
    QCheck.Test.fail_reportf("uncounted command: %s", describe(key))
  };

/* A refused command returns the old page. A new model need not change text. */
let updated =
  List.filter_map(
    actions,
    ~f=
      fun
      | Edit(Insert(_) | Paste(_)) => None
      | key =>
        Some((
          describe(key),
          QuickAndSlow.aim("New model " ++ describe(key)),
        )),
  );
let mark = (table, name) =>
  Option.iter(
    List.Assoc.find(table, name, ~equal=String.equal),
    ~f=QuickAndSlow.reach,
  );

/* The editor may indent a new line. All other characters must survive. */
let keeps_typing = (text, z) => {
  let got =
    Printer.of_segment(
      ~holes="",
      ~concave_holes="",
      Zipper.unselect_and_zip(~erase_buffer=true, z),
    );
  let flush = EditingPrelude.unindent;
  String.equal(flush(text), flush(got))
  || QCheck.Test.fail_reportf("keeps_typing: %S became %S", text, got);
};

/* Every key leaves the caret and both selection ends in bounds and
   distinct pieces with distinct ids (run checks both after each key). */
let editable = ((name, text, edits)) => {
  let keys = type_keys(text);
  let left = ref(List.length(keys));
  let observe = (before, key, _, after) => {
    if (!phys_equal(before, after)) {
      mark(updated, describe(key));
    };
    if (left^ > 0) {
      if (phys_equal(before, after)) {
        QCheck.Test.fail_reportf(
          "refused %s typing %s: %S",
          show_key(key),
          name,
          text,
        );
      };
      decr(left);
      if (left^ == 0 && keeps_typing(text, zipper(after))) {
        mark(typed, "Typed " ++ name);
      };
    };
  };
  run(~observe, ~attempt=attempted, keys @ edits);
  true;
};

let cases = gen =>
  QCheck.make(
    ~shrink=
      QCheck.Shrink.list(~shrink=((name, s, edits)) =>
        QCheck.Iter.map(
          smaller => (name, s, smaller),
          Test_EditSequence.shrink(edits),
        )
      ),
    ~print=
      QCheck.Print.list(((name, s, edits)) =>
        Printf.sprintf("%s %S then %s", name, s, show(edits))
      ),
    gen,
  );

let short = {
  let text = "module M={1;#c#\n2} in M";
  QCheck.Gen.map(
    edits => [("Comment in module", text, edits)],
    block(~slides=true, text),
  );
};

let targeted =
  counts(
    List.map(
      EditorKeys.(on_tile(Util.Id.invalid) @ in_text_area @ on_probe), ~f=a =>
      describe(Edit(a))
    ),
  );

/* A command on a tile, text area or probe also leaves valid offsets and ids. */
let editable_targets = opening => {
  let play = (keys, follow) =>
    run(
      ~observe=
        (before, key, _, after) =>
          if (phys_equal(before, after)) {
            QCheck.Test.fail_reportf(
              "refused %s on %s",
              describe(key),
              show(keys),
            );
          },
      ~attempt=k => mark(targeted, describe(k)),
      ~follow=m => List.map(follow(zipper(m)), ~f=a => Edit(a)),
      keys,
    );
  play(
    type_keys(opening ++ "1"),
    z => {
      let tiles = Segment.incomplete_tiles_deep(Zipper.zip(z));
      switch (tiles) {
      | [tile] => EditorKeys.on_tile(tile.id)
      /* Only a singleton identifies the target unambiguously. */
      | []
      | [_, _, ..._] =>
        QCheck.Test.fail_reportf("expected an unfinished %S", opening)
      };
    },
  );
  play(type_keys("\"abcd\"") @ [left, left, left], _ =>
    EditorKeys.in_text_area
  );
  play([Edit(Paste("^^probe(1)"))], _ => EditorKeys.on_probe);
  true;
};

let tests = (
  "Editor keys",
  QuickAndSlow.law(
    ~quick=1,
    ~count=1,
    ~slow_cases=cases(round),
    ~aims=[
      other_text,
      other_paste,
      ...List.map(typed @ tried @ updated, ~f=snd),
    ],
    "each form keeps its text and further edits keep caret offsets and piece ids valid",
    cases(short),
    List.for_all(~f=editable),
  )
  @ QuickAndSlow.law(
      ~count=1,
      ~aims=List.map(targeted, ~f=snd),
      "commands on tiles and projectors keep caret offsets and piece ids valid",
      QCheck.make(~print=Fn.id, QCheck.Gen.oneof_list(EditorKeys.brackets)),
      editable_targets,
    ),
);

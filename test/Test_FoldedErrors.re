/* Compare the Problems list before and after folding a term, then read
   the inspector at the new fold. */
open Haz3lcore;
open Language;
open Test_CursorInspector;

module Code = Web.CodeWithStatics.Model;

/* Problems lists a type's mark also on the parentheses that carry it.
   A different mark there is a different error. */
let site = (info: Info.t) =>
  switch (info) {
  | InfoTyp({ user_term, _ }) => Typ.rep_id(Typ.strip_wrappers(user_term))
  | InfoExp(_)
  | InfoPat(_)
  | InfoTPat(_)
  | InfoDrv(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => Info.id_of(info)
  };

/* A disagreement between branches names each branch by its root id.
   If that branch was folded, the new projector now stands at its root. */
let rec original_sources = (selected, fold, mark: Mark.t): Mark.t =>
  switch (mark) {
  | NoMeet(kind, sources) =>
    NoMeet(
      kind,
      List.map(sources, ~f=(s: Typ.source) =>
        Id.equal(s.id, fold)
          ? {
            ...s,
            id: selected,
          }
          : s
      ),
    )
  | InexhaustiveMatch(ty, marks, ex) =>
    InexhaustiveMatch(
      ty,
      List.map(marks, ~f=original_sources(selected, fold)),
      ex,
    )
  | BuiltinError(_)
  | Free(_)
  | IsBadPartialAp(_)
  | InvalidUseMode(_)
  | BadTrivAp(_)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(_)
  | BadOperator(_)
  | BadLivelitModel(_)
  | IsLivelitName(_)
  | ExpectationMismatch(_)
  | BadToken(_)
  | BadLabel(_)
  | InvalidLabel(_)
  | UnexpectedLabelSort(_)
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypFunApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | TypEntryDependsOnItself(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CompareFun(_)
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | ExpectedTheoremName
  | ExpectedStringLiteral
  | IsMulti
  | DuplicateLabel(_)
  | DuplicateVar(_) => mark
  };

let same = (normalize, a, b) =>
  Id.equal(site(a), site(b))
  && List.equal(
       Test_Statics_Prelude.equal_mark,
       List.map(Info.marks_of(a), ~f=normalize),
       List.map(Info.marks_of(b), ~f=normalize),
     );

let errors = ({ statics, editor, _ }: Code.t) =>
  ProblemCollection.make_problem_context(
    ~display_warnings=false,
    ~statics,
    ~syntax=editor.syntax,
  )
  |> ProblemCollection.collect_all_problems
  |> List.filter_map(~f=(p: ProblemCollection.problem) =>
       switch (p.category, p.source) {
       | (Hole | Warning, Structural(_) | FromInfo(_) | FromProjector(_)) =>
         None
       | (Syntax | Static | Projector, FromInfo(info)) => Some(info)
       | (
           Syntax | Static | Projector,
           Structural(message) | FromProjector(_, { message }),
         ) =>
         QCheck.Test.fail_reportf(
           "folding_preserves_errors: unexpected problem %s",
           message,
         )
       }
     );

let distinct =
  List.fold(~init=[], ~f=(seen, i) =>
    List.mem(seen, i, ~equal=same(Fn.id)) ? seen : [i, ...seen]
  );

/* Look in the selected syntax itself, also under existing projectors. */
let rec contains = (seg, id) =>
  Segment.exists_deep(seg, ~f=piece =>
    Id.equal(Piece.id(piece), id)
    || (
      switch (piece) {
      | Projector(p) => contains([p.syntax], id)
      | Tile(_)
      | Secondary(_)
      | Grout(_) => false
      }
    )
  );

let root = (info: Info.t) =>
  switch (info) {
  | InfoExp({ user_term, _ }) => Exp.rep_id(Exp.strip_wrappers(user_term))
  | InfoPat({ user_term, _ }) => Pat.rep_id(Pat.strip_wrappers(user_term))
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoDrv(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => site(info)
  };

let show = infos =>
  List.map(infos, ~f=i =>
    Info.cls_label(i)
    ++ " "
    ++ Id.to_string(site(i))
    ++ " "
    ++ String.concat(List.map(Info.marks_of(i), ~f=Mark.show))
  )
  |> String.concat(~sep=", ");

/* Expected errors are distinct. Keep every occurrence in the inspector,
   so two copies of one error cannot make up for another missing error. */
let agrees = (~normalize=Fn.id, property, expected, actual) =>
  List.length(expected) == List.length(actual)
  && List.for_all(expected, ~f=e =>
       List.mem(actual, e, ~equal=same(normalize))
     )
  || QCheck.Test.fail_reportf(
       "%s\nexpected [%s]\ngot [%s]",
       property,
       show(expected),
       show(actual),
     );

/* The same errors occur at the same places in the whole program. */
let folding_preserves_errors = (before, after, selected, cursor) =>
  agrees(
    ~normalize=
      original_sources(
        selected,
        Web.Cursor.indicated_id(cursor) |> Option.value_exn,
      ),
    "folding_preserves_errors",
    distinct(before),
    distinct(errors(after)),
  );

/* The inspector shows the folded term's own error exactly when it has one. */
let own_error = (own, cursor: Web.Cursor.cursor(_), bar) => {
  let expected =
    List.concat_map(own, ~f=statuses(~inject_global=_ => Ui_effect.Ignore))
    |> List.map(~f=text_content);
  let actual =
    H.select(bar, ~selector="#cursor-inspector > .status.error")
    |> List.filter(~f=node => !H.has_class(node, ~cls="hidden-errors"))
    |> List.map(~f=text_content);
  agrees(
    "own_error",
    own,
    Option.to_list(Option.filter(cursor.inspected, ~f=Info.is_error)),
  )
  && (
    List.equal(String.equal, expected, actual)
    || QCheck.Test.fail_reportf(
         "own_error: expected %s, saw %s",
         String.concat(expected),
         text_content(bar),
       )
  );
};

/* The other errors in the term are hidden once each, including those inside earlier folds. */
let hidden_errors = (hidden, after: Code.t, cursor: Web.Cursor.cursor(_)) =>
  agrees(
    "hidden_errors",
    hidden,
    List.map(
      cursor.folded_error_ids,
      ~f=Id.Map.find_exn(after.statics.info_map),
    ),
  );

/* The bar flags an error iff there is one and prints the number hidden, even beside an error. */
let hidden_count = (own, hidden, bar) => {
  let counts =
    H.select(bar, ~selector="#cursor-inspector > .hidden-errors")
    |> List.map(~f=node =>
         String.filter(text_content(node), ~f=Char.is_digit)
       );
  let n = List.length(hidden);
  Bool.equal(is_error(bar), n > 0 || !List.is_empty(own))
  && List.equal(String.equal, counts, n == 0 ? [] : [Int.to_string(n)])
  || QCheck.Test.fail_reportf(
       "hidden_count: expected %d hidden, saw %s",
       n,
       text_content(bar),
     );
};

let law = (before, selected, own, hidden, after) => {
  let cursor = Code.get_cursor_info(after);
  let bar = render_cursor(Web.Cursor.map_opt(_ => None, cursor));
  folding_preserves_errors(before, after, selected, cursor)
  && own_error(own, cursor, bar)
  && hidden_errors(hidden, after, cursor)
  && hidden_count(own, hidden, bar);
};

let fold = ({ editor, statics, _ }: Code.t, was: Zipper.t) => {
  let syntax = editor.syntax;
  let z =
    ProjectorPerform.go(
      syntax.term_data,
      SetIndicated(Specific(Fold)),
      was,
      syntax.projector_list,
      ProjectorPerform.refractor_list(was),
      ~elaborated=statics.elaborated,
      ~root=Exp,
    )
    |> Result.ok
    |> Option.value_exn
    |> Settle.go(~was, ~root=Exp);
  let side = Util.Direction.toggle(was.selection.focus);
  let added =
    switch (Siblings.neighbor(side, z.relatives.siblings)) {
    | Some(Projector({ kind, id, _ }))
        when
          ProjectorCore.Kind.equal(kind, Fold)
          && !Id.Map.mem(syntax.projectors, id) => id
    | Some(Projector(_) | Tile(_) | Grout(_) | Secondary(_))
    | None => QCheck.Test.fail_report("the selection was not folded")
    };
  let after =
    editor_model(Move.jump_to_id_indicated(z, added) |> Option.value_exn);
  switch (Indicated.for_decoration(after.editor.state.zipper)) {
  | Some({ piece: Projector({ id, kind, _ }), _ })
      when ProjectorCore.Kind.equal(kind, Fold) && Id.equal(id, added) => after
  | Some({ piece: Projector(_) | Tile(_) | Grout(_) | Secondary(_), _ })
  | None => QCheck.Test.fail_report("expected the new fold at the caret")
  };
};

/* Only expressions, patterns and types have projector terms. Use the
   syntax sorts: statics also has a pattern for a module name. */
let select = ({ editor, _ }: Code.t, n) => {
  let syntax = editor.syntax;
  let ids =
    Segment.ids(syntax.segment)
    |> List.filter(~f=id =>
         switch (Id.Map.find(syntax.terms, id)) {
         | Some((Exp(_) | Pat(_) | Typ(_)) as t) =>
           Id.equal(Any.rep_id(t), id) && !Id.Map.mem(syntax.projectors, id)
         | Some(
             TPat(_) | Rul(_) | Drv(_) | Mod(_) | Sig(_) | Hyp(_) | MPat(_) |
             Label(_) |
             Any(_),
           )
         | None => false
         }
       );
  if (List.is_empty(ids)) {
    QCheck.Test.fail_report("expected a foldable term");
  };
  let id = List.nth_exn(ids, n mod List.length(ids));
  Select.term(
    syntax.term_data,
    ~defs_exclude_bodies=false,
    ~case_rules=false,
    id,
    editor.state.zipper,
  )
  |> Option.value_exn;
};

let nested = QuickAndSlow.aim(~minimum=5, "errors in inner folds");
let probed = QuickAndSlow.aim(~minimum=5, "probes inside");
let copied = QuickAndSlow.aim(~minimum=5, "copied type errors");
let both = QuickAndSlow.aim(~minimum=1, "own and hidden errors");
let pattern = QuickAndSlow.aim(~minimum=3, "pattern errors");
let typ = QuickAndSlow.aim(~minimum=3, "type errors");
let member = QuickAndSlow.aim(~minimum=5, "module members");

let in_member = (syntax: CachedSyntax.t, info) =>
  List.exists(Info.all_ancestors_of(info), ~f=id =>
    switch (Id.Map.find(syntax.terms, id)) {
    | Some(Mod(_)) => true
    | Some(
        Exp(_) | Pat(_) | Typ(_) | TPat(_) | Rul(_) | Drv(_) | Sig(_) | Hyp(_) |
        MPat(_) |
        Label(_) |
        Any(_),
      )
    | None => false
    }
  );

let coverage = (program: Code.t, seg, raw, own, hidden, after: Code.t) => {
  let within = own @ hidden;
  let reach = (aim, yes) =>
    if (yes) {
      QuickAndSlow.reach(aim);
    };
  reach(
    nested,
    Id.Map.exists(program.editor.syntax.projectors, ~f=(p: Base.projector) =>
      contains(seg, p.id)
      && List.exists(hidden, ~f=i => contains([p.syntax], Info.id_of(i)))
    ),
  );
  /* A probe on the root migrates to the fold. Count only those still inside. */
  reach(
    probed,
    List.exists(Id.Map.keys(after.statics.probe_ids), ~f=contains(seg)),
  );
  reach(copied, List.length(raw) > List.length(within));
  reach(both, !List.is_empty(own) && !List.is_empty(hidden));
  reach(
    pattern,
    List.exists(within, ~f=i => Sort.equal(Info.sort_of(i), Pat)),
  );
  reach(typ, List.exists(within, ~f=i => Sort.equal(Info.sort_of(i), Typ)));
  reach(member, List.exists(within, ~f=in_member(program.editor.syntax)));
};

let check_program = ((text, n)) => {
  let program =
    editor_model(
      PersistentZipper.parse_text(~source="fold", ~root=Exp, text)
      |> Option.value_exn,
    );
  let before = errors(program);
  if (List.is_empty(before)) {
    QCheck.Test.fail_report("expected a program with errors");
  };
  let selected = select(program, n);
  let seg = selected.selection.content;
  /* A comma selects the enclosing parentheses, which may also hold a let. */
  let id = Segment.root_id(Segment.skel(seg), seg);
  let term = Id.Map.find_exn(program.statics.info_map, id);
  let raw = List.filter(before, ~f=i => contains(seg, Info.id_of(i)));
  let (own, hidden) =
    List.partition_tf(distinct(raw), ~f=i =>
      Id.equal(root(term), site(i))
    );
  let after = fold(program, selected);
  coverage(program, seg, raw, own, hidden, after);
  law(before, id, own, hidden, after);
};

/* Every visible term has a chance, with extra weight on the whole
   program so the fold often includes a probe or another fold. */
let cases = fuel =>
  QCheck.make(
    ~print=((s, n)) => Printf.sprintf("%s (term %d)", s, n),
    QCheck.Gen.(
      pair(
        QCheck_Util.gen_program_with_errors(fuel),
        oneof_weighted([(1, return(0)), (3, int_bound(999))]),
      )
    ),
  );
let tests = (
  "FoldedErrors",
  QuickAndSlow.law(
    ~quick=6,
    ~count=600,
    ~aims=[nested, probed, copied, both, pattern, typ, member],
    ~slow_cases=cases(3),
    "folded_errors",
    cases(1),
    check_program,
  ),
);

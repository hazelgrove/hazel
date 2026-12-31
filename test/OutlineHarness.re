open Haz3lcore;
open Outline;

let rec flatten = (rows: t) =>
  List.concat_map(rows, ~f=r => [r, ...flatten(r.children)]);

/* Label and kind are separate. The same spelling can be a value,
   a module or a function. */
let rec show = (~kinds=false, rows: t) => {
  let title = (e: entry) =>
    if (kinds) {
      switch (e.kind) {
      | Module => "module " ++ e.label
      | Function => "fn " ++ e.label
      | Value => "let " ++ e.label
      | Type => "type " ++ e.label
      | Theorem => "theorem " ++ e.label
      | Test => "test " ++ e.label
      | Statement when !String.equal(e.label, "statement") =>
        "statement " ++ e.label
      | Statement
      | Use
      | Result => e.label
      };
    } else {
      e.label;
    };
  String.concat(
    ~sep=", ",
    List.map(rows, ~f=e =>
      title(e)
      ++ (
        List.is_empty(e.children)
          ? "" : " [" ++ show(~kinds, e.children) ++ "]"
      )
    ),
  );
};

let seg = (~root=Sort.Exp, s) =>
  switch (Parser.to_segment(~root, s)) {
  | None => Alcotest.fail("could not read " ++ s)
  | Some(seg) => seg
  };

let text = seg => Printer.of_segment(~holes="?", ~refractors=[], seg);

/* Read through folds directly, leaving their storage parentheses
   in place. The syntax id and the target beneath it must survive. */
let unfold =
  ZipperBase.MapPiece.of_segment(
    fun
    | Projector({ kind: Fold, syntax, _ }) => [syntax]
    /* A jump may uncover folds only. Keep every other piece intact so the
       test cannot reach a destination by opening unrelated storage. */
    | p => [p],
  );

/* Jumping from a row reaches its own written piece and marks that row. */
let reachable = (program, paths, r: entry) => {
  let jump = source => Move.jump_to_tile(Zipper.unzip(source), r.id);
  let reached =
    switch (jump(program)) {
    | Some(_) as at => at
    | None => jump(unfold(program))
    };
  switch (reached) {
  | Some(z) =>
    let marked = List.last(EntryPath.at_caret(~jumped=r.id, paths, z));
    let (left, right) = Zipper.generalized_neighbors(z);
    List.exists(
      [left, right],
      ~f=Option.exists(~f=p => Id.equal(Piece.id(p), r.id)),
    )
    && Option.exists(marked, ~f=m => Id.equal(m.id, r.id));
  | None => false
  };
};

let check_jumps = (program, paths, rows) =>
  List.iter(flatten(rows), ~f=row =>
    if (!reachable(program, paths, row)) {
      QCheck.Test.fail_reportf(
        "jump to %s in %s\n%s",
        row.label,
        show(rows),
        text(program),
      );
    }
  );

/* This reads the syntax tree as a whole. It does not look up the
   term of a tile, or decide where any item ends. */
let declarations = (term, add) => {
  open Language;
  /* An expression used as a module item occupies the whole item.
     Its local in does not begin a new member. */
  let items = ref(Id.Set.empty);
  let f_exp = (go, e: Exp.t) => {
    switch (e.term) {
    | Let(_, _, body)
    | ModuleExp(_, _, body)
    | TyAlias(_, _, body)
    | Theorem(_, _, body)
    | Use(_, body)
    | Filter(_, body) =>
      let id = Exp.rep_id(e);
      add(id, e, Option.some_if(!Id.Set.mem(items^, id), body));
    | Test(_)
    | HintedTest(_) => add(Exp.rep_id(e), e, None)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | DynamicErrorHole(_)
    | Deferral(_)
    | Undefined
    | Atom(_)
    | DrvQuote(_)
    | ListLit(_)
    | Constructor(_)
    | Fun(_)
    | TypFun(_)
    | Tuple(_)
    | LabelLit(_)
    | Dot(_)
    | LivelitName(_)
    | Var(_)
    | Forall(_)
    | FixF(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | If(_)
    | Seq(_)
    | Closure(_)
    | Parens(_)
    | Projector(_)
    | Cons(_)
    | ListConcat(_)
    | UnOp(_)
    | BinOp(_)
    | BuiltinFun(_)
    | Match(_)
    | TupleExtension(_)
    | Asc(_)
    | Module(_) => ()
    };
    go(e);
  };
  let f_mod = (go, m: Mod.t) => {
    switch (m.term) {
    | ModLet(_)
    | ModuleMod(_)
    | ModType(_) => add(Mod.rep_id(m), Exp.temp(Module([m])), None)
    | ModExp(e) => items := Id.Set.add(items^, Exp.rep_id(e))
    | ModVal(_)
    | ModRenamed(_)
    | Invalid(_)
    | EmptyHole
    | MultiHole(_) => ()
    };
    go(m);
  };
  ignore(Exp.map_term(~f_exp, ~f_mod, term));
};

let parsed = (~root, source) => {
  open Language;
  let seg =
    Sort.equal(root, Mod)
      ? [Piece.mk_tile((Compound(ModBody), Exp), [source])] : source;
  let (parse, completion) =
    MakeTerm.from_zip_for_sem_with_completion(~root=Exp, Zipper.unzip(seg));
  let heads = ref(Id.Set.empty);
  declarations(parse.term, (id, _, _) => heads := Id.Set.add(heads^, id));
  /* A missing opener can leave just the closing shard. Its children
     still follow the parent in the tree, even if written before it. */
  let written = Id.Set.of_list(Segment.ids(unfold(source)));
  List.filter(Segment.ids(unfold(completion.completed)), ~f=id =>
    Id.Set.mem(heads^, id) && Id.Set.mem(written, id)
  )
  |> List.stable_dedup(~compare=Id.compare);
};

/* Every written declaration and test in the parse occurs once, in order. */
let check_parse = (~root, source, rows) => {
  let from_rows =
    List.filter_map(flatten(rows), ~f=e =>
      switch (e.kind, e.cls) {
      | (Result, _)
      | (Statement, Some(Exp(Seq))) => None
      | (
          Module | Function | Value | Type | Theorem | Test | Use | Statement,
          _,
        ) =>
        Some(e.id)
      }
    );
  let want = parsed(~root, source);
  if (!List.equal(Id.equal, want, from_rows)) {
    let pieces = ids =>
      String.concat(
        ~sep=",",
        List.map(ids, ~f=id =>
          Option.value_map(
            Segment.find_ctx(source, id), ~default="absent", ~f=((_, _, p)) =>
            text([p])
          )
        ),
      );
    QCheck.Test.fail_reportf(
      "parse [%s], rows [%s] (%s) in %s",
      pieces(want),
      pieces(from_rows),
      show(rows),
      text(source),
    );
  };
};

/* Walking down the new tree to a piece agrees with following the kept links up. */
let check_paths = (source, paths, rows) => {
  let rec visit = (ancestors, rows) =>
    List.iter(
      rows,
      ~f=e => {
        let here = [e, ...ancestors];
        List.iter(e.owned, ~f=id =>
          if (!
                List.equal(
                  phys_equal,
                  List.rev(here),
                  EntryPath.of_piece(paths, id),
                )) {
            QCheck.Test.fail_reportf(
              "path to %s in %s",
              e.label,
              text(source),
            );
          }
        );
        visit(here, e.children);
      },
    );
  visit([], rows);
};

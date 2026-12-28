open Haz3lcore;
open Language;
open Outline;

let rec flatten = (rows: t): t =>
  List.concat_map(rows, ~f=e => [e, ...flatten(e.children)]);

let kind = (k: kind) =>
  switch (k) {
  | Module => "module"
  | Function => "fn"
  | Value => "let"
  | Type => "type"
  | Theorem => "theorem"
  | Use => "use"
  | Test => "test"
  | Statement => "statement"
  | Result => "result"
  };

let rec show = (rows: t): string =>
  List.map(
    rows,
    ~f=e => {
      let name = kind(e.kind);
      let label = String.equal(e.label, name) ? "" : " " ++ e.label;
      let below =
        List.is_empty(e.children) ? "" : " [" ++ show(e.children) ++ "]";
      (Poly.equal(e.kind, Use) ? e.label : name ++ label) ++ below;
    },
  )
  |> String.concat(~sep=", ");

let of_text = (~root=Sort.Exp, src) =>
  build(~root, create(), CorpusUtil.seg_of(~root, src));
let of_exp = (~root=Sort.Exp, e) => {
  let seg =
    ExpToSegment.exp_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=ExpToSegment.Settings.editable(~inline=true),
      e,
    );
  /* The generator represents a Mod program as a module literal, as
     the parser does. Feed only its members to the editor. */
  if (Sort.equal(root, Mod)) {
    switch (seg) {
    | [Tile({ children: [members], _ })] =>
      Segment.trim_secondary(Left, members) |> Segment.trim_secondary(Right)
    | _ => Alcotest.fail("expected a module literal")
    };
  } else {
    seg;
  };
};

/* Read definitions from the parser's term, independently of item spans
   and the outline's lookup of a head in the tile map. The order of
   visiting siblings in map_term is unspecified, so take source order
   from the pieces. */
let parsed_items = (~term_data=?, ~at_expression=?, ~at_binding=?, term) => {
  let items = ref(Id.Map.empty);
  let add = (key, data) => items := Id.Map.set(items^, ~key, ~data);
  let f_exp = (go, e: Exp.t) => {
    Option.iter(at_expression, ~f=visit => visit(e));
    switch (e.term) {
    | Let(p, _, body) =>
      Option.iter(at_binding, ~f=visit => visit(p));
      add(Exp.rep_id(e), (e, Some(body)));
    | TyAlias(_, _, body)
    | ModuleExp(_, _, body)
    | Theorem(_, _, body)
    | Filter(_, body)
    | Use(_, body) => add(Exp.rep_id(e), (e, Some(body)))
    | Test(_)
    | HintedTest(_) => add(Exp.rep_id(e), (e, None))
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
    | TupleExtension(_)
    | LabelLit(_)
    | Dot(_)
    | Var(_)
    | ProofObject(_)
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
    | LivelitName(_)
    | Asc(_)
    | Module(_) => ()
    };
    go(e);
  };
  let f_mod = (go, m: Mod.t) => {
    switch (m.term) {
    | ModLet(p, _) =>
      Option.iter(at_binding, ~f=visit => visit(p));
      add(Mod.rep_id(m), (Exp.temp(Module([m])), None));
    | ModType(_)
    | ModuleMod(_) => add(Mod.rep_id(m), (Exp.temp(Module([m])), None))
    | ModExp(e) =>
      /* For jumps the parser's range locates the first piece of a
         statement member, including one headed by an operator. Recovery
         can wrap a stray type or a hole as another ModExp. Neither has
         its own source tile. They still contribute errors in the enclosing
         definition. */
      Option.iter(
        term_data,
        ~f=data => {
          let id = Mod.rep_id(m);
          switch (
            TermData.root_piece(id, data),
            TermData.extreme_ids(id, data),
          ) {
          | (Some(Tile(_) | Projector(_)), Some((head, _))) =>
            add(head, (e, None))
          | _ => ()
          };
        },
      )
    | Invalid(_)
    | EmptyHole
    | MultiHole(_)
    | ModRenamed(_)
    | ModVal(_) => ()
    };
    go(m);
  };
  ignore(Exp.map_term(~f_exp, ~f_mod, term));
  items^;
};

let check_locations = (~root=Sort.Exp, seg) => {
  let rows = Outline.build(~root, Outline.create(), seg);
  let entries = flatten(rows);
  let paths = EntryPath.update(EntryPath.empty, rows);
  let (parsed, completed) = MakeTerm.from_segment_for_sem(seg, ~root);
  let ids = Segment.ids(completed.completed);
  let items = parsed_items(~term_data=parsed.term_data, parsed.term);
  let expected = List.filter(ids, ~f=Id.Map.mem(items));
  let actual =
    List.filter_map(entries, ~f=(r: Outline.entry) =>
      switch (r.kind) {
      /* A statement can start with a stray label (as in {l=ast}).
         The statement owns the parsed expression after it. Only one
         member may use this row. */
      | Statement
      | Result => List.find(r.owned, ~f=Id.Map.mem(items))
      | Module
      | Value
      | Function
      | Type
      | Test
      | Use
      | Theorem => Some(r.id)
      }
    );
  let z = Zipper.unzip(seg);
  let jumps = (r: Outline.entry) =>
    switch (Move.jump_to_tile(z, r.id)) {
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
  if (!List.equal(Id.equal, expected, actual)) {
    let ids = xs => String.concat(~sep=", ", List.map(xs, ~f=Id.str8));
    QCheck.Test.fail_reportf(
      "parsed %s\nrows %s\n%s\n%s",
      ids(expected),
      ids(actual),
      show(rows),
      CorpusUtil.text_of(seg),
    );
  } else {
    switch (List.find(entries, ~f=r => !jumps(r))) {
    | None => true
    | Some(r) =>
      QCheck.Test.fail_reportf(
        "cannot reach %s in %s\n%s",
        r.label,
        show(rows),
        CorpusUtil.text_of(seg),
      )
    };
  };
};

/* Erase the end just before the caret and the case at the start.
   Typing the rule alone need not give the same tiles. */
let without_case = src =>
  Test_Editing.perform(
    Test_Editing.parse_with_caret(src),
    [
      Destruct(Local(Left, ByToken)),
      Move(Start),
      Destruct(Local(Right, ByToken)),
    ],
  )
  |> MakeTerm.semantic_source;

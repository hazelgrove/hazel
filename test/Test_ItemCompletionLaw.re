open Haz3lcore;
open CanonicalCompletion;
module Order = Test_TypingOrder;

/* Only a newly made hole may have a different id. Keep repeated ids
   repeated, and keep all source ids, including the ids of old holes. */
let number_new_holes = (source, seg) => {
  let old =
    List.fold(Segment.ids(source), ~init=Id.Set.empty, ~f=Id.Set.add);
  let names = Hashtbl.create((module Id.Key));
  let fresh = id =>
    Hashtbl.find_or_add(names, id, ~default=() =>
      Id.derive(~salt=Int.to_string(Hashtbl.length(names)), Id.invalid)
    );
  Zipper.MapPiece.of_segment(
    fun
    | Grout(g) when !Id.Set.mem(old, g.id) => [
        Grout({
          ...g,
          id: fresh(g.id),
        }),
      ]
    | p => [p],
    seg,
  );
};

/* After assembly each visible piece has one id to itself. An enclosing
   projector and its own syntax count as one piece (Segment.ids). */
let distinct_ids = seg =>
  !List.contains_dup(Segment.ids(seg), ~compare=Id.compare);

/* Every piece, sort, delimiter, space and id matches the whole reading. */
let same_pieces = (source, a, b) =>
  Poly.equal(a, b)
  || distinct_ids(b)
  && Poly.equal(number_new_holes(source, a), number_new_holes(source, b));

/* The same shards were supplied, in order, with the same prefix witnesses. */
let same_repairs = (a, b) => Poly.equal(a.shard_records, b.shard_records);

/* The same chips, holes and anchors are offered in the same order. */
let same_insertions = (a, b) => Poly.equal(a.insertions, b.insertions);

let check_result = (~sort, source, who, whole, actual) => {
  let check = (property, holds) =>
    if (!holds) {
      QCheck.Test.fail_reportf(
        "%s: %s at %s in %S\nwhole %s\nread %s",
        property,
        who,
        Sort.show(sort),
        Test_CanonicalCompletion.print_seg(source),
        show_completion_result(whole),
        show_completion_result(actual),
      );
    };
  check(
    "same_pieces",
    same_pieces(source, whole.completed_seg, actual.completed_seg),
  );
  check("same_repairs", same_repairs(whole, actual));
  check("same_insertions", same_insertions(whole, actual));
};

let whole_read = (~sort, source) =>
  TypingWork.from_scratch(() =>
    complete_segment_deep(~sort, Segment.without_owed_spaces(source))
  );

/* A new reader and the one kept from previous edits both agree with
   the whole recursive pass, even when the caller gives them a new list. */
let at_sort = (~sort, source) => {
  let whole = whole_read(~sort, source);
  if (!distinct_ids(whole.completed_seg)) {
    QCheck.Test.fail_reportf(
      "distinct_ids after completion at %s in %S",
      Sort.show(sort),
      Order.print(source),
    );
  };
  let check = check_result(~sort, source);
  check("new", whole, make_completer((), ~sort, source));
  check("kept", whole, complete_items(~sort, source));
  if (Sort.equal(sort, Exp)) {
    let editor = {
      ...whole,
      insertions:
        derive_insertions(
          ~original=source,
          ~records=whole.shard_records,
          whole.completed_seg,
        ),
    };
    check("semantics", whole, for_make_term(source));
    check("editor", editor, for_editor(source));
    check("drawing", editor, for_query(source));
  };
};

/* MakeTerm takes an expression. A module root gets just the braces
   around its completed pieces, with the same masks as the whole pass. */
let completed_read = (~braces=Id.mk(), ~root, z) => {
  let r = complete_items(~sort=root, MakeTerm.semantic_source(z));
  let masks = masks_of_records(r.shard_records);
  let seg =
    Sort.equal(root, Mod)
      ? [
        Piece.Tile({
          id: braces,
          form: Compound(ModBody),
          sort: Exp,
          shards: [0, 1],
          children: [r.completed_seg],
        }),
      ]
      : r.completed_seg;
  MakeTerm.go_impl(~keep_secondary=false, ~masks, seg);
};
let completed_term = (~root, z) => completed_read(~root, z).term;

/* Every term, position and projector is indexed exactly as in a
   fresh read, including ids that no visible decoration uses. */
let check_indexes =
    (
      ~check,
      ~terms,
      ~term_data,
      ~projectors,
      ~projector_list,
      fresh: MakeTerm.t,
    ) => {
  check("terms by id", Id.Map.equal(Poly.equal, terms, fresh.terms));
  check(
    "term positions and pieces",
    Id.Map.equal(Poly.equal, term_data, fresh.term_data),
  );
  check(
    "projectors by id",
    Id.Map.equal(Poly.equal, projectors, fresh.projectors),
  );
  check("projector order", Poly.equal(projector_list, fresh.projector_list));
};

/* A fresh result must actually run the reader, even if its text repeats. */
let display_result = () => {
  let (zero, _) = Segment.IDs.replace(Test_Memo.parse_segment("0"));
  ignore(CachedSyntax.init(Zipper.unzip(zero)));
};

/* The displayed source is read from the zipper, without completion. */
let check_records = (check, kept: MakeTerm.t, fresh: MakeTerm.t) => {
  check("term", Poly.equal(kept.term, fresh.term));
  check_indexes(
    ~check,
    ~terms=kept.terms,
    ~term_data=kept.term_data,
    ~projectors=kept.projectors,
    ~projector_list=kept.projector_list,
    fresh,
  );
};
let check_display = (~check, s: CachedSyntax.t, segment) => {
  let fresh =
    TypingWork.from_scratch(() =>
      MakeTerm.go_impl(~keep_secondary=false, segment)
    );
  check_indexes(
    ~check,
    ~terms=s.terms,
    ~term_data=s.term_data,
    ~projectors=s.projectors,
    ~projector_list=s.projector_list,
    fresh,
  );
  fresh;
};

/* Reparse exactly the completed pieces that supplied the editor's
   hole ids. The complete pass above checks how they were obtained. */
let same_parse = (~root, z) => {
  let (kept, snapshot) = MakeTerm.from_zip_for_sem_with_completion(z, ~root);
  let result = for_make_term(snapshot.source);
  let masks = masks_of_records(result.shard_records);
  let fresh =
    TypingWork.from_scratch(() =>
      MakeTerm.go_impl(~keep_secondary=false, ~masks, snapshot.completed)
    );
  let check = (field, same) =>
    if (!same) {
      QCheck.Test.fail_reportf(
        "same_parse %s at %s in %S",
        field,
        Sort.show(root),
        Order.print(snapshot.source),
      );
    };
  check("source", Poly.equal(MakeTerm.semantic_source(z), snapshot.source));
  check(
    "completed pieces",
    same_pieces(snapshot.source, result.completed_seg, snapshot.completed),
  );
  check_records(check, kept, fresh);
};

let completion_after_key = (~root, z) => {
  let source = MakeTerm.semantic_source(z);
  at_sort(~sort=root, source);
  /* Both callers ask for an expression preview even at other roots
     (MakeTerm.from_zip_for_sem_with_completion). Decorations can keep
     a parsed suggestion where the semantic read clears it. */
  if (!Sort.equal(root, Exp)) {
    at_sort(~sort=Exp, source);
  };
  let shown = Zipper.unselect_and_zip(~erase_buffer=true, z);
  if (!Poly.equal(shown, source)) {
    at_sort(~sort=Exp, shown);
  };
};

let after_key = (~root, z) => {
  same_parse(~root, z);
  completion_after_key(~root, z);
};

let loaded = (~root, text) =>
  Parser.to_zipper(~root, text) |> Option.value_exn;

/* A key keeps every old id in its place, with the same selection,
   probe targets, contact between shards and sharing of fresh ids
   as the whole edit from that same starting state. */
let same_editor = (~before, actual, whole) => {
  let saved = z => Test_ParserPieces.canonical(~before, z);
  Poly.equal(actual, whole) || Sexp.equal(saved(actual), saved(whole));
};

/* The two readers must also agree on a refusal and its reason. */
let perform = (~root, ~syntax=?, z, a) => {
  let syntax =
    Option.value_or_thunk(syntax, ~default=() => CachedSyntax.init(z));
  let step = () => Order.try_at(~root, ~syntax, z, a);
  let actual = step();
  let whole = TypingWork.from_scratch(step);
  if (!Result.equal(same_editor(~before=z), Poly.equal, actual, whole)) {
    QCheck.Test.fail_reportf(
      "same_editor after %s in %S",
      Action.show(a),
      Order.print(Zipper.unselect_and_zip(z)),
    );
  };
  Result.ok(actual) |> Option.value(~default=z);
};

let keys = QuickAndSlow.aim("states compared");
let changes = QuickAndSlow.aim(~minimum=200, "keys changing source");
let repairs = QuickAndSlow.aim(~minimum=100, "states needing delimiters");

let observe = (~root, z) => {
  QuickAndSlow.reach(keys);
  if (!
        List.is_empty(
          Segment.incomplete_tiles_deep(MakeTerm.semantic_source(z)),
        )) {
    QuickAndSlow.reach(repairs);
  };
  after_key(~root, z);
};

/* Compare the initial load and every prefix, including a refused key. */
let edit_sequence = ((root, text, actions)) => {
  let first = String.is_empty(text) ? Zipper.init() : loaded(~root, text);
  observe(~root, first);
  let step = (z, a) => {
    let next = perform(~root, z, a);
    if (!
          Poly.equal(
            MakeTerm.semantic_source(z),
            MakeTerm.semantic_source(next),
          )) {
      QuickAndSlow.reach(changes);
    };
    observe(~root, next);
    next;
  };
  ignore(List.fold(actions, ~init=first, ~f=step));
  true;
};

let show_edit = ((sort, text, actions)) =>
  Printf.sprintf(
    "%s %S %s",
    Sort.show(sort),
    text,
    Test_RoundtripFuzz.show_actions(actions),
  );

let edit_law = {
  let cases = size =>
    QCheck.make(Order.gen_actions(~size), ~print=show_edit);
  QuickAndSlow.law(
    /* A sequence can include twelve moves before its edits. Compare
       every state in two quick sequences and all 1,000 in full. */
    ~quick=2,
    ~count=1000,
    ~slow_cases=cases(6),
    ~aims=[keys, changes, repairs],
    "after every key, warm and cold completion equal the whole reading",
    cases(2),
    edit_sequence,
  );
};

/* Include the damaged prefixes encountered on the way to a program,
   with no previous load to settle their forms. */
let roots = Order.editor_roots;
let entered = size => {
  open QCheck.Gen;
  let* (kind, root) = roots;
  let+ tree = Order.gen_tree(kind, size);
  /* Even a size-one module can take 32 keys. Check every prefix of
     the first 20 keys in quick, and the entire text in full. */
  let keys = Language.Token.to_list(Order.text_of(tree));
  let keys = QuickAndSlow.is_quick_run ? List.take(keys, 20) : keys;
  let actions = List.map(keys, ~f=key => Action.Insert(key));
  (root, "", actions);
};

let entry_law = {
  let cases = size => QCheck.make(entered(size), ~print=show_edit);
  QuickAndSlow.law(
    ~quick=1,
    ~count=200,
    ~slow_cases=cases(4),
    ~aims=[keys],
    "each prefix typed into an empty editor agrees with a full read",
    cases(1),
    edit_sequence,
  );
};

/* The two sides of a written boundary can be edited together. */
let history_draw = {
  open QCheck.Gen;
  let* member = oneof_list(Test_ModulePrinting.module_members);
  let* spec = oneof_list(Test_ModulePrinting.signature_items);
  let* paste =
    oneof_list([
      "2; let c",
      "(; let b",
      "(2); let b",
      "2",
      "3; let d = 4; let b",
    ]);
  let+ redo = bool;
  (member, spec, paste, redo);
};

let history_text = (member, spec) =>
  "module M : { module N : { let a : Int; let b : Int; "
  ++ spec
  ++ " } } = { module N = { let a = 1; let b = a; "
  ++ member
  ++ " } } in M.N.b";

let edit = (a: Action.t): Web.Page.Update.t => Globals(ActiveEditor(a));

let history_step = (model, a) => {
  let zipper = (model: Web.History.Model.t) =>
    Web.Page.Update.get_editor(model.current).editor.state.zipper;
  let step = () => Test_Undo.apply(model, a);
  let before = zipper(model);
  let model = step();
  let actual = zipper(model);
  if (!same_editor(~before, actual, zipper(TypingWork.from_scratch(step)))) {
    QCheck.Test.fail_reportf(
      "same_editor in history, from %S",
      Order.print(Zipper.unselect_and_zip(before)),
    );
  };
  after_key(~root=Exp, actual);
  model;
};

let history_source = (model: Web.History.Model.t) =>
  Order.print(
    MakeTerm.semantic_source(
      Web.Page.Update.get_editor(model.current).editor.state.zipper,
    ),
  );

let require = (claim, holds) =>
  if (!holds) {
    QCheck.Test.fail_report(claim);
  };

let before_token = (z, token) => {
  let tile =
    Test_Editing.find_tiles_by_label([token], MakeTerm.semantic_source(z))
    |> List.hd_exn;
  Measured.find_p(Tile(tile), CachedSyntax.init(z).measured).origin;
};

let select_across = (model: Web.History.Model.t) => {
  let pattern = "1; let b";
  let editor = Web.Page.Update.get_editor(model.current).editor;
  let point = before_token(editor.state.zipper, "1");
  let start = history_step(model, edit(Move(Point(point, None))));
  let steps =
    List.init(String.length(pattern), ~f=_ =>
      edit(Select(Resize(Local(Right, ByChar))))
    );
  let selected = List.fold(steps, ~init=start, ~f=history_step);
  let z = Web.Page.Update.get_editor(selected.current).editor.state.zipper;
  require(
    "selection crosses the member boundary, got " ++ Order.selected(z),
    String.equal(Order.selected(z), pattern),
  );
  selected;
};

/* Replacing code on both sides of a nested member boundary, undoing
   and redoing it must never revive a completion of the other version. */
let history = ((member, spec, paste, redo)) => {
  let text = history_text(member, spec);
  let initial =
    List.fold(
      [edit(Select(All)), edit(Paste(text))],
      ~init=Test_Undo.mk_model(),
      ~f=history_step,
    );
  /* Move(Point) consults the page's measurements from the previous frame. */
  let initial =
    Web.History.Update.calculate(
      ~schedule_action=_ => (),
      ~is_edited=true,
      ~dynamics=false,
      initial,
    );
  let before = history_source(initial);
  let selected = select_across(initial);
  let replaced = history_step(selected, edit(Paste(paste)));
  let after = history_source(replaced);
  require(
    "paste changed the selected members",
    !String.equal(before, after),
  );
  let back = history_step(replaced, Test_Undo.undo);
  require(
    "undo restored both members",
    String.equal(before, history_source(back)),
  );
  if (redo) {
    let again = history_step(back, Test_Undo.redo);
    require(
      "redo restored the edit",
      String.equal(after, history_source(again)),
    );
  };
  true;
};

let history_law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=120,
    "pasting across a nested member and navigating history agree with a full read",
    QCheck.make(history_draw, ~print=((m, s, p, r)) =>
      Printf.sprintf("%S paste %S redo %b", history_text(m, s), p, r)
    ),
    history,
  );

/* A generated subtree in a written pair guarantees a delimiter to break. */
let broken = size => {
  open QCheck.Gen;
  let* (kind, root) = roots;
  let* tree = Order.gen_tree(kind, size);
  let* index = int_bound(1000000);
  let+ side = oneof_list([Util.Direction.Left, Right]);
  let child = Order.text_of(tree);
  let text =
    switch (kind) {
    | E => "let v = (" ++ child ++ ") in v"
    | M => "module M = { " ++ child ++ " }; let w = M"
    | _ => "module M : { " ++ child ++ " }; let w : Int"
    };
  (root, text, index, side);
};

/* Target an actual delimiter of the loaded tree. Neither direction may
   silently miss every target. */
let backward = QuickAndSlow.aim(~minimum=175, "Backspaces that changed text");
let forward = QuickAndSlow.aim(~minimum=175, "Deletes that changed text");

let delete_delimiter = ((root, text, index, side)) => {
  /* Load the program at once. Here the edit starts with the move to
     a delimiter. [entry_law] checks typing from the empty editor. */
  let z = AtOnce.zipper_at(~root, text);
  after_key(~root, z);
  let measured = CachedSyntax.init(z).measured;
  let targets =
    EditingPrelude.find_tiles(
      t => Tile.arity(t) > 1,
      MakeTerm.semantic_source(z),
    )
    |> List.concat_map(~f=t => Measured.find_shards(t, measured));
  let (_, m: Measured.measurement) =
    List.nth_exn(targets, index mod List.length(targets));
  let (point, aim) =
    switch (side) {
    | Util.Direction.Left => (m.last, backward)
    | Right => (m.origin, forward)
    };
  let step = (z, a) => {
    let next = perform(~root, z, a);
    after_key(~root, next);
    next;
  };
  let at = step(z, Move(Point(point, None)));
  let after = step(at, Destruct(Local(side, ByChar)));
  if (!
        String.equal(
          Order.print(MakeTerm.semantic_source(at)),
          Order.print(MakeTerm.semantic_source(after)),
        )) {
    QuickAndSlow.reach(aim);
  };
  true;
};

let deletion_law = {
  let cases = size =>
    QCheck.make(broken(size), ~print=((sort, text, i, side)) =>
      Printf.sprintf(
        "%s %S target %d %s",
        Sort.show(sort),
        text,
        i,
        Util.Direction.show(side),
      )
    );
  QuickAndSlow.law(
    /* Six deletions exceeded half a processor second even with a bulk
       load. Keep the full run's 34 batches and their draws. */
    ~quick=3,
    ~count=1000,
    ~parts=34,
    ~slow_cases=cases(6),
    ~aims=[backward, forward],
    "deleting into a delimiter from either side agrees with a full read",
    cases(2),
    delete_delimiter,
  );
};

let renames = {
  open QCheck.Gen;
  let* literal = int_range(0, 100);
  let* suffix = int_range(0, 100);
  let+ count = int_range(1, 4);
  (literal, suffix, count);
};

/* Rename a member and its uses in one edit. Check the changed names
   before comparing the new completion against the whole program. */
let rename = ((literal, suffix, count)) => {
  let name = "z" ++ Int.to_string(suffix);
  let code = x =>
    Printf.sprintf(
      "module M = { let %s = %d; let y = %s } in M.y",
      x,
      literal,
      String.concat(~sep=" + ", List.init(count, ~f=_ => x)),
    );
  let z = loaded(~root=Exp, code("x"));
  after_key(~root=Exp, z);
  let changed =
    perform(~root=Exp, z, Structural(Update(Pattern, "M/x", name)));
  let output = Order.print(MakeTerm.semantic_source(changed));
  require(
    "rename changed the member and every use: " ++ output,
    String.equal(output, code(name)),
  );
  after_key(~root=Exp, changed);
  true;
};

let rename_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=100,
    "renaming a member and its uses agrees with a full read",
    QCheck.make(renames, ~print=((literal, suffix, count)) =>
      Printf.sprintf("x = %d, z%d, %d uses", literal, suffix, count)
    ),
    rename,
  );

/* Renumbering is legal for a new id only, even on identical text. */
let identities = () => {
  let z = loaded(~root=Exp, "f(1)");
  let copy = EditorWork.fresh_copy(z);
  require("new ids may differ", same_editor(~before=Zipper.init(), z, copy));
  require("old ids must stay", !same_editor(~before=z, z, copy));
};

let tests = (
  "CompletionLaw",
  edit_law
  @ deletion_law
  @ history_law
  @ rename_law
  @ entry_law
  @ [
    Alcotest.test_case(
      "edit comparison keeps the old ids",
      `Quick,
      identities,
    ),
  ],
);

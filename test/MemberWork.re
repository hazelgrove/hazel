/* With bench/scaling/count_work.js preloaded, run perf_budgets.bc.js
   --keys members 300 or --keys table 300. Use the page's history for
   the actions, including undo. As in scaling.re, count the preview,
   semantic read and syntax refresh separately, without statics. */
open Haz3lcore;
open Test_ItemCompletionLaw;

let name = i => "v" ++ Int.to_string(i);

/* Each v ends just before a closing parenthesis. The probe types a
   letter there and deletes that parenthesis in a separate edit. */
let program = (shape, lines) => {
  let rows = (sep, row) =>
    List.init(lines - 2, ~f=i => row(Int.to_string(i), name(i)))
    |> String.concat(~sep);
  switch (shape) {
  | "members" =>
    "module M = {\n"
    ++ rows(";\n", (i, v) => "  let x" ++ i ++ " = (" ++ v ++ ")")
    ++ "\n} in M.x0"
  | "table" =>
    "let f = fun z -> let table = [\n"
    ++ rows(",\n", (i, v) => "  (" ++ i ++ ", " ++ v ++ ")")
    ++ "\n] in table in f(1)"
  | "case" =>
    "case x\n"
    ++ rows("\n", (n, v) => "| " ++ n ++ " => ((" ++ v ++ "), x)")
    ++ "\nend"
  | "local" =>
    "let f=fun x ->\n"
    ++ rows("\n", (n, v) => "let y" ++ n ++ "=((" ++ v ++ "),x) in")
    ++ "\ny0 in f(2)"
  | _ => failwith("expected members, table, case or local")
  };
};

let editor = (m: Web.History.Model.t) =>
  Web.Page.Update.get_editor(m.current).editor;

let warm = m => {
  let z = editor(m).state.zipper;
  ignore(CanonicalCompletion.for_editor(MakeTerm.semantic_source(z)));
  MakeTerm.from_zip_for_sem(z, ~root=Exp);
};

let retained = (before: MakeTerm.t, after: MakeTerm.t) =>
  Id.Map.counti(before.terms, ~f=(~key, ~data) =>
    Option.exists(Id.Map.find(after.terms, key), ~f=phys_equal(data))
  );

let count = (label, m, action) => {
  let original = warm(m);
  ignore(EditorWork.take_work());
  let changed = Test_Undo.apply(m, action);
  let update = EditorWork.take_work();
  let e = editor(changed);
  let z = e.state.zipper;
  let preview = CanonicalCompletion.for_editor(MakeTerm.semantic_source(z));
  let complete = EditorWork.take_work();
  let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let read = EditorWork.take_work();
  ignore(
    Editor.Update.calculate(
      ~settings=EditorWork.settings,
      ~autoprobe_mode=Off,
      ~is_edited=true,
      CachedStatics.empty,
      Id.Map.empty,
      e,
    ),
  );
  let refresh = EditorWork.take_work();
  /* Count this outside the measured stages. Equal ids alone cannot show
     whether a row was read again. */
  let kept = retained(original, parsed);
  Stdlib.Printf.printf(
    "%s %.0f %.0f %.0f %.0f %d %d %d\n%!",
    label,
    update,
    complete,
    read,
    refresh,
    kept,
    Id.Map.length(original.terms),
    List.length(preview.shard_records),
  );
  changed;
};

let measure = (shape, lines) => {
  let text = program(shape, lines);
  let loaded =
    Test_Undo.mk_model()
    |> Test_Undo.apply(_, edit(Select(All)))
    |> Test_Undo.apply(_, edit(Paste(text)))
    |> Web.History.Update.calculate(
         ~schedule_action=_ => (),
         ~is_edited=true,
         ~dynamics=false,
       );
  let token = name(lines / 2);
  let p = before_token(editor(loaded).state.zipper, token);
  let at = offset =>
    Test_Undo.apply(
      loaded,
      edit(
        Move(
          Point(
            {
              ...p,
              col: p.col + String.length(token) + offset,
            },
            None,
          ),
        ),
      ),
    );
  let inside = at(0);
  let source = history_source(inside);
  if (List.length(String.split_lines(source)) != lines) {
    failwith("the paste changed the line count");
  };
  let changed = (label, action, expect) => {
    let after = count(label, inside, edit(action)) |> history_source;
    if (!String.is_substring(after, ~substring=token ++ expect)) {
      failwith(label ++ " missed " ++ token);
    };
  };
  print_endline("key update completion read syntax kept initial repairs");
  changed("letter", Insert("x"), "x)");
  changed("open", Insert("("), "(");
  changed("equals", Insert("="), "=");
  changed("enter", Insert("\n"), "\n");
  let back =
    count("backspace", at(1), edit(Destruct(Local(Left, ByChar))));
  if (!
        String.equal(
          history_source(back),
          String.substr_replace_first(
            source,
            ~pattern=token ++ ")",
            ~with_=token,
          ),
        )) {
    failwith("Backspace did not remove the closing bracket");
  };
  let restored = count("undo", back, Test_Undo.undo);
  if (!String.equal(history_source(restored), source)) {
    failwith("Undo did not restore the program");
  };
  changed("paste", Paste(" + (2 * 3)"), " + (2 * 3)");
};

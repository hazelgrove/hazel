/* Every error and every warning has one place, in the program that was written,
   and a message of its own there. */
open Language;
open Test_Statics_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;

/* A program that was checked */
type checked = {
  written: Id.Set.t,
  map: Statics.Map.t,
  /* Where the program was read from its text */
  editor: option(Haz3lcore.Editor.Model.t),
};

/* A message has content beyond a fallback. */
let is_message = text =>
  !String.is_empty(String.strip(text))
  && !
       List.exists(
         ["(static error)", "(internal)", "Type error"], ~f=substring =>
         String.is_substring(text, ~substring)
       );

/* What a term has inside that is only parentheses, or a projector */
let wrapped = (info: Info.t): option(Id.t) =>
  switch (info) {
  | InfoExp({ user_term: { term: Parens(e) | Projector(_, e), _ }, _ }) =>
    Some(Exp.rep_id(e))
  | InfoPat({ user_term: { term: Parens(p) | Projector(_, p), _ }, _ }) =>
    Some(Pat.rep_id(p))
  | InfoTyp({ user_term: { term: Parens(t) | Projector(_, t), _ }, _ }) =>
    Some(Typ.rep_id(t))
  | InfoTPat({ user_term: { term: Parens(tp), _ }, _ }) =>
    Some(TPat.rep_id(tp))
  | InfoExp(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoDrv(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoHyp(_)
  | InfoLabel(_)
  | Secondary(_) => None
  };

/* --- The properties, each of a term with an error --- */

/* The term is one that was written. */
let is_in_the_program = ({ written, _ }, info) =>
  Id.Set.mem(written, Info.id_of(info));

/* The error is printed with a message of its own. */
let is_explained_in_print = (_, info) =>
  is_message(
    Haz3lcore.ErrorPrint.string_of_marks(info, Info.marks_of(info)),
  );

let statuses =
  Test_CursorInspector.statuses(~inject_global=_ => Ui_effect.Ignore);

/* The inspector shows an error at the cursor, with a message of its own. */
let is_explained_at_the_cursor = (_, info) =>
  List.exists(statuses(info), ~f=node =>
    H.has_class(node, ~cls="error") && is_message(H.inner_text(node))
  );

let broken = QuickAndSlow.aim("two broken terms");

/* Parentheses and projectors do not say again what is wrong inside. But two broken
   terms are two errors: in `? : { (2 3) }`, `(2 3)` is no item of a signature, and
   `2 3` is no term. */
let is_said_once = ({ map, _ }, info) => {
  let inside =
    Option.bind(wrapped(info), ~f=Statics.Map.lookup(_, map))
    |> Option.value_map(~default=[], ~f=Info.marks_of)
    |> List.filter(~f=List.mem(Info.marks_of(info), ~equal=equal_mark));
  if (List.exists(inside, ~f=Mark.is_ismulti)) {
    QuickAndSlow.reach(broken);
  };
  List.for_all(inside, ~f=Mark.is_ismulti);
};

/* The editor draws it, where the program is in one. */
let is_drawn = ({ map, editor, _ }, info) =>
  switch (editor) {
  | None => true
  | Some({ syntax: { measured, _ }, _ }) =>
    !
      List.is_empty(
        Haz3lcore.ErrorSites.drawn(
          ~info_map=map,
          ~measured,
          [Info.id_of(info)],
        ),
      )
  };

/* --- And a property of a term with warnings --- */

/* It does not have the same warning twice. */
let has_no_warning_twice = (_, info) =>
  !
    List.contains_dup(
      List.map(Info.warnings_of(info), ~f=Warning.show_list_item),
      ~compare=String.compare,
    );

/* The inspector names the unused variable unless an error takes precedence. */
let names_the_unused_variable = (_, info) =>
  Info.is_error(info)
  || List.exists(statuses(info), ~f=node =>
       H.has_class(node, ~cls="warning")
       && List.for_all(
            Info.warnings_of(info), ~f=(Warning.Pat(UnusedVar(name))) =>
            String.equal(
              String.strip(H.inner_text(node)),
              name ++ " is unused",
            )
          )
     );

/* --- Exceptions: faults that dev has, too --- */

type fault = {
  /* The smallest program that has it */
  program: string,
  is_of: (checked, Info.t) => bool,
  /* How many errors are excused */
  count: QuickAndSlow.aim,
};

/* What is wrong with a function that is written in the binding, `f(1)`, is an error
   of the function that this stands for (SugaredLet), which nobody wrote. */
let function_from_sugar = {
  program: "let f(1) = 2 in 0",
  is_of: ({ written, _ }, info) =>
    switch (info) {
    | InfoExp({ user_term: { term: Fun(p, _, _, _), _ }, _ }) =>
      Id.Set.mem(written, Pat.rep_id(p))
    | InfoExp({ user_term: { term: TypFun(tp, _, _), _ }, _ }) =>
      Id.Set.mem(written, TPat.rep_id(tp))
    /* Nothing else is excused. */
    | _ => false
    },
  count: QuickAndSlow.aim(~maximum=50, "errors of a function from sugar"),
};

/* #3898: parentheses and projectors copy the enclosed type error. */
let wrapped_type = {
  program: "? : (T)",
  is_of: (_, info) =>
    switch (info) {
    | InfoTyp({ user_term: { term: Parens(_) | Projector(_), _ }, _ })
    | InfoTPat({ user_term: { term: Parens(_), _ }, _ }) => true
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoExp(_)
    | InfoPat(_)
    | InfoDrv(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | InfoHyp(_)
    | InfoLabel(_)
    | Secondary(_) => false
    },
  count: QuickAndSlow.aim(~maximum=400, "repeated errors of wrapped types"),
};

/* Statics checks a text that lacks a delimiter with that put in. A term that then
   begins with a tile or an operator which the editor does not have is nowhere on
   the screen. */
let completed = {
  program: "(1) > )\n2",
  is_of: ({ editor, _ }, info) =>
    switch (editor) {
    | Some({ syntax: { segment, measured, _ }, _ }) =>
      Option.is_none(
        Haz3lcore.Measured.find_opt_by_id(Info.id_of(info), measured),
      )
      && !List.is_empty(Haz3lcore.Segment.incomplete_tiles_deep(segment))
    | None => false
    },
  count: QuickAndSlow.aim(~maximum=100, "errors of a completed text"),
};

/* --- The law --- */

type property = {
  says: string,
  holds: (checked, Info.t) => bool,
  but: option(fault),
};
let property = (~but=?, says, holds) => {
  says,
  holds,
  but,
};

let of_an_error = [
  property("is in the program", is_in_the_program, ~but=function_from_sugar),
  property("is explained in print", is_explained_in_print),
  property("is explained at the cursor", is_explained_at_the_cursor),
  property("is said once", is_said_once, ~but=wrapped_type),
  property("is drawn", is_drawn, ~but=completed),
];
let of_a_warning = [
  property("is in the program", is_in_the_program),
  property("has no warning twice", has_no_warning_twice),
  property("names the unused variable", names_the_unused_variable),
];

let has = (checked, info, { says, holds, but }) =>
  holds(checked, info)
  || (
    switch (but) {
    | Some({ is_of, count, _ }) when is_of(checked, info) =>
      QuickAndSlow.reach(count);
      true;
    | Some(_)
    | None =>
      QCheck.Test.fail_reportf(
        "It is not so that this %s: %s, a %s, with %s",
        says,
        Haz3lcore.ErrorPrint.term_string_of(info),
        Cls.show(Info.cls_of(info)),
        String.concat(
          ~sep=" and ",
          List.map(Info.marks_of(info), ~f=Mark.Variants.to_name)
          @ List.map(Info.warnings_of(info), ~f=Warning.show_list_item),
        ),
      )
    }
  );

let errors_seen = QuickAndSlow.aim(~minimum=1, "errors");
let warnings_seen = QuickAndSlow.aim("warnings");
let multiple = QuickAndSlow.aim("terms with several marks");
let hidden = QuickAndSlow.aim("warnings superseded by an error");

let properties_of = info => {
  let error = Info.is_error(info);
  let warning = Info.is_warning(info);
  if (error) {
    QuickAndSlow.reach(errors_seen);
    if (List.length(Info.marks_of(info)) > 1) {
      QuickAndSlow.reach(multiple);
    };
  };
  if (warning) {
    QuickAndSlow.reach(warnings_seen);
    if (error) {
      QuickAndSlow.reach(hidden);
    };
  };
  (error ? of_an_error : []) @ (warning ? of_a_warning : []);
};

let messages_have_a_place_and_a_text = checked =>
  List.for_all(Test_CursorInspector.infos_in(checked.map), ~f=info =>
    List.for_all(properties_of(info), ~f=has(checked, info))
  );

/* --- The programs --- */

let ids_of = (exp: Exp.t): Id.Set.t => {
  let ids = ref(Id.Set.empty);
  Exp.each_tag(
    tag => ids := List.fold(tag.ids, ~init=ids^, ~f=Id.Set.add),
    exp,
  );
  ids^;
};
let of_term = exp => {
  written: ids_of(exp),
  map: statics_unchecked(exp),
  editor: None,
};
let of_text = text => {
  let editor = Test_ProblemCollection.editor_of_src(text);
  let { term, info_map, _ }: Haz3lcore.CachedStatics.t =
    Test_ProblemCollection.statics_of_editor(editor);
  {
    written: ids_of(term),
    map: info_map,
    editor: Some(editor),
  };
};

let counter = "module M : { type T; let x : T } = { type T = Int; let x = 1 } ";

/* Each kind of error, in a program where it wins priority. */
let kinds = [
  ("BuiltinError", {|project_labels(1, `a`)|}),
  ("BuiltinError", {|project_labels((1, 2))|}),
  ("BuiltinError", {|group_by_label(5, `a`)|}),
  ("BuiltinError", {|group_by_label([(a=1, b=2)], `a`)|}),
  ("BuiltinError", {|group_by_label(_)|}),
  ("BuiltinError", {|to_lvs(1, 2)|}),
  ("Free", "x"),
  ("Free", "let y = 1 in ^^fold(x)"),
  ("IsBadPartialAp", "(fun (x : Int, y : Int) -> x)(_, 1, 2)"),
  ("InexhaustiveMatch", "case 1 | 0 => 1 end"),
  ("InexhaustiveMatch", {|case 1 | 0 => 1 | 1 => "a" end|}),
  ("InexhaustiveMatch", "let 1 = 1 in 0"),
  ("InexhaustiveMatch", "module M = { let 1 = 1 } in 0"),
  ("InexhaustiveMatch", "fun 1 -> 0"),
  ("InvalidUseMode", "use Bool in 1"),
  ("BadTrivAp", "(fun (x : Int) -> x)()"),
  ("DotOperatorRequiresTuple", "true.a"),
  ("TupleExtensionRequiresTuples", "(a=1) ... 2"),
  ("LabelNotFound", "(a=1, b=2).c"),
  /* M hides its type. */
  ("HiddenType", counter ++ "in M.x == M.x"),
  ("HiddenType", "[" ++ counter ++ "in M.x]"),
  ("HiddenType", "fun (m : { type T; let x : T }) -> m.x"),
  ("HiddenType", "? : { type T; let x : T }..x"),
  ("HiddenType", "{ type T = Int } : { type T(a) }"),
  ("ModuleMissingMembers", "{ let x = 1 } : { let y : Int }"),
  ("ModuleMemberNotFound", "module M = { let x = 1 } in M.y"),
  ("ModuleMemberIsType", "module M = { type T = Int } in M.T"),
  ("SigDuplicateMember", "? : { let x : Int; let x : Bool }"),
  ("SigDuplicateMember", "? : { type T = Int; type T = Bool }"),
  ("BadOperator", "use Nat in 3 - 1"),
  ("BadLivelitModel", "^slider(true)"),
  ("ExpectationMismatch", "1 : Bool"),
  /* The pattern is lifted into the tuple. */
  ("ExpectationMismatch", {|case (b=1) | "a" => 1 | _ => 0 end|}),
  ("ExpectationMismatch", "{ let f(x) = 1 } : { let f : Int }"),
  ("ModuleTypeMemberMismatch", "{ type T = Int } : { type T = Bool }"),
  ("BadToken", "$"),
  ("BadLabel", "(1 + 1 = 2)"),
  ("InvalidLabel", "let x : (Int, Int) = (a=1, 2) in x"),
  ("UnexpectedLabelSort", "`a`"),
  ("TPatShadowsType", "type Int = Bool in 1"),
  ("TPatNotAVar", "type 1 = Int in 1"),
  ("TPatParamNotAtAliasHead", "typfun A(a) -> 1"),
  ("TypFreeTypeVariable", "? : T"),
  ("TypFreeTypeVariable", "? : ^^fold(T)"),
  ("TypFreeTypeVariable", "? : M.T"),
  ("TypVariableCalled", "let f : a -> a = typfun b -> fun (x : a) -> x in f"),
  ("TypKindMismatch", "type F(a) = [a] in ? : F"),
  ("TypParamApplyNonArrowKind", "type T = Int in ? : T(Int)"),
  ("TypParamApplyArityMismatch", "type F(a) = [a] in ? : F(Int, Int)"),
  ("TypFunApplyArityMismatch", "(typfun a -> 1)@<Int, Bool>"),
  ("TypDuplicateConstructor", "type T = + A + A in 1"),
  ("TypWantPath", "type T = f(1 + 1).T in 1"),
  ("TypWantProduct", "? : Int..a"),
  ("TypWantProduct", "? : (Int ... (a=Int))"),
  ("TypDotOnType", "? : Int.a"),
  ("ModuleTypeMemberNotFound", "module M = { let x = 1 } in ? : M.T"),
  ("ModuleTypeMemberNotFound", "module M = { let x = 1 } in ? : M.P.T"),
  ("TypWantModule", "let m = 1 in ? : m.T"),
  ("TypEntryDependsOnItself", "type R = (a=R..a) in 1"),
  ("TypOnlyItself", "type T = T in 1"),
  ("TypOnlyItself", "? : (rec a -> a)"),
  ("TypWantConstructorFoundType", "? : (+ [Int] + A)"),
  ("TypParseFailure", "? : (Int Int)"),
  ("IsDeferral", "_"),
  ("FreeConstructor", "Nope"),
  (
    "CtrPatMissingArg",
    "type T = + A(Int) + B in fun (x : T) -> case x | A => 1 | B => 2 end",
  ),
  ("CtrExtraArg", "type T = + A in A(1)"),
  ("CompareFun", "(fun x -> x) == (fun x -> x)"),
  ("NoMeet", "[1, true]"),
  ("NoMeet", {|if true then 1 else "a"|}),
  ("NoMeet", {|case 1 | 0 => 1 | _ => "a" end|}),
  ("NoMeet", "1 == true"),
  ("Redundant", "case 1 | _ => 0 | 1 => 1 end"),
  ("Redundant", "case 1 | _ => 0 | f(x) => 1 end"),
  ("ExpectedConstructor", "case 1 | f(x) => 0 | _ => 1 end"),
  ("ExpectedSignatureName", "? : { let 1 : Int }"),
  ("ExpectedSignatureName", "? : { module F(X) : { let x : Int } }"),
  ("ExpectedTheoremName", "theorem 1 = true in 0"),
  ("ExpectedStringLiteral", "hint 1 test true end"),
  ("IsMulti", "1 2"),
  ("IsMulti", "module M = { let x = 1; 2 3 } in 0"),
  ("DuplicateLabel", "(a=1, a=2)"),
  ("DuplicateVar", "let (x, x) = (1, 2) in x"),
  ("DuplicateVar", "typfun (a, a) -> 1"),
];

/* These two terms have a second mark behind the one the cursor shows. */
let competing = [
  ("FreeConstructor", "Redundant", "case 1 | _ => 0 | Nope => 1 end"),
  (
    "ExpectationMismatch",
    "ExpectedConstructor",
    "module M(1(2)) = { let x = 1 } in 0",
  ),
];

let examples =
  List.map(kinds, ~f=snd) @ List.map(competing, ~f=((_, _, src)) => src);

/* Put the examples under different expectations. */
let contexts = [
  program => program,
  Printf.sprintf("(%s)"),
  Printf.sprintf("(%s) : ?"),
  Printf.sprintf("let _ = ^^fold(%s) in 0"),
  Printf.sprintf("let f(p) = (%s) in 0"),
  Printf.sprintf("[(%s)]"),
  Printf.sprintf("case 0 | _ => (%s) end"),
  Printf.sprintf("module N = { let n = (%s) } in N.n"),
  Printf.sprintf(
    "module F(P : { type T; let p : T }) = { let n = (%s) } in 0",
  ),
  Printf.sprintf("fun (P : { module Q : { type T = Int } }) -> (%s)"),
];
/* No program has these: nothing in statics marks a term with them. */
let never_given = [
  "IsLivelitName",
  "TypWantTypeFoundAp",
  "TypWantConstructorFoundAp",
];

let kinds_are_complete =
  Alcotest.test_case(
    "each kind of error has a program here",
    `Quick,
    () => {
      let sorted = List.dedup_and_sort(~compare=String.compare);
      Alcotest.(check(list(string)))(
        "all kinds",
        sorted(List.map(Mark.Variants.descriptions, ~f=fst)),
        sorted(List.map(kinds, ~f=fst) @ never_given),
      );
    },
  );

/* The intended mark must lead the message at some site in the program. */
let has_its_kind = (~also=?, kind, program) => {
  let checked = of_text(program);
  let has_name = (name, mark) =>
    String.equal(name, Mark.Variants.to_name(mark));
  let found =
    List.exists(
      marked(checked.map),
      ~f=info => {
        let marks = Info.marks_of(info);
        Option.exists(Mark.highest(marks), ~f=has_name(kind))
        && Option.for_all(also, ~f=name =>
             List.exists(marks, ~f=has_name(name))
           );
      },
    );
  if (!found) {
    Alcotest.failf(
      "%s lacks a leading %s%s",
      program,
      kind,
      Option.value_map(also, ~default="", ~f=name => " beside " ++ name),
    );
  };
  /* An expected hole may change which errors remain. */
  List.iter(
    [checked, of_text(Printf.sprintf("(%s) : ?", program))], ~f=checked =>
    ignore(messages_have_a_place_and_a_text(checked))
  );
};

let competing_marks =
  Alcotest.test_case(
    "the higher priority mark leads at a site with two errors", `Quick, () =>
    List.iter(competing, ~f=((kind, also, program)) =>
      has_its_kind(~also, kind, program)
    )
  );

/* In parts, as each is to be quick. */
let each_kind =
  List.chunks_of(kinds, ~length=7)
  |> List.mapi(~f=(i, kinds) =>
       Alcotest.test_case(
         Printf.sprintf(
           "each kind of error has a place and a message, %d",
           i + 1,
         ),
         `Quick,
         () =>
         List.iter(kinds, ~f=((kind, program)) =>
           has_its_kind(kind, program)
         )
       )
     );

/* An exception is there as long as its fault. */
let faults_are_there =
  Alcotest.test_case("each exception is of a fault that is there", `Quick, () =>
    List.iter(of_an_error, ~f=({ says, holds, but }) =>
      switch (but) {
      | None => ()
      | Some({ program, is_of, _ }) =>
        let checked = of_text(program);
        Alcotest.(check(bool))(
          Printf.sprintf("%s: an error is not one that %s", program, says),
          true,
          List.exists(Test_CursorInspector.infos_in(checked.map), ~f=info =>
            Info.is_error(info)
            && is_of(checked, info)
            && !holds(checked, info)
          ),
        );
      }
    )
  );

let law = (~quick, ~count, ~parts=?, name, programs, check) =>
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~parts?,
    ~aims=
      [errors_seen, multiple, warnings_seen, hidden, broken]
      @ List.filter_map(of_an_error, ~f=({ but, _ }) =>
          Option.map(but, ~f=({ count, _ }) => count)
        ),
    "each error has a place and a message: " ++ name,
    programs,
    program =>
    messages_have_a_place_and_a_text(check(program))
  );

let laws =
  law(
    ~quick=6,
    ~parts=20,
    ~count=1000,
    "every kind of error, in a context",
    QCheck.make(
      ~print=Fn.id,
      QCheck.Gen.(
        map3(
          (program, inner, outer) => outer(inner(program)),
          oneof_list(examples),
          oneof_list(contexts),
          oneof_list(contexts),
        )
      ),
    ),
    of_text,
  )
  @ law(
      ~quick=15,
      ~count=1000,
      "programs with mistakes in their text",
      Mistyped.programs(~size=5, ~fuel=2, ()),
      of_text,
    )
  @ law(
      ~quick=25,
      ~count=1000,
      "every form of the language",
      QCheck_Util.arb_exp_full(~fuel=3, ~loose_rules=true, ()),
      of_term,
    )
  @ law(
      ~quick=25,
      ~count=1000,
      "items of modules and of signatures",
      QCheck_Util.arb_exp_full(~fuel=3, ~items=true, ()),
      of_term,
    );

/* When elements have no common type under a compatible expectation, print and
   cursor identify both conflicting types. */
let names_both_types = ((source, (ty1, ty2))) => {
  let both = text =>
    String.is_substring(text, ~substring=ty1)
    && String.is_substring(text, ~substring=ty2);
  let at_cursor = node =>
    H.has_class(node, ~cls="error")
    && both(Test_CursorInspector.text_content(node));
  List.exists(
    marked(of_text(source).map),
    ~f=info => {
      let marks = Info.marks_of(info);
      switch (Mark.highest(marks)) {
      | Some(NoMeet(_)) =>
        both(Haz3lcore.ErrorPrint.string_of_marks(info, marks))
        && List.exists(statuses(info), ~f=at_cursor)
      /* Only NoMeet errors are checked by this property. */
      | _ => false
      };
    },
  );
};

let mixed_lists = {
  open QCheck.Gen;
  let* context = oneof_list(contexts);
  let* n = int_range(0, 99);
  let* b = bool;
  let+ (expr, expected) =
    oneof_list([
      (Printf.sprintf("let v = [%d, %b] in v", n, b), ("Int", "Bool")),
      (
        Printf.sprintf("(case 1 | 0 => %d | _ => %b end : ?)", n, b),
        ("Int", "Bool"),
      ),
      (
        Printf.sprintf(
          "let (x, y) = if %b then (%d, %b) else (%b, %d) in (x, y)",
          b,
          n,
          b,
          b,
          n,
        ),
        ("(Int, Bool)", "(Bool, Int)"),
      ),
    ]);
  (context(expr), expected);
};

let tests = (
  "Statics.Messages",
  [kinds_are_complete, faults_are_there, competing_marks]
  @ each_kind
  @ laws
  @ QuickAndSlow.law(
      ~quick=6,
      ~count=100,
      "names_both_types",
      QCheck.make(~print=fst, mixed_lists),
      names_both_types,
    ),
);

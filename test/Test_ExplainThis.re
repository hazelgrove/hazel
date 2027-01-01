open Haz3lcore;
open Language;

module ET = Web.ExplainThis;

let globals = Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());
let docs = Web.ExplainThisModel.init;

/* The words that a view shows */
let words_of = (view: Virtual_dom.Vdom.Node.t): string =>
  view
  |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
  |> Virtual_dom_test_helpers.Node_helpers.inner_text
  |> String.split_on_chars(~on=[' ', '\n'])
  |> List.filter(~f=word => !String.is_empty(word))
  |> String.concat(~sep=" ");

let statics = term =>
  fst(
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      term,
    ),
  );

/* Every node with static information has an explanation that renders. */
let explains_every_node = exp => {
  let map = statics(exp);
  Id.Map.iter(map, ~f=(info: Info.t) =>
    ignore(
      ET.color_map_of(
        ~globals,
        ET.decide(~docs, ~indicated=None, ~projector=None, Some(info)),
      ),
    )
  );
  Id.Map.mem(map, Exp.rep_id(exp));
};

let qcheck_explainthis_does_not_crash =
  QuickAndSlow.law(
    ~quick=10,
    ~count=1000,
    ~slow_cases=QCheck_Util.arb_exp_full(),
    "ExplainThis.decide does not crash",
    QCheck_Util.arb_exp_full(~fuel=2, ~size=5, ()),
    explains_every_node,
  );
/* A term at the cursor gets an answer even when it is ill typed. */
let has_answer = (decision: ET.decision) =>
  switch (decision) {
  | NoDoc => false
  | Prose(text)
  | Markdown(text)
  | Projected(_, text)
  | DrvSyntax(_, text) => !String.is_empty(text)
  | Doc(d) => !String.is_empty(d.explanation)
  };

/* With no saved choice the first (most specific) form is shown. */
let default_form = (d: ET.doc) =>
  List.hd(d.group.forms)
  |> Option.exists(~f=(form: Web.ExplainThisForm.form) =>
       Poly.equal(form.id, d.form.id)
     );

/* A Boolean's example in the header has the value under the cursor. */
let same_boolean = (info: Info.t, decision: ET.decision) =>
  switch (info) {
  | InfoExp({ user_term: { term: Atom(Bool(b)), _ }, _ }) =>
    switch (decision) {
    | Doc(d) =>
      String.equal(
        Printer.of_segment(d.form.syntactic_form),
        string_of_bool(b),
      )
    | NoDoc
    | Prose(_)
    | Markdown(_)
    | Projected(_)
    | DrvSyntax(_) => false
    }
  /* Only Boolean literal expressions are constrained here. */
  | _ => true
  };

/* At an equals sign the linked label and the equals sign select the same value. */
let right_entry = (term, value, links) =>
  Id.Map.length(links) == 2
  && Id.Map.mem(links, Any.rep_id(value))
  && List.exists(Id.Map.keys(links), ~f=id =>
       Any.value_at_label(id, term)
       |> Option.exists(~f=v => Id.equal(Any.rep_id(v), Any.rep_id(value)))
     );

/* Every highlight belongs to the local term. */
let actual_targets = (term, links) => {
  let ids = Option.value_map(term, ~default=[], ~f=Test_Exp.ids_of_any);
  List.for_all(Id.Map.keys(links), ~f=id =>
    List.mem(ids, id, ~equal=Id.equal)
  );
};

let clicks = explanation => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let actions = ref([]);
  let globals =
    Web.Globals.Model.{
      ...globals,
      inject_global: action => {
        actions := [action, ...actions^];
        Ui_effect.Ignore;
      },
    };
  let (nodes, _) = ET.mk_translation(~globals, ~inject=_ => (), explanation);
  let view = Virtual_dom.Vdom.Node.div(nodes) |> H.unsafe_convert_exn;
  H.select(view, ~selector=".clickable")
  |> List.map(~f=link => {
       actions := [];
       H.User_actions.click_on(link);
       switch (actions^) {
       | [Web.Globals.Action.JumpToTile(id)] => (H.inner_text(link), id)
       /* Any other action list violates the single-jump invariant. */
       | _ => QCheck.Test.fail_report("one jump per link")
       };
     });
};

/* Each numbered link jumps to that position, including repeated arguments. */
let partial_call = (fn, args, decision: ET.decision, links) => {
  let expected = [
    ("function", Exp.rep_id(fn)),
    ...List.mapi(args, ~f=(i, arg) =>
         (
           Printf.sprintf("argument %d", i + 1),
           Exp.rep_id(TupleEntry.value(arg)),
         )
       ),
  ];
  switch (decision) {
  | Doc(d) =>
    let jumped = clicks(d.explanation);
    List.length(jumped) == List.length(expected)
    && Id.Map.length(links) == List.length(expected)
    && List.for_all(expected, ~f=((_, id) as target) =>
         List.mem(jumped, target, ~equal=Poly.equal) && Id.Map.mem(links, id)
       );
  | NoDoc
  | Prose(_)
  | Markdown(_)
  | Projected(_)
  | DrvSyntax(_) => false
  };
};

/* A colored placeholder belongs to this template and names a linked term. */
let template_links = (d: ET.doc, links) => {
  let pieces = Segment.ids(d.form.syntactic_form);
  List.for_all(d.colorings, ~f=((piece, target)) =>
    List.mem(pieces, piece, ~equal=Id.equal) && Id.Map.mem(links, target)
  );
};

/* Each multi-form group offers all of its forms from general to specific. */
let menu_order = (d: ET.doc) =>
  switch (d.group.forms) {
  | [] => false
  | [_] => List.is_empty(d.options)
  | forms =>
    List.equal(
      Poly.equal,
      List.rev_map(forms, ~f=(form: Web.ExplainThisForm.form) => form.id),
      List.map(d.options, ~f=fst),
    )
    && List.for_all(d.options, ~f=((_, seg)) => !List.is_empty(seg))
  };

let choose_form = (group, selected) =>
  Web.ExplainThisUpdate.set_update(
    docs,
    UpdateGroupSelection(group, selected),
  ).
    model;

/* Each saved alternative explains the same term using the selected form. */
let saved_form = (id, info, group, selected) => {
  let docs = choose_form(group, selected);
  let decision =
    ET.decide(~docs, ~indicated=Some(id), ~projector=None, Some(info));
  switch (decision) {
  | Doc(d) =>
    let links = fst(ET.color_map_of(~globals, decision));
    Poly.equal(selected, d.form.id)
    && has_answer(decision)
    && actual_targets(Info.any_of(info), links)
    && template_links(d, links);
  | NoDoc
  | Prose(_)
  | Markdown(_)
  | Projected(_)
  | DrvSyntax(_) => false
  };
};

let explained = QuickAndSlow.aim(~minimum=1000, "map entries");
let equals = QuickAndSlow.aim(~minimum=1, "entry equals signs");
let folds = QuickAndSlow.aim(~minimum=1, "folded types");
let partial = QuickAndSlow.aim(~minimum=1, "partial calls");
let choices = QuickAndSlow.aim(~minimum=1, "saved choices");
let menus = QuickAndSlow.aim(~minimum=1, "specificity menus");
let booleans = QuickAndSlow.aim(~minimum=1, "Boolean literals");

let check_forms = (require, id, info, decision: ET.decision, links) => {
  switch (decision) {
  | Doc(d) =>
    if (!List.is_empty(d.options)) {
      QuickAndSlow.reach(menus);
    };
    require("default_form", default_form(d));
    require("template_links", template_links(d, links));
    require("menu_order", menu_order(d));
    List.iter(
      d.options,
      ~f=((selected, _)) => {
        QuickAndSlow.reach(choices);
        require("saved_form", saved_form(id, info, d.group.id, selected));
      },
    );
  | NoDoc
  | Prose(_)
  | Markdown(_)
  | Projected(_)
  | DrvSyntax(_) => ()
  };
};

let rec is_folded_type = (t: Typ.t) =>
  switch (Typ.written_term(t)) {
  | Parens(inner) => is_folded_type(inner)
  | Projector({ kind: Fold, _ }, _) => true
  /* Any other type form is not a visible fold. */
  | _ => false
  };

let at_tile = (~key as id, ~data as info) => {
  QuickAndSlow.reach(explained);
  let decision =
    ET.decide(~docs, ~indicated=Some(id), ~projector=None, Some(info));
  let require = (name, holds) =>
    if (!holds) {
      QCheck.Test.fail_reportf("%s at %s", name, Info.cls_label(info));
    };
  require("has_answer", has_answer(decision));
  require("same_boolean", same_boolean(info, decision));
  let links = fst(ET.color_map_of(~globals, decision));
  switch (info) {
  | InfoExp({ user_term: { term: Atom(Bool(_)), _ }, _ }) =>
    QuickAndSlow.reach(booleans)
  | InfoTyp({ user_term, _ }) when is_folded_type(user_term) =>
    QuickAndSlow.reach(folds);
    require(
      "folded_type_hides_inner",
      switch (decision) {
      | Projected(Fold, msg) =>
        String.is_substring(msg, ~substring="fold hides a type")
        && Id.Map.is_empty(links)
      | NoDoc
      | Prose(_)
      | Projected(_)
      | Markdown(_)
      | DrvSyntax(_)
      | Doc(_) => false
      },
    );
  /* Other info kinds need no extra aim or fold check here. */
  | _ => ()
  };
  let term = Info.any_of(info);
  require("actual_targets", actual_targets(term, links));
  switch (term) {
  | Some(t) =>
    switch (Any.value_at_eq(id, t), t) {
    | (Some(value), _) =>
      QuickAndSlow.reach(equals);
      require("right_entry", right_entry(t, value, links));
    | (None, Exp({ term: DeferredAp(fn, args), _ })) =>
      QuickAndSlow.reach(partial);
      require("partial_call", partial_call(fn, args, decision, links));
    /* Only entry equals signs and partial calls have extra checks here. */
    | _ => ()
    }
  | None => ()
  };
  check_forms(require, id, info, decision, links);
};

let explanations =
  QuickAndSlow.law(
    ~quick=8,
    ~count=1000,
    ~aims=[explained, equals, partial, folds, menus, choices, booleans],
    "ExplainThis answers at each tile and links to the indicated term",
    QCheck_Util.(
      arb_exp(~minimal_idents=true, 12)
      |> with_folded_type(~ratio=0.2, arb_typ(~minimal_idents=true, 5))
    ),
    exp => {
      let map = statics(exp);
      Id.Map.iteri(map, ~f=at_tile);
      Id.Map.mem(map, Exp.rep_id(exp));
    },
  );

/* The ExplainThis section title and the cursor inspector label both come
   from Info.cls_label, which must reflect the statics-re-kinded negation
   op rather than the user term's (always-Int) op. */
let unop_label = (program: string): option(string) => {
  let exp =
    switch (Haz3lcore.Parser.to_term(program, ~root=Exp)) {
    | Some(e) => e
    | None => Alcotest.fail("Failed to parse expression: " ++ program)
    };
  Id.Map.fold(
    statics(exp), ~init=None, ~f=(~key as _id, ~data as info: Info.t, acc) =>
    switch (acc, Info.cls_of(info)) {
    | (None, Exp(UnOp(_))) => Some(Info.cls_label(info))
    | _ => acc
    }
  );
};

let negation_labels = () => {
  Alcotest.(check(option(string)))(
    "float negation label",
    Some("Float Negation"),
    unop_label("-1.5"),
  );
  Alcotest.(check(option(string)))(
    "integer negation label",
    Some("Integer Negation"),
    unop_label("-5"),
  );
};

/* ===================== Characterization (golden) test =====================

   The law above checks the links in an explanation. These examples also
   check which terms the template colors at each specificity level.

   The color map is no use as a fingerprint: it is re-derived from the
   explanation's markdown links and never reads `colorings` at all, so it is
   blind to the very mapping being moved. `decide` returns the decision itself —
   group, selected form, and colorings — with no rendering in the way.

   `Id.t` is a UUID, freshly generated per parse, so raw ids can't appear in a
   golden. Each id is canonicalized to the printed text of the sub-term it
   belongs to, looked up in the statics info map. */

let print_any = (any: Any.t): string =>
  switch (
    any
    |> ExpToSegment.any_to_segment(
         ~ctx=ExpToSegment.in_scope_everywhere,
         ~settings=ExpToSegment.Settings.editable(~inline=true),
       )
    |> Printer.of_segment(~holes="?", _)
  ) {
  | s => s
  | exception _ => "<unprintable>"
  };

let canonical_id = (info_map, id: Id.t): string =>
  switch (Id.Map.find(info_map, id)) {
  | Some(info) =>
    Info.any_of(info)
    |> Option.value_map(~default="<secondary>", ~f=print_any)
  | None => "<unmapped>"
  };

/* Only a `Doc` decision names a group and a form; prose and derivation terms
   carry no colorings to characterize. */
let doc_of = (~docs, info: Info.t): option(ET.doc) =>
  switch (ET.decide(~docs, ~indicated=None, ~projector=None, Some(info))) {
  | ET.Doc(d) => Some(d)
  | ET.NoDoc
  | ET.Prose(_)
  | ET.Markdown(_)
  | ET.DrvSyntax(_)
  | ET.Projected(_) => None
  };

let render_doc = (info_map, d: ET.doc): string => {
  let colorings =
    d.colorings
    |> List.map(~f=((_sf_id, code_id)) => canonical_id(info_map, code_id))
    |> List.sort(~compare=String.compare)
    |> String.concat(~sep=",");
  Web.ExplainThisForm.show_form_id(d.form.id)
  ++ " colorings=["
  ++ colorings
  ++ "]";
};

/* `ExplainThisModel.init` records no group selections, so
   `get_selected_option` always returns the *most specific* form — meaning a
   harness built only on `init` never reaches a single fallback form, which is
   exactly what the specificity ladders select. So for each documented sub-term
   we sweep every form its group offers by planting a selection for it. */
let swept_docs = (info: Info.t): list(ET.doc) =>
  switch (doc_of(~docs, info)) {
  | None => []
  | Some(d) =>
    d.group.forms
    |> List.filter_map(~f=(form: Web.ExplainThisForm.form) => {
         let docs' = choose_form(d.group.id, form.id);
         doc_of(~docs=docs', info);
       })
  };

let fingerprint_of_info = (info_map, info: Info.t): list(string) =>
  switch (swept_docs(info)) {
  | [] => ["(no group doc)"]
  | ds => List.map(~f=render_doc(info_map), ds)
  };

let info_map_of = (src: string) =>
  switch (Haz3lcore.Parser.to_term(src, ~root=Exp)) {
  | Some(e) => statics(e)
  | None => failwith("corpus entry failed to parse: " ++ src)
  };

let doc_fingerprint = (src: string): string => {
  let info_map = info_map_of(src);
  Id.Map.fold(
    info_map, ~init=[], ~f=(~key as _id, ~data as info: Info.t, acc) =>
    switch (Info.any_of(info)) {
    | None => acc /* Secondary — no doc */
    | Some(any) =>
      let cursor = print_any(any);
      List.map(
        ~f=l => cursor ++ " => " ++ l,
        fingerprint_of_info(info_map, info),
      )
      @ acc;
    }
  )
  |> List.dedup_and_sort(~compare=Poly.compare)
  |> String.concat(~sep="\n");
};

/* Each entry is chosen so that its root, plus the sub-terms it contains,
   exercise a doc form the refactor touches. Fixed inputs let us compare
   the names and children of specific forms across changes. */
let corpus = [
  ("fun-var", "fun x -> x"),
  ("fun-parens-var", "fun (x) -> x"),
  ("fun-tuple2", "fun (a, b) -> a"),
  ("fun-tuple3", "fun (a, b, c) -> a"),
  ("fun-cons", "fun h::t -> h"),
  ("fun-intlit", "fun 1 -> 2"),
  ("fun-wild", "fun _ -> 3"),
  ("let-var", "let x = 1 in x"),
  ("let-tuple2", "let (a, b) = (1, 2) in a"),
  ("let-cons", "let h::t = [1] in h"),
  ("binop-plus", "1 + 2"),
  ("ascription", "1 : Int"),
  ("if", "if true then 1 else 2"),
  ("case", "case 1 | 1 => 2 | _ => 3 end"),
  ("listlit", "[1, 2]"),
  ("tuple2", "(1, 2)"),
  ("arrow3", "let f : Int -> Bool -> Int = f in f"),
  ("pipeline", "1 |> fun x -> x"),
  ("test", "test true end"),
  ("seq", "1; 2"),
  /* Bypass shapes: an annotated pattern diverges between the specific and
     fallback forms the same way a parenthesized one does. */
  ("fun-annot-pat", "fun x : Int -> x"),
  ("let-annot-pat", "let x : Int = 1 in x"),
  /* Application patterns — reaches AppPat.funaps/conaps. */
  ("ap-pat", "let f(x) = x * 2 in f(3)"),
  /* Type abstractions — reaches TypFunctionExp. */
  ("typfun", "typfun a -> fun x : a -> x"),
  /* Parameterized types, type functions, multi-binder poly and type
     application — reach ParamTyAliasExp, ParamTPat, TypAbsTyp,
     TypParamApTyp, TypArgsTyp, PolyTyp, TupleTPat and TypFunApExp. */
  (
    "param-alias",
    "type T(a, b) = (a, b) in let x : T(Int, Bool) = (1, true) in x",
  ),
  ("abs", "type F = abs a -> [a] in let x : F(Int) = [1] in x"),
  /* A deferred type argument — reaches DeferredTypParamApTyp and
     DeferralTyp. */
  (
    "deferred-typ-ap",
    "type P(a, b) = (a, b) in type S = P(Bool, _) in let r : S(Int) = (true, 1) in r",
  ),
  (
    "poly2",
    "let f : poly a, b -> (a, b) -> a = typfun a, b -> fun (x, _) -> x in f@<Int, Bool>",
  ),
  /* Labeled tuple pattern — reaches FunctionExp.functions_tuplabel. */
  ("fun-tuplabel", "fun (x=y) -> y"),
  /* Two-level cons pattern — reaches ListPat.cons2. */
  ("cons2-pat", "let a::b::c = [1, 2] in a"),
  ("tuple3", "(1, 2, 3)"),
  ("unop-not", "!true"),
  ("power", "2 ** 4"),
  /* Partial application — its doc links a synthesized id that is not a real
     term, which shows up as <unmapped>. */
  ("deferred-ap", "let plus = fun (x, y) -> x + y in plus(1, _)"),
  /* Module paths and member access, in types and terms, and a tuple type
     projection for contrast. */
  (
    "module-path",
    "module M = { module P = { type T = Int }; let x = 1 } in let y : M.P.T = M.x in y",
  ),
  (
    "sig-module",
    "let m : { module P : { type T = Int }; let x : Int } = { module P = { type T = Int }; let x = 1 } in m",
  ),
  ("tuple-path", "type P = (x = Int) in let a : P..x = 1 in a"),
  /* These reach forms whose coloring function is named differently from the
     form itself, where a dropped ~colorings argument regresses silently. */
  ("tuplabel-exp", "(x=1)"),
  ("dot", "(x=1, y=2).x"),
  ("tuple4-exp", "(1, 2, 3, 4)"),
  ("tuple4-pat", "let (a, b, c, d) = ? in a"),
  ("tyalias", "type T = Int in 1"),
  /* The list *expression* forms. Without these the pattern-side cons docs are
     covered but the expression-side ones are not, so a coloring pointing at the
     wrong piece in either would go unnoticed. */
  ("cons-exp", "1::[]"),
  ("concat-exp", "[1] @ [2]"),
];

/* Captured from the current implementation. A refactor of the coloring or
   specificity plumbing must leave every line byte-identical; a diff here is
   either a regression or a deliberate, reviewed behavior change.

   Note `fun (x) -> x`: the Base (fallback) form links the *parenthesized*
   pattern while the Var form links the inner `x`. That asymmetry is real and
   easy to erase by accident, so it is pinned here. */
let golden = [
  (
    "fun-var",
    {|fun x -> x => (FunctionExp Base) colorings=[x,x]
fun x -> x => (FunctionExp Var) colorings=[x,x]
x => VarExp colorings=[]
x => VarPat colorings=[]|},
  ),
  (
    "fun-parens-var",
    {|(x) => VarPat colorings=[]
fun (x) -> x => (FunctionExp Base) colorings=[(x),x]
fun (x) -> x => (FunctionExp Var) colorings=[x,x]
x => VarExp colorings=[]
x => VarPat colorings=[]|},
  ),
  (
    "fun-tuple2",
    {|(a, b) => Tuple2Pat colorings=[a,b]
(a, b) => TuplePat colorings=[]
a => VarExp colorings=[]
a => VarPat colorings=[]
b => VarPat colorings=[]
fun (a, b) -> a => (FunctionExp Base) colorings=[(a, b),a]
fun (a, b) -> a => (FunctionExp Tuple) colorings=[(a, b),a]
fun (a, b) -> a => (FunctionExp Tuple2) colorings=[a,a,b]|},
  ),
  (
    "fun-tuple3",
    {|(a, b, c) => Tuple3Pat colorings=[a,b,c]
(a, b, c) => TuplePat colorings=[]
a => VarExp colorings=[]
a => VarPat colorings=[]
b => VarPat colorings=[]
c => VarPat colorings=[]
fun (a, b, c) -> a => (FunctionExp Base) colorings=[(a, b, c),a]
fun (a, b, c) -> a => (FunctionExp Tuple) colorings=[(a, b, c),a]
fun (a, b, c) -> a => (FunctionExp Tuple3) colorings=[a,a,b,c]|},
  ),
  (
    "fun-cons",
    {|fun h:: t -> h => (FunctionExp Base) colorings=[h,h:: t]
fun h:: t -> h => (FunctionExp ListCons) colorings=[h,h,t]
h => VarExp colorings=[]
h => VarPat colorings=[]
h:: t => ConsPat colorings=[h,t]
t => VarPat colorings=[]|},
  ),
  (
    "fun-intlit",
    {|1 => IntPat colorings=[]
2 => IntExp colorings=[]
fun 1 -> 2 => (FunctionExp Base) colorings=[1,2]
fun 1 -> 2 => (FunctionExp Int) colorings=[1,2]|},
  ),
  (
    "fun-wild",
    {|3 => IntExp colorings=[]
_ => WildPat colorings=[]
fun _ -> 3 => (FunctionExp Base) colorings=[3,_]
fun _ -> 3 => (FunctionExp Wild) colorings=[3]|},
  ),
  (
    "let-var",
    {|1 => IntExp colorings=[]
let x = 1 in x => (LetExp Base) colorings=[1,x]
let x = 1 in x => (LetExp Var) colorings=[1,x,x]
x => VarExp colorings=[]
x => VarPat colorings=[]|},
  ),
  (
    "let-tuple2",
    {|(1, 2) => Tuple2Exp colorings=[1,2]
(1, 2) => TupleExp colorings=[]
(a, b) => Tuple2Pat colorings=[a,b]
(a, b) => TuplePat colorings=[]
1 => IntExp colorings=[]
2 => IntExp colorings=[]
a => VarExp colorings=[]
a => VarPat colorings=[]
b => VarPat colorings=[]
let (a, b) = (1, 2) in a => (LetExp Base) colorings=[(1, 2),(a, b)]
let (a, b) = (1, 2) in a => (LetExp Tuple) colorings=[(1, 2),(a, b)]
let (a, b) = (1, 2) in a => (LetExp Tuple2) colorings=[(1, 2),a,b]|},
  ),
  (
    "let-cons",
    {|1 => IntExp colorings=[]
[1] => ListExp colorings=[]
h => VarExp colorings=[]
h => VarPat colorings=[]
h:: t => ConsPat colorings=[h,t]
let h:: t = [1] in h => (LetExp Base) colorings=[[1],h:: t]
let h:: t = [1] in h => (LetExp ListCons) colorings=[[1],h,t]
t => VarPat colorings=[]|},
  ),
  (
    "binop-plus",
    {|1 + 2 => (BinOpExp (Int Plus)) colorings=[1,2]
1 => IntExp colorings=[]
2 => IntExp colorings=[]|},
  ),
  (
    "ascription",
    {|1 => IntExp colorings=[]
1:Int => AscExp colorings=[1,Int]
Int => IntTyp colorings=[]|},
  ),
  (
    "if",
    {|1 => IntExp colorings=[]
2 => IntExp colorings=[]
if true then 1 else 2 => IfExp colorings=[1,2,true]
true => BoolExp colorings=[]|},
  ),
  (
    "case",
    {|1 => IntExp colorings=[]
1 => IntPat colorings=[]
2 => IntExp colorings=[]
3 => IntExp colorings=[]
_ => WildPat colorings=[]
case 1 | 1 => 2| _ => 3 end => CaseExp colorings=[1]|},
  ),
  (
    "listlit",
    {|1 => IntExp colorings=[]
2 => IntExp colorings=[]
[1, 2] => ListExp colorings=[]|},
  ),
  (
    "tuple2",
    {|(1, 2) => Tuple2Exp colorings=[1,2]
(1, 2) => TupleExp colorings=[]
1 => IntExp colorings=[]
2 => IntExp colorings=[]|},
  ),
  (
    "arrow3",
    {|Bool -> Int => ArrowTyp colorings=[Bool,Int]
Bool => BoolTyp colorings=[]
Int -> Bool -> Int => Arrow3Typ colorings=[Bool,Int,Int]
Int -> Bool -> Int => ArrowTyp colorings=[Bool -> Int,Int]
Int => IntTyp colorings=[]
f => VarExp colorings=[]
f => VarPat colorings=[]
f:(Int -> Bool -> Int) => TypAnnPat colorings=[Int -> Bool -> Int,f]
let f:(Int -> Bool -> Int) = f in f => (LetExp Base) colorings=[f,f]
let f:(Int -> Bool -> Int) = f in f => (LetExp Var) colorings=[f,f,f]|},
  ),
  (
    "pipeline",
    {|1 => IntExp colorings=[]
1 |> (fun x -> x) => PipelineExp colorings=[1,fun x -> x]
fun x -> x => (FunctionExp Base) colorings=[x,x]
fun x -> x => (FunctionExp Var) colorings=[x,x]
x => VarExp colorings=[]
x => VarPat colorings=[]|},
  ),
  (
    "test",
    {|test true end => TestExp colorings=[true]
true => BoolExp colorings=[]|},
  ),
  (
    "seq",
    {|1 => IntExp colorings=[]
1; 2 => SeqExp colorings=[1,2]
2 => IntExp colorings=[]|},
  ),
  (
    "fun-annot-pat",
    {|Int => IntTyp colorings=[]
fun x:Int -> x => (FunctionExp Base) colorings=[x,x:Int]
fun x:Int -> x => (FunctionExp Var) colorings=[x,x]
x => VarExp colorings=[]
x => VarPat colorings=[]
x:Int => TypAnnPat colorings=[Int,x]|},
  ),
  (
    "let-annot-pat",
    {|1 => IntExp colorings=[]
Int => IntTyp colorings=[]
let x:Int = 1 in x => (LetExp Base) colorings=[1,x]
let x:Int = 1 in x => (LetExp Var) colorings=[1,x,x]
x => VarExp colorings=[]
x => VarPat colorings=[]
x:Int => TypAnnPat colorings=[Int,x]|},
  ),
  (
    "ap-pat",
    {|2 => IntExp colorings=[]
3 => IntExp colorings=[]
f => VarExp colorings=[]
f => VarPat colorings=[]
f(3) => FunApExp colorings=[3,f]
f(x) => ApFuncPat colorings=[f,x]
fun x -> x * 2 => (FunctionExp Base) colorings=[x,x * 2]
fun x -> x * 2 => (FunctionExp Var) colorings=[x,x * 2]
let f(x) = x * 2 in f(3) => (LetExp ApFunc) colorings=[f,x,x * 2]
let f(x) = x * 2 in f(3) => (LetExp Base) colorings=[f(x),x * 2]
x * 2 => (BinOpExp (Int Times)) colorings=[2,x]
x => VarExp colorings=[]
x => VarPat colorings=[]|},
  ),
  (
    "typfun",
    {|a => VarTPat colorings=[]
a => VarTyp colorings=[]
fun x:a -> x => (FunctionExp Base) colorings=[x,x:a]
fun x:a -> x => (FunctionExp Var) colorings=[x,x]
typfun a -> fun x:a -> x => TypFunctionExp colorings=[a,fun x:a -> x]
x => VarExp colorings=[]
x => VarPat colorings=[]
x:a => TypAnnPat colorings=[a,x]|},
  ),
  (
    "param-alias",
    {|(1, true) => Tuple2Exp colorings=[1,true]
(1, true) => TupleExp colorings=[]
(a, b) => Tuple2Typ colorings=[a,b]
(a, b) => TupleTyp colorings=[]
1 => IntExp colorings=[]
Bool => BoolTyp colorings=[]
Int => IntTyp colorings=[]
Int, Bool => TypArgsTyp colorings=[Bool,Int]
T => VarTPat colorings=[]
T => VarTyp colorings=[]
T(Int, Bool) => TypParamApTyp colorings=[Bool,Int,T]
T(a, b) => ParamTPat colorings=[T,a,b]
a => VarTPat colorings=[]
a => VarTyp colorings=[]
b => VarTPat colorings=[]
b => VarTyp colorings=[]
let x:T(Int, Bool) = (1, true) in x => (LetExp Base) colorings=[(1, true),x]
let x:T(Int, Bool) = (1, true) in x => (LetExp Var) colorings=[(1, true),x,x]
true => BoolExp colorings=[]
type T(a, b) = (a, b) in let x:T(Int, Bool) = (1, true) in x => ParamTyAliasExp colorings=[(a, b),T,a,b]
x => VarExp colorings=[]
x => VarPat colorings=[]
x:T(Int, Bool) => TypAnnPat colorings=[T(Int, Bool),x]|},
  ),
  (
    "abs",
    {|1 => IntExp colorings=[]
F => VarTPat colorings=[]
F => VarTyp colorings=[]
F(Int) => TypParamApTyp colorings=[F,Int]
Int => IntTyp colorings=[]
[1] => ListExp colorings=[]
[a] => ListTyp colorings=[a]
a => VarTPat colorings=[]
a => VarTyp colorings=[]
abs a -> [a] => TypAbsTyp colorings=[[a],a]
let x:F(Int) = [1] in x => (LetExp Base) colorings=[[1],x]
let x:F(Int) = [1] in x => (LetExp Var) colorings=[[1],x,x]
type F = abs a -> [a] in let x:F(Int) = [1] in x => TyAliasExp colorings=[F,abs a -> [a]]
x => VarExp colorings=[]
x => VarPat colorings=[]
x:F(Int) => TypAnnPat colorings=[F(Int),x]|},
  ),
  (
    "deferred-typ-ap",
    {|(a, b) => Tuple2Typ colorings=[a,b]
(a, b) => TupleTyp colorings=[]
(true, 1) => Tuple2Exp colorings=[1,true]
(true, 1) => TupleExp colorings=[]
1 => IntExp colorings=[]
Bool => BoolTyp colorings=[]
Bool, _ => TypArgsTyp colorings=[Bool,_]
Int => IntTyp colorings=[]
P => VarTPat colorings=[]
P => VarTyp colorings=[]
P(Bool, _) => DeferredTypParamApTyp colorings=[Bool,P,_]
P(a, b) => ParamTPat colorings=[P,a,b]
S => VarTPat colorings=[]
S => VarTyp colorings=[]
S(Int) => TypParamApTyp colorings=[Int,S]
_ => DeferralTyp colorings=[]
a => VarTPat colorings=[]
a => VarTyp colorings=[]
b => VarTPat colorings=[]
b => VarTyp colorings=[]
let r:S(Int) = (true, 1) in r => (LetExp Base) colorings=[(true, 1),r]
let r:S(Int) = (true, 1) in r => (LetExp Var) colorings=[(true, 1),r,r]
r => VarExp colorings=[]
r => VarPat colorings=[]
r:S(Int) => TypAnnPat colorings=[S(Int),r]
true => BoolExp colorings=[]
type P(a, b) = (a, b) in type S = P(Bool, _) in let r:S(Int) = (true, 1) in r => ParamTyAliasExp colorings=[(a, b),P,a,b]
type S = P(Bool, _) in let r:S(Int) = (true, 1) in r => TyAliasExp colorings=[P(Bool, _),S]|},
  ),
  (
    "poly2",
    {|(a, b) -> a => ArrowTyp colorings=[(a, b),a]
(a, b) => Tuple2Typ colorings=[a,b]
(a, b) => TupleTyp colorings=[]
(x, _) => Tuple2Pat colorings=[_,x]
(x, _) => TuplePat colorings=[]
Bool => BoolTyp colorings=[]
Int => IntTyp colorings=[]
Int, Bool => TypArgsTyp colorings=[Bool,Int]
_ => WildPat colorings=[]
a => VarTPat colorings=[]
a => VarTyp colorings=[]
a, b => TupleTPat colorings=[a,b]
b => VarTPat colorings=[]
b => VarTyp colorings=[]
f => VarExp colorings=[]
f => VarPat colorings=[]
f @< Int, Bool > => TypFunApExp colorings=[Bool,Int,f]
f:(poly a, b -> (a, b) -> a) => TypAnnPat colorings=[f,poly a, b -> (a, b) -> a]
fun (x, _) -> x => (FunctionExp Base) colorings=[(x, _),x]
fun (x, _) -> x => (FunctionExp Tuple) colorings=[(x, _),x]
fun (x, _) -> x => (FunctionExp Tuple2) colorings=[_,x,x]
let f:(poly a, b -> (a, b) -> a) = typfun a, b -> fun (x, _) -> x in f @< Int, Bool > => (LetExp Base) colorings=[f,typfun a, b -> fun (x, _) -> x]
let f:(poly a, b -> (a, b) -> a) = typfun a, b -> fun (x, _) -> x in f @< Int, Bool > => (LetExp Var) colorings=[f,f @< Int, Bool >,typfun a, b -> fun (x, _) -> x]
poly a, b -> (a, b) -> a => PolyTyp colorings=[(a, b) -> a,a,b]
typfun a, b -> fun (x, _) -> x => TypFunctionExp colorings=[a,b,fun (x, _) -> x]
x => VarExp colorings=[]
x => VarPat colorings=[]|},
  ),
  (
    "fun-tuplabel",
    {|(x=y) => LabeledPat colorings=[x,y]
fun (x=y) -> y => (FunctionExp Base) colorings=[(x=y),y]
fun (x=y) -> y => (FunctionExp TupLabel) colorings=[x,y,y]
x => Label colorings=[]
y => VarExp colorings=[]
y => VarPat colorings=[]|},
  ),
  /* The ConsPat fallback shows the *outer* tail `b:: c`, supplied by `decide`'s
     override rather than by the form, which carries the inner tail. */
  (
    "cons2-pat",
    {|1 => IntExp colorings=[]
2 => IntExp colorings=[]
[1, 2] => ListExp colorings=[]
a => VarExp colorings=[]
a => VarPat colorings=[]
a:: b:: c => Cons2Pat colorings=[a,b,c]
a:: b:: c => ConsPat colorings=[a,b:: c]
b => VarPat colorings=[]
b:: c => ConsPat colorings=[b,c]
c => VarPat colorings=[]
let a:: b:: c = [1, 2] in a => (LetExp Base) colorings=[[1, 2],a:: b:: c]
let a:: b:: c = [1, 2] in a => (LetExp ListCons) colorings=[[1, 2],a,b:: c]|},
  ),
  (
    "tuple3",
    {|(1, 2, 3) => Tuple3Exp colorings=[1,2,3]
(1, 2, 3) => TupleExp colorings=[]
1 => IntExp colorings=[]
2 => IntExp colorings=[]
3 => IntExp colorings=[]|},
  ),
  (
    "unop-not",
    {|! true => (UnOpExp (Bool Not)) colorings=[true]
true => BoolExp colorings=[]|},
  ),
  (
    "power",
    {|2 ** 4 => (BinOpExp (Int Power)) colorings=[2,4]
2 => IntExp colorings=[]
4 => IntExp colorings=[]|},
  ),
  (
    "deferred-ap",
    {|(x, y) => Tuple2Pat colorings=[x,y]
(x, y) => TuplePat colorings=[]
1 => IntExp colorings=[]
_ => DeferralExp colorings=[]
fun (x, y) -> x + y => (FunctionExp Base) colorings=[(x, y),x + y]
fun (x, y) -> x + y => (FunctionExp Tuple) colorings=[(x, y),x + y]
fun (x, y) -> x + y => (FunctionExp Tuple2) colorings=[x,x + y,y]
let plus = fun (x, y) -> x + y in plus(1, _) => (LetExp Base) colorings=[fun (x, y) -> x + y,plus]
let plus = fun (x, y) -> x + y in plus(1, _) => (LetExp Var) colorings=[fun (x, y) -> x + y,plus,plus(1, _)]
plus => VarExp colorings=[]
plus => VarPat colorings=[]
plus(1, _) => DeferredApExp colorings=[1,_,plus]
x + y => (BinOpExp (Int Plus)) colorings=[x,y]
x => VarExp colorings=[]
x => VarPat colorings=[]
y => VarExp colorings=[]
y => VarPat colorings=[]|},
  ),
  (
    "tuplabel-exp",
    {|(x=1) => LabeledExp colorings=[1,x]
1 => IntExp colorings=[]
x => Label colorings=[]|},
  ),
  (
    "dot",
    {|(x=1, y=2) => Tuple2Exp colorings=[1,2]
(x=1, y=2) => TupleExp colorings=[]
(x=1, y=2).x => DotExp colorings=[(x=1, y=2),x]
1 => IntExp colorings=[]
2 => IntExp colorings=[]
x => Label colorings=[]
y => Label colorings=[]|},
  ),
  (
    "tuple4-exp",
    {|(1, 2, 3, 4) => TupleExp colorings=[]
1 => IntExp colorings=[]
2 => IntExp colorings=[]
3 => IntExp colorings=[]
4 => IntExp colorings=[]|},
  ),
  (
    "tuple4-pat",
    {|(a, b, c, d) => TuplePat colorings=[]
? => EmptyHoleExp colorings=[]
a => VarExp colorings=[]
a => VarPat colorings=[]
b => VarPat colorings=[]
c => VarPat colorings=[]
d => VarPat colorings=[]
let (a, b, c, d) = ? in a => (LetExp Base) colorings=[(a, b, c, d),?]
let (a, b, c, d) = ? in a => (LetExp Tuple) colorings=[(a, b, c, d),?]|},
  ),
  (
    "cons-exp",
    {|1 => IntExp colorings=[]
1:: [] => ConsExp colorings=[1,[]]
[] => ListExp colorings=[]|},
  ),
  (
    "concat-exp",
    {|1 => IntExp colorings=[]
2 => IntExp colorings=[]
[1] => ListExp colorings=[]
[1] @ [2] => ListConcatExp colorings=[[1],[2]]
[2] => ListExp colorings=[]|},
  ),
  (
    "tyalias",
    {|1 => IntExp colorings=[]
Int => IntTyp colorings=[]
T => VarTPat colorings=[]
type T = Int in 1 => TyAliasExp colorings=[Int,T]|},
  ),
  (
    "module-path",
    {|1 => IntExp colorings=[]
Int => IntTyp colorings=[]
M => ModuleRefTyp colorings=[]
M => VarExp colorings=[]
M => VarPat colorings=[]
M.P => ModuleDotTyp colorings=[]
M.P.T => ModuleDotTyp colorings=[]
M.x => ModuleDotExp colorings=[M,x]
P => ModuleMember colorings=[]
P => VarPat colorings=[]
T => ModuleMember colorings=[]
T => VarTPat colorings=[]
let x = 1 => ModLetDecl colorings=[]
let y:M.P.T = M.x in y => (LetExp Base) colorings=[M.x,y]
let y:M.P.T = M.x in y => (LetExp Var) colorings=[M.x,y,y]
module M = { module P = { type T = Int }; let x = 1 } in let y:M.P.T = M.x in y => ModuleKeywordExp colorings=[]
module P = { type T = Int } => ModuleKeywordDecl colorings=[]
type T = Int => ModTypeDecl colorings=[]
x => ModuleMember colorings=[]
x => VarPat colorings=[]
y => VarExp colorings=[]
y => VarPat colorings=[]
y:M.P.T => TypAnnPat colorings=[M.P.T,y]
{ module P = { type T = Int }; let x = 1 } => ModuleExp colorings=[]
{ type T = Int } => ModuleExp colorings=[]|},
  ),
  (
    "sig-module",
    {|1 => IntExp colorings=[]
Int => IntTyp colorings=[]
P => SigModuleDecl colorings=[]
P => VarPat colorings=[]
P:{ type T = Int } => SigModuleDecl colorings=[]
T => VarTPat colorings=[]
let m:{ module P:{ type T = Int }; let x:Int } = { module P = { type T = Int }; let x = 1 } in m => (LetExp Base) colorings=[m,{ module P = { type T = Int }; let x = 1 }]
let m:{ module P:{ type T = Int }; let x:Int } = { module P = { type T = Int }; let x = 1 } in m => (LetExp Var) colorings=[m,m,{ module P = { type T = Int }; let x = 1 }]
let x = 1 => ModLetDecl colorings=[]
let x:Int => SigLetDecl colorings=[]
m => VarExp colorings=[]
m => VarPat colorings=[]
m:{ module P:{ type T = Int }; let x:Int } => TypAnnPat colorings=[m,{ module P:{ type T = Int }; let x:Int }]
module P = { type T = Int } => ModuleKeywordDecl colorings=[]
module P:{ type T = Int } => SigModuleDecl colorings=[]
type T = Int => ModTypeDecl colorings=[]
type T = Int => SigTypeDecl colorings=[]
x => VarPat colorings=[]
x:Int => TypAnnPat colorings=[Int,x]
{ module P = { type T = Int }; let x = 1 } => ModuleExp colorings=[]
{ module P:{ type T = Int }; let x:Int } => SigTyp colorings=[]
{ type T = Int } => ModuleExp colorings=[]
{ type T = Int } => SigTyp colorings=[]|},
  ),
  (
    "tuple-path",
    {|(x=Int) => LabeledTyp colorings=[Int,x]
1 => IntExp colorings=[]
Int => IntTyp colorings=[]
P => VarTPat colorings=[]
P => VarTyp colorings=[]
P..x => DotTyp colorings=[]
a => VarExp colorings=[]
a => VarPat colorings=[]
a:P..x => TypAnnPat colorings=[P..x,a]
let a:P..x = 1 in a => (LetExp Base) colorings=[1,a]
let a:P..x = 1 in a => (LetExp Var) colorings=[1,a,a]
type P = (x=Int) in let a:P..x = 1 in a => TyAliasExp colorings=[(x=Int),P]
x => Label colorings=[]|},
  ),
];

/* What the sidebar says about the type names of a program, where they are bound
   and where they are used. */
let texts_of_type_names = (src: string): list(string) =>
  Id.Map.data(info_map_of(src))
  |> List.filter_map(~f=(info: Info.t) => {
       let name =
         switch (info) {
         /* a constructor of a sum */
         | InfoTyp(typ) when Info.typ_is_constructor_expected(typ) => false
         | InfoTPat({ user_term: { term: Var(_), _ }, _ }) => true
         | InfoTyp({ user_term, _ }) =>
           Option.is_some(Typ.var_of(user_term))
         | _ => false
         };
       if (name) {
         switch (
           ET.decide(~docs, ~indicated=None, ~projector=None, Some(info))
         ) {
         | Doc(d) => Some(d.explanation)
         | Prose(_)
         | Markdown(_)
         | NoDoc
         | DrvSyntax(_)
         | Projected(_) => None
         };
       } else {
         None;
       };
     })
  |> List.dedup_and_sort(~compare=String.compare);

let alias_texts = ["`T` is the name of a type.", "`T` names a type."];
let variable_texts = [
  "`a` binds a type variable.",
  "`a` is a type variable.",
];

let type_name_cases =
  List.map(
    [
      ("type T = Int in let x : T = 1 in x", alias_texts),
      ("type T = + A + B(T) in let x : T = A in x", alias_texts),
      ("typfun a -> fun x : a -> x", variable_texts),
      ("let x : poly a -> a = ? in x", variable_texts),
      ("let x : rec a -> [a] = ? in x", variable_texts),
      (
        "type T = abs a -> [a] in let x : T(Int) = [] in x",
        alias_texts @ variable_texts,
      ),
      (
        "type T(a) = [a] in let x : T(Int) = [] in x",
        alias_texts @ variable_texts,
      ),
      ("typfun a, a -> 1", ["`a` binds a type variable."]),
    ],
    ~f=((src, texts)) =>
    Alcotest.test_case("type names in " ++ src, `Quick, () =>
      Alcotest.(check(list(string)))(src, texts, texts_of_type_names(src))
    )
  );

let invalid_type_name =
  Alcotest.test_case(
    "an invalid type name",
    `Quick,
    () => {
      let said =
        Id.Map.data(info_map_of("type 1a = Int in 1"))
        |> List.filter_map(~f=(info: Info.t) =>
             switch (info) {
             | InfoTPat(_) =>
               switch (
                 ET.decide(
                   ~docs,
                   ~indicated=None,
                   ~projector=None,
                   Some(info),
                 )
               ) {
               | Prose(text) => Some(text)
               | Doc(_)
               | Markdown(_)
               | NoDoc
               | DrvSyntax(_)
               | Projected(_) => None
               }
             /* Only the type name is of interest. */
             | _ => None
             }
           )
        |> List.dedup_and_sort(~compare=String.compare);
      Alcotest.(check(list(string)))(
        "what is said of it",
        ["This is not a valid type name."],
        said,
      );
    },
  );

let module_name_docs =
  Alcotest.test_case(
    "Only the name of a signature member describes a declaration",
    `Quick,
    () => {
      let check = (src, expected, info_map) => {
        let found =
          Id.Map.data(info_map)
          |> List.filter_map(~f=(info: Info.t) =>
               switch (info) {
               | InfoMPat({ user_term: { term: Var("M"), _ }, _ })
               | InfoPat({ user_term: { term: Var("M"), _ }, _ }) =>
                 Some(
                   switch (
                     ET.decide(
                       ~docs,
                       ~indicated=None,
                       ~projector=None,
                       Some(info),
                     )
                   ) {
                   | Doc(d) => Web.ExplainThisForm.show_group_id(d.group.id)
                   | Prose(msg) => msg
                   | _ => "other"
                   },
                 )
               | _ => None
               }
             )
          |> List.dedup_and_sort(~compare=String.compare);
        Alcotest.(check(list(string)))(src, [expected], found);
      };
      List.iter(
        [
          ("{ module M = { let x = 1 } }", "VarPat"),
          ("module M = { let x = 1 } in M", "VarPat"),
          ("type S = { module M : { let x : Int } } in 1", "SigModuleDecl"),
        ],
        ~f=((src, expected)) =>
        check(src, expected, info_map_of(src))
      );
      /* While editing, a definition can occur in a hole, outside the literal
         which would check its binder as an ordinary value pattern. */
      let m = MPat.fresh(Var("M"));
      let item = Mod.fresh(ModuleMod(m, Exp.fresh(Module([]))));
      check(
        "a definition in a hole",
        "Module name",
        statics(Exp.fresh(MultiHole([Mod(item)]))),
      );
    },
  );
let signature_module_item =
  Alcotest.test_case(
    "a module that a signature declares",
    `Quick,
    () => {
      let info_map =
        info_map_of("type S = { module M : { let x : Int } } in 1");
      let groups =
        Id.Map.data(info_map)
        |> List.filter_map(~f=(info: Info.t) =>
             switch (info) {
             | InfoSig({ cls: Sig(SigModule), _ }) =>
               switch (
                 ET.decide(
                   ~docs,
                   ~indicated=None,
                   ~projector=None,
                   Some(info),
                 )
               ) {
               | Doc(d) =>
                 Some(Web.ExplainThisForm.show_group_id(d.group.id))
               | Prose(_)
               | Markdown(_)
               | NoDoc
               | DrvSyntax(_)
               | Projected(_) => None
               }
             /* Only the module item is of interest. */
             | _ => None
             }
           )
        |> List.dedup_and_sort(~compare=String.compare);
      Alcotest.(check(list(string)))(
        "its documentation",
        ["SigModuleDecl"],
        groups,
      );
    },
  );

/* Which doc groups the corpus actually reaches. A golden fingerprint only
   guards the docs it visits, so the reached set is asserted exactly: losing
   coverage fails rather than going quiet, and "not covered" stays
   distinguishable from "not reachable at all". */
/* Folds `f` over every doc decision the corpus produces, with every form of
   every reached group selected in turn. */
let over_corpus_docs =
    (f: (Id.Map.t(Info.t), ET.doc) => list('a)): list('a) =>
  corpus
  |> List.concat_map(~f=((_name, src)) => {
       let info_map = info_map_of(src);
       Id.Map.fold(
         info_map, ~init=[], ~f=(~key as _id, ~data as info: Info.t, acc) =>
         List.concat_map(~f=f(info_map), swept_docs(info)) @ acc
       );
     });

let reached_groups = () =>
  over_corpus_docs((_info_map, d: ET.doc) =>
    [Web.ExplainThisForm.show_group_id(d.group.id)]
  )
  |> List.dedup_and_sort(~compare=Poly.compare);

/* Recorded from the corpus above. Add to this when a new corpus entry reaches a
   new doc; a drop means a doc silently stopped being exercised.

   Note what is absent. `FunctionExp(Base)` and `LetExp(Base)` name the shared
   least-specific form, and are a *group* only for a pattern of which no more is
   to be said, a folded or an invalid one, which the corpus has none of. `FunctionExp(Tuple)` and
   `LetExp(Tuple)` are only dispatched for tuples of size other than 2 or 3. */
let expected_groups = [
  "(BinOpExp (Int Plus))",
  "(BinOpExp (Int Power))",
  "(BinOpExp (Int Times))",
  "(FunctionExp Int)",
  "(FunctionExp ListCons)",
  "(FunctionExp TupLabel)",
  "(FunctionExp Tuple2)",
  "(FunctionExp Tuple3)",
  "(FunctionExp Var)",
  "(FunctionExp Wild)",
  "(LetExp ApFunc)",
  "(LetExp ListCons)",
  "(LetExp Tuple)",
  "(LetExp Tuple2)",
  "(LetExp Var)",
  "(UnOpExp (Bool Not))",
  "ApFuncPat",
  "Arrow3Typ",
  "ArrowTyp",
  "AscExp",
  "BoolExp",
  "BoolTyp",
  "CaseExp",
  "Cons2Pat",
  "ConsExp",
  "ConsPat",
  "DeferralExp",
  "DeferralTyp",
  "DeferredApExp",
  "DeferredTypParamApTyp",
  "DotExp",
  "DotTyp",
  "EmptyHoleExp",
  "FunApExp",
  "IfExp",
  "IntExp",
  "IntPat",
  "IntTyp",
  "Label",
  "LabeledExp",
  "LabeledPat",
  "LabeledTyp",
  "ListConcatExp",
  "ListExp",
  "ListTyp",
  "ModLetDecl",
  "ModTypeDecl",
  "ModuleDotExp",
  "ModuleDotTyp",
  "ModuleExp",
  "ModuleKeywordDecl",
  "ModuleKeywordExp",
  "ModuleMember",
  "ModuleRefTyp",
  "ParamTPat",
  "ParamTyAliasExp",
  "PipelineExp",
  "PolyTyp",
  "SeqExp",
  "SigLetDecl",
  "SigModuleDecl",
  "SigTyp",
  "SigTypeDecl",
  "TestExp",
  "Tuple2Exp",
  "Tuple2Pat",
  "Tuple2Typ",
  "Tuple3Exp",
  "Tuple3Pat",
  "TupleExp",
  "TuplePat",
  "TupleTPat",
  "TyAliasExp",
  "TypAbsTyp",
  "TypAnnPat",
  "TypArgsTyp",
  "TypFunApExp",
  "TypFunctionExp",
  "TypParamApTyp",
  "VarExp",
  "VarPat",
  "VarTPat",
  "VarTyp",
  "WildPat",
];

/* Groups that no corpus entry can reach because nothing in the surface language
   dispatches to them. Asserted unreached so that if one ever becomes reachable
   the test says so rather than staying silent.

   - SInt/Nat binary operators: Operators.op_bin has these arms and form_id
     admits the groups, but they share the Int forms.
   - SIntPat: MakeTerm only ever builds Atom(Int) literal patterns from surface
     syntax, so the SInt pattern doc appears unreachable from the editor. */
let known_unreachable = [
  "(BinOpExp (SInt Plus))",
  "(BinOpExp (Nat Plus))",
  "SIntPat",
];

let coverage_case =
  Alcotest.test_case(
    "group coverage",
    `Quick,
    () => {
      let reached = reached_groups();
      Alcotest.check(
        Alcotest.list(Alcotest.string),
        "doc groups reached by the corpus",
        expected_groups,
        reached,
      );
      List.iter(
        ~f=
          g =>
            Alcotest.check(
              Alcotest.bool,
              "expected to be unreachable: " ++ g,
              false,
              List.mem(reached, g, ~equal=Poly.equal),
            ),
        known_unreachable,
      );
    },
  );

/* A coloring pairs a piece of the form's *own* syntactic form with a term in the
   user's code. Naming a piece that the form does not contain is always a bug, and
   a silent one: the pair simply never matches anything while the map is built, so
   the explanation renders with that link unhighlighted and nothing complains.

   This is the invariant a builder that created each placeholder and recorded its
   pairing in one step would give for free (issue #1170). Checking it here gets the
   same guarantee over every form the corpus reaches without rewriting all 154 of
   them, and it is what makes the *_coloring_ids functions safe to leave in place:
   they cannot drift from the form they belong to undetected. */
let stray_colorings = (info_map, d: ET.doc): list(string) => {
  /* Segment.ids recurses into tile children, so template-built forms count. */
  let sf_ids = Segment.ids(d.form.syntactic_form);
  d.colorings
  |> List.filter(~f=((sf_id, _)) =>
       !List.mem(sf_ids, sf_id, ~equal=Poly.equal)
     )
  |> List.map(~f=((_sf_id, code_id)) =>
       Web.ExplainThisForm.show_form_id(d.form.id)
       ++ " links "
       ++ canonical_id(info_map, code_id)
       ++ " to a piece it does not contain"
     );
};

let pairing_case =
  Alcotest.test_case("colorings name the form's own pieces", `Quick, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "colorings referring to a piece outside the form",
      [],
      over_corpus_docs(stray_colorings)
      |> List.dedup_and_sort(~compare=Poly.compare),
    )
  );

let golden_case = ((name, src)) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let expected =
        List.Assoc.find(golden, name, ~equal=Poly.equal)
        |> Option.value(~default="<no golden recorded for " ++ name ++ ">");
      Alcotest.check(Alcotest.string, name, expected, doc_fingerprint(src));
    },
  );

let parameterized_types_vdom_case =
  Alcotest.test_case(
    "ExplainThis Vdom renders typfun, abs, and poly entries cleanly",
    `Quick,
    () => {
      module H = Virtual_dom_test_helpers.Node_helpers;
      let render_info = (info: Info.t): string =>
        switch (
          ET.decide(~docs, ~indicated=None, ~projector=None, Some(info))
        ) {
        | ET.Doc({ group, form, explanation, _ }) =>
          let (node, _color_map) =
            ET.mk_explanation(
              ~globals,
              ~inject=_ => Ui_effect.Ignore,
              group.id,
              form.id,
              explanation,
              docs,
            );
          node |> H.unsafe_convert_exn |> H.inner_text;
        /* The test reads rendered documentation, so any decision without it is
           a failure. */
        | _ => Alcotest.fail("expected ExplainThis Doc decision")
        };
      let find_info = (src: string, pred: Info.t => bool): Info.t => {
        let info_map = statics(AtOnce.exp(src));
        let found =
          Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
            Id.equal(id, Info.id_of(info)) && pred(info)
              ? [info, ...acc] : acc
          );
        switch (found) {
        | [info] => info
        /* The test is meaningful only when exactly one info matches. */
        | _ =>
          Alcotest.failf(
            "expected 1 matching info in %s, found %d",
            src,
            List.length(found),
          )
        };
      };
      let typfun_text =
        render_info(
          find_info(
            "let swap : poly a, b -> (a, b) -> (b, a) = typfun a, b -> fun (x, y) -> (y, x) in swap@<Int, Bool>",
            fun
            | InfoExp({ user_term: { term: TypFun(_), _ }, _ }) => true
            /* Only the `typfun` is sought. */
            | _ => false,
          ),
        );
      Alcotest.(check(bool))(
        "typfun explanation mentions type abstraction and poly: "
        ++ typfun_text,
        true,
        String.is_substring(typfun_text, ~substring="type abstraction")
        && String.is_substring(typfun_text, ~substring="poly"),
      );
      let abs_text =
        render_info(
          find_info(
            "type F = abs a -> [a] in let x : F(Int) = [1] in x",
            fun
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | TypAbs(_) => true
              | _ => false
              }
            /* Only the `abs` type is sought. */
            | _ => false,
          ),
        );
      Alcotest.(check(bool))(
        "abs explanation mentions type function and kind Type -> Type: "
        ++ abs_text,
        true,
        String.is_substring(abs_text, ~substring="type function")
        && String.is_substring(abs_text, ~substring="Type -> Type"),
      );
      /* Not "a type", as statics has it: what the outer `abs` gives is a type
         function. */
      let curried_text =
        render_info(
          find_info(
            "type Res = abs e -> abs o -> + Err(e) + Ok(o) in 1",
            fun
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | TypAbs(_, body) =>
                switch (Typ.written_term(body)) {
                | TypAbs(_) => true
                | _ => false
                }
              | _ => false
              }
            /* Only the outer `abs` is sought. */
            | _ => false,
          ),
        );
      Alcotest.(check(bool))(
        "a curried abs gives a result: " ++ curried_text,
        true,
        String.is_substring(
          curried_text,
          ~substring="Apply it to a type argument to get the result",
        ),
      );
      let rec_text =
        render_info(
          find_info(
            "type T = rec R -> abs a -> + Leaf + Branch(R(a)) in 1",
            fun
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | Rec(_) => true
              | _ => false
              }
            /* Only the `rec` type is sought. */
            | _ => false,
          ),
        );
      Alcotest.(check(bool))(
        "rec explanation mentions type function and kind Type -> Type: "
        ++ rec_text,
        true,
        String.is_substring(rec_text, ~substring="recursive type function")
        && String.is_substring(rec_text, ~substring="Type -> Type"),
      );
      /* Multi-binder `abs`: one "and" between the binders, and the
         arguments counted rather than spelled as an unexplained `T(…)`
         (2254/F61, F62). */
      let abs2_text =
        render_info(
          find_info(
            "type F = abs a, b -> (a, b) in let x : F(Int, Bool) = (1, true) in x",
            fun
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | TypAbs(_) => true
              | _ => false
              }
            /* Only the `abs` type is sought. */
            | _ => false,
          ),
        );
      Alcotest.(check(bool))(
        "two-binder abs explanation is concise: " ++ abs2_text,
        true,
        String.is_substring(abs2_text, ~substring="mapping a and b to body")
        && String.is_substring(abs2_text, ~substring="2 type arguments")
        && !String.is_substring(abs2_text, ~substring=" and returning")
        && !String.is_substring(abs2_text, ~substring="`T("),
      );
      /* Multi-item `links` forms number their labels instead of doubling
         the noun (2254/F63). */
      let no_doubled_nouns = (name, text) =>
        Alcotest.(check(bool))(
          name ++ " has no doubled nouns: " ++ text,
          false,
          List.exists(
            ["argument argument", "type type", "and and"], ~f=substring =>
            String.is_substring(String.lowercase(text), ~substring)
          ),
        );
      let numbered = (name, text) =>
        Alcotest.(check(bool))(
          name ++ " numbers its type arguments: " ++ text,
          true,
          String.is_substring(
            text,
            ~substring="type argument 1 and type argument 2",
          ),
        );
      let param_ap_text =
        render_info(
          find_info(
            "type T(a, b) = (a, b) in let x : T(Int, Bool) = (1, true) in x",
            fun
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | TypParamAp(_) => true
              | _ => false
              }
            /* Only the type application is sought. */
            | _ => false,
          ),
        );
      numbered("T(Int, Bool)", param_ap_text);
      no_doubled_nouns("T(Int, Bool)", param_ap_text);
      let typ_fun_ap_text =
        render_info(
          find_info(
            "let f : poly a, b -> (a, b) -> a = typfun a, b -> fun (x, _) -> x in f@<Int, Bool>",
            fun
            | InfoExp({ user_term: { term: TypAp(_), _ }, _ }) => true
            /* Only the `@<…>` application is sought. */
            | _ => false,
          ),
        );
      numbered("f@<Int, Bool>", typ_fun_ap_text);
      no_doubled_nouns("f@<Int, Bool>", typ_fun_ap_text);
      /* A deferred type argument, on the application and on the `_`. */
      let deferred_src = "type R(e, o) = + E(e) + O(o) in type S = R(String, _) in 1";
      let deferred_text =
        render_info(
          find_info(
            deferred_src,
            fun
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | TypParamAp(_, arg) => TypDeferral.has_deferral(arg)
              | _ => false
              }
            /* Only the application with a deferred argument is sought. */
            | _ => false,
          ),
        );
      Alcotest.(check(bool))(
        "deferred application explanation: " ++ deferred_text,
        true,
        String.is_substring(
          deferred_text,
          ~substring="Applies the type function to type argument 1",
        )
        && String.is_substring(
             deferred_text,
             ~substring="deferring type argument 2",
           )
        && String.is_substring(deferred_text, ~substring="Type -> Type")
        && String.is_substring(
             deferred_text,
             ~substring="of the deferred argument.",
           ),
      );
      no_doubled_nouns("R(String, _)", deferred_text);
      let deferral_text =
        render_info(
          find_info(
            deferred_src,
            fun
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | Deferral => true
              | _ => false
              }
            /* Only the `_` argument is sought. */
            | _ => false,
          ),
        );
      Alcotest.(check(bool))(
        "deferral explanation: " ++ deferral_text,
        true,
        String.is_substring(
          deferral_text,
          ~substring="Defers this type argument",
        ),
      );
      let all_deferred_text =
        render_info(
          find_info(
            "type F(a) = [a] in type B = F(_) in 1",
            fun
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | TypParamAp(_, arg) => TypDeferral.has_deferral(arg)
              | _ => false
              }
            /* Only the application with a deferred argument is sought. */
            | _ => false,
          ),
        );
      Alcotest.(check(bool))(
        "single deferred slot explanation: " ++ all_deferred_text,
        true,
        String.is_substring(
          all_deferred_text,
          ~substring="Defers the type argument of the type function",
        ),
      );
      let poly_text =
        render_info(
          find_info(
            "let f : poly a, b -> (a, b) -> a = typfun a, b -> fun (x, _) -> x in f@<Int, Bool>",
            fun
            | InfoTyp({ user_term, _ }) =>
              switch (Typ.written_term(user_term)) {
              | Poly(_) => true
              | _ => false
              }
            /* Only the `poly` type is sought. */
            | _ => false,
          ),
        );
      Alcotest.(check(bool))(
        "poly explanation mentions polymorphic type and typfun: " ++ poly_text,
        true,
        String.is_substring(poly_text, ~substring="polymorphic type")
        && String.is_substring(poly_text, ~substring="typfun"),
      );
      /* Check the embedded examples for layout and static errors. */
      let check_examples = (src: string, pred: Info.t => bool) => {
        let info = find_info(src, pred);
        switch (doc_of(~docs, info)) {
        | None => Alcotest.fail("expected ExplainThis doc for " ++ src)
        | Some(d) =>
          List.iter(
            d.form.examples,
            ~f=(ex: Web.ExplainThisForm.example) => {
              /* About what the panel shows without scrolling: it is 400px
                 wide, some 60px of them padding, and a character of the
                 code font 10.4px. */
              let fits = line => String.length(line) <= 34;
              Alcotest.(check(list(string)))(
                "example has no line wider than the panel: " ++ ex.message,
                [],
                Printer.of_segment(~holes="?", Lazy.force(ex.term))
                |> String.split_lines
                |> List.map(~f=String.rstrip)
                |> List.filter(~f=line => !fits(line)),
              );
              let exp = MakeTerm.go(Lazy.force(ex.term)).term;
              let info_map = statics(exp);
              let error_count =
                Id.Map.fold(
                  info_map, ~init=0, ~f=(~key as _, ~data as i, acc) =>
                  Info.is_error(i) ? acc + 1 : acc
                );
              Alcotest.(check(int))(
                "example has 0 static errors: " ++ ex.message,
                0,
                error_count,
              );
            },
          )
        };
      };
      check_examples(
        "module M : {type T = Int; let x : T} = {type T = Int; let x = 1} in M",
        fun
        | InfoSig({ cls: Sig(SigType), _ }) => true
        | _ => false,
      );
      check_examples(
        "typfun a -> fun x : a -> x",
        fun
        | InfoExp({ user_term: { term: TypFun(_), _ }, _ }) => true
        /* Only the `typfun` is sought. */
        | _ => false,
      );
      check_examples(
        "typfun a, b -> fun (x, y) : (a, b) -> (y, x)",
        fun
        | InfoExp({ user_term: { term: TypFun(_), _ }, _ }) => true
        /* Only the `typfun` is sought. */
        | _ => false,
      );
      check_examples(
        "type F = abs a -> [a] in 1",
        fun
        | InfoTyp({ user_term, _ }) =>
          switch (Typ.written_term(user_term)) {
          | TypAbs(_) => true
          | _ => false
          }
        /* Only the `abs` type is sought. */
        | _ => false,
      );
      check_examples(
        "type T(a, b) = (a, b) in let x : T(Int, Bool) = (1, true) in x",
        fun
        | InfoExp({ user_term: { term: TyAlias(_), _ }, _ }) => true
        /* Only the type alias expression is sought. */
        | _ => false,
      );
      List.iter(
        ["let x : T(Int) = 1 in x", "let x : T(Int, Int) = 1 in x"], ~f=src =>
        check_examples(
          src,
          fun
          | InfoTyp({ user_term, _ }) =>
            switch (Typ.written_term(user_term)) {
            | TypParamAp(_) => true
            | _ => false
            }
          /* Only the type application is sought. */
          | _ => false,
        )
      );
      let is_rec: Info.t => bool =
        fun
        | InfoTyp({ user_term, _ }) =>
          switch (Typ.written_term(user_term)) {
          | Rec(_) => true
          | _ => false
          }
        /* Only the `rec` type is sought. */
        | _ => false;
      let rec_type = "type P = rec P -> + Z + S(P) in 1";
      let rec_function = "type T = rec R -> abs a -> + Leaf + Branch(R(a)) in 1";
      check_examples(rec_type, is_rec);
      check_examples(rec_function, is_rec);
      let example_ids = src =>
        switch (doc_of(~docs, find_info(src, is_rec))) {
        | None => Alcotest.fail("expected ExplainThis doc for " ++ src)
        | Some(d) =>
          List.map(d.form.examples, ~f=(ex: Web.ExplainThisForm.example) =>
            Web.ExplainThisForm.show_example_id(ex.sub_id)
          )
        };
      Alcotest.(check(list(string)))(
        "a recursive type has the Peano example",
        ["RecTyp"],
        example_ids(rec_type),
      );
      Alcotest.(check(list(string)))(
        "a recursive type function is shown written both ways",
        ["RecTypFunction"],
        example_ids(rec_function),
      );
      check_examples(
        "type T(a, b) = (a, b) in type U = T(Int, _) in 1",
        fun
        | InfoTyp({ user_term, _ }) =>
          switch (Typ.written_term(user_term)) {
          | TypParamAp(_) => true
          | _ => false
          }
        /* Only the application with a deferred argument is sought. */
        | _ => false,
      );
    },
  );

/* A capitalized name is parsed as a constructor; when its newest binding is
   a module, it is documented as the variable it is. */
let capitalized_reference_case =
  Alcotest.test_case(
    "a module reference is a variable, a constructor stays one", `Quick, () =>
    List.iter(
      ~f=
        ((src, expected)) =>
          Alcotest.check(
            Alcotest.bool,
            src ++ " documents M as " ++ expected,
            true,
            List.mem(
              String.split_lines(doc_fingerprint(src)),
              "M => " ++ expected ++ " colorings=[]",
              ~equal=String.equal,
            ),
          ),
      [
        ("module M = { let x = 1 } in M", "VarExp"),
        ("type C = + M in module M = { let x = 1 } in M", "VarExp"),
        ("type C = + M in M", "CtrExp"),
        ("module M = { let x = 1 } in type C = + M in M", "CtrExp"),
      ],
    )
  );

/* `narrow_color_map` keeps one id's entry (or none, for an absent id) when
   the highlight setting names one, and harvests nothing when highlighting is
   off or the sidebar is collapsed. */
let narrow_with = (~highlight, ~sidebar_show) => {
  let settings = Web.Settings.Model.init;
  let globals =
    Web.Globals.Model.init(
      ~settings={
        ...settings,
        explainThis: {
          ...settings.explainThis,
          highlight,
        },
        sidebar:
          Web.SidebarModel.Settings.set_current(
            ~mode=Scratch,
            {
              panel: LanguageDocumentation,
              show: sidebar_show,
            },
            settings.sidebar,
          ),
      },
      (),
    );
  let id_a = Id.mk_str("a");
  let id_b = Id.mk_str("b");
  let harvested = ref(false);
  let result =
    ET.narrow_color_map(
      ~globals,
      ~mode=Scratch,
      ~tutorial_reference_available=false,
      () => {
        harvested := true;
        Id.Map.of_alist_exn([(id_a, "red"), (id_b, "blue")]);
      },
    );
  (
    harvested^,
    Option.map(result, ~f=map =>
      Id.Map.to_alist(map)
      |> List.map(~f=((id, c)) => (Id.equal(id, id_a) ? "a" : "b", c))
      |> List.sort(~compare=Poly.compare)
    ),
  );
};

let narrow_result =
  Alcotest.(pair(bool, option(list(pair(string, string)))));

let narrow_color_map_tests = [
  Alcotest.test_case(
    "narrow_color_map One(id) keeps only that entry", `Quick, () =>
    Alcotest.check(
      narrow_result,
      "result",
      (true, Some([("b", "blue")])),
      narrow_with(~highlight=One(Id.mk_str("b")), ~sidebar_show=true),
    )
  ),
  Alcotest.test_case(
    "narrow_color_map One(absent id) is an empty map", `Quick, () =>
    Alcotest.check(
      narrow_result,
      "result",
      (true, Some([])),
      narrow_with(~highlight=One(Id.mk_str("zzz")), ~sidebar_show=true),
    )
  ),
  Alcotest.test_case("narrow_color_map All keeps every entry", `Quick, () =>
    Alcotest.check(
      narrow_result,
      "result",
      (true, Some([("a", "red"), ("b", "blue")])),
      narrow_with(~highlight=All, ~sidebar_show=true),
    )
  ),
  Alcotest.test_case(
    "narrow_color_map does not harvest when off or collapsed",
    `Quick,
    () => {
      Alcotest.check(
        narrow_result,
        "no highlight",
        (false, None),
        narrow_with(~highlight=NoHighlight, ~sidebar_show=true),
      );
      Alcotest.check(
        narrow_result,
        "sidebar collapsed",
        (false, None),
        narrow_with(~highlight=All, ~sidebar_show=false),
      );
    },
  ),
];

/* 2254/F156: the parentheses of a binder explain what they hold. */
let parenthesized_binders = () =>
  List.iter(
    [
      "typfun (a, b) -> 0",
      "typfun ((a, b)) -> 0",
      "typfun (a) -> 0",
      "type T = abs (a, b) -> a in 0",
    ],
    ~f=src => {
      let term =
        switch (Haz3lcore.Parser.to_term(src, ~root=Exp)) {
        | Some(e) => e
        | None => Alcotest.fail("Failed to parse: " ++ src)
        };
      let info_map = statics(term);
      let form = info =>
        doc_of(~docs, info)
        |> Option.map(~f=(d: ET.doc) =>
             Web.ExplainThisForm.show_form_id(d.form.id)
           );
      let parens =
        Id.Map.data(info_map)
        |> List.filter_map(~f=(info: Info.t) =>
             switch (info) {
             | InfoTPat({ user_term: { term: Parens(inner), _ }, _ }) =>
               Some((info, inner))
             /* Only parenthesized type patterns are sought. */
             | _ => None
             }
           );
      Alcotest.(check(bool))(
        src ++ ": has a parenthesized binder",
        false,
        List.is_empty(parens),
      );
      List.iter(
        parens,
        ~f=((info, inner)) => {
          Alcotest.(check(bool))(
            src ++ ": documented",
            true,
            Option.is_some(form(info)),
          );
          Alcotest.(check(option(string)))(
            src ++ ": as what it holds",
            Option.bind(Id.Map.find(info_map, TPat.rep_id(inner)), ~f=form),
            form(info),
          );
        },
      );
    },
  );

/* An implicitly quantified annotation is explained as it is written: what
   the explanation highlights is in the program (2955/F18). */
let implicit_poly_annotation = () => {
  let info_map = info_map_of("let id : a -> a = fun x -> x in id");
  let colorings =
    Id.Map.data(info_map)
    |> List.concat_map(~f=(info: Info.t) =>
         switch (info) {
         | InfoPat({ user_term: { term: Asc(_, _), _ }, _ }) =>
           List.concat_map(swept_docs(info), ~f=(d: ET.doc) => d.colorings)
         /* only the annotated pattern's explanation is asked for */
         | _ => []
         }
       );
  Alcotest.(check(list(string)))(
    "highlights",
    ["a -> a", "id"],
    List.map(colorings, ~f=((_, id)) => canonical_id(info_map, id))
    |> List.sort(~compare=String.compare),
  );
};

/* The head of `type T(a) = …` may be in parentheses, and is explained as the
   same declaration. */
let parenthesized_alias_head = () => {
  let form = src => {
    let term =
      switch (Haz3lcore.Parser.to_term(src, ~root=Exp)) {
      | Some(e) => e
      | None => Alcotest.fail("Failed to parse: " ++ src)
      };
    Id.Map.find(statics(term), Exp.rep_id(term))
    |> Option.bind(~f=doc_of(~docs))
    |> Option.map(~f=(d: ET.doc) =>
         Web.ExplainThisForm.show_form_id(d.form.id)
       );
  };
  let explains = (expected, src) =>
    Alcotest.(check(option(string)))(src, form(expected), form(src));
  explains("type T(a) = [a] in 1", "type (T(a)) = [a] in 1");
  explains("type T = Int in 1", "type (T) = Int in 1");
  Alcotest.(check(bool))(
    "a parameterized declaration has an explanation of its own",
    false,
    Option.equal(
      String.equal,
      form("type T(a) = [a] in 1"),
      form("type T = Int in 1"),
    ),
  );
};

/* A labeled entry's `=` belongs to the term whose entries it is in (a
   tuple, or a partial application's arguments), so the indicated tile
   decides whether the cursor gets the labeled-entry doc or that term's. */
let labeled_entry_group =
    (
      ~src: string,
      ~entries_of: Exp.term => option(list(TupleEntry.t(Exp.t))),
      ~indicate: list(Id.t) => option(Id.t),
    )
    : string => {
  let info_map = info_map_of(src);
  let tuple =
    Id.Map.fold(info_map, ~init=None, ~f=(~key as _, ~data as info, acc) =>
      switch (acc, info) {
      | (None, Info.InfoExp({ user_term: { term, _ }, _ })) =>
        entries_of(term) |> Option.map(~f=entries => (info, entries))
      | _ => acc
      }
    );
  switch (tuple) {
  | None => Alcotest.fail("no info for a term with entries")
  | Some((info, entries)) =>
    switch (
      ET.decide(
        ~docs,
        ~indicated=indicate(TupleEntry.eq_ids(entries)),
        ~projector=None,
        Some(info),
      )
    ) {
    | ET.Doc(d) => Web.ExplainThisForm.show_group_id(d.group.id)
    | ET.NoDoc
    | ET.Prose(_)
    | ET.Markdown(_)
    | ET.DrvSyntax(_)
    | ET.Projected(_) => Alcotest.fail("no doc for the tuple")
    }
  };
};

/* The doc at the first `=` of the one info whose term [entries_of] finds
   entries in, and the doc away from any `=` */
let eq_docs =
    (~src: string, ~entries_of: Info.t => option((list(Id.t), Info.t)))
    : (string, string) => {
  let found =
    Id.Map.fold(info_map_of(src), ~init=None, ~f=(~key as _, ~data, acc) =>
      switch (acc) {
      | None => entries_of(data)
      | Some(_) => acc
      }
    );
  switch (found) {
  | None => Alcotest.fail("no info with entries")
  | Some((eq_ids, info)) =>
    let group = indicated =>
      switch (ET.decide(~docs, ~indicated, ~projector=None, Some(info))) {
      | ET.Doc(d) => Web.ExplainThisForm.show_group_id(d.group.id)
      | ET.NoDoc
      | ET.Prose(_)
      | ET.Markdown(_)
      | ET.DrvSyntax(_)
      | ET.Projected(_) => Alcotest.fail("no doc")
      };
    (group(List.hd(eq_ids)), group(None));
  };
};

let labeled_pat_and_typ_docs = () => {
  Alcotest.(check(pair(string, string)))(
    "a tuple pattern's `=` explains its labeled entry",
    ("LabeledPat", "Tuple2Pat"),
    eq_docs(~src="fun (a=x, b=y) -> x", ~entries_of=info =>
      switch (info) {
      | InfoPat({ user_term: { term: Tuple(entries), _ }, _ }) =>
        Some((TupleEntry.eq_ids(entries), info))
      | _ => None
      }
    ),
  );
  Alcotest.(check(pair(string, string)))(
    "a product type's `=` explains its labeled entry",
    ("LabeledTyp", "Tuple2Typ"),
    eq_docs(~src="let x : (a=Int, b=Int) = ? in x", ~entries_of=info =>
      switch (info) {
      | InfoTyp({ user_term, _ }) =>
        switch (Typ.written_term(user_term)) {
        | Prod(entries) => Some((TupleEntry.eq_ids(entries), info))
        | _ => None
        }
      | _ => None
      }
    ),
  );
};

let labeled_entry_docs = () => {
  let tuple =
    labeled_entry_group(
      ~src="(a=1, b=2)",
      ~entries_of=
        fun
        | Tuple(entries) => Some(entries)
        | _ => None,
    );
  Alcotest.(check(string))(
    "the second `=` explains its labeled entry",
    "LabeledExp",
    tuple(~indicate=ids => List.nth(ids, 1)),
  );
  Alcotest.(check(string))(
    "a comma explains the tuple",
    "Tuple2Exp",
    tuple(~indicate=_ => None),
  );
  let partial_ap =
    labeled_entry_group(
      ~src="let g = fun (x : Int, y : Int) -> x + y in g(x=1, _)",
      ~entries_of=
        fun
        | DeferredAp(_, entries) => Some(entries)
        | _ => None,
    );
  Alcotest.(check(string))(
    "a partial application's `=` explains its labeled argument",
    "LabeledExp",
    partial_ap(~indicate=ids => List.hd(ids)),
  );
  Alcotest.(check(string))(
    "elsewhere it explains the partial application",
    "DeferredApExp",
    partial_ap(~indicate=_ => None),
  ); /* A singleton's `=` is its only tile, so it explains its entry */
  Alcotest.(check(string))(
    "a singleton tuple explains its labeled entry",
    "LabeledExp",
    labeled_entry_group(
      ~src="(a=1)",
      ~entries_of=
        fun
        | Tuple(entries) => Some(entries)
        | _ => None,
      ~indicate=_ =>
      None
    ),
  );
  /* A partial application's parentheses are its own tiles, so only its
     `=` explains a singleton argument */
  let singleton_ap =
    labeled_entry_group(
      ~src="let g = fun (x : Int) -> x in g(x=_)",
      ~entries_of=
        fun
        | DeferredAp(_, entries) => Some(entries)
        | _ => None,
    );
  Alcotest.(check(string))(
    "a singleton partial application's `=` explains its labeled argument",
    "LabeledExp",
    singleton_ap(~indicate=ids => List.hd(ids)),
  );
  Alcotest.(check(string))(
    "elsewhere it explains the singleton partial application",
    "DeferredApExp",
    singleton_ap(~indicate=_ => None),
  );
};

/* Read the actual expander under the let pattern at the current font size. */
let arrow_style = (col_width, row_height) => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  let exp = AtOnce.exp("let x = 1 in x");
  let cursor = Some(Id.Map.find_exn(statics(exp), Exp.rep_id(exp)));
  let live = {
    ...globals.live,
    font_metrics: {
      col_width,
      row_height,
    },
  };
  let sidebar =
    ET.view(
      ~globals={
        ...globals,
        live,
      },
      ~inject=_ => Ui_effect.Ignore,
      ~explainThisModel=docs,
      {
        cursor,
        deduction: None,
        indicated: None,
        projector: None,
      },
    );
  switch (
    sidebar
    |> H.unsafe_convert_exn
    |> H.select_first_exn(~selector=".expandable-target .arrow")
  ) {
  | Element({ attributes, _ }) =>
    List.Assoc.find_exn(attributes, "style", ~equal=String.equal)
  | Text(_)
  | Widget => Alcotest.fail("expected the expand arrow")
  };
};

let expand_arrow_fits_one_column = () => {
  let check = (width, height, half) => {
    let style = arrow_style(width, height);
    let has = declaration =>
      Alcotest.(check(bool))(
        declaration ++ " in " ++ style,
        true,
        String.is_substring(style, ~substring=declaration),
      );
    has("border-style: solid solid none;");
    has(Printf.sprintf("top: %fpx;", height));
    List.iter(["left", "right", "top"], ~f=side =>
      has(Printf.sprintf("border-%s-width: %fpx;", side, half))
    );
  };
  check(9., 20., 4.5);
  check(12., 24., 6.);
};

/* An explanation spells a float as the editor does, so a small one isn't
   rounded to another float. */
let float_spelling = () =>
  List.iter(
    [
      "case 1.0 | 0.0000172 => 1 | _ => 2 end",
      "fun 0.0000172 -> 1",
      "let 0.0000172 = 1.0 in 1",
    ],
    ~f=src => {
      let explanations =
        info_map_of(src)
        |> Id.Map.data
        |> List.concat_map(~f=swept_docs)
        |> List.map(~f=(d: ET.doc) => d.explanation)
        |> List.filter(~f=String.is_substring(~substring="`0.0"));
      Alcotest.(check(bool))(
        src ++ " has an explanation naming the float",
        false,
        List.is_empty(explanations),
      );
      List.iter(explanations, ~f=explanation =>
        Alcotest.(check(bool))(
          explanation,
          true,
          String.is_substring(explanation, ~substring="`0.0000172`"),
        )
      );
    },
  );

let tests = (
  "ExplainThis",
  explanations
  @ narrow_color_map_tests
  @ [
    Alcotest.test_case(
      "member explanations cover a projection from a signature",
      `Quick,
      () => {
        let src = "type S = { type T = Int } in let x : S..T = 1 in x";
        let docs =
          info_map_of(src) |> Id.Map.data |> List.concat_map(~f=swept_docs);
        let doc =
          List.find_exn(docs, ~f=(d: ET.doc) =>
            switch (d.group.id) {
            | ModuleMember => true
            | _ => false
            }
          );
        Alcotest.(
          check(
            bool,
            doc.explanation,
            true,
            String.is_substring(doc.explanation, ~substring="signature"),
          )
        );
      },
    ),
    Alcotest.test_case(
      "The enclosing form links the fold and leaves out the hidden variable",
      `Quick,
      () =>
      List.iter(
        [
          ("fun ^^fold(x) -> x", "FunctionExp", "^^fold(x),x"),
          ("let ^^fold(x) = 1 in x", "LetExp", "1,^^fold(x)"),
        ],
        ~f=((src, form, links)) => {
          let docs = doc_fingerprint(src);
          Alcotest.(check(bool))(
            docs,
            true,
            String.is_substring(
              docs,
              ~substring="(" ++ form ++ " Base) colorings=[" ++ links ++ "]",
            )
            && !String.is_substring(docs, ~substring="(" ++ form ++ " Var)"),
          );
        },
      )
    ),
  ]
  @ qcheck_explainthis_does_not_crash
  @ [
    Alcotest.test_case("a function with a label pattern", `Quick, () =>
      Alcotest.(check(bool))(
        "function",
        true,
        String.is_substring(
          doc_fingerprint("fun `x` -> 0"),
          ~substring="(FunctionExp Base)",
        ),
      )
    ),
    Alcotest.test_case("a let with a label pattern", `Quick, () =>
      Alcotest.(check(bool))(
        "let",
        true,
        String.is_substring(
          doc_fingerprint("let `x` = 0 in 0"),
          ~substring="(LetExp Base)",
        ),
      )
    ),
    Alcotest.test_case(
      "equal supplied arguments have different sites",
      `Quick,
      () => {
        let e = AtOnce.exp("f(1, _, 1)");
        let id = Exp.rep_id(e);
        let info = Id.Map.find_exn(statics(e), id);
        switch (e.term) {
        | DeferredAp(fn, args) =>
          let decision =
            ET.decide(
              ~docs,
              ~indicated=Some(id),
              ~projector=None,
              Some(info),
            );
          Alcotest.(check(bool))(
            "partial_call",
            true,
            partial_call(
              fn,
              args,
              decision,
              fst(ET.color_map_of(~globals, decision)),
            ),
          );
        /* The fixed test expression parses as a partial application. */
        | _ => Alcotest.fail("expected a partial application")
        };
      },
    ),
    Alcotest.test_case(
      "a folded type has its own explanation",
      `Quick,
      () => {
        let check_fold = (label, info) => {
          let decision =
            ET.decide(~docs, ~indicated=None, ~projector=None, Some(info));
          Alcotest.(check(bool))(
            label ++ " describes the fold",
            true,
            switch (decision) {
            | Projected(Fold, msg) =>
              String.is_substring(msg, ~substring="fold hides a type")
            | NoDoc
            | Prose(_)
            | Projected(_)
            | Markdown(_)
            | DrvSyntax(_)
            | Doc(_) => false
            },
          );
          Alcotest.(check(int))(
            label ++ " links no hidden sub-terms",
            0,
            Id.Map.length(fst(ET.color_map_of(~globals, decision))),
          );
        };
        let folded =
          statics(AtOnce.exp("0 : ^^fold(Int)"))
          |> Id.Map.data
          |> List.filter(~f=info =>
               switch (info) {
               | Info.InfoTyp({ user_term, _ }) =>
                 switch (Typ.written_term(user_term)) {
                 | Projector(_) => true
                 | _ => false
                 }
               /* Only folded type infos are sought. */
               | _ => false
               }
             );
        Alcotest.(check(int))("one folded type", 1, List.length(folded));
        check_fold("fold", List.hd_exn(folded));
        let wrapped =
          statics(AtOnce.exp("0 : (^^fold(Int -> Bool))"))
          |> Id.Map.data
          |> List.filter(~f=info =>
               switch (info) {
               | Info.InfoTyp({ user_term, _ }) =>
                 switch (Typ.written_term(user_term)) {
                 | Parens(_) => true
                 | _ => false
                 }
               /* Only the enclosing parens around the fold are sought. */
               | _ => false
               }
             );
        Alcotest.(check(int))(
          "one parenthesized folded type",
          1,
          List.length(wrapped),
        );
        check_fold("parenthesized fold", List.hd_exn(wrapped));
      },
    ),
    Alcotest.test_case(
      "a parenthesized binder is explained as what it holds",
      `Quick,
      parenthesized_binders,
    ),
    Alcotest.test_case(
      "a parenthesized alias head is explained as without parentheses",
      `Quick,
      parenthesized_alias_head,
    ),
    Alcotest.test_case("negation labels re-kind by class", `Quick, () =>
      negation_labels()
    ),
    Alcotest.test_case(
      "an implicitly quantified annotation is highlighted (2955/F18)",
      `Quick,
      implicit_poly_annotation,
    ),
    Alcotest.test_case(
      "ExplainThis.decide picks the indicated labeled entry",
      `Quick,
      labeled_entry_docs,
    ),
    Alcotest.test_case(
      "A tuple pattern's or product type's = explains its labeled entry",
      `Quick,
      labeled_pat_and_typ_docs,
    ),
    Alcotest.test_case(
      "expand arrow fits one column",
      `Quick,
      expand_arrow_fits_one_column,
    ),
    Alcotest.test_case("explanations spell floats in full", `Quick, () =>
      float_spelling()
    ),
    coverage_case,
    pairing_case,
    parameterized_types_vdom_case,
    capitalized_reference_case,
    invalid_type_name,
    module_name_docs,
    signature_module_item,
    ...type_name_cases @ List.map(~f=golden_case, corpus),
  ],
);

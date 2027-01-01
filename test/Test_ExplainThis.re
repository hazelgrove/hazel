open Haz3lcore;
open Language;

module ET = Web.ExplainThis;
module H = Virtual_dom_test_helpers.Node_helpers;

let globals = Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());
let docs = Web.ExplainThisModel.init;

let inspector_text = node => {
  node
  |> H.inner_text
  |> String.split_on_chars(~on=[' ', '\n'])
  |> List.filter(~f=word => !String.is_empty(word))
  |> String.concat(~sep=" ");
};

/* The words that a view shows */
let words_of = (view: Virtual_dom.Vdom.Node.t): string =>
  view
  |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
  |> inspector_text;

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
      inject_global: action =>
        Ui_effect.of_sync_fun(() => actions := [action, ...actions^], ()),
    };
  let (nodes, _) = ET.mk_translation(~globals, ~inject=_ => (), explanation);
  let view = Virtual_dom.Vdom.Node.div(nodes) |> H.unsafe_convert_exn;
  H.select(view, ~selector=".clickable")
  |> List.map(~f=link => {
       actions := [];
       H.User_actions.click_on(link);
       switch (actions^) {
       | [
           Web.Globals.Action.JumpToTile(id),
           Set(ExplainThis(SetHighlight(Clear))),
         ] => (
           H.inner_text(link),
           id,
         )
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

/* The body placeholder and the rendered explanation point to the same body. */
let links_body = (body_id, d: ET.doc) => {
  let slot = Piece.id(List.last_exn(d.form.syntactic_form));
  let paired =
    List.filter_map(d.colorings, ~f=((piece, id)) =>
      Id.equal(piece, slot) ? Some(id) : None
    );
  List.equal(Id.equal, paired, [body_id])
  && Id.Map.mem(fst(ET.color_map_of(~globals, Doc(d))), body_id);
};

/* The scope sentence itself must point to the name bound by statics. */
let links_function_name = (pat, d: ET.doc) => {
  let function_group =
    Poly.equal(d.group.id, Web.ExplainThisForm.LetExp(ApFunc));
  let mentions = substring => String.is_substring(d.explanation, ~substring);
  switch (SugaredLet.detect(pat)) {
  | None => !function_group && !mentions("The [*function*]")
  | Some((head, _, _)) =>
    function_group
    && mentions(
         "The [*function*](" ++ Id.to_string(Pat.rep_id(head)) ++ ")",
       )
    && !mentions("Any variables bound")
  };
};

/* At the most specific level, every value argument is paired and linked. */
let shows_arguments = (args, d: ET.doc) => {
  let colors = fst(ET.color_map_of(~globals, Doc(d)));
  let expected = List.map(args, ~f=Pat.rep_id);
  let actual =
    List.filter_map(d.colorings, ~f=((_, id)) =>
      List.mem(expected, id, ~equal=Id.equal) ? Some(id) : None
    );
  List.equal(Id.equal, expected, actual)
  && List.for_all(expected, ~f=Id.Map.mem(colors));
};

/* Check the let at the same time as its per-program fingerprint. */
let check_let_level = (info: Info.t, d: ET.doc) =>
  switch (info) {
  | InfoExp({ user_term: { term: Let(pat, _, body), _ }, _ }) =>
    let form = Web.ExplainThisForm.show_form_id(d.form.id);
    Alcotest.(check(bool))(
      form ++ " links the body",
      true,
      links_body(Exp.rep_id(body), d),
    );
    Alcotest.(check(bool))(
      form ++ " describes the function binding",
      true,
      links_function_name(pat, d),
    );
  | _ => ()
  };

let fingerprint_of_info = (info_map, info: Info.t): list(string) =>
  switch (swept_docs(info)) {
  | [] => ["(no group doc)"]
  | ds =>
    List.iter(ds, ~f=check_let_level(info));
    List.map(~f=render_doc(info_map), ds);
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
  ("let-wild", "let _ = 1 in 2"),
  ("let-tuple3", "let (a, b, c) = (1, 2, 3) in a"),
  ("let-tuple4", "let (a, b, c, d) = (1, 2, 3, 4) in a"),
  ("let-listlit", "let [a, b] = [1, 2] in a"),
  ("let-conap", "type T = None + Some(Int) in let Some(a) = Some(2) in a"),
  ("let-curried-ap", "let add(x)(y) = x + y in add(3)(4)"),
  /* Patterns that bind nothing: holes, literals, `()`, `[]` and nullary
     constructors. Each has its own let group, and each of those must still link
     the body at every level. */
  ("let-emptyhole", "let ? = 1 in 2"),
  ("let-multihole", "let 1 2 = 1 in 2"),
  ("let-int", "let 1 = 1 in 2"),
  ("let-float", "let 1.5 = 1.5 in 2"),
  ("let-bool", "let true = true in 2"),
  ("let-string", "let \"a\" = \"a\" in 2"),
  ("let-triv", "let () = () in 2"),
  ("let-listnil", "let [] = [] in 2"),
  ("let-ctr", "type T = A + B in let A = A in 2"),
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
let x = 1 in x => (LetExp Base) colorings=[1,x,x]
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
let (a, b) = (1, 2) in a => (LetExp Base) colorings=[(1, 2),(a, b),a]
let (a, b) = (1, 2) in a => (LetExp Tuple) colorings=[(1, 2),(a, b),a]
let (a, b) = (1, 2) in a => (LetExp Tuple2) colorings=[(1, 2),a,a,b]|},
  ),
  (
    "let-cons",
    {|1 => IntExp colorings=[]
[1] => ListExp colorings=[]
h => VarExp colorings=[]
h => VarPat colorings=[]
h:: t => ConsPat colorings=[h,t]
let h:: t = [1] in h => (LetExp Base) colorings=[[1],h,h:: t]
let h:: t = [1] in h => (LetExp ListCons) colorings=[[1],h,h,t]
t => VarPat colorings=[]|},
  ),
  (
    "let-wild",
    {|1 => IntExp colorings=[]
2 => IntExp colorings=[]
_ => WildPat colorings=[]
let _ = 1 in 2 => (LetExp Base) colorings=[1,2,_]
let _ = 1 in 2 => (LetExp Wild) colorings=[1,2]|},
  ),
  (
    "let-tuple3",
    {|(1, 2, 3) => Tuple3Exp colorings=[1,2,3]
(1, 2, 3) => TupleExp colorings=[]
(a, b, c) => Tuple3Pat colorings=[a,b,c]
(a, b, c) => TuplePat colorings=[]
1 => IntExp colorings=[]
2 => IntExp colorings=[]
3 => IntExp colorings=[]
a => VarExp colorings=[]
a => VarPat colorings=[]
b => VarPat colorings=[]
c => VarPat colorings=[]
let (a, b, c) = (1, 2, 3) in a => (LetExp Base) colorings=[(1, 2, 3),(a, b, c),a]
let (a, b, c) = (1, 2, 3) in a => (LetExp Tuple) colorings=[(1, 2, 3),(a, b, c),a]
let (a, b, c) = (1, 2, 3) in a => (LetExp Tuple3) colorings=[(1, 2, 3),a,a,b,c]|},
  ),
  (
    "let-tuple4",
    {|(1, 2, 3, 4) => TupleExp colorings=[]
(a, b, c, d) => TuplePat colorings=[]
1 => IntExp colorings=[]
2 => IntExp colorings=[]
3 => IntExp colorings=[]
4 => IntExp colorings=[]
a => VarExp colorings=[]
a => VarPat colorings=[]
b => VarPat colorings=[]
c => VarPat colorings=[]
d => VarPat colorings=[]
let (a, b, c, d) = (1, 2, 3, 4) in a => (LetExp Base) colorings=[(1, 2, 3, 4),(a, b, c, d),a]
let (a, b, c, d) = (1, 2, 3, 4) in a => (LetExp Tuple) colorings=[(1, 2, 3, 4),(a, b, c, d),a]|},
  ),
  (
    "let-listlit",
    {|1 => IntExp colorings=[]
2 => IntExp colorings=[]
[1, 2] => ListExp colorings=[]
[a, b] => ListLitPat colorings=[]
a => VarExp colorings=[]
a => VarPat colorings=[]
b => VarPat colorings=[]
let [a, b] = [1, 2] in a => (LetExp Base) colorings=[[1, 2],[a, b],a]
let [a, b] = [1, 2] in a => (LetExp ListLit) colorings=[[1, 2],[a, b],a]|},
  ),
  (
    "let-conap",
    {|2 => IntExp colorings=[]
Int => IntTyp colorings=[]
None + Some(Int) => LabelledSumTyp colorings=[]
None => SumTypNullaryConstructorDef colorings=[]
Some => CtrExp colorings=[]
Some => CtrPat colorings=[]
Some => SumTypNullaryConstructorDef colorings=[]
Some(2) => ConApExp colorings=[2,Some]
Some(a) => ApConsPat colorings=[Some,a]
T => VarTPat colorings=[]
a => VarExp colorings=[]
a => VarPat colorings=[]
let Some(a) = Some(2) in a => (LetExp ApCons) colorings=[Some,Some(2),a,a]
let Some(a) = Some(2) in a => (LetExp Base) colorings=[Some(2),Some(a),a]
type T = None + Some(Int) in let Some(a) = Some(2) in a => TyAliasExp colorings=[None + Some(Int),T]|},
  ),
  (
    "let-curried-ap",
    {|3 => IntExp colorings=[]
4 => IntExp colorings=[]
add => VarExp colorings=[]
add => VarPat colorings=[]
add(3) => FunApExp colorings=[3,add]
add(3)(4) => FunApExp colorings=[4,add(3)]
add(x) => ApFuncPat colorings=[add,x]
add(x)(y) => ApFuncPat colorings=[add,x,y]
fun x -> fun y -> x + y => (FunctionExp Base) colorings=[fun y -> x + y,x]
fun x -> fun y -> x + y => (FunctionExp Var) colorings=[fun y -> x + y,x]
fun y -> x + y => (FunctionExp Base) colorings=[x + y,y]
fun y -> x + y => (FunctionExp Var) colorings=[x + y,y]
let add(x)(y) = x + y in add(3)(4) => (LetExp ApFunc) colorings=[add,add(3)(4),x,x + y,y]
let add(x)(y) = x + y in add(3)(4) => (LetExp Base) colorings=[add(3)(4),add(x)(y),x + y]
x + y => (BinOpExp (Int Plus)) colorings=[x,y]
x => VarExp colorings=[]
x => VarPat colorings=[]
y => VarExp colorings=[]
y => VarPat colorings=[]|},
  ),
  (
    "let-emptyhole",
    {|1 => IntExp colorings=[]
2 => IntExp colorings=[]
? => EmptyHolePat colorings=[]
let ? = 1 in 2 => (LetExp Base) colorings=[1,2,?]
let ? = 1 in 2 => (LetExp EmptyHole) colorings=[1,2,?]|},
  ),
  (
    "let-multihole",
    {|1  2 => MultiHolePat colorings=[]
1 => IntExp colorings=[]
1 => IntPat colorings=[]
2 => IntExp colorings=[]
2 => IntPat colorings=[]
let 1  2 = 1 in 2 => (LetExp Base) colorings=[1,1  2,2]
let 1  2 = 1 in 2 => (LetExp MultiHole) colorings=[1,1  2,2]|},
  ),
  (
    "let-int",
    {|1 => IntExp colorings=[]
1 => IntPat colorings=[]
2 => IntExp colorings=[]
let 1 = 1 in 2 => (LetExp Base) colorings=[1,1,2]
let 1 = 1 in 2 => (LetExp Int) colorings=[1,1,2]|},
  ),
  (
    "let-float",
    {|1.5 => FloatExp colorings=[]
1.5 => FloatPat colorings=[]
2 => IntExp colorings=[]
let 1.5 = 1.5 in 2 => (LetExp Base) colorings=[1.5,1.5,2]
let 1.5 = 1.5 in 2 => (LetExp Float) colorings=[1.5,1.5,2]|},
  ),
  (
    "let-bool",
    {|2 => IntExp colorings=[]
let true = true in 2 => (LetExp Base) colorings=[2,true,true]
let true = true in 2 => (LetExp Bool) colorings=[2,true,true]
true => BoolExp colorings=[]
true => BoolPat colorings=[]|},
  ),
  (
    "let-string",
    {|"a" => StrPat colorings=[]
"a" => StringExp colorings=[]
2 => IntExp colorings=[]
let "a" = "a" in 2 => (LetExp Base) colorings=["a","a",2]
let "a" = "a" in 2 => (LetExp String) colorings=["a","a",2]|},
  ),
  (
    "let-triv",
    {|() => TrivExp colorings=[]
() => TrivPat colorings=[]
2 => IntExp colorings=[]
let () = () in 2 => (LetExp Base) colorings=[(),(),2]
let () = () in 2 => (LetExp Triv) colorings=[(),(),2]|},
  ),
  (
    "let-listnil",
    {|2 => IntExp colorings=[]
[] => ListExp colorings=[]
[] => ListNilPat colorings=[]
let [] = [] in 2 => (LetExp Base) colorings=[2,[],[]]
let [] = [] in 2 => (LetExp ListNil) colorings=[2,[],[]]|},
  ),
  (
    "let-ctr",
    {|2 => IntExp colorings=[]
A + B => LabelledSumTyp colorings=[]
A => CtrExp colorings=[]
A => CtrPat colorings=[]
A => SumTypNullaryConstructorDef colorings=[]
B => SumTypNullaryConstructorDef colorings=[]
T => VarTPat colorings=[]
let A = A in 2 => (LetExp Base) colorings=[2,A,A]
let A = A in 2 => (LetExp Ctr) colorings=[2,A,A]
type T = A + B in let A = A in 2 => TyAliasExp colorings=[A + B,T]|},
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
let f:(Int -> Bool -> Int) = f in f => (LetExp Base) colorings=[f,f,f]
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
let x:Int = 1 in x => (LetExp Base) colorings=[1,x,x]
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
let f(x) = x * 2 in f(3) => (LetExp ApFunc) colorings=[f,f(3),x,x * 2]
let f(x) = x * 2 in f(3) => (LetExp Base) colorings=[f(3),f(x),x * 2]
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
let x:T(Int, Bool) = (1, true) in x => (LetExp Base) colorings=[(1, true),x,x]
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
let x:F(Int) = [1] in x => (LetExp Base) colorings=[[1],x,x]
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
let r:S(Int) = (true, 1) in r => (LetExp Base) colorings=[(true, 1),r,r]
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
let f:(poly a, b -> (a, b) -> a) = typfun a, b -> fun (x, _) -> x in f @< Int, Bool > => (LetExp Base) colorings=[f,f @< Int, Bool >,typfun a, b -> fun (x, _) -> x]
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
let a:: b:: c = [1, 2] in a => (LetExp Base) colorings=[[1, 2],a,a:: b:: c]
let a:: b:: c = [1, 2] in a => (LetExp ListCons) colorings=[[1, 2],a,a,b:: c]|},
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
let plus = fun (x, y) -> x + y in plus(1, _) => (LetExp Base) colorings=[fun (x, y) -> x + y,plus,plus(1, _)]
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
let (a, b, c, d) = ? in a => (LetExp Base) colorings=[(a, b, c, d),?,a]
let (a, b, c, d) = ? in a => (LetExp Tuple) colorings=[(a, b, c, d),?,a]|},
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
let y:M.P.T = M.x in y => (LetExp Base) colorings=[M.x,y,y]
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
let m:{ module P:{ type T = Int }; let x:Int } = { module P = { type T = Int }; let x = 1 } in m => (LetExp Base) colorings=[m,m,{ module P = { type T = Int }; let x = 1 }]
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
let a:P..x = 1 in a => (LetExp Base) colorings=[1,a,a]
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
/* These three slow checks share the whole sweep. In quick shards each
   would have to analyze the entire corpus on its own. */
let corpus_docs =
  lazy(
    corpus
    |> List.concat_map(~f=((_name, src)) => {
         let info_map = statics(AtOnce.exp(src));
         Id.Map.data(info_map)
         |> List.concat_map(~f=info =>
              List.map(swept_docs(info), ~f=d => (info_map, d))
            );
       })
  );

let over_corpus_docs =
    (f: (Id.Map.t(Info.t), ET.doc) => list('a)): list('a) =>
  Lazy.force(corpus_docs)
  |> List.concat_map(~f=((info_map, d)) => f(info_map, d));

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
  "(LetExp ApCons)",
  "(LetExp ApFunc)",
  "(LetExp Bool)",
  "(LetExp Ctr)",
  "(LetExp EmptyHole)",
  "(LetExp Float)",
  "(LetExp Int)",
  "(LetExp ListCons)",
  "(LetExp ListLit)",
  "(LetExp ListNil)",
  "(LetExp MultiHole)",
  "(LetExp String)",
  "(LetExp Triv)",
  "(LetExp Tuple)",
  "(LetExp Tuple2)",
  "(LetExp Tuple3)",
  "(LetExp Var)",
  "(LetExp Wild)",
  "(UnOpExp (Bool Not))",
  "ApConsPat",
  "ApFuncPat",
  "Arrow3Typ",
  "ArrowTyp",
  "AscExp",
  "BoolExp",
  "BoolPat",
  "BoolTyp",
  "CaseExp",
  "ConApExp",
  "Cons2Pat",
  "ConsExp",
  "ConsPat",
  "CtrExp",
  "CtrPat",
  "DeferralExp",
  "DeferralTyp",
  "DeferredApExp",
  "DeferredTypParamApTyp",
  "DotExp",
  "DotTyp",
  "EmptyHoleExp",
  "EmptyHolePat",
  "FloatExp",
  "FloatPat",
  "FunApExp",
  "IfExp",
  "IntExp",
  "IntPat",
  "IntTyp",
  "Label",
  "LabeledExp",
  "LabeledPat",
  "LabeledTyp",
  "LabelledSumTyp",
  "ListConcatExp",
  "ListExp",
  "ListLitPat",
  "ListNilPat",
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
  "MultiHolePat",
  "ParamTPat",
  "ParamTyAliasExp",
  "PipelineExp",
  "PolyTyp",
  "SeqExp",
  "SigLetDecl",
  "SigModuleDecl",
  "SigTyp",
  "SigTypeDecl",
  "StrPat",
  "StringExp",
  "SumTypNullaryConstructorDef",
  "TestExp",
  "TrivExp",
  "TrivPat",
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
   - SIntPat and (LetExp SInt): MakeTerm only ever builds Atom(Int) literal
     patterns from surface syntax, so the SInt pattern doc, and the let group
     dispatched on an SInt pattern, appear unreachable from the editor. */
let known_unreachable = [
  "(BinOpExp (SInt Plus))",
  "(BinOpExp (Nat Plus))",
  "(LetExp SInt)",
  "SIntPat",
];

let coverage_case =
  Alcotest.test_case(
    "group coverage",
    `Slow,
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
  Alcotest.test_case("colorings name the form's own pieces", `Slow, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "colorings referring to a piece outside the form",
      [],
      over_corpus_docs(stray_colorings)
      |> List.dedup_and_sort(~compare=Poly.compare),
    )
  );

/* Every piece in a form's syntactic form has a distinct piece ID. */
let syntactic_form_ids_are_distinct = (_info_map, d: ET.doc): list(string) => {
  let ids = Segment.ids(d.form.syntactic_form);
  let unique = List.dedup_and_sort(ids, ~compare=Id.compare);
  List.length(ids) == List.length(unique)
    ? []
    : [
      Web.ExplainThisForm.show_form_id(d.form.id)
      ++ " reuses a piece ID inside its syntactic_form",
    ];
};

/* Every user-term ID in a form's colorings is linked in its explanation so the
   syntactic form and explanation highlight the same subterms. */
let every_colored_term_is_linked = (info_map, d: ET.doc): list(string) => {
  /* The links of the text alone: the editor's colors can have terms that the
     explanation does not link. */
  let (_, (linked, _)) =
    ET.mk_translation(~globals, ~inject=_ => Ui_effect.Ignore, d.explanation);
  d.colorings
  |> List.filter(~f=((_sf_id, code_id)) => !Id.Map.mem(linked, code_id))
  |> List.map(~f=((_sf_id, code_id)) =>
       Web.ExplainThisForm.show_form_id(d.form.id)
       ++ " colors "
       ++ canonical_id(info_map, code_id)
       ++ " without linking it in the explanation"
     );
};

/* Every form in a multi-form group anchors a non-empty specificity menu entry
   on a piece inside its own syntactic form. */
let multi_form_groups_have_anchored_expanders =
    (_info_map, d: ET.doc): list(string) =>
  switch (d.group.forms, d.form.expandable_id) {
  | ([_], _) => []
  | (_, Some((anchor, [_, ..._])))
      when
        List.mem(Segment.ids(d.form.syntactic_form), anchor, ~equal=Id.equal) =>
    []
  | _ => [
      Web.ExplainThisForm.show_form_id(d.form.id)
      ++ " lacks an anchored menu option",
    ]
  };

let form_integrity_cases = [
  Alcotest.test_case(
    "form integrity (distinct piece IDs, linked colorings, anchored expanders)",
    `Slow,
    () => {
      let check_all = (info_map, d) =>
        syntactic_form_ids_are_distinct(info_map, d)
        @ every_colored_term_is_linked(info_map, d)
        @ multi_form_groups_have_anchored_expanders(info_map, d);
      Alcotest.(check(list(string)))(
        "form integrity violations",
        [],
        over_corpus_docs(check_all)
        |> List.dedup_and_sort(~compare=String.compare),
      );
    },
  ),
];

/* A label in either role keeps its quoted spelling on one label tile. */
let label_tile = name => {
  let displays = (g: Web.ExplainThisForm.group) =>
    switch (List.hd_exn(g.forms).syntactic_form) {
    | [Tile(t)] =>
      Sort.equal(Tile.mold(t).out, Label)
      && String.equal(
           Printer.of_segment(~holes="?", [Tile(t)]),
           Token.quote_label_when_necessary(Web.Example.abbreviate(name)),
         )
    | _ => false
    };
  displays(Web.LabelTerm.labels(name))
  && displays(Web.LabelTerm.module_member(name, ~what="member"));
};

/* The rendered code span preserves the whole string, including its quotes. */
let string_pattern = s => {
  let id = Id.mk_str("q");
  let shows = (g: Web.ExplainThisForm.group) => {
    let form = List.hd_exn(g.forms);
    let rendered =
      ET.mk_explanation(
        ~globals,
        ~inject=_ => Ui_effect.Ignore,
        g.id,
        form.id,
        form.explanation,
        docs,
      )
      |> fst
      |> H.unsafe_convert_exn;
    List.exists(
      H.select(rendered, ~selector=".code"),
      ~f=
        fun
        | H.Element({ children: [H.Text(text)], styles, _ }) =>
          String.equal(text, Token.string_quote(s))
          && (
            !String.mem(s, '\n')
            || List.mem(
                 styles,
                 ("white-space", "pre-wrap"),
                 ~equal=Poly.equal,
               )
          )
        /* A literal must occupy one uninterrupted code span. */
        | _ => false,
    );
  };
  shows(Web.TerminalPat.strlit(s))
  && shows(Web.FunctionExp.functions_str(~pat_id=id, ~body_id=id, ~s))
  && shows(Web.LetExp.lets_str(~def_id=id, ~pat_id=id, ~s, ~body_id=id));
};

let literal_laws = {
  let tokens = gen => QCheck.make(~print=Printf.sprintf("%S"), gen);
  QuickAndSlow.law(
    ~quick=60,
    ~count=500,
    "Labels display as one label tile",
    tokens(MenhirParser.AST.Label.gen),
    label_tile,
  )
  @ QuickAndSlow.law(
      ~quick=20,
      ~count=200,
      "Rendered patterns preserve string literals",
      tokens(MenhirParser.AST.gen_string_literal),
      string_pattern,
    );
};

/* Every specificity choice for a generated let must point to its body. */
let all_levels_link_body = (e: Exp.t) => {
  let info = Id.Map.find_exn(statics(e), Exp.rep_id(e));
  switch (info, swept_docs(info)) {
  | (
      InfoExp({ user_term: { term: Let(pat, _, body), _ }, _ }),
      [first, ..._] as levels,
    ) =>
    let args =
      switch (SugaredLet.detect(pat)) {
      | None => []
      | Some((_, params, _)) => SugaredLet.value_params(params)
      };
    shows_arguments(args, first)
    && List.length(levels) == List.length(first.group.forms)
    && List.for_all(levels, ~f=d =>
         links_body(Exp.rep_id(body), d) && links_function_name(pat, d)
       );
  | _ => false
  };
};

let let_programs = {
  open MenhirParser.AST;
  open QCheck.Gen;
  /* General patterns only apply constructors. A let header can also
     introduce a function with type or value parameters. */
  let pat = with_minimal_names(gen_pat_full(~size=4, ~fuel=4, ()));
  let typed = TypeParamsPat(VarPat("f"), VarTPat("a"));
  let header =
    oneof([
      return(typed),
      map(p => ApPat(EmptyHolePat, p), pat),
      map2(
        (p, q) =>
          ApPat(TypeParamsPat(ApPat(VarPat("f"), p), VarTPat("a")), q),
        pat,
        pat,
      ),
      map(p => ApPat(typed, p), pat),
      map2((p, q) => ApPat(ApPat(VarPat("f"), p), q), pat, pat),
    ]);
  QCheck_Util.core_exps(
    QCheck.make(
      map(
        p => Let(p, Var("d"), Var("b")),
        oneof_weighted([(4, pat), (1, header)]),
      ),
    ),
  );
};

let body_law =
  QuickAndSlow.law(
    ~quick=12,
    ~count=200,
    "Let levels link the body and respect function scope",
    let_programs,
    all_levels_link_body,
  );

let invalid_heads =
  Alcotest.test_case("invalid heads bind no function", `Quick, () =>
    List.iter(
      ["1", "_", "?"],
      ~f=head => {
        let src = "let " ++ head ++ "(x) = x in x";
        Alcotest.(check(bool))(
          src,
          true,
          all_levels_link_body(AtOnce.exp(src)),
        );
      },
    )
  );

let mixed_header =
  Alcotest.test_case(
    "mixed headers keep both value arguments",
    `Quick,
    () => {
      let e = AtOnce.exp("let f(x)@<a>(y) = x in f");
      let m = statics(e);
      let pat =
        switch (e.term) {
        | Let(pat, _, _) => pat
        /* Any other parse would leave us without the written let header
           whose arguments both views must show. */
        | _ => Alcotest.fail("expected let")
        };
      let (_, params, _) = Option.value_exn(SugaredLet.detect(pat));
      let args = SugaredLet.value_params(params);
      Alcotest.(check(int))("two value parameters", 2, List.length(args));
      List.iter(
        [Exp.rep_id(e), Pat.rep_id(pat)],
        ~f=id => {
          let d = Option.value_exn(doc_of(~docs, Id.Map.find_exn(m, id)));
          Alcotest.(check(bool))(
            Web.ExplainThisForm.show_form_id(d.form.id),
            true,
            shows_arguments(args, d),
          );
        },
      );
    },
  );

let header_case =
  Alcotest.test_case(
    "type parameters and module paths keep the let body", `Quick, () =>
    List.iter(
      [
        "let f@<a> = 1 in f",
        "let f@<a>(x:a) = x in f",
        "let M.A = x in 2",
        "let (x : Int) = 1 in x",
      ],
      ~f=src =>
      Alcotest.(check(bool))(
        src,
        true,
        all_levels_link_body(AtOnce.exp(src)),
      )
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

let render_info = (info: Info.t): string =>
  switch (ET.decide(~docs, ~indicated=None, ~projector=None, Some(info))) {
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
      Id.equal(id, Info.id_of(info)) && pred(info) ? [info, ...acc] : acc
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

let rendered_pattern_heading = () => {
  module H = Virtual_dom_test_helpers.Node_helpers;
  List.iter(
    ["1", String.make(33, '1')],
    ~f=n => {
      let cursor =
        find_info(
          "fun " ++ n ++ " -> ?",
          fun
          | InfoPat({ user_term: { term: Atom(_), _ }, _ }) => true
          /* Only the argument atom selects the numeric pattern heading. */
          | _ => false,
        );
      let view =
        ET.view(
          ~globals,
          ~inject=_ => Ui_effect.Ignore,
          ~explainThisModel=docs,
          {
            cursor: Some(cursor),
            indicated: None,
            projector: None,
            deduction: None,
          },
        )
        |> H.unsafe_convert_exn;
      let tokens = H.select(view, ~selector=".syntactic-form .token.Pat");
      Alcotest.(check(int))(
        "pattern color for " ++ n,
        1,
        List.length(tokens),
      );
    },
  );
};

let parameterized_types_vdom_case =
  Alcotest.test_case(
    "ExplainThis Vdom renders typfun, abs, and poly entries cleanly",
    `Slow,
    () => {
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

/* Example messages are markdown, like explanations (issue #2302): a code span
   renders as code rather than showing its backticks, and a message is one
   unbroken paragraph, so a multi-line literal cannot turn into a code block or
   gain line breaks mid-sentence. */

let rendered_message = (message: string) =>
  ET.mk_translation(~globals, ~inject=_ => Ui_effect.Ignore, message)
  |> fst
  |> Util.WebUtil.div_c("explanation-contents", _)
  |> H.unsafe_convert_exn;

let malformed_caption = (ex: Web.ExplainThisForm.example): option(string) => {
  let contents = rendered_message(ex.message);
  let one_paragraph =
    !
      List.is_empty(
        H.select(contents, ~selector=".explanation-contents > p:only-child"),
      );
  let breaks = List.length(H.select(contents, ~selector="br"));
  let raw_code = String.mem(H.inner_text(contents), '`');
  one_paragraph && breaks == 0 && !raw_code
    ? None
    : Some(
        Web.ExplainThisForm.show_example_id(ex.sub_id)
        ++ sprintf(
             ": one paragraph %b, %d line breaks, raw backticks %b",
             one_paragraph,
             breaks,
             raw_code,
           ),
      );
};

/* English prose has no use for a number standing alone ("2-tuple" is a word),
   a boolean or these symbols, so outside a code span they are code that lost
   its backticks. Names and keywords are also English words: not checked. */
let code_outside_spans = (ex: Web.ExplainThisForm.example): option(string) => {
  let code =
    Str.regexp(
      {|\(^\|[ (]\)[0-9]+\(\.[0-9]*\)?\($\|[] ,.:;)]\)\|\btrue\b\|\bfalse\b\|["$_=<>+*|]\|\[\|->\|()\|'[A-Za-z]'|},
    );
  let has_code = prose =>
    switch (Str.search_forward(code, prose, 0)) {
    | _ => true
    | exception Stdlib.Not_found => false
    };
  let rec exposed = (node: H.t) =>
    switch (node) {
    | Text(text) => has_code(text)
    | Element({ children, _ }) =>
      !H.has_class(node, ~cls="code") && List.exists(children, ~f=exposed)
    | Widget => false
    };
  exposed(rendered_message(ex.message))
    ? Some(
        Web.ExplainThisForm.show_example_id(ex.sub_id) ++ ": " ++ ex.message,
      )
    : None;
};

/* Programs for docs the corpus does not reach, so that their captions are
   checked too. Float operators are here because a caption that opens with a
   float literal reads as a list unless the literal is in a code span. */
let message_programs = [
  "(x=1) ... (y=2)",
  "use SInt in 1 + 2",
  "fix f -> f",
  "1. +. 2.",
  "1. -. 2.",
  "1. *. 2.",
  "1. **. 2.",
  "1. /. 2.",
  "1. <. 2.",
  "1. <=. 2.",
  "1. >. 2.",
  "1. >=. 2.",
  "1. ==. 2.",
  "fun true -> 1",
  "fun 1.1 -> 1",
  {|fun "a" -> 1|},
  "fun () -> 1",
  "fun [] -> 1",
  "fun [x] -> 1",
  "type T = A + B(Int) in fun A -> B(1)",
  "type T = A + B(Int) in fun B(x) -> x",
  "use SInt in fun 1 -> 1",
  "let _ = 1 in 2",
  "let 1 = 1 in 2",
  "use SInt in let 1 = 1 in 2",
  "let 1.1 = 1.1 in 2",
  "let true = true in 2",
  {|let "a" = "a" in 2|},
  "let () = () in 2",
  "let [] = [] in 2",
  "let [x] = [1] in x",
  "type T = A in let A = A in 2",
  "type T = A + B(Int) in let B(x) = B(1) in x",
  "let add(x)(y) = x + y in add(3)(4)",
  "-1",
  "1 - 2",
  "1 / 2",
  "1 < 2",
  "1 <= 2",
  "1 > 2",
  "1 >= 2",
  "true && false",
  "true || false",
  "1 != 2",
  {|hint "h" test true end|},
  "pause $e in 1",
  "eval $e in 1",
  "debug $e in 1",
  "hide $e in 1",
  "let m = { let x = 1 } in m.x",
  "let m = { type T = Int } in m",
  "module M = { let x = 1 } in M.x",
  "let m = { module N = { let x = 1 } } in m",
  "let m : { let x : Int } = { let x = 1 } in m",
  "let m : { type T = Int } = { type T = Int } in m",
  "let x : M.T = 1 in x",
  "type F = rec R -> abs a -> + Leaf + Branch(R(a)) in 1",
  "type S = { type T } in 1",
  "type P = rec P -> Z + S(P) in Z",
  "undefined",
  "^slider(50)",
  "typfun a -> 1",
  "f@<Int>",
  "(x=1) : (x=Int)",
  "let (x=a) = (x=1) in a",
  "fun (v : Void) -> case v end",
];

let examples_documenting =
    (info_map: Id.Map.t(Info.t)): list(Web.ExplainThisForm.example) =>
  Id.Map.data(info_map)
  |> List.concat_map(~f=swept_docs)
  |> List.concat_map(~f=(d: ET.doc) => d.group.forms)
  |> List.concat_map(~f=(form: Web.ExplainThisForm.form) => form.examples);

let program_text = (ex: Web.ExplainThisForm.example): string =>
  Printer.of_segment(~holes="?", ~concave_holes="?", Lazy.force(ex.term));

let dedup_examples =
  List.dedup_and_sort(
    ~compare=(a: Web.ExplainThisForm.example, b: Web.ExplainThisForm.example) =>
    Poly.compare(
      (a.sub_id, a.message, program_text(a)),
      (b.sub_id, b.message, program_text(b)),
    )
  );

/* The captions the programs above lead to, and those that their examples' own
   programs lead to, which covers most docs that no program here names. */
let captioned_examples =
  lazy({
    let first =
      over_corpus_docs((_, d: ET.doc) => d.form.examples)
      @ List.concat_map(message_programs, ~f=src =>
          examples_documenting(statics(AtOnce.exp(src)))
        )
      |> dedup_examples;
    let second =
      List.concat_map(first, ~f=ex =>
        examples_documenting(
          statics(MakeTerm.go(Lazy.force(ex.term)).term),
        )
      );
    dedup_examples(first @ second);
  });

/* What a caption says about its program, in the caption's own words:
   - "error": the program has a static error, and otherwise it has none;
   - "evaluates to `v`", "evaluated to `v`" or "which is `v`" (the last one):
     the program's result, after applying it to `a` if the caption speaks of
     "given the argument `a`" or "given an argument, such as `a`,";
   - "passing test" or "failing test": how its tests turn out;
   - "stops first at `e`": the first expression at which the stepper waits. */
let captured = (~pattern: string, ~group=1, message: string): option(string) => {
  let regexp = Str.regexp(pattern);
  switch (Str.search_backward(regexp, message, String.length(message))) {
  | _ => Some(Str.matched_group(group, message))
  | exception Stdlib.Not_found => None
  };
};

let named_result =
  captured(
    ~pattern={|\(evaluates to\|evaluated to\|which is\) `\([^`]*\)`|},
    ~group=2,
  );
let named_argument =
  captured(
    ~pattern={|given \(the argument\|an argument, such as\) `\([^`]*\)`|},
    ~group=2,
  );
let named_stop = captured(~pattern={|stops first at `\([^`]*\)`|});

let same_exp = (a, b) =>
  Alcotest.equal(
    Test_Evaluator_Prelude.testable_exp(~ignore_constructor_types=true, ()),
    a,
    b,
  );

let value_of = exp => Test_Evaluator_Prelude.(evaluate(elaborate(exp)));

/* Takes the steps the filters hide, as the stepper does by itself, up to the
   first expression at which it waits for the user. */
let rec first_stop = (exp: Exp.t): Exp.t =>
  switch (
    EvaluatorStep.get_status(
      ~settings=CoreSettings.on,
      exp,
      Environment.empty,
    )
  ) {
  | AutoStep(step) =>
    first_stop(Option.value_exn(EvaluatorStep.take_step(step)))
  | AvailableSteps(_) => exp
  };

/* A caption naming an inexhaustive match cannot stand in for another error. */
let only_inexhaustive = (info_map, error_ids) => {
  let marks =
    List.concat_map(error_ids, ~f=id =>
      Id.Map.find(info_map, id)
      |> Option.value_map(~default=[], ~f=Info.marks_of)
    );
  !List.is_empty(marks)
  && List.for_all(
       marks,
       ~f=
         fun
         | Language.Mark.InexhaustiveMatch(_) => true
         /* This asks for one constructor: no other one, present or future,
            is it. */
         | _ => false,
     );
};
let static_faults = (says, fault, program) => {
  let info_map = statics(program);
  let error_ids = Statics.Map.error_ids(info_map);
  let has_error = !List.is_empty(error_ids);
  let error =
    Bool.equal(has_error, says("error"))
      ? []
      : [
        fault(
          has_error
            ? "has a static error its caption does not mention"
            : "has no static error, but its caption mentions one",
        ),
      ];
  let inexhaustive = only_inexhaustive(info_map, error_ids);
  let kind =
    Bool.equal(inexhaustive, says("inexhaustive match error"))
      ? []
      : [
        fault(
          "does not have an inexhaustive match as its only error, or does not say so",
        ),
      ];
  error @ kind;
};
let result_faults = (message, fault, program) =>
  switch (named_result(message)) {
  | None => []
  | Some(expected) =>
    let applied =
      switch (named_argument(message)) {
      | None => program
      | Some(argument) =>
        IdTagged.FreshGrammar.Exp.ap(
          Forward,
          program,
          Test_Evaluator_Prelude.parse_exp(argument),
        )
      };
    let actual = value_of(applied);
    same_exp(value_of(Test_Evaluator_Prelude.parse_exp(expected)), actual)
      ? []
      : [
        fault(
          "evaluates to " ++ print_any(Exp(actual)) ++ ", not " ++ expected,
        ),
      ];
  };
let test_faults = (says, fault, program) => {
  let expected =
    says("passing test")
      ? Some(TestStatus.Pass)
      : says("failing test") ? Some(TestStatus.Fail) : None;
  switch (expected) {
  | None => []
  | Some(expected) =>
    let (_, state) =
      Evaluator.evaluate(
        ~env=Builtins.env_init,
        Test_Evaluator_Prelude.elaborate(program),
      );
    let statuses =
      EvaluatorState.get_tests(state)
      |> TestMap.to_list
      |> List.map(~f=((_, reports)) => TestMap.joint_status(reports));
    List.equal(Poly.equal, statuses, [expected])
      ? [] : [fault("does not have the test result its caption says")];
  };
};
let stop_faults = (message, fault, program) =>
  switch (named_stop(message)) {
  | None => []
  | Some(expected) =>
    let actual = first_stop(Test_Evaluator_Prelude.elaborate(program));
    /* The stepper's expression is still inside its filters. */
    Equality.semantic.exp(Test_Evaluator_Prelude.parse_exp(expected), actual)
      ? []
      : [
        fault(
          "first stops at " ++ print_any(Exp(actual)) ++ ", not " ++ expected,
        ),
      ];
  };
let program_faults = (ex: Web.ExplainThisForm.example): list(string) => {
  let says = substring => String.is_substring(ex.message, ~substring);
  let text = program_text(ex);
  let program = MakeTerm.go(Lazy.force(ex.term)).term;
  let fault = what =>
    Web.ExplainThisForm.show_example_id(ex.sub_id)
    ++ " "
    ++ what
    ++ ": "
    ++ text;
  let holes =
    String.is_empty(text) || String.mem(text, '?')
      ? [fault("has a hole or does not parse")] : [];
  holes
  @ static_faults(says, fault, program)
  @ result_faults(ex.message, fault, program)
  @ test_faults(says, fault, program)
  @ stop_faults(ex.message, fault, program);
};

/* Ids that no checked example has: most have no example at all, and no
   program leads to the SInt literal's, which is the Int one. Every other id must
   be checked, so that an example no program here reaches is noticed. */
let unchecked_ids: list(Web.ExplainThisForm.example_id) = [
  Fun(SIntLit),
  Let(TupLabel),
  Theorem,
  Forall,
  Yes,
  FilterSelector,
];

let ids_not_reached = () => {
  let reached = List.map(Lazy.force(captioned_examples), ~f=ex => ex.sub_id);
  Web.ExplainThisForm.all_of_example_id
  |> List.filter(~f=id => !List.mem(reached, id, ~equal=Poly.equal))
  |> List.map(~f=Web.ExplainThisForm.show_example_id);
};

let extension_info = () =>
  find_info(
    "(x=1) ... (y=2)",
    fun
    | InfoExp({ user_term: { term: TupleExtension(_), _ }, _ }) => true
    /* Only the extension itself is the sidebar target, so skip all other cursor entries. */
    | _ => false,
  );

let extension_panel = show_feedback => {
  let settings = globals.settings;
  let explainThis = {
    ...settings.explainThis,
    show_feedback,
  };
  ET.view(
    ~globals={
      ...globals,
      settings: {
        ...settings,
        explainThis,
      },
    },
    ~inject=_ => Ui_effect.Ignore,
    ~explainThisModel=docs,
    {
      cursor: Some(extension_info()),
      indicated: None,
      projector: None,
      deduction: None,
    },
  )
  |> H.unsafe_convert_exn;
};

let caption_nodes = panel =>
  H.select(
    panel,
    ~selector=".example > .explanation > .explanation-contents:first-child",
  );

let check_feedback = () => {
  let off = extension_panel(false);
  let on = extension_panel(true);
  let captions = panel =>
    List.map(caption_nodes(panel), ~f=n => H.to_string_html(n));
  Alcotest.(check(int))(
    "tuple captions",
    3,
    List.length(caption_nodes(off)),
  );
  Alcotest.(check(list(string)))(
    "unchanged captions",
    captions(off),
    captions(on),
  );
  Alcotest.(check(int))(
    "disabled",
    0,
    List.length(H.select(off, ~selector=".example .feedback")),
  );
  Alcotest.(check(int))(
    "one final widget per caption",
    3,
    List.length(
      H.select(
        on,
        ~selector=".example .explanation-contents + .feedback:last-child",
      ),
    ),
  );
  let second = List.nth_exn(caption_nodes(on), 1);
  Alcotest.(check(list(string)))(
    "tuple update",
    ["(x=1, y=2)", "(x=3, z=4)", "x", "3", "z", "4"],
    List.map(H.select(second, ~selector=".code"), ~f=H.inner_text),
  );
};

let caption_links = () => {
  let d = Option.value_exn(doc_of(~docs, extension_info()));
  let extra = Id.mk();
  let ex = List.hd_exn(d.form.examples);
  let message =
    "Apply `f` to *each* [element](" ++ Id.to_string(extra) ++ ")";
  let example = {
    ...ex,
    message,
  };
  let form = {
    ...d.form,
    examples: [example],
  };
  let original = ET.color_map_of(~globals, Doc(d));
  let colors =
    fst(
      ET.color_map_of(
        ~globals,
        Doc({
          ...d,
          form,
        }),
      ),
    );
  Alcotest.(check(bool))("extra link", true, Id.Map.mem(colors, extra));
  Alcotest.(check(option(string)))(
    "valid markup",
    None,
    code_outside_spans(example),
  );
  Alcotest.(check(string))(
    "continues explanation colors",
    fst(Web.ColorSteps.get_color(extra, original)),
    Id.Map.find_exn(colors, extra),
  );
  Id.Map.iteri(fst(original), ~f=(~key, ~data) =>
    Alcotest.(check(string))(
      "same color",
      data,
      Id.Map.find_exn(colors, key),
    )
  );
};

let example_markdown_cases = [
  Alcotest.test_case(
    "tuple captions and optional feedback",
    `Slow,
    check_feedback,
  ),
  Alcotest.test_case("caption markup and term links", `Quick, caption_links),
  Alcotest.test_case("example messages render as markdown", `Slow, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "example messages not rendered as a single markdown paragraph",
      [],
      List.filter_map(~f=malformed_caption, Lazy.force(captioned_examples)),
    )
  ),
  Alcotest.test_case("example messages keep code in backticks", `Slow, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "example messages with code outside backticks",
      [],
      List.filter_map(~f=code_outside_spans, Lazy.force(captioned_examples)),
    )
  ),
  Alcotest.test_case("every example is checked", `Slow, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "ids of examples that no program leads to",
      List.map(~f=Web.ExplainThisForm.show_example_id, unchecked_ids),
      ids_not_reached(),
    )
  ),
  Alcotest.test_case("example programs do what their captions say", `Slow, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "example programs at odds with their captions",
      [],
      List.concat_map(~f=program_faults, Lazy.force(captioned_examples)),
    )
  ),
  Alcotest.test_case(
    "example code spans render as code",
    `Quick,
    () => {
      let contents =
        rendered_message(
          "Applies `f` to *each* [element](" ++ Id.to_string(Id.mk()) ++ ")",
        );
      let texts = selector =>
        H.select(contents, ~selector) |> List.map(~f=H.inner_text);
      Alcotest.(check(list(string)))(
        "emphasis",
        ["each"],
        texts("p > span:not(.code):not(.clickable)"),
      );
      Alcotest.(check(list(string)))(
        "link",
        ["element"],
        texts(".clickable"),
      );
      Alcotest.check(
        Alcotest.(pair(list(string), string)),
        "code spans and text",
        (["f"], "Applies f to each element"),
        (
          H.select(contents, ~selector=".code") |> List.map(~f=H.inner_text),
          H.inner_text(contents),
        ),
      );
    },
  ),
];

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

let saved_highlight = () => {
  open Web;
  let settings = Settings.Model.init;
  let check = (highlight, expected) => {
    let stored =
      Settings.Store.serialize({
        ...settings,
        explainThis: {
          ...settings.explainThis,
          highlight,
        },
      })
      |> Sexplib.Sexp.of_string
      |> Settings.Store.t_of_sexp;
    Alcotest.check(
      Alcotest.testable(ExplainThisModel.Settings.pp_highlight, Poly.equal),
      "highlight after reload",
      expected,
      stored.explainThis.highlight,
    );
  };
  check(One(Focus, Id.mk(), None), NoHighlight);
  check(One(Pointer, Id.mk(), Some(Id.mk())), NoHighlight);
  check(All, All);
  check(NoHighlight, NoHighlight);
};

let narrow_color_map_tests = [
  Alcotest.test_case(
    "only show all survives a reload",
    `Quick,
    saved_highlight,
  ),
  Alcotest.test_case(
    "narrow_color_map One(id) keeps only that entry", `Quick, () =>
    Alcotest.check(
      narrow_result,
      "result",
      (true, Some([("b", "blue")])),
      narrow_with(
        ~highlight=One(Pointer, Id.mk_str("b"), None),
        ~sidebar_show=true,
      ),
    )
  ),
  Alcotest.test_case(
    "narrow_color_map One(absent id) is an empty map", `Quick, () =>
    Alcotest.check(
      narrow_result,
      "result",
      (true, Some([])),
      narrow_with(
        ~highlight=One(Pointer, Id.mk_str("zzz"), None),
        ~sidebar_show=true,
      ),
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

module HoverNode = Virtual_dom_test_helpers.Node_helpers;

/* Each link highlights its target. Show All also colors the other
   arguments in that group, which have no link of their own. */
let partial_application_links = () => {
  let check = (source, expected) => {
    let info_map = info_map_of(source);
    let doc =
      Id.Map.data(info_map)
      |> List.filter_map(~f=doc_of(~docs))
      |> List.find_exn(~f=(d: ET.doc) =>
           Poly.equal(d.form.id, Web.ExplainThisForm.DeferredApExp)
         );
    let (colors, _) = ET.color_map_of(~globals, Doc(doc));
    let (_, (links, _)) =
      ET.mk_translation(~globals, ~inject=_ => (), doc.explanation);
    let targets =
      Id.Map.to_alist(links)
      |> List.map(~f=((id, color)) => {
           Alcotest.(check(option(string)))(
             "editor color",
             Some(color),
             Id.Map.find(colors, id),
           );
           let others =
             Id.Map.to_alist(colors)
             |> List.filter_map(~f=((arg, c)) =>
                  String.equal(c, color) && !Id.equal(arg, id)
                    ? Some(canonical_id(info_map, arg)) : None
                )
             |> List.sort(~compare=String.compare);
           (canonical_id(info_map, id), others);
         })
      |> List.sort(~compare=Poly.compare);
    Alcotest.(check(list(pair(string, list(string)))))(
      source,
      expected,
      targets,
    );
  };
  check(
    "let plus = fun (x, y) -> x + y in plus(1, _)",
    [("1", []), ("_", []), ("plus", [])],
  );
  check(
    "let f = fun (a, b, c) -> a in f(_, 2, 3)",
    [("2", []), ("3", []), ("_", []), ("f", [])],
  );
  check(
    "let f = fun (a, b) -> a in f(_, _)",
    [("_", []), ("_", []), ("f", [])],
  );
};

/* Check what the editor will show by applying the real settings update. */
let watch_highlight = (injected: ref(list(Web.Globals.Action.t))) => {
  let settings = ref(Web.Settings.Model.init);
  (link, event_name) => {
    injected := [];
    HoverNode.trigger(link, ~event_name);
    switch (injected^) {
    | [Set(ExplainThis(SetHighlight(change)))] =>
      settings :=
        Web.Settings.Update.update(
          ~mode=Scratch,
          ~tutorial_reference_available=false,
          ~settings=settings^,
          ~action=ExplainThis(SetHighlight(change)),
        ).
          model
    /* Each focus or pointer event must dispatch exactly one highlight change.
       Every other action or sequence is a test failure. */
    | _ => Alcotest.fail("expected a highlight change")
    };
    switch (settings^.explainThis.highlight) {
    | One(_, id, _) => Some(id)
    | NoHighlight => None
    | All => Alcotest.fail("unexpected show all")
    };
  };
};

/* The sidebar for `let x = 1 in x`, on its `let`, and what its links do. */
let let_sidebar = () => {
  let injected = ref([]);
  let globals = {
    ...globals,
    inject_global: action =>
      Ui_effect.of_sync_fun(() => injected := [action, ...injected^], ()),
  };
  let exp = AtOnce.exp("let x = 1 in x");
  let info = Id.Map.find(statics(exp), Exp.rep_id(exp)) |> Option.value_exn;
  let d = doc_of(~docs, info) |> Option.value_exn;
  let node =
    ET.view(
      ~globals,
      ~inject=_ => Ui_effect.Ignore,
      ~explainThisModel=docs,
      {
        cursor: Some(info),
        indicated: None,
        projector: None,
        deduction: None,
      },
    )
    |> HoverNode.unsafe_convert_exn;
  Alcotest.(check(int))("colored pieces", 3, List.length(d.colorings));
  let colors = ET.color_map_of(~globals, Doc(d));
  let links =
    List.map(
      d.colorings,
      ~f=((_, id)) => {
        let (color, _) = Web.ColorSteps.get_color(id, colors);
        let select = selector => HoverNode.select_first_exn(node, ~selector);
        let piece =
          select(".syntactic-form svg.highlight-code-" ++ color ++ " > path");
        let prose = select(".explanation-contents .highlight-" ++ color);
        (color, id, piece, prose);
      },
    );
  (links, injected);
};

/* The last link entered wins. When either input leaves, only the
   other input can still have a target, possibly on a different link. */
let link_highlight_law =
  QuickAndSlow.law(
    ~quick=20,
    ~count=200,
    "leaving a link restores the term under the other input",
    QCheck.(list_small(pair(bool, int_bound(5)))),
    moves => {
      let (pairs, injected) = let_sidebar();
      let links =
        List.concat_map(pairs, ~f=((_, id, piece, prose)) =>
          [(piece, id), (prose, id)]
        );
      let trigger = watch_highlight(injected);
      let term = Alcotest.(option(testable(Id.pp, Id.equal)));
      let pointer = ref(None);
      let focus = ref(None);
      List.iter(
        moves,
        ~f=((of_pointer, index)) => {
          let (current, other, enter, leave) =
            of_pointer
              ? (pointer, focus, "onmouseenter", "onmouseleave")
              : (focus, pointer, "onfocus", "onblur");
          switch (current^) {
          | None =>
            let (link, id) = List.nth_exn(links, index);
            Alcotest.check(term, enter, Some(id), trigger(link, enter));
            current := Some((link, id));
          | Some((link, _)) =>
            Alcotest.check(
              term,
              leave,
              Option.map(other^, ~f=snd),
              trigger(link, leave),
            );
            current := None;
          };
        },
      );
      true;
    },
  );

let syntax_form_hover = () => {
  let (pairs, injected) = let_sidebar();
  List.iter(
    pairs,
    ~f=((color, id, piece, _)) => {
      let check_events = (events, expected) => {
        injected := [];
        List.iter(events, ~f=event_name =>
          HoverNode.trigger(piece, ~event_name)
        );
        let action =
          Alcotest.testable(
            Fmt.of_to_string(Web.Globals.Action.show),
            Poly.equal,
          );
        Alcotest.check(
          Alcotest.list(action),
          color ++ " " ++ String.concat(~sep=", ", events),
          expected,
          List.rev(injected^),
        );
      };
      let set = change =>
        Web.Globals.Action.Set(ExplainThis(SetHighlight(change)));
      check_events(
        ["onmouseenter", "onmouseleave"],
        [set(Enter(Pointer, id)), set(Leave(Pointer))],
      );
      check_events(
        ["onfocus", "onblur"],
        [set(Enter(Focus, id)), set(Leave(Focus))],
      );
      /* The jump may remove the link before a leave event. */
      check_events(
        ["onmouseenter", "onclick"],
        [set(Enter(Pointer, id)), set(Clear), JumpToTile(id)],
      );
    },
  );
};

/* Quoted operator, punctuation, and keyword labels render as Label tiles
   without raising in Example.operand. */
let panel_text = (~globals=globals, ~cursor=?, ~deduction=?, ()) =>
  ET.view(
    ~globals,
    ~inject=_ => Ui_effect.Ignore,
    ~explainThisModel=docs,
    {
      cursor,
      indicated: None,
      projector: None,
      deduction,
    },
  )
  |> H.unsafe_convert_exn
  |> H.inner_text;

let quoted_labels = () =>
  List.iter(
    [
      "(`+`=1)",
      "let (`->`=x) = ? in x",
      "let x : (`if`=Int) = ? in x",
      "x.`...`",
    ],
    ~f=src => {
      let info =
        find_info(
          src,
          fun
          | InfoLabel({ user_term: { term: Label(_), _ }, _ }) => true
          | _ => false,
        );
      ignore(render_info(info));
      ignore(panel_text(~cursor=info, ()));
    },
  );

/* Evaluate an ExplainThis example and return (error_count, printed_result). */
let eval_example = (ex: Web.ExplainThisForm.example): (int, string) => {
  let seg = Lazy.force(ex.term);
  let term = MakeTerm.go(seg).term;
  let (info_map, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      term,
    );
  let errs = List.length(Statics.Map.error_ids(info_map));
  let (res, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  (errs, print_any(Exp(res)));
};

let bool_or_examples = () => {
  let id = Id.mk_str("op");
  let forms = Web.OpExp.bool_or(~left_id=id, ~right_id=id).forms;
  let results =
    List.concat_map(forms, ~f=(f: Web.ExplainThisForm.form) =>
      List.map(f.examples, ~f=eval_example)
    );
  Alcotest.(check(list(pair(int, string))))(
    "bool_or examples analyze error-free and evaluate to false and true",
    [(0, "false"), (0, "true")],
    results,
  );
};

let float_minus_example = () => {
  let id = Id.mk_str("op");
  let forms = Web.OpExp.float_minus(~left_id=id, ~right_id=id).forms;
  let results =
    List.concat_map(forms, ~f=(f: Web.ExplainThisForm.form) =>
      List.map(
        f.examples,
        ~f=(ex: Web.ExplainThisForm.example) => {
          let (errs, res) = eval_example(ex);
          (errs, res, String.is_substring(ex.message, ~substring=res));
        },
      )
    );
  Alcotest.(check(list(triple(int, string, bool))))(
    "float_minus example evaluates to the value stated in its message",
    [(0, "1.5", true)],
    results,
  );
};

let filter_examples = () => {
  let id = Id.mk();
  let check_filter = (simple, keyword, result) => {
    let form =
      List.hd_exn(Web.ExplainThisForm.Simple.to_group(simple).forms);
    let ex = List.hd_exn(form.examples);
    let src = Printer.of_segment(~holes="?", Lazy.force(ex.term));
    Alcotest.(check(bool))(
      src,
      true,
      String.is_substring(src, ~substring=keyword ++ " "),
    );
    Alcotest.(check(bool))(
      ex.message,
      true,
      String.is_substring(ex.message, ~substring=keyword),
    );
    Alcotest.(check(pair(int, string)))(
      keyword,
      (0, result),
      eval_example(ex),
    );
  };
  check_filter(
    Web.FilterExp.filter_pause(~p_id=id, ~body_id=id),
    "pause",
    "14",
  );
  check_filter(
    Web.FilterExp.filter_eval(~p_id=id, ~body_id=id),
    "eval",
    "20",
  );
};

let folded_types = () =>
  List.iter(
    [("Int", "IntTyp"), ("Int -> Bool", "ArrowTyp")],
    ~f=((ty, expected)) => {
      let src = "let x : ^^fold(" ++ ty ++ ") = ? in x";
      let forms =
        info_map_of(src)
        |> Id.Map.data
        |> List.filter_map(
             ~f=
               fun
               | Info.InfoTyp({ user_term, _ }) as info
                   when
                     switch (Typ.written_term(user_term)) {
                     | Projector(_) => true
                     | _ => false
                     } =>
                 doc_of(~docs, info)
                 |> Option.map(~f=(d: ET.doc) =>
                      Web.ExplainThisForm.show_form_id(d.form.id)
                    )
               | _ => None,
           );
      Alcotest.(check(list(string)))(src, [expected], forms);
    },
  );

let unit_exp_doc = () => {
  let info_map = info_map_of("()");
  let docs_found =
    Id.Map.data(info_map)
    |> List.filter_map(~f=doc_of(~docs))
    |> List.map(~f=(d: ET.doc) =>
         (
           Web.ExplainThisForm.show_form_id(d.form.id),
           Printer.of_segment(~holes="?", d.form.syntactic_form),
         )
       );
  Alcotest.(check(list(pair(string, string))))(
    "unit expression () uses TrivExp",
    [("TrivExp", "()")],
    docs_found,
  );
};

let color_steps_match_css = () => {
  /* Every color assigned across 7+ linked subterms exists in explainthis.css
     (a..f). */
  let info_map = info_map_of("typfun a, b, c, d, e, f -> 1");
  let colors =
    Id.Map.data(info_map)
    |> List.concat_map(~f=(info: Info.t) =>
         ET.color_map_of(
           ~globals,
           ET.decide(~docs, ~indicated=None, ~projector=None, Some(info)),
         )
         |> fst
         |> Id.Map.data
       )
    |> List.dedup_and_sort(~compare=String.compare);
  Alcotest.(check(list(string)))(
    "all highlight colors are defined in CSS (a..f)",
    ["a", "b", "c", "d", "e", "f"],
    colors,
  );
};

let funap_let_and_pat_explanations = () => {
  let text = pred => find_info("let f(x) = x in f", pred) |> render_info;
  Alcotest.(check(string))(
    "function definition",
    "Defines a function with argument and definition . The function can be referenced in the body .",
    text(
      fun
      | InfoExp({ user_term: { term: Let(_), _ }, _ }) => true
      | _ => false,
    ),
  );
  Alcotest.(check(string))(
    "function pattern",
    "Defines a function with arguments .",
    text(
      fun
      | InfoPat({ user_term: { term: Ap(_), _ }, _ }) => true
      | _ => false,
    ),
  );
};

let let_str_example_message = () => {
  let id = Id.mk_str("s");
  let msgs =
    Web.LetExp.lets_str(~def_id=id, ~pat_id=id, ~s="abc", ~body_id=id).forms
    |> List.hd_exn
    |> (
      f =>
        List.map(f.examples, ~f=(ex: Web.ExplainThisForm.example) =>
          ex.message
        )
    );
  Alcotest.(check(list(string)))(
    "let string example refers to \"abc\", not true",
    [
      "The `\"abc\"` is thrown away, so the expression evaluates to `2`. The pattern does not match every `String`, so this is marked with an inexhaustive match error.",
    ],
    msgs,
  );
};

let let_expanders = () => {
  let id = Id.mk_str("e");
  let option_strs = (group: Web.ExplainThisForm.group) =>
    Web.ExplainThisModel.get_form_and_options(group, docs)
    |> snd
    |> List.map(~f=((_, seg)) => Printer.of_segment(~holes="?", seg));
  Alcotest.(check(list(string)))(
    "curried let has both specificity options",
    ["p", "p_fun(p_arg1)(p_arg2)"],
    option_strs(
      Web.LetExp.lets_curried_funap(
        ~def_id=id,
        ~x_id=id,
        ~arg_ids=[id, id],
        ~pat_id=id,
        ~body_id=id,
      ),
    ),
  );
  Alcotest.(check(list(string)))(
    "let listlit menu option has list brackets",
    ["p", "[p1, …]"],
    option_strs(
      Web.LetExp.lets_listlit(~body_id=id, ~def_id=id, ~pat_id=id, ~n=2),
    ),
  );
  Alcotest.(check(list(string)))(
    "let sint menu option says SIntLit",
    ["p", "SIntLit"],
    option_strs(
      Web.LetExp.lets_sint(~def_id=id, ~pat_id=id, ~i="1", ~body_id=id),
    ),
  );
};

let function_labeled_markdown = () => {
  let text =
    find_info(
      "fun (a=b) -> b",
      fun
      | InfoExp({ user_term: { term: Fun(_), _ }, _ }) => true
      | _ => false,
    )
    |> render_info;
  List.iter(["[", "]", "'x'", "'y'"], ~f=substring =>
    Alcotest.(check(bool))(
      text,
      false,
      String.is_substring(text, ~substring),
    )
  );
};

let plain_captions = () => {
  let id = Id.mk();
  let plain = text =>
    Alcotest.(check(bool))(text, false, String.contains(text, '`'));
  List.iter(
    [
      Web.TerminalTyp.void,
      Web.TupLabelTyp.labeled_typs(~label_id=id, ~typ_id=id),
      Web.TupleExp.tuple_extensions(~x_id=id, ~y_id=id),
    ],
    ~f=(g: Web.ExplainThisForm.group) =>
    List.iter(
      List.hd_exn(g.forms).examples, ~f=(ex: Web.ExplainThisForm.example) =>
      plain(H.inner_text(rendered_message(ex.message)))
    )
  );
};

let markdown_prose = () => {
  let plain = text =>
    Alcotest.(check(bool))(text, false, String.contains(text, '`'));
  let rendered = (src, pred, expected) => {
    let info = find_info(src, pred);
    let text = panel_text(~cursor=info, ());
    Alcotest.(check(bool))(
      text,
      true,
      String.is_substring(text, ~substring=expected),
    );
    plain(text);
  };
  rendered(
    "let x : DrvJdmt = ? in x",
    fun
    | Info.InfoTyp({ user_term, _ }) =>
      switch (Typ.written_term(user_term)) {
      | DrvQuoteTy(_) => true
      | _ => false
      }
    | _ => false,
    "judgements",
  );
  rendered(
    "type T(1a) = Int in 1",
    fun
    | Info.InfoTPat({ user_term: { term: Invalid(_), _ }, _ }) => true
    | _ => false,
    "parameter",
  );
};

let deduction_partial_correct_no_stray_paren = () => {
  let settings = Web.Settings.Model.init;
  let globals =
    Web.Globals.Model.init(
      ~settings={
        ...settings,
        explainThis: {
          ...settings.explainThis,
          highlight: All,
        },
      },
      (),
    );
  let specced: Language.RuleVerify.specced = (
    Exp(Language.Drv.Exp.fresh(Var("x"))),
    Exp(Language.Drv.Exp.fresh(ExpHole)),
  );
  let text =
    panel_text(
      ~globals,
      ~deduction={
        rule: None,
        res: PartialCorrect(specced),
      },
      (),
    );
  Alcotest.(check(bool))(
    text,
    true,
    String.is_substring(text, ~substring="hole x"),
  );
  Alcotest.(check(bool))(
    "PartialCorrect message has no stray closing paren: " ++ text,
    false,
    String.contains(text, ')'),
  );
};

let drvdoc_matched_arrow_and_let = () => {
  let (_, matched_arrow_msg) =
    Web.DrvDoc.exp_form(
      Language.Drv.Exp.fresh(
        MatchedArrow(
          Language.Drv.Typ.fresh(Var("t")),
          Language.Drv.Typ.fresh(TypHole),
        ),
      ),
    );
  let (_, let_msg) =
    Web.DrvDoc.exp_form(
      Language.Drv.Exp.fresh(
        Let(
          Language.Drv.Pat.fresh(Var("x")),
          Language.Drv.Exp.fresh(ExpHole),
          Language.Drv.Exp.fresh(ExpHole),
        ),
      ),
    );
  Alcotest.(check(bool))(
    "MatchedArrow says ? -> ?",
    true,
    String.is_substring(matched_arrow_msg, ~substring="? -> ?"),
  );
  Alcotest.(check(bool))(
    "Let binds x to e_def in e_body",
    true,
    String.is_substring(
      let_msg,
      ~substring=
        "binding of the variable `x` to the expression `e_def` in the expression `e_body`",
    ),
  );
};

/* A placeholder inside a binder must have the sort required by its tile. */
let check_binder = (group: Web.ExplainThisForm.group) => {
  let form = List.hd_exn(group.forms);
  switch (form.syntactic_form) {
  | [Tile(t), ..._] =>
    let (expected, child) = List.hd_exn(Tile.sorted_children(t));
    let actual =
      child
      |> List.filter_map(
           ~f=
             fun
             | Piece.Tile(child) => Some(Sort.show(Tile.mold(child).out))
             | _ => None,
         );
    Alcotest.(check(list(string)))(
      Web.ExplainThisForm.show_form_id(form.id),
      [Sort.show(expected)],
      actual,
    );
  | _ => Alcotest.fail("expected a binder tile")
  };
};

let binder_sorts = () => {
  let id = Id.mk();
  check_binder(Web.ForallExp.forall(~pat_id=id, ~body_id=id));
  check_binder(
    Web.FixFExp.single(~pat_id=id, ~body_id=id)
    |> Web.ExplainThisForm.Simple.to_group,
  );
  check_binder(
    Web.UseExp.single(~typ_id=id, ~body_id=id)
    |> Web.ExplainThisForm.Simple.to_group,
  );
};

let fun_and_let_invalid_pat = () =>
  List.iter(["1a", "`x`"], ~f=p =>
    List.iter(
      ["fun " ++ p ++ " -> 1", "let " ++ p ++ " = 1 in 1"],
      ~f=src => {
        let text =
          find_info(
            src,
            fun
            | InfoExp({ user_term: { term: Fun(_) | Let(_), _ }, _ }) => true
            | _ => false,
          )
          |> render_info;
        Alcotest.(check(bool))(
          src ++ text,
          true,
          String.is_substring(text, ~substring="invalid"),
        );
      },
    )
  );

let string_pattern_markdown = () =>
  List.iter(
    ["", "a`b", "a``b", "a\nb", "a\n\nb", "\n`\n", "a\\nb", "%0A\n\\n"], ~f=s =>
    Alcotest.(check(bool))(s, true, string_pattern(s))
  );

let op_comparison_example_messages = () => {
  let id = Id.mk_str("c");
  let groups = [
    Web.OpExp.int_less_than(~left_id=id, ~right_id=id),
    Web.OpExp.int_less_than_equal(~left_id=id, ~right_id=id),
    Web.OpExp.float_less_than(~left_id=id, ~right_id=id),
    Web.OpExp.float_less_than_equal(~left_id=id, ~right_id=id),
  ];
  List.iter(groups, ~f=(g: Web.ExplainThisForm.group) =>
    List.iter(g.forms, ~f=(f: Web.ExplainThisForm.form) =>
      List.iter(f.examples, ~f=(ex: Web.ExplainThisForm.example) =>
        Alcotest.(check(bool))(
          "no 'is less not less' in caption: " ++ ex.message,
          false,
          String.is_substring(ex.message, ~substring="is less not less"),
        )
      )
    )
  );
};

/* Each primitive function has the same label, name and type before and
   after lookup. Its written name can still be rebound locally. */
let builtin_explanations = () => {
  let describe = term => {
    let info = Id.Map.find_exn(statics(term), Exp.rep_id(term));
    (
      Info.cls_label(info),
      (doc_of(~docs, info) |> Option.value_exn).explanation,
    );
  };
  let primitives =
    List.filter_map(Builtins.builtins, ~f=BuiltinsUtil.form_of_builtin);
  Alcotest.(check(bool))(
    "string_compare covered",
    true,
    List.Assoc.mem(primitives, "string_compare", ~equal=String.equal),
  );
  List.iter(
    primitives,
    ~f=((name, _)) => {
      let source = describe(Exp.fresh(Var(name)));
      Alcotest.(check(string))(name, "Built-in Function", fst(source));
      Alcotest.(check(pair(string, string)))(
        name,
        source,
        describe(Exp.fresh(BuiltinFun(name))),
      );
      let entry =
        Ctx.lookup_var(Builtins.ctx_init(None), name) |> Option.value_exn;
      List.iter([name, Typ.pretty_print(entry.typ)], ~f=substring =>
        Alcotest.(check(bool))(
          substring,
          true,
          String.is_substring(snd(source), ~substring),
        )
      );
    },
  );
};

/* Each example has one source use of the requested name. Neither its binder
   nor a variable in the definition is the reference being explained. */
let reference = (~name="string_compare", src) =>
  info_map_of(src)
  |> Id.Map.data
  |> List.find_exn(
       ~f=
         fun
         | Info.InfoExp({ user_term: { term: Var(n), _ }, _ }) =>
           String.equal(name, n)
         | _ => false,
     );

/* The name of a primitive is ordinary inside a local definition. */
let shadowed_builtin = () => {
  let source = reference("string_compare(\"a\", \"b\")");
  Alcotest.(check(string))(
    "builtin",
    "Built-in Function",
    Info.cls_label(source),
  );
  let explanation = info =>
    Option.value_exn(doc_of(~docs, info)).explanation;
  let ordinary = explanation(reference(~name="f", "let f = 4 in f"));
  List.iter(
    ["4", "fun x -> x"],
    ~f=definition => {
      let local =
        reference(
          "let string_compare = " ++ definition ++ " in string_compare",
        );
      Alcotest.(check(string))(
        definition,
        "Variable reference",
        Info.cls_label(local),
      );
      Alcotest.(check(bool))(
        "local binding",
        true,
        Option.is_some(Info.get_binding_site(local)),
      );
      Alcotest.(check(string))(
        "ordinary variable explanation",
        ordinary,
        explanation(local),
      );
    },
  );
};

/* Parenthesizing a primitive's type preserves its classification and spelling. */
let wrapped_arrow = () => {
  let name = "string_compare";
  let entry =
    Ctx.lookup_var(Builtins.ctx_init(None), name) |> Option.value_exn;
  let typ = Typ.fresh(Parens(entry.typ));
  let ctx =
    Ctx.of_entries([
      VarEntry({
        ...entry,
        typ,
      }),
    ]);
  let check = (label, ctx, syn_ty, term) =>
    Alcotest.(check(bool))(
      label,
      true,
      Info.builtin_function_type(~ctx, ~syn_ty, term)
      |> Option.exists(~f=Typ.equal(typ)),
    );
  check("source binding", ctx, Typ.fresh(Unknown(Internal)), Var(name));
  check("evaluated primitive", Ctx.empty, typ, BuiltinFun(name));
};

/* A recovered term names the expected sort and offers both syntax checks. */
let has_guidance = (sort, info) => {
  let message =
    switch (ET.decide(~docs, ~indicated=None, ~projector=None, Some(info))) {
    | Doc(d) => d.explanation
    | Prose(s) => s
    | Markdown(_)
    | DrvSyntax(_)
    | Projected(_)
    | NoDoc => Alcotest.fail("Missing guidance for " ++ sort)
    };
  List.iter(["one " ++ sort ++ ".", "operator", "delimiter"], ~f=substring =>
    Alcotest.(check(bool))(
      sort ++ ": " ++ message,
      true,
      String.is_substring(message, ~substring),
    )
  );
};

let broken_expression = () =>
  info_map_of("let x = 1 2 in x")
  |> Id.Map.data
  |> List.find_exn(~f=i => Cls.equal(Info.cls_of(i), Exp(MultiHole)))
  |> has_guidance("expression");

/* Give every sort its own id, distinct from the enclosing recovery hole
   and its parts. A stranded rule has no Info of its own. */
let broken_terms = {
  let parts = (): list(Any.t) => [
    Exp(Exp.fresh(EmptyHole)),
    Exp(Exp.fresh(EmptyHole)),
  ];
  let cases: list((string, Any.t)) = [
    ("signature item", Sig(Sig.fresh(Sig.hole(parts())))),
    ("module item", Mod(Mod.fresh(Mod.hole(parts())))),
    ("module name", MPat(MPat.fresh(MPat.hole(parts())))),
    ("theorem name", Hyp(Hyp.fresh(Hyp.hole(parts())))),
    ("label", Label(IdTagged.fresh(Label.hole(parts())))),
    ("type pattern", TPat(TPat.fresh(TPat.hole(parts())))),
    ("pattern", Pat(Pat.fresh(Pat.hole(parts())))),
    ("type", Typ(Typ.fresh(Typ.hole(parts())))),
  ];
  List.map(cases, ~f=((sort, term)) =>
    Alcotest.test_case(
      "broken " ++ sort ++ " guidance",
      `Quick,
      () => {
        let infos = statics(Exp.fresh(MultiHole([term])));
        has_guidance(sort, Id.Map.find_exn(infos, Any.rep_id(term)));
      },
    )
  );
};

module Number = {
  let number_info = src => statics(AtOnce.exp(src));
  let doc = (sort, info_map): ET.doc =>
    info_map
    |> Id.Map.data
    |> List.concat_map(~f=swept_docs)
    |> List.find_exn(~f=(d: ET.doc) =>
         switch (sort, d.form.id) {
         | (`Exp, Web.ExplainThisForm.IntExp | SIntExp | NatExp | FloatExp)
         | (`Pat, Web.ExplainThisForm.IntPat | SIntPat | FloatPat) => true
         /* Only the requested numeric sort counts. A case also has a numeric scrutinee and branch bodies. */
         | _ => false
         }
       );
  let pat_doc = number =>
    doc(`Pat, number_info("case 1 | " ++ number ++ " => 1 | _ => 2 end"));

  let fun_or_let_explanation = (src: string): string =>
    number_info(src)
    |> Id.Map.data
    |> List.concat_map(~f=swept_docs)
    |> List.find_map_exn(~f=(d: ET.doc) =>
         switch (d.form.id) {
         | Web.ExplainThisForm.FunctionExp(Int | SInt | Float)
         | Web.ExplainThisForm.LetExp(Int | SInt | Float) =>
           Some(d.explanation)
         /* The surrounding binder must name the value independently of its subterms. */
         | _ => None
         }
       );
  let form_text = (d: ET.doc) =>
    Printer.of_segment(~holes="?", d.form.syntactic_form);
  let check_heading = (label, sort: Haz3lcore.Sort.t, d: ET.doc) =>
    switch (d.form.syntactic_form) {
    | [Tile(t)] =>
      Alcotest.(check(bool))(
        label ++ " sort",
        true,
        Haz3lcore.Sort.equal(t.sort, sort)
        && Haz3lcore.Sort.equal(Haz3lcore.Tile.mold(t).out, sort),
      )
    /* A literal must have one tile carrying the sort of the entire heading. */
    | _ => Alcotest.fail(label ++ ": heading is not one tile")
    };
  let check_number = (number, expected) => {
    let e_doc = doc(`Exp, number_info(number));
    check_heading(number ++ " exp heading", Exp, e_doc);
    Alcotest.(check(string))(
      number ++ " exp heading",
      expected,
      form_text(e_doc),
    );
    Alcotest.(check(bool))(
      "expression prose names " ++ number,
      true,
      String.is_substring(e_doc.explanation, ~substring="`" ++ number ++ "`"),
    );
    let p_doc = pat_doc(number);
    check_heading(number ++ " pat heading", Pat, p_doc);
    Alcotest.(check(string))(
      number ++ " pat heading",
      expected,
      form_text(p_doc),
    );
    Alcotest.(check(bool))(
      number ++ " pat explanation names " ++ number,
      true,
      String.is_substring(p_doc.explanation, ~substring="`" ++ number ++ "`"),
    );
    let f_exp = fun_or_let_explanation("fun " ++ number ++ " -> 1");
    Alcotest.(check(bool))(
      number ++ " fun explanation names " ++ number,
      true,
      String.is_substring(f_exp, ~substring="`" ++ number ++ "`"),
    );
    let l_exp = fun_or_let_explanation("let " ++ number ++ " = 1 in 1");
    Alcotest.(check(bool))(
      number ++ " let explanation names " ++ number,
      true,
      String.is_substring(l_exp, ~substring="`" ++ number ++ "`"),
    );
  };
  /* A decimal pattern that fits keeps every digit in its heading. */
  let pattern_keeps_spelling = number => {
    let heading = form_text(pat_doc(number));
    Alcotest.(check(string))(
      "pattern heading for " ++ number,
      number,
      heading,
    );
  };
  /* Selecting parentheses preserves the inner decimal’s trailing zero. */
  let wrapper_keeps_spelling = number => {
    let wrapped = "(" ++ number ++ "0)";
    let outer =
      find_info(
        wrapped,
        fun
        | InfoExp({ user_term: { term: Parens(_), _ }, _ }) => true
        /* Selecting the atom instead would bypass the wrapper. */
        | _ => false,
      );
    switch (doc_of(~docs, outer)) {
    | Some(d) =>
      Alcotest.(check(string))(
        "wrapped heading for " ++ wrapped,
        number ++ "0",
        form_text(d),
      )
    | None => Alcotest.fail("missing heading for " ++ wrapped)
    };
  };
  let decimal_headings = ((zeros, digit)) => {
    let number = "0." ++ String.make(zeros, '0') ++ string_of_int(digit);
    pattern_keeps_spelling(number);
    wrapper_keeps_spelling(number);
    true;
  };

  let spelling = () => {
    check_number("0.00000000000000000001", "0.00000000000000000001");
    check_number("0.00000000000000000002", "0.00000000000000000002");
    check_number("0.10", "0.10");
    let first = String.make(16, '1');
    let last = String.make(15, '1');
    List.iter(["00", "01"], ~f=middle =>
      check_number(first ++ middle ++ last, first ++ "…" ++ last)
    );

    check_number("100000000000000000000", "100000000000000000000");
    let long_int = "1234567890" ++ String.make(40, '0') ++ "9876543210";
    check_number(long_int, "1234567890000000…000009876543210");
    let long_float = "0." ++ String.make(57, '0') ++ "1";
    check_number(long_float, "0.00000000000000…000000000000001");
    check_number(String.make(32, '1'), String.make(32, '1'));
    check_number(
      String.make(33, '1'),
      String.make(16, '1') ++ "…" ++ String.make(15, '1'),
    );
    /* Without a lexeme (synthetic terms), canonical spelling (never scientific
       notation) is used for int, sint, nat, and float, in both exp and pat. */
    let check_synthetic_exp = (label, atom, expected) => {
      let e: Exp.t = IdTagged.fresh(Atom(atom): Exp.term);
      let d = doc(`Exp, statics(e));
      Alcotest.(check(string))(label, expected, form_text(d));
    };
    let check_synthetic_pat = (label, atom, expected) => {
      let p: Pat.t = IdTagged.fresh(Atom(atom): Pat.term);
      let e: Exp.t =
        IdTagged.fresh(
          Fun(
            p,
            IdTagged.fresh(Atom(Int(Bigint.one)): Exp.term),
            None,
            None,
          ): Exp.term,
        );
      let d = doc(`Pat, statics(e));
      Alcotest.(check(string))(label ++ " heading", expected, form_text(d));
      Alcotest.(check(bool))(
        label ++ " explanation",
        true,
        String.is_substring(d.explanation, ~substring="`" ++ expected ++ "`"),
      );
    };
    check_synthetic_exp(
      "synthetic float exp 1e-20",
      Float(1e-20),
      "0.00000000000000000001",
    );
    check_synthetic_pat(
      "synthetic float pat 1e-20",
      Float(1e-20),
      "0.00000000000000000001",
    );
    check_synthetic_exp("synthetic sint exp", SInt(42), "42");
    check_synthetic_pat("synthetic sint pat", SInt(42), "42");
    check_synthetic_exp(
      "synthetic nat exp",
      Nat(Bigint.of_string("100000000000000000000")),
      "100000000000000000000",
    );
    check_synthetic_pat(
      "synthetic nat pat",
      Nat(Bigint.of_string("100000000000000000000")),
      "100000000000000000000",
    );
  };
};

let tests = (
  "ExplainThis",
  explanations
  @ narrow_color_map_tests
  @ link_highlight_law
  @ example_markdown_cases
  @ broken_terms
  @ [
    Alcotest.test_case("syntax form hover", `Quick, syntax_form_hover),
    Alcotest.test_case(
      "partial application links",
      `Quick,
      partial_application_links,
    ),
    Alcotest.test_case(
      "comparison operator example captions do not say 'is less not less'",
      `Quick,
      op_comparison_example_messages,
    ),
    Alcotest.test_case(
      "string patterns preserve empty strings, backticks and line breaks in Markdown",
      `Quick,
      string_pattern_markdown,
    ),
    Alcotest.test_case(
      "fun and let with invalid patterns explain the invalid pattern",
      `Quick,
      fun_and_let_invalid_pat,
    ),
    Alcotest.test_case(
      "ForallExp, FixFExp, and UseExp use the child sort required by the grammar",
      `Quick,
      binder_sorts,
    ),
    Alcotest.test_case(
      "DrvDoc MatchedArrow and Let explanations match their syntactic forms",
      `Quick,
      drvdoc_matched_arrow_and_let,
    ),
    Alcotest.test_case(
      "derivation PartialCorrect message has no stray closing paren",
      `Quick,
      deduction_partial_correct_no_stray_paren,
    ),
    Alcotest.test_case(
      "rendered captions have no raw backticks",
      `Quick,
      plain_captions,
    ),
    Alcotest.test_case(
      "derivation types and invalid type parameters render inline code",
      `Quick,
      markdown_prose,
    ),
    Alcotest.test_case(
      "labeled function explanation has valid markdown and no hardcoded names",
      `Quick,
      function_labeled_markdown,
    ),
    Alcotest.test_case(
      "LetExp specificity menus match their forms",
      `Quick,
      let_expanders,
    ),
    Alcotest.test_case(
      "let string literal example describes \"abc\" not true",
      `Quick,
      let_str_example_message,
    ),
    Alcotest.test_case(
      "let f(x) and f(x) pattern have accurate explanations",
      `Quick,
      funap_let_and_pat_explanations,
    ),
    Alcotest.test_case(
      "ColorSteps only assigns colors defined in explainthis.css",
      `Quick,
      color_steps_match_css,
    ),
    Alcotest.test_case(
      "unit expression () explains the trivial value",
      `Quick,
      unit_exp_doc,
    ),
    Alcotest.test_case(
      "folded types explain the wrapped type",
      `Quick,
      folded_types,
    ),
    Alcotest.test_case(
      "filter_pause and filter_eval examples demonstrate their own filters",
      `Quick,
      filter_examples,
    ),
    Alcotest.test_case(
      "float_minus example matches its stated result",
      `Quick,
      float_minus_example,
    ),
    Alcotest.test_case(
      "bool_or examples evaluate to their stated results",
      `Quick,
      bool_or_examples,
    ),
    Alcotest.test_case(
      "quoted operator and keyword labels do not crash ExplainThis",
      `Quick,
      quoted_labels,
    ),
    Alcotest.test_case(
      "broken expression guidance",
      `Quick,
      broken_expression,
    ),
    Alcotest.test_case("parenthesized primitive type", `Quick, wrapped_arrow),
    Alcotest.test_case("a shadowed string_compare", `Quick, shadowed_builtin),
    Alcotest.test_case(
      "primitive functions before and after lookup",
      `Quick,
      builtin_explanations,
    ),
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
          ("let ^^fold(x) = 1 in x", "LetExp", "1,^^fold(x),x"),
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
            ET.decide(
              ~docs,
              ~indicated=Some(Info.id_of(info)),
              ~projector=None,
              Some(info),
            );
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
                 | Projector(_) => is_folded_type(user_term)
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
                 | Parens(_) => is_folded_type(user_term)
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
    Alcotest.test_case(
      "number literals show as written and shorten in the middle", `Quick, () =>
      Number.spelling()
    ),
    Alcotest.test_case(
      "numeric pattern headings render as patterns",
      `Quick,
      rendered_pattern_heading,
    ),
    coverage_case,
    pairing_case,
    invalid_heads,
    mixed_header,
    header_case,
    ...body_law
       @ literal_laws
       @ form_integrity_cases
       @ [
         parameterized_types_vdom_case,
         capitalized_reference_case,
         invalid_type_name,
         module_name_docs,
         signature_module_item,
       ]
       @ type_name_cases
       @ List.map(~f=golden_case, corpus),
  ]
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=40,
      "Decimal patterns and parenthesized decimals keep their spelling",
      QCheck.make(QCheck.Gen.(pair(int_range(19, 28), int_range(1, 9)))),
      Number.decimal_headings,
    ),
);

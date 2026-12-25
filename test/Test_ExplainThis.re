open Haz3lcore;
open Language;

module ET = Web.ExplainThis;

/* Property-based test ensuring ExplainThis never raises while producing
   documentation for any sub-term of an expression. The documentation for
   each form substitutes term ids into its explanation string via a format,
   so a mismatch between the number of `%s` placeholders and the number of
   supplied arguments crashes at runtime. This test guards against that. */

let globals = Web.Globals.Model.init(~settings=Web.Settings.Model.init, ());
let docs = Web.ExplainThisModel.init;

let statics = term =>
  fst(
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      term,
    ),
  );

let qcheck_explainthis_does_not_crash =
  QCheck.Test.make(
    ~name="ExplainThis.decide does not crash",
    ~count=1000,
    QCheck_Util.arb_exp(~minimal_idents=true, 12),
    exp => {
    /* Statics failures are out of scope; we only assert that ExplainThis
       itself does not raise for any sub-term it is asked to document. The
       color map is harvested too, since that is where the explanation's
       markdown is parsed. */
    switch (statics(exp)) {
    | exception _ => true
    | info_map =>
      Id.Map.iter(
        info_map,
        ~f=(info: Info.t) => {
          let _ =
            ET.color_map_of(
              ~globals,
              ET.decide(~docs, ~indicated=None, Some(info)),
            );
          ();
        },
      );
      true;
    }
  });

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

   The property test above only asserts that `decide` doesn't raise. Nothing
   pinned down *which* sub-term each explanation actually links to, which is
   exactly what a refactor of the coloring/specificity plumbing moves around.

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
  switch (ET.decide(~docs, ~indicated=None, Some(info))) {
  | ET.Doc(d) => Some(d)
  | ET.NoDoc
  | ET.Prose(_)
  | ET.Markdown(_)
  | ET.DrvSyntax(_) => None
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
         let docs': Web.ExplainThisModel.t = {
           ...Web.ExplainThisModel.init,
           groups: [
             {
               group: d.group.id,
               selected: form.id,
             },
           ],
         };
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
   exercise a doc form the refactor touches. Hand-written because
   AST.gen_exp_sized cannot produce Asc, SInt/Nat, module forms or pipelines. */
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
  /* Type functions — reaches TypFunctionExp. */
  ("typfun", "typfun a -> fun x : a -> x"),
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
fun x:(Int) -> x => (FunctionExp Base) colorings=[x,x:(Int)]
fun x:(Int) -> x => (FunctionExp Var) colorings=[x,x]
x => VarExp colorings=[]
x => VarPat colorings=[]
x:(Int) => TypAnnPat colorings=[Int,x]|},
  ),
  (
    "let-annot-pat",
    {|1 => IntExp colorings=[]
Int => IntTyp colorings=[]
let x:(Int) = 1 in x => (LetExp Base) colorings=[1,x]
let x:(Int) = 1 in x => (LetExp Var) colorings=[1,x,x]
x => VarExp colorings=[]
x => VarPat colorings=[]
x:(Int) => TypAnnPat colorings=[Int,x]|},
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
fun x:(a) -> x => (FunctionExp Base) colorings=[x,x:(a)]
fun x:(a) -> x => (FunctionExp Var) colorings=[x,x]
typfun a -> fun x:(a) -> x => TypFunctionExp colorings=[a,fun x:(a) -> x]
x => VarExp colorings=[]
x => VarPat colorings=[]
x:(a) => TypAnnPat colorings=[a,x]|},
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
plus(1, _) => DeferredApExp colorings=[_,plus]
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
];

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

   Note what is absent. `FunctionExp(Base)` and `LetExp(Base)` never appear as a
   *group*: they name the shared least-specific form, and `decide` always
   dispatches to a more specific group that contains it. `FunctionExp(Tuple)` and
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
  "DeferredApExp",
  "DotExp",
  "EmptyHoleExp",
  "FunApExp",
  "IfExp",
  "IntExp",
  "IntPat",
  "IntTyp",
  "Label",
  "LabeledExp",
  "LabeledPat",
  "ListConcatExp",
  "ListExp",
  "PipelineExp",
  "SeqExp",
  "TestExp",
  "Tuple2Exp",
  "Tuple2Pat",
  "Tuple3Exp",
  "Tuple3Pat",
  "TupleExp",
  "TuplePat",
  "TyAliasExp",
  "TypAnnPat",
  "TypFunctionExp",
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
     admits the groups, but OpExp defines no docs for them, so they fall through
     to "No docs available".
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
        Some(info),
      )
    ) {
    | ET.Doc(d) => Web.ExplainThisForm.show_group_id(d.group.id)
    | ET.NoDoc
    | ET.Prose(_)
    | ET.Markdown(_)
    | ET.DrvSyntax(_) => Alcotest.fail("no doc for the tuple")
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
      switch (ET.decide(~docs, ~indicated, Some(info))) {
      | ET.Doc(d) => Web.ExplainThisForm.show_group_id(d.group.id)
      | ET.NoDoc
      | ET.Prose(_)
      | ET.Markdown(_)
      | ET.DrvSyntax(_) => Alcotest.fail("no doc")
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
      | InfoTyp({ user_term: { term: Prod(entries), _ }, _ }) =>
        Some((TupleEntry.eq_ids(entries), info))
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
let expand_arrow_fits_one_column = () => {
  let font_metrics: Web.FontMetrics.t = {
    row_height: 20.,
    col_width: 9.,
  };
  Alcotest.(check(string))(
    "arrow base is exactly one column wide",
    "position: absolute; top: 20.000000px; border-left-width: 4.500000px; border-right-width: 4.500000px; border-top-width: 4.500000px;",
    ET.expand_arrow_style(font_metrics),
  );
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

let number_literal_spelling = () => {
  let exp_doc = (src: string): ET.doc =>
    info_map_of(src)
    |> Id.Map.data
    |> List.concat_map(~f=swept_docs)
    |> List.find_exn(~f=(d: ET.doc) =>
         switch (d.form.id) {
         | Web.ExplainThisForm.IntExp
         | Web.ExplainThisForm.SIntExp
         | Web.ExplainThisForm.NatExp
         | Web.ExplainThisForm.FloatExp => true
         | _ => false
         }
       );
  let pat_doc = (src: string): ET.doc =>
    info_map_of(src)
    |> Id.Map.data
    |> List.concat_map(~f=swept_docs)
    |> List.find_exn(~f=(d: ET.doc) =>
         switch (d.form.id) {
         | Web.ExplainThisForm.IntPat
         | Web.ExplainThisForm.SIntPat
         | Web.ExplainThisForm.FloatPat => true
         | _ => false
         }
       );
  let fun_or_let_explanation = (src: string): string =>
    info_map_of(src)
    |> Id.Map.data
    |> List.concat_map(~f=swept_docs)
    |> List.find_map_exn(~f=(d: ET.doc) =>
         switch (d.form.id) {
         | Web.ExplainThisForm.FunctionExp(Int | SInt | Float)
         | Web.ExplainThisForm.LetExp(Int | SInt | Float) =>
           Some(d.explanation)
         | _ => None
         }
       );
  let form_text = (d: ET.doc) =>
    Printer.of_segment(~holes="?", d.form.syntactic_form);
  /* The heading is one tile of the number's own sort, which gives its color,
     and is short enough for the sidebar. */
  let check_heading = (label, sort: Haz3lcore.Sort.t, d: ET.doc) =>
    switch (d.form.syntactic_form) {
    | [Tile(t)] =>
      Alcotest.(check(bool))(
        label ++ " sort",
        true,
        Haz3lcore.Sort.equal(t.sort, sort)
        && Haz3lcore.Sort.equal(Haz3lcore.Tile.mold(t).out, sort),
      );
      Alcotest.(check(bool))(
        label ++ " length",
        true,
        Haz3lcore.Token.length(form_text(d)) <= 32,
      );
    | _ => Alcotest.fail(label ++ ": heading is not one tile")
    };
  let check_number = (number, expected) => {
    let e_doc = exp_doc(number);
    check_heading(number ++ " exp heading", Exp, e_doc);
    Alcotest.(check(string))(
      number ++ " exp heading",
      expected,
      form_text(e_doc),
    );
    let p_doc = pat_doc("case 1 | " ++ number ++ " => 1 | _ => 2 end");
    check_heading(number ++ " pat heading", Pat, p_doc);
    Alcotest.(check(string))(
      number ++ " pat heading",
      expected,
      form_text(p_doc),
    );
    Alcotest.(check(bool))(
      number ++ " pat explanation names " ++ expected,
      true,
      String.is_substring(
        p_doc.explanation,
        ~substring="`" ++ expected ++ "`",
      ),
    );
    let f_exp = fun_or_let_explanation("fun " ++ number ++ " -> 1");
    Alcotest.(check(bool))(
      number ++ " fun explanation names " ++ expected,
      true,
      String.is_substring(f_exp, ~substring="`" ++ expected ++ "`"),
    );
    let l_exp = fun_or_let_explanation("let " ++ number ++ " = 1 in 1");
    Alcotest.(check(bool))(
      number ++ " let explanation names " ++ expected,
      true,
      String.is_substring(l_exp, ~substring="`" ++ expected ++ "`"),
    );
  };
  check_number("0.00000000000000000001", "0.00000000000000000001");
  check_number("0.10", "0.10");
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
    let d =
      statics(e)
      |> Id.Map.data
      |> List.concat_map(~f=swept_docs)
      |> List.find_exn(~f=(d: ET.doc) =>
           switch (d.form.id) {
           | Web.ExplainThisForm.IntExp
           | Web.ExplainThisForm.SIntExp
           | Web.ExplainThisForm.NatExp
           | Web.ExplainThisForm.FloatExp => true
           | _ => false
           }
         );
    Alcotest.(check(string))(label, expected, form_text(d));
  };
  let check_synthetic_pat = (label, atom, expected) => {
    let p: Pat.t = IdTagged.fresh(Atom(atom): Pat.term);
    let e: Exp.t =
      IdTagged.fresh(
        Fun(p, IdTagged.fresh(Atom(Int(Bigint.one)): Exp.term), None, None): Exp.term,
      );
    let d =
      statics(e)
      |> Id.Map.data
      |> List.concat_map(~f=swept_docs)
      |> List.find_exn(~f=(d: ET.doc) =>
           switch (d.form.id) {
           | Web.ExplainThisForm.IntPat
           | Web.ExplainThisForm.SIntPat
           | Web.ExplainThisForm.FloatPat => true
           | _ => false
           }
         );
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

let tests = (
  "ExplainThis",
  narrow_color_map_tests
  @ [
    QCheck_alcotest.to_alcotest(qcheck_explainthis_does_not_crash),
    Alcotest.test_case("negation labels re-kind by class", `Quick, () =>
      negation_labels()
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
      number_literal_spelling()
    ),
    coverage_case,
    pairing_case,
    ...List.map(~f=golden_case, corpus),
  ],
);

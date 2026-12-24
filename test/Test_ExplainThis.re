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
/* Folds `f` over every doc decision `programs` produce, with every form of
   every reached group selected in turn. */
let over_docs =
    (programs: list(string), f: (Id.Map.t(Info.t), ET.doc) => list('a))
    : list('a) =>
  programs
  |> List.concat_map(~f=src => {
       let info_map = info_map_of(src);
       Id.Map.fold(
         info_map, ~init=[], ~f=(~key as _id, ~data as info: Info.t, acc) =>
         List.concat_map(~f=f(info_map), swept_docs(info)) @ acc
       );
     });

let over_corpus_docs = f => over_docs(List.map(~f=snd, corpus), f);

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

/* Example messages are markdown, like explanations (issue #2302): a code span
   renders as code rather than showing its backticks, and a message is one
   unbroken paragraph, so a multi-line literal cannot turn into a code block or
   gain line breaks mid-sentence. */
module H = Virtual_dom_test_helpers.Node_helpers;

let rendered_message = (message: string) =>
  H.unsafe_convert_exn(
    ET.example_message_view(
      ~globals,
      ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
      message,
    ),
  );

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
  ex.message
  |> String.split(~on='`')
  |> List.filteri(~f=(i, _) => i % 2 == 0)
  |> List.exists(~f=has_code)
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
      List.map(~f=snd, corpus)
      @ message_programs
      |> List.concat_map(~f=src => examples_documenting(info_map_of(src)))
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
  /* The one kind of error that captions name: another error would otherwise
     stand in for it. */
  let marks =
    List.concat_map(error_ids, ~f=id =>
      Id.Map.find(info_map, id)
      |> Option.value_map(~default=[], ~f=Info.marks_of)
    );
  let inexhaustive =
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
  let kind =
    Bool.equal(inexhaustive, says("inexhaustive match error"))
      ? []
      : [
        fault(
          "does not have an inexhaustive match as its only error, or does not say so",
        ),
      ];
  let result =
    switch (named_result(ex.message)) {
    | None => []
    | Some(expected) =>
      let applied =
        switch (named_argument(ex.message)) {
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
  let tests = {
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
        |> List.map(~f=((_, reports)) => TestMap.joint_status(reports));
      List.equal(Poly.equal, statuses, [expected])
        ? [] : [fault("does not have the test result its caption says")];
    };
  };
  let stop =
    switch (named_stop(ex.message)) {
    | None => []
    | Some(expected) =>
      let actual = first_stop(Test_Evaluator_Prelude.elaborate(program));
      /* The stepper's expression is still inside its filters. */
      Equality.semantic.exp(
        Test_Evaluator_Prelude.parse_exp(expected),
        actual,
      )
        ? []
        : [
          fault(
            "first stops at "
            ++ print_any(Exp(actual))
            ++ ", not "
            ++ expected,
          ),
        ];
    };
  holes @ error @ kind @ result @ tests @ stop;
};

/* Ids that no checked example has: most have no example at all, and no
   program leads to the SInt literal's, which is the Int one. Every other id must
   be checked, so that an example no program here reaches is noticed. */
let unchecked_ids: list(Web.ExplainThisForm.example_id) = [
  TypFun(EmptyHole),
  TypFun(MultiHole),
  TypFun(Var),
  Fun(SIntLit),
  Let(TupLabel),
  Theorem,
  ProofOf,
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

/* `example_explanation_view` (the part of `example_view` beside the example
   editor, which needs a DOM) puts the feedback widget after the markdown
   contents. */
let explanation_shape = (~feedback) => {
  let contents =
    H.unsafe_convert_exn(
      ET.example_explanation_view(
        ~globals,
        ~inject=_ => Virtual_dom.Vdom.Effect.Ignore,
        ~feedback,
        "Applies `f` to each element.",
      ),
    );
  (
    List.length(
      H.select(
        contents,
        ~selector=".explanation > .explanation-contents .code",
      ),
    ),
    /* Pins the order: the feedback widget must be the last child, right after
       the markdown contents. */
    List.length(
      H.select(
        contents,
        ~selector=
          ".explanation > .explanation-contents:first-child + .feedback:last-child",
      ),
    ),
  );
};

let example_markdown_cases = [
  Alcotest.test_case(
    "example explanation renders message then optional feedback",
    `Quick,
    () => {
      let feedback_widget =
        Virtual_dom.Vdom.Node.div(
          ~attrs=[Util.WebUtil.clss(["feedback"])],
          [],
        );
      Alcotest.check(
        Alcotest.(pair(int, int)),
        "no feedback",
        (1, 0),
        explanation_shape(~feedback=[]),
      );
      Alcotest.check(
        Alcotest.(pair(int, int)),
        "feedback",
        (1, 1),
        explanation_shape(~feedback=[feedback_widget]),
      );
    },
  ),
  Alcotest.test_case("example messages render as markdown", `Quick, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "example messages not rendered as a single markdown paragraph",
      [],
      List.filter_map(~f=malformed_caption, Lazy.force(captioned_examples)),
    )
  ),
  Alcotest.test_case("example messages keep code in backticks", `Quick, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "example messages with code outside backticks",
      [],
      List.filter_map(~f=code_outside_spans, Lazy.force(captioned_examples)),
    )
  ),
  Alcotest.test_case("every example is checked", `Quick, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "ids of examples that no program leads to",
      List.map(~f=Web.ExplainThisForm.show_example_id, unchecked_ids),
      ids_not_reached(),
    )
  ),
  Alcotest.test_case("example programs do what their captions say", `Quick, () =>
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
      let contents = rendered_message("Applies `f` to *each* element.");
      Alcotest.check(
        Alcotest.(pair(list(string), string)),
        "code spans and text",
        (["f"], "Applies f to each element."),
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
  narrow_color_map_tests
  @ example_markdown_cases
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
    Alcotest.test_case("explanations spell floats in full", `Quick, () =>
      float_spelling()
    ),
    coverage_case,
    pairing_case,
    ...List.map(~f=golden_case, corpus),
  ],
);

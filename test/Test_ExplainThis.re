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
type T = (None + Some(Int)) in let Some(a) = Some(2) in a => TyAliasExp colorings=[None + Some(Int),T]|},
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
let (1  2) = 1 in 2 => (LetExp Base) colorings=[1,1  2,2]
let (1  2) = 1 in 2 => (LetExp MultiHole) colorings=[1,1  2,2]|},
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
    {|() => TrivPat colorings=[]
() => TupleExp colorings=[]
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
type T = (A + B) in let A = A in 2 => TyAliasExp colorings=[A + B,T]|},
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
let x:(Int) = 1 in x => (LetExp Base) colorings=[1,x,x]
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
   dispatches to a more specific group that contains it. `FunctionExp(Tuple)` is
   only dispatched for tuples of size other than 2 or 3, and no function in the
   corpus takes one. */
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
  "DeferredApExp",
  "DotExp",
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
  "LabelledSumTyp",
  "ListConcatExp",
  "ListExp",
  "ListLitPat",
  "ListNilPat",
  "MultiHolePat",
  "PipelineExp",
  "SeqExp",
  "StrPat",
  "StringExp",
  "SumTypNullaryConstructorDef",
  "TestExp",
  "TrivPat",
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

/* Every let form, at every level of specificity, links the let's body: the
   body is where the pattern's bindings are in scope, so a form that leaves it
   unhighlighted explains only half the construct (issue #906). The body must be
   both a coloring (so the syntactic form's `e_body` lights up) and a link in
   the explanation (so the user's body lights up in the editor). */
let unlinked_let_bodies = (info_map, info: Info.t): list(string) =>
  switch (info) {
  | InfoExp({ user_term: { term: Let(_, _, body), _ }, _ }) =>
    let body_id = Exp.rep_id(body);
    swept_docs(info)
    |> List.filter(~f=(d: ET.doc) =>
         !List.exists(d.colorings, ~f=((_, id)) => Id.equal(id, body_id))
         || !
              String.is_substring(
                d.explanation,
                ~substring=Id.to_string(body_id),
              )
       )
    |> List.map(~f=(d: ET.doc) =>
         Web.ExplainThisForm.show_form_id(d.form.id)
         ++ " does not link the body "
         ++ canonical_id(info_map, body_id)
       );
  /* Only a `Let` has a let body: no other term or info, whatever constructors
     are added, has one to link. */
  | _ => []
  };

let let_body_case =
  Alcotest.test_case("every let form links the body", `Quick, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "let forms that leave the body unlinked",
      [],
      corpus
      |> List.concat_map(~f=((_name, src)) => {
           let info_map = info_map_of(src);
           Id.Map.data(info_map)
           |> List.concat_map(~f=unlinked_let_bodies(info_map));
         })
      |> List.dedup_and_sort(~compare=Poly.compare),
    )
  );

/* A function-definition let `let f(x) = e in body` brings only `f` into scope
   in the body; `x` is in scope in the definition. So no level of an `ApFunc`
   let, not even the least specific, may say the pattern's variables reach the
   body. Every level must instead name the function. */
let misscoped_function_lets = (info_map, info: Info.t): list(string) =>
  swept_docs(info)
  |> List.filter(~f=(d: ET.doc) =>
       Poly.equal(d.group.id, Web.ExplainThisForm.LetExp(ApFunc))
       && (
         String.is_substring(d.explanation, ~substring="Any variables bound")
         || !String.is_substring(d.explanation, ~substring="The [*function*]")
       )
     )
  |> List.map(~f=(d: ET.doc) =>
       Web.ExplainThisForm.show_form_id(d.form.id)
       ++ " misdescribes what "
       ++ canonical_id(info_map, Info.id_of(info))
       ++ " binds in its body"
     );

let function_let_scope_case =
  Alcotest.test_case(
    "function lets bind only the function in the body", `Quick, () =>
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "ApFunc let forms that misdescribe the body's scope",
      [],
      corpus
      |> List.concat_map(~f=((_name, src)) => {
           let info_map = info_map_of(src);
           Id.Map.data(info_map)
           |> List.concat_map(~f=misscoped_function_lets(info_map));
         })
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
    let_body_case,
    function_let_scope_case,
    ...List.map(~f=golden_case, corpus),
  ],
);

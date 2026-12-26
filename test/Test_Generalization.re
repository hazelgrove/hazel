open Alcotest;
open Language;
open Test_Statics_Prelude;

module Written = Test_ImplicitQuantificationLaws;

let check_value = (src, expected) => {
  let (map, elaborated) = Test_Inference.checked(AtOnce.exp(src));
  check(list(string), src, [], messages(map));
  check(
    Test_Evaluator_Prelude.testable_exp(~ignore_constructor_types=true, ()),
    src,
    Written.result(snd(Test_Inference.checked(AtOnce.exp(expected)))),
    Written.result(elaborated),
  );
  elaborated;
};
let check_program = (~poly,src,expected) => {
  let elaborated = check_value(src,expected);
  let rec last = (e:Exp.t) => switch(e.term){
    | Let(_,_,{term:Let(_),_} as body) => last(body)
    | Let(_,def,_) => Written.inserts(def)
    | _ => false
  };
  check(bool, src, poly, last(elaborated));
};

let functions = [
  (true, "let f(x) = if true then x else f(x) in f(2)", "2"),
  (true, "let id = fun x -> x in (id(1),id(true))", "(1,true)"),
  (true, "let id(x) = x in (id(1),id(true))", "(1,true)"),
  (true, "let id(x) = x in id@<Int>(2)", "2"),
  (true, "let f(x) = (x,x) in f(1)", "(1,1)"),
  (true, "let f(x) = fun y -> x in f(1)(true)", "1"),
  (true, "let f(x) = let y = x in y in f(1)", "1"),
  (false, "let f(x) = x + 1 in if true then 0 else f(false)", "0"),
  (false, "let f(x) = (x + 1, x && true) in 0", "0"),
  (false, "let f(x) = x(x) in 0", "0"),
  (false, "let f(x) = x.a in f((a=2,b=3))", "2"),
  (false, "let f(x : ?) = x in (f(1),f(true))", "(1,true)"),
];

let compose = "let compose : (b -> c, a -> b) -> a -> c = fun (g,f) -> fun x -> g(f(x)) in let id : a -> a = fun x -> x in ";
let take = "let take : ([a],Int) -> [a] = fun (xs,n) -> if n == 0 then [] else case xs | [] => [] | x :: ys => x :: take(ys,n - 1) end in ";
let computed = [
 (true,compose ++ "let both = compose(id,id) in (both(1),both(true))","(1,true)"),
 (true,compose ++ "let both = compose(id,id) in both@<Bool>(true)","true"),
 (false,compose ++ "let both = compose@<?, ?, ?>(id,id) in (both(1),both(true))","(1,true)"),
 (false,compose ++ "let both : ? -> ? = compose(id,id) in (both(1),both(true))","(1,true)"),
 (false,compose ++ "let both = compose(id@<?>,id@<?>) in (both(1),both(true))","(1,true)"),
 (false,compose ++ "let both = compose(id@<?>,id) in (both(1),both(true))","(1,true)"),
 (true,take ++ "let first3 = take(_, 3) in first3([1, 2, 3, 4])","[1,2,3]"),
 (true,take ++ "let first3 = take(_, 3) in (first3([1, 2, 3, 4]), first3([\"a\"]))","([1,2,3],[\"a\"])"),
 (true,"let keep : ([a],Int) -> [a] = fun (l,n) -> l in let f = keep(_,3) in (f([1]),f([\"a\"]))","([1],[\"a\"])"),
 (true,"let f = if true then fun x -> x else fun x -> x in (f(1),f(true))","(1,true)"),
 (false,"let id : a -> a = fun x -> x in let x = id(3) in x+x","6"),
];

let observed = [
 Test_Evaluator_Probes.probe_line_test(
  "computation repeated, both samples kept",
  "let f = (^^probe(3); fun x -> x) in (f(1), f(true))", [(0,["3","3"])]),
 Test_Evaluator_Probes.probe_line_test(
  "ordinary computation keeps its single sample",
  "let f = (^^probe(3); fun (x : ?) -> x) in (f(1), f(true))", [(0,["3"])]),
];
let counts = (~uses, ~failures, ~unfinished, src) =>
 test_case("tests in " ++ src,`Quick, () => {
   let (m,e) = Test_Inference.checked(AtOnce.exp(src));
   check(list(string), src, [], messages(m));
   let (_,state) = Evaluator.evaluate(~env=Builtins.env_init,e);
   let results = TestResults.mk_results(EvaluatorState.get_tests(state));
   check(int,"one site",1,results.total);
   check(int,"failed",failures,results.failing);
   check(int,"unfinished",unfinished,results.unfinished);
   check(int,"reports",uses,List.length(snd(List.hd_exn(results.test_map))));
 });
let reports = [
 counts(~uses=2,~failures=0,~unfinished=0,"let f = (test true end; fun x -> x) in (f(1),f(true))"),
 counts(~uses=2,~failures=1,~unfinished=0,"let f = (test false end; fun x -> x) in (f(1),f(true))"),
 counts(~uses=0,~failures=0,~unfinished=1,"let f = (test false end; fun x -> x) in 0"),
 counts(~uses=0,~failures=0,~unfinished=1,"let f = typfun a -> (test false end; fun (x : a) -> x) in 0"),
];

let modules = [
 ("module M = { let id(x) = x } in (M.id@<Int>(1), M.id(true))","(1,true)"),
 ("module M = { let id = fun x -> x; let f = id(1) } in (M.f, M.id(true))","(1,true)"),
 (compose ++ "module M = { let both = compose(id,id) } in (M.both@<Int>(1), M.both(true))","(1,true)"),
 ("module M : { let id : ? -> ? } = { let id(x) = x } in (M.id(1), M.id(true))","(1,true)"),
] |> List.map(~f=((src,expected)) =>
 test_case(src,`Quick, () => ignore(check_value(src,expected))));

let options = "let none : () -> Option(a) = fun () -> None in let length : [a] -> Int = fun xs -> 2 in ";
let shown = (prefix, name) => test_case("list inspected as Option(" ++ name ++ ")",`Quick, () => {
  let src = options ++ prefix ++ "length([none(), none()])";
  let (map,elab) = Test_Inference.checked(AtOnce.exp(src));
  check(list(string),src,[],messages(map));
  let info = List.find_exn(Test_ImplicitQuantificationDisplay.exp_infos_of_map(map),~f=info =>
    switch(info.user_term.term) {
    | ListLit(_) => true
    | _ => false
    });
  let text = Test_ImplicitQuantificationDisplay.(words(inspect_exp(~show_implicit_quantifiers=false,info)));
  check(bool,text,true,String.is_substring(String.filter(text,~f=c => !Char.is_whitespace(c)),~substring="[Option(" ++ name ++ ")]"));
  check(bool,"no runtime variable",false,Typ.is_open(info.elab_syn_ty));
  if (String.is_empty(prefix)) {
    check(Test_Evaluator_Prelude.testable_exp(),src,AtOnce.exp("2"),Written.result(elab));
  };
});
let inspector = [shown("","a"),shown("typfun a -> ","b")];

let tests = (
  "Generalization",
  inspector @ observed @ reports @ modules @ List.map(functions @ computed, ~f=((poly, src, expected)) =>
    test_case(src, `Quick, () => check_program(~poly, src, expected))
  ),
);

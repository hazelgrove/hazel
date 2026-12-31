/* What a name was lives on in the types that speak of it after its scope has ended
   (Typ.leave_scope). None of that leads back to itself. */
open Language;
module Laws = Test_ModuleNameLaws;
module Gen = QCheck.Gen;

let fmt = Printf.sprintf;

/* A program and its elaboration, which has the names that statics gave. */
let check_twice = source => {
  let checked = Laws.check(source);
  ignore(
    Statics.mk(CoreSettings.on, Builtins.ctx_init(None), checked.elab),
  );
  checked;
};

/* What is wrong, each on one line. Of two names that are written alike one is shown with
   a tag, as `f~3a1`, which is made of an id. */
let errors = source => {
  let without_tags = error =>
    String.split(error, ~on='~')
    |> List.mapi(~f=(i, part) =>
         i == 0 ? part : String.lstrip(part, ~drop=Char.is_alphanum)
       )
    |> String.concat;
  List.map(check_twice(source).errors, ~f=error =>
    Test_ModuleDesign.on_one_line(error) |> without_tags
  )
  |> List.sort(~compare=String.compare);
};
let has_errors = (name, source, expected) =>
  Alcotest.test_case(name, `Quick, () =>
    Alcotest.(check(list(string), source, expected, errors(source)))
  );

let cases = [
  Alcotest.test_case(
    "a call in a module with a member of a module there",
    `Quick,
    () => {
      let source = "module T = {let f = fun x -> x + 1; module Q = {module R = {let q = 1 + 1}; let r = f(R.q)}} in T.Q.r";
      ignore(check_twice(source): Laws.checked);
      Alcotest.(check(string, source, "3", Laws.value(Laws.clean(source))));
    },
  ),
  has_errors(
    "the same with names that are bound nowhere, and one name at each depth",
    "module T = {let p : ? = A; module Q = {module Q = {let p : Int = free}; let p : Int = p(Q.p)}} in 1",
    [
      "Error in term: A Nature of error: Constructor is not defined",
      "Error in term: free Nature of error: Variable free is not bound",
    ],
  ),
];

let tests = ("Statics: names that have ended", cases);

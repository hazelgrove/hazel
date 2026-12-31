/* A small stack chosen in test/dune. Long programs must not require
   another nested call for every line. */
open Alcotest;
open Haz3lcore;
open Language;
module F = IdTagged.FreshGrammar;
let lines = 3000;
let print = Printer.of_segment(~holes="?", ~refractors=[]);

let read = text =>
  switch (FastParse.parsed_of_text(~root=Exp,text)) {
  | Error(why) => fail("fast parse failed: " ++ why)
  | Ok({segment,_}) =>
    check(string,"exact text",text,print(segment));
    segment;
  };

let bindings = () => {
  let text = EditorWork.let_chain(lines);
  let seg = read(text);
  check(string,"layout",text,print(PrettySegment.prettify(seg)));
  let term = MakeTerm.from_zip_for_sem(Zipper.unzip(seg),~root=Exp).term;
  let ast = Grammar.map_exp_annotation(_=>false,term) |> MenhirParser.Conversion.Exp.of_core;
  let rec depth = (count, e:MenhirParser.AST.exp) =>
    switch(e) {
    | Let(_,_,body) => depth(count+1,body)
    | _ => count
    };
  check(int,"every definition",lines,depth(0,ast));
};

let tests = ("Long programs", [
  test_case("read and lay out 3000 bindings", `Slow, bindings),
  test_case("read a semicolon chain", `Slow, ()=>ignore(read(String.concat(~sep="; ", List.init(lines,~f=Int.to_string))))),
]);

let () = Alcotest.run("Small stack", [tests,Test_LongSegments.tests, ("Long prints", [Test_ExpToSegment.strip_long])]);

/* Printing a static error, and a node's type, for the user to read. */

open Alcotest;
open Haz3lcore;
open Language;

let info_map = (code: string): Statics.Map.t =>
  switch (Parser.to_zipper(~root=Exp, code)) {
  | None => fail("parse failure: " ++ code)
  | Some(z) =>
    fst(
      Statics.mk(
        CoreSettings.on,
        Builtins.ctx_init(Some(Operators.default_mode)),
        MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
      ),
    )
  };

/* Programs where statics renames a shadowing type binder (Typ.unshadow),
   each with an error mentioning a type it renamed. */
let shadowing = [
  "typfun T -> fun (t : T) -> typfun T -> fun (u : T) -> (t : T)",
  "typfun T -> fun (t : T) -> typfun T -> fun (u : T) -> ((t, u) : (T, T))",
  "(typfun T -> fun (t : T) -> typfun T -> t) && true",
  "type a' = Bool in (typfun a -> fun (x : a) -> typfun a -> fun (y : a') -> fun (z : a) -> (x, y, z)) && true",
  "type T = Int in let x : T = 1 in type T = Bool in !x",
  "typfun T -> fun (t : T) -> type T = Int -> T in fun (g : T) -> (g, t) && true",
  "typfun T -> type X = T in fun (g : poly T -> T) -> (g : poly T -> X)",
];

let errors_of = (code: string): list(string) =>
  ErrorPrint.all(info_map(code));

/* Whether one of [code]'s messages matches [pattern]. */
let reports = (code: string, pattern: string) => {
  let messages = errors_of(code);
  let matches = m =>
    switch (Str.search_forward(Str.regexp(pattern), m, 0)) {
    | _ => true
    | exception Stdlib.Not_found => false
    };
  check(
    bool,
    String.concat(~sep="\n", messages),
    true,
    List.exists(messages, ~f=matches),
  );
};

let contains = (needle: string, hay: string): bool =>
  String.is_substring(hay, ~substring=needle);

let check_has = (code: string, expected: string) => {
  let errs = errors_of(code);
  if (!List.exists(errs, ~f=contains(expected))) {
    fail(
      Printf.sprintf(
        "expected an error containing %S, got: [%s]",
        expected,
        String.concat(~sep="; ", errs),
      ),
    );
  };
};

let tests = [
  (
    "ErrorPrint.TypeNames",
    [
      test_case("a renamed binder's own info shows it as written", `Quick, () =>
        List.iter(shadowing, ~f=code =>
          check(
            list(string),
            code,
            [],
            Id.Map.fold(
              (_, info: Info.t, renamed) =>
                switch (info) {
                | InfoTPat({user_term, _}) =>
                  switch (TPat.tyvar_of_utpat(user_term)) {
                  | Some(x) when Option.is_none(TyVar.as_written(x)) => [
                      TyVar.show(x),
                      ...renamed,
                    ]
                  | Some(_)
                  | None => renamed
                  }
                | _ => renamed
                },
              info_map(code),
              [],
            ),
          )
        )
      ),
      test_case(
        "a mismatch between two bindings of one name tags the one not meant here",
        `Quick,
        () =>
        reports(
          "typfun T -> fun (t : T) -> typfun T -> fun (u : T) -> (t : T)",
          "Expecting type T but got inconsistent type T~[0-9a-f][0-9a-f][0-9a-f]$",
        )
      ),
      test_case(
        "a binder inside a type with nothing else of its name in scope is not tagged",
        `Quick,
        () =>
        reports(
          "typfun T -> type X = T in fun (g : poly T -> T) -> (g : poly T -> X)",
          "Expecting type poly T -> X but got inconsistent type poly T -> T$",
        )
      ),
      /* https://github.com/hazelgrove/hazel/issues/2478 */
      test_case(
        "a type shown alone is tagged when its name means another binding here",
        `Quick,
        () =>
        reports(
          "type T = Int in let x : T = 1 in type T = Bool in !x",
          "Expecting type Bool but got inconsistent type T~[0-9a-f][0-9a-f][0-9a-f]$",
        )
      ),
      test_case(
        "a type in a message that expects no particular type is tagged too",
        `Quick,
        () =>
        reports(
          "type T = Int in let x : T = 1 in type T = Bool in x(1)",
          "but got inconsistent type T~[0-9a-f][0-9a-f][0-9a-f]$",
        )
      ),
      /* An unbound type name is unknown to statics, and a message shows it
         as any unknown: shown by name, it would read as a type of that
         name, which a type bound later, and shown beside it, may be. */
      test_case(
        "an unbound type name in an annotation is shown as unknown", `Quick, () =>
        reports(
          "let f : T -> Int = fun x -> 1 in (f : Bool)",
          "Expecting type Bool but got inconsistent type \\? -> Int$",
        )
      ),
      test_case(
        "an unbound type name inside a list type is shown as unknown",
        `Quick,
        () =>
        reports(
          "let xs : [T] = [] in (xs : Int)",
          "Expecting type Int but got inconsistent type \\[\\?\\]$",
        )
      ),
      test_case(
        "an unbound type name beside a written unknown is shown as it is",
        `Quick,
        () =>
        reports(
          "let f = fun (x : T) -> fun (y : ?) -> y in (f : Int)",
          "Expecting type Int but got inconsistent type \\? -> \\? -> \\?$",
        )
      ),
      test_case(
        "an unbound type name is not shown as the type bound to its name later",
        `Quick,
        () =>
        reports(
          "let f = fun (x : T) -> x in type T = Int in let h : T = f in h",
          "Expecting type T but got inconsistent type \\? -> \\?$",
        )
      ),
      test_case(
        "an unknown from an unbound type name is told from a bound type of its name",
        `Quick,
        () =>
        reports(
          "let f = fun (x : T) -> x in type T = Int in let g = fun (y : T) -> (f(1), y) in (g : Bool)",
          "Expecting type Bool but got inconsistent type T -> (\\?, T)$",
        )
      ),
      test_case(
        "an unbound type name in a let annotation is told from a bound type of its name",
        `Quick,
        () =>
        reports(
          "let xs : [T] = [] in type T = Int in let ys : [T] = [1] in ((xs, ys) : Bool)",
          "Expecting type Bool but got inconsistent type (\\[\\?\\], \\[T\\])$",
        )
      ),
    ],
  ),
  /* Unknown types read as "?" (issue #2977), never as nothing. */
  (
    "ErrorPrint unknown types",
    [
      test_case("unbound type name prints ? (? -> ?), not blank", `Quick, () =>
        check_has(
          "let f = fun (x : T) -> x in (f : Int)",
          "got inconsistent type ? -> ?",
        )
      ),
      test_case(
        "labeled tuple with unknown entries prints a=?, b=?", `Quick, () =>
        check_has(
          "let x : Int = (a=?, b=?) in x",
          "got inconsistent type (a=?, b=?)",
        )
      ),
      test_case("plain unknown type prints ?", `Quick, () =>
        check_has(
          "let f : Int = fun (x : ?) -> x in f",
          "got inconsistent type ? -> ?",
        )
      ),
      test_case("unknown expected type prints ?", `Quick, () =>
        check_has("let x : ? -> Bool = 1 in x", "Expecting type ? -> Bool")
      ),
    ],
  ),
];

/* A list value keeps the type of its program. The programs build lists by
   literal, cons, append, tail, projection and builtin, with parts of their
   types hidden behind `?`, so the element types that meet at a step often say
   more or less than each other. Each has no static error. Every
   element in its value agrees with the type its list carries (one whose cast
   failed is of the type of the cast), and the value's type says no less than
   the program's. */

open Language;

type ty =
  | Int
  | String
  | Hole
  | List(ty);

let rec print_ty = (ty: ty): string =>
  switch (ty) {
  | Int => "Int"
  | String => "String"
  | Hole => "?"
  | List(ty) => "[" ++ print_ty(ty) ++ "]"
  };

let below = (n, rs) => Stdlib.Random.State.int(rs, n);

let rec random_ty = (~depth=2, rs): ty =>
  switch (below(depth == 0 ? 3 : 4, rs)) {
  | 0 => Int
  | 1 => String
  | 2 => Hole
  | _ => List(random_ty(~depth=depth - 1, rs))
  };

/* `ty` with some of it behind `?`. */
let rec less = (ty: ty, rs): ty =>
  below(4, rs) == 0
    ? Hole
    : (
      switch (ty) {
      | List(ty) => List(less(ty, rs))
      | Int
      | String
      | Hole => ty
      }
    );

/* An expression whose type agrees with `ty`, but for `?`. */
let rec exp = (~size: int, ty: ty, rs): string => {
  let sub = ty => exp(~size=size - 1, ty, rs);
  let f = Printf.sprintf;
  let any = () =>
    switch (below(4, rs)) {
    | 0 => f("(%s : %s)", sub(ty), print_ty(less(ty, rs)))
    | 1 => f("(let x : ? = %s in x)", sub(ty))
    | 2 => f("(fun (x : %s) -> x)(%s)", print_ty(less(ty, rs)), sub(ty))
    | _ => f("(if true then %s else %s)", sub(ty), sub(less(ty, rs)))
    };
  switch (ty) {
  | Int => size == 0 ? "1" : any()
  | String => size == 0 ? "\"a\"" : any()
  | Hole => exp(~size, random_ty(~depth=1, rs), rs)
  | List(elem) when size == 0 =>
    below(2, rs) == 0
      ? f("([] : %s)", print_ty(ty)) : f("[%s]", exp(~size=0, elem, rs))
  | List(elem) =>
    let list = () => sub(List(less(elem, rs)));
    switch (below(8, rs)) {
    | 0 => f("[%s, %s]", sub(elem), sub(less(elem, rs)))
    | 1 => f("(%s :: %s)", sub(less(elem, rs)), list())
    | 2 => f("(%s @ %s)", list(), list())
    | 3 => f("(case %s | _ :: xs => xs | [] => [] end)", list())
    | 4 => f("[(a=%s), (a=%s)].a", sub(elem), sub(less(elem, rs)))
    | 5 => f("reverse(%s)", list())
    | _ => any()
    };
  };
};

/* The lists in `value` with an element that disagrees with the type carried. */
let bad_lists = (info_map: Statics.Map.t, value: Exp.t): list(Exp.t) => {
  let found = ref([]);
  let agrees = (ty, e: Exp.t) =>
    switch (Statics.Map.ty_of(Exp.rep_id(e), info_map)) {
    | Some(elem_ty) => Typ.is_consistent(Ctx.empty, elem_ty, ty)
    | None => false
    };
  let f_exp = (continue, e: Exp.t) => {
    switch (e.term) {
    | ListLit((es, Some(ty))) when !List.for_all(es, ~f=agrees(ty)) =>
      found := [e, ...found^]
    /* Any other form carries no element type. */
    | _ => ()
    };
    continue(e);
  };
  ignore(TermBase.Exp.map_term(~f_exp, value): Exp.t);
  found^;
};

let keeps_type = (src: string): bool => {
  let uexp = Test_Evaluator_Prelude.parse_exp(src);
  let (info_map, elab) = StandaloneProgram.statics_and_elab(uexp);
  switch (Haz3lcore.ErrorPrint.all(info_map)) {
  | [_, ..._] => QCheck.assume_fail()
  | [] =>
    let ty = Test_Evaluator_Prelude.elaborated_type(info_map, uexp);
    let value = Test_Evaluator_Prelude.evaluate(elab);
    let (value_map, _) = StandaloneProgram.statics_and_elab(value);
    let fail = what =>
      QCheck.Test.fail_reportf(
        "%s: %s\nis: %s",
        what,
        src,
        QCheck_Util.show_core_exp(value),
      );
    switch (bad_lists(value_map, value)) {
    | [_, ..._] => fail("an element is not of the type its list carries")
    | [] =>
      switch (Statics.Map.ty_of(Exp.rep_id(value), value_map)) {
      | Some(value_ty) when Typ.is_more_precise(Ctx.empty, value_ty, ty) =>
        true
      | Some(_)
      | None => fail("the value's type says less")
      }
    };
  };
};

let random = (~speed_level, ~count, name) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level,
    QCheck.Test.make(
      ~name,
      ~count,
      ~max_gen=count * 10,
      QCheck.make(
        rs =>
          exp(~size=1 + below(4, rs), List(random_ty(~depth=1, rs)), rs),
        ~print=Fn.id,
      ),
      keeps_type,
    ),
  );

let one = src =>
  Alcotest.test_case(src, `Quick, () =>
    Alcotest.(check(bool, "keeps its type", true, keeps_type(src)))
  );

let tests = (
  "Evaluator.List: random lists keep their types",
  [
    one({|let x : ? = "a" in x :: ([] : [Int])|}),
    one({|(["a"] : [?]) @ ([] : [Int])|}),
    one({|reverse(["a"]) @ ([] : [Int])|}),
    one({|([1] : [Int]) @ (["a"] : [?])|}),
    one({|let f = fun (n : Int) -> ([] : [Int]) in "a" :: (f(1) : [?])|}),
    one({|"a" :: (case ([1] : ?) | _ :: xs => xs | [] => [] end)|}),
    one("case ([0] : [?]) | 0 :: xs => xs | _ => [] end"),
    one("case ([[0], ([] : [?])] : [?]) | [[0], xs] => xs | _ => [] end"),
    one("case group_on_key([1], fun x -> x) | _ :: xs => xs | [] => [] end"),
    one("case to_lvs((a=1)) | _ :: xs => xs | [] => [] end"),
    one("(case to_lvs((a=1)) | _ :: xs => xs | [] => [] end).value"),
    one("zip([1], [])"),
    one("case zip([1], [2]) | _ :: xs => xs | [] => [] end"),
    one("range(1, 0)"),
    one("case range(1, 2) | _ :: xs => xs | [] => [] end"),
    one("enumerate([])"),
    one("case enumerate([1]) | _ :: xs => xs | [] => [] end"),
    one("remove_assoc([], 1)"),
    one({|case string_split("", "a") | _ :: xs => xs | [] => [] end|}),
    random(~speed_level=`Quick, ~count=100, "a random list"),
    random(~speed_level=`Slow, ~count=2000, "a random list, more"),
  ],
);

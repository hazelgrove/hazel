open Alcotest;
open Test_Evaluator_Prelude;

/* A list builtin's result keeps the type the program declares. */
module DeclaredTypes = {
  open Language;
  open Alcotest;

  let tests = [
    test_case(
      "Both empty unzip lists store their declared element types", `Quick, () =>
      switch (parse_and_evaluate("unzip([])").term) {
      | Tuple([
          Unlabeled({ term: ListLit(([], a)), _ }),
          Unlabeled({ term: ListLit(([], b)), _ }),
        ]) =>
        List.iter([a, b], ~f=t =>
          check(
            bool,
            Typ.pretty_print(t),
            true,
            Typ.equal(t, Typ.fresh(Unknown(Dynamic))),
          )
        )
      | _ => fail("expected two empty lists")
      }
    ),
    test_case("An empty range keeps its declared type", `Quick, () =>
      evaluates_to_type("range(1, 0)", List(Atom(Int) |> Typ.fresh))
    ),
  ];
};

let lists =
  QCheck.list_size(QCheck.Gen.int_bound(6), QCheck.int_range(-4, 4));
let below_zero =
  QuickAndSlow.aim(~minimum=8, "negative cuts of nonempty lists");
let empty = QuickAndSlow.aim(~minimum=2, "empty lists");

let literal = xs =>
  "[" ++ String.concat(~sep=",", List.map(xs, ~f=Int.to_string)) ++ "]";

/* In parsed source -1 is a negation, in the result it is a literal. */
module E = Language.IdTagged.FreshGrammar.Exp;
let int_list = xs =>
  E.list_lit(
    ~ty=Language.IdTagged.FreshGrammar.Typ.int(),
    List.map(xs, ~f=E.int),
  );
let pair_result = (source, a, b) =>
  evaluation_test(source, E.tuple([a, b]), elaborate(AtOnce.exp(source)));

/* A cut keeps exactly the positions before it on the left and the rest on the right. */
let cut = (xs, i) => {
  let text = literal(xs);
  let source =
    Printf.sprintf("(take(%s, %d), drop(%s, %d))", text, i, text, i);
  let before = List.filteri(xs, ~f=(j, _) => j < i);
  let after = List.filteri(xs, ~f=(j, _) => j >= i);
  pair_result(source, int_list(before), int_list(after));
};

let sum = List.sum((module Int), ~f=Fn.id);
let alternating_sum = xs =>
  sum(List.mapi(xs, ~f=(i, x) => i mod 2 == 0 ? x : - x));

/* Right subtraction alternates signs starting with plus. Left subtraction negates the sum. */
let folds = xs => {
  let text = literal(xs);
  let source =
    Printf.sprintf(
      "(fold_left(%s, fun (a,x) -> a - x, 0), fold_right(%s, fun (x,a) -> x - a, 0))",
      text,
      text,
    );
  pair_result(source, E.int(- sum(xs)), E.int(alternating_sum(xs)));
};

/* Every two-list operation stops at the shorter side, even when it is empty. */
let paired = ((xs, ys)) => {
  let n = min(List.length(xs), List.length(ys));
  let pairs = List.zip_exn(List.take(xs, n), List.take(ys, n));
  let source =
    Printf.sprintf(
      {|let a = %s in let b = %s in
    (zip(a, b), map2(a, b, fun (x,y) -> x - y),
     all2(a, b, fun (x,y) -> x < y), any2(a, b, fun (x,y) -> x == y),
     fold_left2(a, b, fun (acc,x,y) -> acc + x - y, 0),
     fold_right2(a, b, fun (x,y,acc) -> x - y - acc, 0))|},
      literal(xs),
      literal(ys),
    );
  let differences = List.map(pairs, ~f=((x, y)) => x - y);
  let values =
    List.map(pairs, ~f=((x, y)) => E.tuple([E.int(x), E.int(y)]));
  let expected =
    E.tuple([
      E.list_lit(
        ~ty=Language.IdTagged.FreshGrammar.Typ.unknown(Internal),
        values,
      ),
      int_list(differences),
      E.bool(List.for_all(pairs, ~f=((x, y)) => x < y)),
      E.bool(List.exists(pairs, ~f=((x, y)) => x == y)),
      E.int(sum(differences)),
      E.int(alternating_sum(differences)),
    ]);
  evaluation_test(source, expected, elaborate(AtOnce.exp(source)));
};

/* Sorting keeps all duplicates, unique keeps just the first of each. */
let repeated = xs => {
  let source =
    Printf.sprintf(
      "let a = %s in (sort(int_compare, a), unique(a))",
      literal(xs),
    );
  pair_result(
    source,
    int_list(List.sort(xs, ~compare=Int.compare)),
    int_list(List.stable_dedup(xs, ~compare=Int.compare)),
  );
};

let unequal = QuickAndSlow.aim(~minimum=20, "unequal lengths");
let duplicates = QuickAndSlow.aim(~minimum=3, "lists with duplicates");

let paired_tests =
  QuickAndSlow.law(
    ~quick=2,
    ~count=48,
    ~aims=[unequal, duplicates],
    "Paired calls consume a shared prefix and sorting and unique respect multiplicity",
    QCheck.pair(lists, lists),
    ((xs, ys)) => {
      if (List.length(xs) != List.length(ys)) {
        QuickAndSlow.reach(unequal);
      };
      if (List.contains_dup(xs, ~compare=Int.compare)) {
        QuickAndSlow.reach(duplicates);
      };
      paired((xs, ys));
      repeated(xs);
      true;
    },
  );

let position_tests =
  QuickAndSlow.law(
    ~quick=4,
    ~count=80,
    ~aims=[below_zero, empty],
    "List cuts and subtraction folds follow the original positions",
    QCheck.pair(lists, QCheck.int_range(-6, 9)),
    ((xs, i)) => {
      if (List.is_empty(xs)) {
        QuickAndSlow.reach(empty);
      } else if (i < 0) {
        QuickAndSlow.reach(below_zero);
      };
      cut(xs, i);
      folds(xs);
      true;
    },
  );

/* A failed lookup identifies the library call that exhausted its list. */
let reports_failure = (~index=`One, source, name, reason) => {
  Language.(
    switch (DHExp.strip_ascriptions(parse_and_evaluate(source)).term) {
    | DynamicErrorHole(
        { term: Ap(_, { term: BuiltinFun(actual), _ }, arg), _ },
        err,
      ) =>
      String.equal(name, actual)
      && InvalidOperationError.equal(reason, err)
      && (
        switch (name, arg.term) {
        | (
            "nth",
            Tuple([Unlabeled({ term: ListLit(([], _)), _ }), Unlabeled(i)]),
          ) =>
          switch (index, i.term) {
          | (`One, Atom(Int(n))) => Bigint.equal(n, Bigint.one)
          | (`Hole, EmptyHole)
          | (`Error, DynamicErrorHole(_, DivideByZero)) => true
          /* The remaining index itself must survive the lookup. */
          | _ => false
          }
        /* Only nth has a remaining index. No other argument shape can
           witness its expected empty list and index. */
        | ("nth", _) => false
        | _ => true
        }
      )
    /* Only an error around a builtin call identifies both name and reason. */
    | _ => false
    }
  );
};

/* Every index past the end and every unsuccessful search have a reason. */
let failed_lookups =
  QuickAndSlow.law(
    ~quick=2,
    ~count=40,
    "Missing list elements leave a marked call with a reason",
    QCheck.pair(lists, QCheck.bool),
    ((xs, hole)) => {
      let text = literal(xs);
      let index = Int.to_string(List.length(xs) + 1);
      let pairs =
        "["
        ++ String.concat(
             ~sep=",",
             List.map(xs, ~f=x => "(" ++ Int.to_string(x) ++ ",0)"),
           )
        ++ "]";
      reports_failure(
        "nth(" ++ text ++ "," ++ index ++ ")",
        "nth",
        ListIndexOutOfBounds,
      )
      && reports_failure(
           ~index=hole ? `Hole : `Error,
           hole ? "nth([], ?)" : "nth([], 1 / 0)",
           "nth",
           ListIndexOutOfBounds,
         )
      && reports_failure(
           "find(" ++ text ++ ",fun x -> false)",
           "find",
           NoMatchingElement,
         )
      && reports_failure("assoc(" ++ pairs ++ ",9)", "assoc", MissingKey);
    },
  );

let tests = (
  "Evaluator.ListBuiltins",
  [
    test_case("length of empty list", `Quick, () =>
      parse_and_evaluate_test({|0|}, {|length([])|})
    ),
    test_case("length of multi-element list", `Quick, () =>
      parse_and_evaluate_test({|3|}, {|length([1, 2, 3])|})
    ),
    test_case("map with identity function", `Quick, () =>
      parse_and_evaluate_test({|[1, 2, 3]|}, {|map([1, 2, 3], fun x -> x)|})
    ),
    test_case("map with increment function", `Quick, () =>
      parse_and_evaluate_test(
        {|[2, 3, 4]|},
        {|map([1, 2, 3], fun x -> x + 1)|},
      )
    ),
    test_case("filter even numbers", `Quick, () =>
      parse_and_evaluate_test(
        {|[2, 4]|},
        {|filter([1, 2, 3, 4], fun x -> int_mod(x, 2) == 0)|},
      )
    ),
    test_case("fold_left sum", `Quick, () =>
      parse_and_evaluate_test(
        {|6|},
        {|fold_left([1, 2, 3], fun (acc, x) -> acc + x, 0)|},
      )
    ),
    test_case("flat_map duplicate elements", `Quick, () =>
      parse_and_evaluate_test(
        {|[1, 1, 2, 2]|},
        {|flat_map([1, 2], fun x -> [x, x])|},
      )
    ),
    test_case("zip two lists", `Quick, () =>
      parse_and_evaluate_test({|[(1, 3), (2, 4)]|}, {|zip([1, 2], [3, 4])|})
    ),
    test_case("unzip list of pairs", `Quick, () =>
      parse_and_evaluate_test(
        {|([1, 2], [3, 4])|},
        {|unzip([(1, 3), (2, 4)])|},
      )
    ),
    test_case("reverse list", `Quick, () =>
      parse_and_evaluate_test({|[3, 2, 1]|}, {|reverse([1, 2, 3])|})
    ),
    test_case("take first two elements", `Quick, () =>
      parse_and_evaluate_test({|[1, 2]|}, {|take([1, 2, 3], 2)|})
    ),
    test_case("drop first two elements", `Quick, () =>
      parse_and_evaluate_test({|[3]|}, {|drop([1, 2, 3], 2)|})
    ),
    test_case("range from 1 to 3", `Quick, () =>
      parse_and_evaluate_test({|[1, 2, 3]|}, {|range(1, 3)|})
    ),
    test_case("enumerate list", `Quick, () =>
      parse_and_evaluate_test({|[(0, 10), (1, 20)]|}, {|enumerate([10, 20])|})
    ),
    test_case("any with true predicate", `Quick, () =>
      parse_and_evaluate_test({|true|}, {|any([1, 2, 3], fun x -> x > 2)|})
    ),
    test_case("all with false predicate", `Quick, () =>
      parse_and_evaluate_test({|false|}, {|all([1, 2, 3], fun x -> x > 5)|})
    ),
    test_case("intersperse with separator", `Quick, () =>
      parse_and_evaluate_test({|[1, 0, 2]|}, {|intersperse([1, 2], 0)|})
    ),
    test_case("cons element to list", `Quick, () =>
      parse_and_evaluate_test({|[1, 2, 3]|}, {|cons(1, [2, 3])|})
    ),
    test_case("head of non-empty list", `Quick, () =>
      parse_and_evaluate_test({|1|}, {|head([1, 2, 3])|})
    ),
    test_case("tl of non-empty list", `Quick, () =>
      parse_and_evaluate_test({|[2, 3]|}, {|tail([1, 2, 3])|})
    ),
    test_case("is_empty of empty list", `Quick, () =>
      parse_and_evaluate_test({|true|}, {|is_empty([])|})
    ),
    test_case("nth element at index 1", `Quick, () =>
      parse_and_evaluate_test({|2|}, {|nth([1, 2, 3], 1)|})
    ),
    test_case("fold_right subtract", `Quick, () =>
      parse_and_evaluate_test(
        {|2|},
        {|fold_right([1, 2, 3], fun (x, acc) -> x - acc, 0)|},
      )
    ),
    test_case("append two lists", `Quick, () =>
      parse_and_evaluate_test({|[1, 2, 3, 4]|}, {|append([1, 2], [3, 4])|})
    ),
    test_case("concat list of lists", `Quick, () =>
      parse_and_evaluate_test(
        {|[1, 2, 3, 4, 5]|},
        {|concat([[1, 2], [3], [4, 5]])|},
      )
    ),
    test_case("mapi with index", `Quick, () =>
      parse_and_evaluate_test(
        {|[10, 21]|},
        {|mapi([10, 20], fun (i, x) -> i + x)|},
      )
    ),
    test_case("filteri even indices", `Quick, () =>
      parse_and_evaluate_test(
        {|[1, 3]|},
        {|filteri([1, 2, 3, 4], fun (i, x) -> int_mod(i, 2) == 0)|},
      )
    ),
    test_case("mem element in list", `Quick, () =>
      parse_and_evaluate_test({|true|}, {|mem([1, 2, 3], 2)|})
    ),
    test_case("partition even and odd", `Quick, () =>
      parse_and_evaluate_test(
        {|([2, 4], [1, 3])|},
        {|partition([1, 2, 3, 4], fun x -> int_mod(x, 2) == 0)|},
      )
    ),
    test_case("rev_append reversed list", `Quick, () =>
      parse_and_evaluate_test(
        {|[2, 1, 3, 4]|},
        {|rev_append([1, 2], [3, 4])|},
      )
    ),
    test_case("fold_left2 sum pairs", `Quick, () =>
      parse_and_evaluate_test(
        {|10|},
        {|fold_left2([1, 2], [3, 4], fun (acc, x, y) -> acc + x + y, 0)|},
      )
    ),
    test_case("fold_right2 subtract pairs", `Quick, () =>
      parse_and_evaluate_test(
        {|2|},
        {|fold_right2([2, 1], [4, 3], fun (x, y, acc) -> x + y - acc, 0)|},
      )
    ),
    test_case("map2 add pairs", `Quick, () =>
      parse_and_evaluate_test(
        {|[4, 6]|},
        {|map2([1, 2], [3, 4], fun (x, y) -> x + y)|},
      )
    ),
    test_case("all2 compare pairs", `Quick, () =>
      parse_and_evaluate_test(
        {|true|},
        {|all2([1, 2], [3, 4], fun (x, y) -> x < y)|},
      )
    ),
    test_case("any2 find equal pairs", `Quick, () =>
      parse_and_evaluate_test(
        {|true|},
        {|any2([1, 2], [3, 2], fun (x, y) -> x == y)|},
      )
    ),
    test_case("find first even number", `Quick, () =>
      parse_and_evaluate_test(
        {|2|},
        {|find([1, 2, 3, 4], fun x -> int_mod(x, 2) == 0)|},
      )
    ),
    test_case("take_while positive numbers", `Quick, () =>
      parse_and_evaluate_test(
        {|[1, 2]|},
        {|take_while([1, 2, -3, 4], fun x -> x > 0)|},
      )
    ),
    test_case("drop_while positive numbers", `Quick, () =>
      parse_and_evaluate_test(
        {|[0, 4]|},
        {|drop_while([1, 2, 0, 4], fun x -> x > 0)|},
      )
    ),
    test_case("init with identity function", `Quick, () =>
      parse_and_evaluate_test({|[0, 1, 2]|}, {|init(3, fun i -> i)|})
    ),
    test_case("init with square function", `Quick, () =>
      parse_and_evaluate_test({|[0, 1, 4, 9]|}, {|init(4, fun i -> i * i)|})
    ),
    test_case("init empty list", `Quick, () =>
      parse_and_evaluate_test({|[]|}, {|init(0, fun i -> i)|})
    ),
    test_case("slice middle of list", `Quick, () =>
      parse_and_evaluate_test({|[2, 3, 4]|}, {|slice(1, 4, [1, 2, 3, 4, 5])|})
    ),
    test_case("slice from beginning", `Quick, () =>
      parse_and_evaluate_test({|[1, 2, 3]|}, {|slice(0, 3, [1, 2, 3, 4, 5])|})
    ),
    test_case("slice to end", `Quick, () =>
      parse_and_evaluate_test({|[3, 4, 5]|}, {|slice(2, 5, [1, 2, 3, 4, 5])|})
    ),
    test_case("slice empty result", `Quick, () =>
      parse_and_evaluate_test({|[]|}, {|slice(5, 7, [1, 2, 3, 4, 5])|})
    ),
    test_case("slice with length 0", `Quick, () =>
      parse_and_evaluate_test({|[]|}, {|slice(1, 1, [1, 2, 3, 4, 5])|})
    ),
    test_case("filter_map with Some values", `Quick, () =>
      parse_and_evaluate_test(
        {|[4, 8]|},
        {|filter_map([1, 2, 3, 4], fun x -> if int_mod(x, 2) == 0 then Some(x * 2) else None)|},
      )
    ),
    test_case("nth_opt valid index", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(2)|},
        {|nth_opt([1, 2, 3], 1)|},
      )
    ),
    test_case("nth_opt invalid index", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|nth_opt([1, 2, 3], 5)|},
      )
    ),
    test_case("find_opt found element", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(2)|},
        {|find_opt([1, 2, 3, 4], fun x -> int_mod(x, 2) == 0)|},
      )
    ),
    test_case("find_opt not found", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|find_opt([1, 3, 5], fun x -> int_mod(x, 2) == 0)|},
      )
    ),
    test_case("find_index found element", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(1)|},
        {|find_index([1, 2, 3, 4], fun x -> int_mod(x, 2) == 0)|},
      )
    ),
    test_case("find_index not found", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|find_index([1, 3, 5], fun x -> int_mod(x, 2) == 0)|},
      )
    ),
    test_case("find_map found element", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(4)|},
        {|find_map([1, 2, 3, 4], fun x -> if int_mod(x, 2) == 0 then Some(x * 2) else None)|},
      )
    ),
    test_case("find_map not found", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|find_map([1, 3, 5], fun x -> if int_mod(x, 2) == 0 then Some(x * 2) else None)|},
      )
    ),
    test_case("find_map nested in a branch of find_map", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(2)|},
        {|find_map([1], fun r -> if r == 1 then find_map([1, 2], fun x -> if x == 2 then Some(x) else None) else None)|},
      )
    ),
    /* Annotated like the builtin, whose result has type ?. */
    test_case("user-written find_map nested in a branch of itself", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(2)|},
        {|let my_find_map : ([?], ? -> ?) -> ? = fun (xs, f) ->
            case xs
            | [] => None
            | x :: xs =>
              case f(x)
              | None => my_find_map(xs, f)
              | Some(y) => Some(y)
              end
            end in
          my_find_map([1], fun r -> if r == 1 then my_find_map([1, 2], fun x -> if x == 2 then Some(x) else None) else None)|},
      )
    ),
    test_case("other builtins given a branch cast to an option", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|([2], Some(2), Some(3))|},
        {|(
            filter_map([1], fun r -> if r == 1 then find_opt([1, 2], fun x -> x == 2) else None),
            find_mapi([1], fun (i, r) -> if r == 1 then hd_opt([2]) else None),
            fold_left([1, 2], fun (acc, x) -> case acc | Some(y) => Some(y + x) | None => if x == 1 then option_map(Some(0), fun z -> z + x) else None end, None)
          )|},
      )
    ),
    test_case("find_mapi found element", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(1)|},
        {|find_mapi([1, 2, 3, 4], fun (i, x) -> if int_mod(x, 2) == 0 then Some(i) else None)|},
      )
    ),
    test_case("find_mapi not found", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|find_mapi([1, 3, 5], fun (i, x) -> if int_mod(x, 2) == 0 then Some(i) else None)|},
      )
    ),
    test_case("hd_opt of non-empty list", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(1)|},
        {|hd_opt([1, 2, 3])|},
      )
    ),
    test_case("hd_opt of empty list", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|hd_opt([])|},
      )
    ),
    test_case("tl_opt of non-empty list", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some([2, 3])|},
        {|tl_opt([1, 2, 3])|},
      )
    ),
    test_case("tl_opt of empty list", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|tl_opt([])|},
      )
    ),
    test_case("assoc found key", `Quick, () =>
      parse_and_evaluate_test(
        {|42|},
        {|assoc([(1, 10), (2, 42), (3, 30)], 2)|},
      )
    ),
    test_case("assoc_opt found key", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|Some(42)|},
        {|assoc_opt([(1, 10), (2, 42), (3, 30)], 2)|},
      )
    ),
    test_case("assoc_opt not found", `Quick, () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        {|None|},
        {|assoc_opt([(1, 10), (2, 42), (3, 30)], 5)|},
      )
    ),
    test_case("mem_assoc found key", `Quick, () =>
      parse_and_evaluate_test(
        {|true|},
        {|mem_assoc([(1, 10), (2, 42), (3, 30)], 2)|},
      )
    ),
    test_case("mem_assoc not found", `Quick, () =>
      parse_and_evaluate_test(
        {|false|},
        {|mem_assoc([(1, 10), (2, 42), (3, 30)], 5)|},
      )
    ),
    test_case("remove_assoc removes first occurrence", `Quick, () =>
      parse_and_evaluate_test(
        {|[(1, 10), (3, 30)]|},
        {|remove_assoc([(1, 10), (2, 42), (3, 30)], 2)|},
      )
    ),
    test_case("remove_assoc removes all occurrences", `Quick, () =>
      parse_and_evaluate_test(
        {|[(1, 10), (3, 30)]|},
        {|remove_assoc([(1, 10), (2, 42), (2, 99), (3, 30)], 2)|},
      )
    ),
    test_case("remove_assoc key not found", `Quick, () =>
      parse_and_evaluate_test(
        {|[(1, 10), (2, 42), (3, 30)]|},
        {|remove_assoc([(1, 10), (2, 42), (3, 30)], 5)|},
      )
    ),
    test_case("partition_map with L and R values", `Quick, () =>
      parse_and_evaluate_test(
        {|([2, 4], [1, 3])|},
        {|partition_map([1, 2, 3, 4], fun x -> if int_mod(x, 2) == 0 then L(x) else R(x))|},
      )
    ),
    test_case("partition_map with all L values", `Quick, () =>
      parse_and_evaluate_test(
        {|([1, 2, 3], [])|},
        {|partition_map([1, 2, 3], fun x -> L(x))|},
      )
    ),
    test_case("partition_map with all R values", `Quick, () =>
      parse_and_evaluate_test(
        {|([], [1, 2, 3])|},
        {|partition_map([1, 2, 3], fun x -> R(x))|},
      )
    ),
    test_case("partition_map with empty list", `Quick, () =>
      parse_and_evaluate_test(
        {|([], [])|},
        {|partition_map([], fun x -> L(x))|},
      )
    ),
    test_case("sort empty list", `Quick, () =>
      parse_and_evaluate_test(
        {|[]|},
        {|sort(fun (x, y) -> if x == y then Eq else (if x < y then Lt else Gt), [])|},
      )
    ),
    test_case("sort singleton list", `Quick, () =>
      parse_and_evaluate_test(
        {|[1]|},
        {|sort(fun (x, y) -> if x == y then Eq else (if x < y then Lt else Gt), [1])|},
      )
    ),
    test_case("sort sorted list of 2 numbers", `Quick, () => {
      parse_and_evaluate_test(
        {|[1, 2]|},
        {|sort(fun (x, y) -> if x == y then Eq else (if x < y then Lt else Gt), [1, 2])|},
      )
    }),
    test_case("sort unsorted list of 2 numbers", `Quick, () => {
      parse_and_evaluate_test(
        {|[1, 2]|},
        {|sort(fun (x, y) -> if x == y then Eq else (if x < y then Lt else Gt), [2, 1])|},
      )
    }),
    test_case("sort unsorted list of 3 numbers", `Quick, () => {
      parse_and_evaluate_test(
        {|[1, 2, 3]|},
        {|sort(fun (x, y) -> if x == y then Eq else (if x < y then Lt else Gt), [1, 3, 2])|},
      )
    }),
    test_case("sort ascending", `Quick, () => {
      parse_and_evaluate_test(
        {|[1, 1, 3, 4, 5]|},
        {|sort(fun (x, y) -> if x == y then Eq else (if x < y then Lt else Gt), [3, 1, 4, 1, 5])|},
      )
    }),
    test_case("sort descending", `Quick, () => {
      parse_and_evaluate_test(
        {|[5, 4, 3, 1, 1]|},
        {|sort(fun (x, y) -> if x == y then Eq else (if x < y then Gt else Lt), [3, 1, 4, 1, 5])|},
      )
    }),
    test_case("unique", `Quick, () =>
      parse_and_evaluate_test({|[1, 2, 3]|}, {|unique([1, 2, 2, 3, 1, 3])|})
    ),
    test_case("group_on_key by parity", `Quick, () =>
      parse_and_evaluate_test(
        {|[(1, [1, 3]), (0, [2, 4])]|},
        {|group_on_key([1, 2, 3, 4], fun x -> int_mod(x, 2))|},
      )
    ),
    test_case("pivot_table", `Quick, () =>
      parse_and_evaluate_test(
        {|
      [(index=true, `A`=60, `B`=30, `C`=0), (index=false, `A`=20, `B`=40, `C`=60)]
      |},
        {|pivot_table(
  [
    ("A", true, 10),
    ("A", false, 20),
    ("B", true, 30),
    ("B", false, 40),
    ("A", true, 50),
    ("C", false, 60)
  ],
  fun (r, _, _) -> r,
  fun (_, c, _) -> c,
  fold_left(_, fun (acc, (_, _, v)) -> acc + v, 0)
)
|},
      )
    ),
  ]
  @ DeclaredTypes.tests
  @ position_tests
  @ paired_tests
  @ failed_lookups
  @ [
    test_case("head and tail need an element", `Quick, () =>
      List.iter(["head", "tail"], ~f=name =>
        check(
          bool,
          name,
          true,
          reports_failure(name ++ "([])", name, EmptyList),
        )
      )
    ),
    test_case("a written undefined stays a hole", `Quick, () =>
      evaluation_test(
        "undefined",
        E.undefined(),
        elaborate(parse_exp("undefined")),
      )
    ),
  ],
);

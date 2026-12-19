open Alcotest;
open Haz3lcore;
open Language;
open Poly;

/* DefStatics updates a chain's bookkeeping where items changed: after
   member edits (literals, retypes, renames, adds, removes, moves within
   and across modules) its maps and aggregates equal a calc from scratch
   (DefStaticsCheck.delta_diffs, which DefStaticsParity's mega scripts
   run too). and a clean member keeps its term, so its head costs no
   structural compare */

let settings = CoreSettings.on;

/* each step's calc from the last one's equals a cold calc; [mono] also
   checks it against monolithic statics */
let script =
    (
      ~root=Sort.Exp,
      ~mono=false,
      src: string,
      steps: list(Test_DefStaticsParity.step),
      (),
    ) => {
  let calc = (~prev=?, seg) =>
    DefStatics.calc(
      ~settings,
      ~prev?,
      MakeTerm.Incr.term_of_root(~root, seg),
    );
  let seg = CorpusUtil.seg_of(~root, src);
  ignore(
    List.fold_left(
      ~f=
        ((i, seg, prev), s: Test_DefStaticsParity.step) => {
          let seg = s.edit(~root, seg);
          let ds = calc(~prev, seg);
          let name = "step " ++ string_of_int(i);
          check(
            list(string),
            name,
            [],
            DefStaticsCheck.delta_diffs(~settings, ~prev, ds),
          );
          if (mono) {
            check(
              list(string),
              name ++ " vs monolithic",
              [],
              DefStaticsCheck.divergences(~settings, ~cold=false, ds),
            );
          };
          (i + 1, seg, ds);
        },
      ~init=(1, seg, calc(seg)),
      steps,
    ),
  );
};

/* typed key by key into [src] after its line [after], each key's program
   as semantics reads it (its completion), each calc from the last key's */
let typed = (~root, src, after, keys, ()) => {
  module MC = Test_ModuleCompletion;
  let term_of = z =>
    MakeTerm.semantic_term(~root, MakeTerm.semantic_source(z));
  let z0 = MC.at_line(~root, src, after);
  ignore(
    List.fold_left(
      ~f=
        ((z, prev, typed), c) => {
          let z = MC.perform(~root, z, Insert(c));
          let typed = typed ++ c;
          let ds = DefStatics.calc(~settings, ~prev, term_of(z));
          let name = Stdlib.String.escaped(typed);
          check(
            list(string),
            name,
            [],
            DefStaticsCheck.delta_diffs(~settings, ~prev, ds),
          );
          check(
            list(string),
            name ++ " vs monolithic",
            [],
            DefStaticsCheck.divergences(~settings, ~cold=false, ds),
          );
          (z, ds, typed);
        },
      ~init=(z0, DefStatics.calc(~settings, term_of(z0)), ""),
      List.map(~f=String.of_char, String.to_list(keys)),
    ),
  );
};

/* an id that moves from a module's own entries into a member: a `;`
   typed after the member of a module whose `}` isn't typed separates the
   outer module's members until a member follows it there, and the grout
   a missing `;` leaves is the `+` typed in its place */
let moved_ids = [
  (
    "a `;` into a module whose `}` isn't typed",
    Sort.Exp,
    Test_ModuleCompletion.counter,
    "  let start = 0;",
    "\nmodule N = {\nlet a = 1;\nl",
  ),
  (
    "a `;` into a module whose `}` isn't typed, at a Mod root",
    Sort.Mod,
    ModHarness.counter_mod,
    "  let start = 0;",
    "\nmodule N = {\nlet a = 1;\nl",
  ),
  (
    "a missing `;` typed over as a `+`",
    Sort.Exp,
    Test_ModuleCompletion.counter,
    "module Counter = {",
    "\nlet q = fun x -> x +",
  ),
  (
    "a missing `;` typed over as a `+`, at a Mod root",
    Sort.Mod,
    ModHarness.counter_mod,
    "module Counter = {",
    "\nlet q = fun x -> x +",
  ),
];

/* the stdlib's shape: Option and List (cut down), a type member, a
   nested module, a let-chain member and member tests */
let lib = "module Option = {
  type t = None + Some(?);
  let map : (Option, ? -> ?) -> ? = fun (opt, f) ->
    case opt
    | None => None
    | Some(x) => Some(f(x))
    end;
  let bind : (Option, ? -> ?) -> ? = fun (opt, f) ->
    case opt
    | None => None
    | Some(x) => f(x)
    end;
  let to_list : Option -> [?] = fun opt ->
    case opt
    | None => []
    | Some(x) => [x]
    end
};

module List = {
  let length : [?] -> Int = fun xs ->
    case xs
    | [] => 0
    | _ :: xs => 1 + length(xs)
    end;
  let map : ([?], ? -> ?) -> [?] = fun (xs, f) ->
    case xs
    | [] => []
    | x :: xs => f(x) :: map(xs, f)
    end;
  let filter : ([?], ? -> Bool) -> [?] = fun (xs, f) ->
    case xs
    | [] => []
    | x :: xs => if f(x) then x :: filter(xs, f) else filter(xs, f)
    end;
  let fold_left : ([?], (?, ?) -> ?, ?) -> ? = fun (xs, f, acc) ->
    case xs
    | [] => acc
    | x :: xs => fold_left(xs, f, f(acc, x))
    end;
  let flat_map : ([?], ? -> [?]) -> [?] = fun (xs, f) ->
    fold_left(xs, fun (acc, x) -> acc @ f(x), []);
  type Pair = (Float, ?);
  let unzip : [Pair] -> ([?], [?]) = fun xs ->
    case xs
    | [] => ([], [])
    | (a, b) :: xs =>
      let (as, bs) = unzip(xs) in
      (a :: as, b :: bs)
    end;
  let reverse : [?] -> [?] = fun xs ->
    case xs
    | [] => []
    | x :: xs => reverse(xs) @ [x]
    end;
  let range : (Int, Int) -> [Int] = fun (start, stop) ->
    if start > stop then [] else start :: range(start + 1, stop);
  let enumerate : [?] -> [(Int, ?)] = fun xs ->
    let enumerate_helper = fun (xs, index) ->
      case xs
      | [] => []
      | x :: xs => (index, x) :: enumerate_helper(xs, index + 1)
      end
    in
    enumerate_helper(xs, 0);
  let any : ([?], ? -> Bool) -> Bool = fun (xs, pred) ->
    case xs
    | [] => false
    | x :: xs => if pred(x) then true else any(xs, pred)
    end;
  let exists = any;
  module Sorted = {
    let insert : (Int, [Int]) -> [Int] = fun (x, xs) ->
      case xs
      | [] => [x]
      | y :: ys => if x <= y then x :: xs else y :: insert(x, ys)
      end;
    let sort : [Int] -> [Int] = fun xs ->
      fold_left(xs, fun (acc, x) -> insert(x, acc), [])
  };
  let k = 10 in
  test length(range(1, k)) == k end;
  let init : (Int, Int -> ?) -> [?] = fun (n, f) ->
    let init_helper = fun (n, f, i) ->
      if i >= n then [] else f(i) :: init_helper(n, f, i + 1)
    in
    init_helper(n, f, 0);
  test length(init(3, fun i -> i)) == 3 end;
  let last : [?] -> ? = fun xs -> fold_left(xs, fun (acc, x) -> x, 0)
};

let pair : List.Pair = (1.5, 2);

test List.length([1, 2, 3]) == 3 end;

List.length(List.map(~f=[1, 2, 3], fun x -> x + 1))";

module P = Test_DefStaticsParity;
let token = P.token;

/* [token]'s edit where the program has the token */
let token_if = (~at, needle, repl): P.step =>
  P.step((~root as _, seg) =>
    fst(CorpusUtil.edit_token(~at, ~keep_id=true, ~needle, ~repl, seg))
  );

/* edits within members: monolithic statics agrees too */
let lib_edits = [
  /* a literal in the first member, its id kept as typing does */
  token(~at=`First, ~keep_id=true, "0", "5"),
  /* a retype: its users go dirty */
  token(~at=`First, "Int", "Bool"),
  /* renames: a binder alone, and a binder with its uses */
  token(~at=`First, "range", "span"),
  token("reverse", "rev"),
  /* in a nested module and in a let-chain member */
  token("<=", "<"),
  token("10", "11"),
  /* a type member, which a later member's annotation reads */
  token("Float", "String"),
];

/* a member edit in List: MakeTerm keeps the other members' terms and
   DefStatics their wrappers, so the only structural compares are the
   edited member's head and List's own; the sums recomputed are the
   member's, List's and the item above List's */
let clean_heads = () => {
  let term_of = seg => MakeTerm.Incr.term_of_root(~root=Mod, seg);
  let seg = CorpusUtil.seg_of(~root=Mod, lib);
  let t0 = term_of(seg);
  let ds0 = DefStatics.calc(~settings, t0);
  let (edited, _) =
    CorpusUtil.edit_token(
      ~at=`First,
      ~keep_id=true,
      ~needle="0",
      ~repl="5",
      seg,
    );
  let t1 = term_of(edited);
  let members = (t: Exp.t) =>
    switch (DefStatics.strip(t).term) {
    | Module(items) =>
      List.concat_map(
        ~f=
          (m: Mod.t) =>
            switch (m.term) {
            | ModuleMod(_, {term: Module(ms), _}) => ms
            | _ => []
            },
        items,
      )
    | _ => fail("not a module root")
    };
  let kept =
    List.fold2_exn(members(t0), members(t1), ~init=0, ~f=(n, a, b) =>
      phys_equal(a, b) ? n + 1 : n
    );
  check(
    int,
    "MakeTerm keeps every member's term but the edited one",
    List.length(members(t0)) - 1,
    kept,
  );
  DefStatics.head_compares := 0;
  let ds1 = DefStatics.calc(~settings, ~prev=ds0, t1);
  /* each head's pattern and definition */
  check(int, "structural head compares", 4, DefStatics.head_compares^);
  check(int, "sums recomputed", 3, DefStatics.summed^);
  let module_members = (ds: DefStatics.t) =>
    List.concat_map(~f=(it: DefStatics.item) => it.d_members, ds.items);
  let same_nodes =
    List.fold2_exn(
      module_members(ds0),
      module_members(ds1),
      ~init=0,
      ~f=(n, a: DefStatics.item, b: DefStatics.item) =>
      phys_equal(a.d_node, b.d_node) ? n + 1 : n
    );
  check(
    int,
    "members keep their nodes",
    List.length(module_members(ds0)) - 1,
    same_nodes,
  );
  check(
    list(string),
    "and the result is a cold calc's",
    [],
    DefStaticsCheck.delta_diffs(~settings, ds1),
  );
};

/* co_union is CoCtx.union([a, b]) on the corpus's co_ctxs, each name's
   uses in order included; only the order of the names differs (co_union
   keeps b's tail rather than rebuilding it) */
let co_union_is_union = () => {
  let ds =
    DefStatics.calc(
      ~settings,
      MakeTerm.Incr.term_of_root(
        ~root=Mod,
        CorpusUtil.seg_of(~root=Mod, lib),
      ),
    );
  let cos =
    Id.Map.fold(ds.merged, ~init=[], ~f=(~key as _, ~data as info, acc) =>
      switch (info) {
      | Info.InfoExp({co_ctx, _}) when co_ctx != [] => [co_ctx, ...acc]
      | _ => acc
      }
    );
  let show = (co: CoCtx.t) =>
    String.concat(
      ~sep=" ",
      List.map(
        ~f=
          ((n, es: list(CoCtx.entry))) =>
            n
            ++ ":"
            ++ String.concat(
                 ~sep=",",
                 List.map(~f=(e: CoCtx.entry) => Id.str8(e.id), es),
               ),
        List.sort(~compare=((a, _), (b, _)) => String.compare(a, b), co),
      ),
    );
  let n = ref(0);
  List.iteri(
    ~f=
      (i, a) =>
        List.iteri(
          ~f=
            (j, b) =>
              if ((i + j) mod 7 == 0) {
                incr(n);
                check(
                  string,
                  "union",
                  show(CoCtx.union([a, b])),
                  show(DefStatics.co_union(a, b)),
                );
              },
          cos,
        ),
    cos,
  );
  check(bool, "pairs checked", true, n^ > 100);
};

/* co_union shares b: whole when a's names are b's others, else past the
   last of a's names that b has */
let co_union_shares = () => {
  let co = names =>
    CoCtx.union(
      List.map(
        ~f=n => CoCtx.singleton(n, Id.mk(), Typ.fresh(Unknown(Internal))),
        names,
      ),
    );
  let b = co(["e", "d", "c", "b", "a"]);
  let tail_shared = (r: CoCtx.t, k) =>
    phys_equal(List.drop(r, List.length(r) - k), List.drop(b, 5 - k));
  let disjoint = DefStatics.co_union(co(["x", "y"]), b);
  check(bool, "disjoint: b is the tail", true, tail_shared(disjoint, 5));
  let overlap = DefStatics.co_union(co(["x", "b"]), b);
  check(int, "overlap: names", 6, List.length(overlap));
  check(
    int,
    "overlap: b's uses of b follow a's",
    2,
    List.length(Option.value_exn(CoCtx.lookup(overlap, "b"))),
  );
  check(
    bool,
    "overlap: b's tail past b kept",
    true,
    tail_shared(overlap, 3),
  );
};

/* n definitions, each with its own unresolved name: every suffix's free
   names and co_ctx differ from the next one's by a name. a tail edit
   re-sums every item, each step sharing all but O(log n) of the sum
   below's free-name sets and all of its co_ctx (a list per sum once held
   n(n+1)/2 names), and the result is a cold calc's and monolithic
   statics' */
let distinct_free_names = () => {
  let n = 500;
  let src =
    String.concat(
      List.init(n, ~f=i => Printf.sprintf("let x%d = u%d in\n", i, i)),
    )
    ++ "12345";
  let calc = (~prev=?, seg) =>
    DefStatics.calc(
      ~settings,
      ~prev?,
      MakeTerm.Incr.term_of_root(~root=Exp, seg),
    );
  let seg0 = CorpusUtil.seg_of(src);
  let ds0 = calc(seg0);
  let seg1 =
    switch (CorpusUtil.edit_token(~needle="12345", ~repl="54321", seg0)) {
    | (seg, true) => seg
    | (_, false) => fail("no tail literal")
    };
  let t0 = Stdlib.Sys.time();
  let ds1 = calc(~prev=ds0, seg1);
  let elapsed = Stdlib.Sys.time() -. t0;
  check(int, "every item re-summed", n + 1, DefStatics.summed^);
  check(
    bool,
    Printf.sprintf("tail edit took %.2fs", elapsed),
    true,
    Float.(elapsed < 10.),
  );
  let top = Option.value_exn(List.hd(ds1.sums));
  check(
    list(string),
    "the top's free names",
    List.sort(
      ~compare=String.compare,
      List.init(n, ~f=i => "u" ++ string_of_int(i)),
    ),
    DefStatics.SSet.elements(top.s_free),
  );
  /* each sum's co_ctx is its own uses over the one below's, shared */
  let rec shares = (sums: list(DefStatics.sum)) =>
    switch (sums) {
    | [a, b, ...rest] =>
      let k = List.length(b.s_co);
      List.length(a.s_co) >= k
      && phys_equal(List.drop(a.s_co, List.length(a.s_co) - k), b.s_co)
      && shares([b, ...rest]);
    | [_]
    | [] => true
    };
  check(bool, "co_ctx tails shared", true, shares(ds1.sums));
  check(
    bool,
    "co_names index is co_ctx's names",
    true,
    List.for_all(ds1.sums, ~f=(s: DefStatics.sum) =>
      DefStatics.SSet.equal(s.s_co_names, DefStatics.co_names(s.s_co))
    ),
  );
  check(
    list(string),
    "a cold calc's",
    [],
    DefStaticsCheck.delta_diffs(~settings, ~prev=ds0, ds1),
  );
  check(
    list(string),
    "monolithic statics'",
    [],
    DefStaticsCheck.divergences(~settings, ~cold=false, ds1),
  );
};

let tests = (
  "DefStaticsDelta",
  [
    test_case("clean members compare in O(1)", `Quick, clean_heads),
    test_case("co_union is CoCtx.union", `Quick, co_union_is_union),
    test_case("co_union shares its right side", `Quick, co_union_shares),
    test_case(
      "500 distinct free names: a tail edit shares the suffix sums",
      `Quick,
      distinct_free_names,
    ),
    test_case(
      "a lib-like module's edits",
      `Slow,
      script(~root=Mod, ~mono=true, lib, lib_edits),
    ),
    test_case(
      "the lib-like module at an Exp root",
      `Slow,
      script(
        ~mono=true,
        "module Wrap = {\n" ++ lib ++ "\n} in\nWrap.List.length([1])",
        [
          token(~at=`First, ~keep_id=true, "0", "5"),
          token("reverse", "rev"),
        ],
      ),
    ),
  ]
  @ List.map(
      ~f=
        ((name, root, src, after, keys)) =>
          test_case(
            "typed, an id moved into a member: " ++ name,
            `Quick,
            typed(~root, src, after, keys),
          ),
      moved_ids,
    )
  @ List.map(
      ~f=
        ((path, src)) =>
          test_case(
            Filename.basename(path),
            `Quick,
            script(
              ~root=Mod,
              src,
              [
                token_if(~at=`First, "0", "5"),
                token_if(~at=`Last, "1", "2"),
              ],
            ),
          ),
      Test_ItemSpans.stdlib_corpus(),
    ),
);

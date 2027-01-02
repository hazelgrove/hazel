/* Modules drawn at random, against a model of what they are.

   The names are few, so that they meet: a pattern binds two at once, a member
   has the name of a builtin, of a variable outside or of a renamed member, and a
   type has the name of a module beside it or of one outside. */
open Alcotest;
open Language;
open Test_Evaluator_Prelude;
module Gen = QCheck.Gen;

/* A value and its type, as written; or a function that gives it. */
type leaf = {
  text: string,
  ty: string,
  called: bool,
};

type ty =
  | Int
  | Bool;

type entry =
  | Value(string, value)
  | Type(string, type_def)
and value =
  | Leaf(leaf)
  | Module(list(entry))
/* A type, or a signature with a type `T` in it. */
and type_def =
  | Is(ty)
  | Has_T(ty);

let ty_text =
  fun
  | Int => "Int"
  | Bool => "Bool";
let ty_value =
  fun
  | Int => "7"
  | Bool => "true";
let def_text =
  fun
  | Is(ty) => ty_text(ty)
  | Has_T(ty) => "{ type T = " ++ ty_text(ty) ++ " }";
let tuple =
  fun
  | [one] => one
  | several => "(" ++ String.concat(~sep=", ", several) ++ ")";

/* The entries of a scope, or of a module, are the newest first. */
let value_named = (scope, name) =>
  List.find_map(
    scope,
    ~f=
      fun
      | Value(x, value) when String.equal(x, name) => Some(value)
      | Value(_)
      | Type(_) => None,
  );
let type_named = (scope, name) =>
  List.find_map(
    scope,
    ~f=
      fun
      | Type(t, def) when String.equal(t, name) => Some(def)
      | Value(_)
      | Type(_) => None,
  );

/* Each expression in scope that is a leaf, as written, with what it is. */
let leaves_in = (scope): list((string, leaf)) => {
  let values = (~prefix, entries) =>
    List.filter_map(
      entries,
      ~f=
        fun
        | Value(x, Leaf(_)) =>
          /* Of values of one name, the newest is meant. */
          switch (value_named(entries, x)) {
          | Some(Leaf(leaf)) =>
            Some((prefix ++ x ++ (leaf.called ? "()" : ""), leaf))
          | Some(Module(_))
          | None => None
          }
        | Value(_, Module(_))
        | Type(_) => None,
    );
  values(~prefix="", scope)
  @ List.concat_map(
      scope,
      ~f=
        fun
        | Value(m, Module(_)) =>
          switch (value_named(scope, m)) {
          | Some(Module(entries)) => values(~prefix=m ++ ".", entries)
          | Some(Leaf(_))
          | None => []
          }
        | Value(_, Leaf(_))
        | Type(_) => [],
    );
};

let type_names = ["T", "M", "U"];

/* Either namespace can supply a path. Generate both spellings when
   a module and a signature share a name. */
let types_in = (scope): list((string, ty)) => {
  let named = (~prefix, entries) =>
    List.filter_map(type_names, ~f=t =>
      switch (type_named(entries, t)) {
      | Some(Is(ty)) => Some((prefix ++ t, ty))
      | Some(Has_T(_))
      | None => None
      }
    );
  named(~prefix="", scope)
  @ List.concat_map(
      type_names,
      ~f=name => {
        let projected =
          switch (type_named(scope, name)) {
          | Some(Has_T(ty)) => [(name ++ "..T", ty)]
          | Some(Is(_))
          | None => []
          };
        switch (value_named(scope, name)) {
        | Some(Module(entries)) =>
          named(~prefix=name ++ ".", entries) @ projected
        | Some(Leaf(_))
        | None => projected
        };
      },
    );
};

/* An expression: `z` is the variable `x`, bound nowhere, and `g` is the builtin
   `string_length`. */
let gen_use = (scope): Gen.t((string, leaf)) =>
  Gen.oneof_weighted(
    [
      (
        1,
        Gen.map(
          n =>
            (
              Int.to_string(n),
              {
                text: Int.to_string(n),
                ty: "Int",
                called: false,
              },
            ),
          Gen.int_bound(9),
        ),
      ),
      (
        2,
        Gen.return((
          "z",
          {
            text: "x",
            ty: "Int",
            called: false,
          },
        )),
      ),
      (
        1,
        Gen.return((
          {|g("ab")|},
          {
            text: "2",
            ty: "Int",
            called: false,
          },
        )),
      ),
    ]
    @ (
      switch (value_named(scope, "string_length")) {
      | None => [
          (
            1,
            Gen.return((
              {|string_length("ab")|},
              {
                text: "2",
                ty: "Int",
                called: false,
              },
            )),
          ),
        ]
      | Some(_) => []
      }
    )
    @ (
      switch (leaves_in(scope)) {
      | [] => []
      | leaves => [(5, Gen.oneof_list(leaves))]
      }
    ),
  );

let value_names = ["x", "x'", "y", "string_length"];

/* An item: its text and what it adds, the newest first. */
let rec gen_item = (~depth, scope): Gen.t((string, list(entry))) => {
  open Gen;
  let gen_let = {
    let* x = oneof_list(value_names);
    let* called = bool;
    /* A function's own name in it is the function: it calls no other `x`. */
    let* (e, leaf) =
      gen_use(called ? [Value(x, Module([])), ...scope] : scope);
    return((
      "let " ++ x ++ " = " ++ (called ? "fun () -> " : "") ++ e,
      [
        Value(
          x,
          Leaf({
            ...leaf,
            called,
          }),
        ),
      ],
    ));
  };
  let gen_two = {
    let* x = oneof_list(value_names);
    let* x' =
      oneof_list(List.filter(value_names, ~f=y => !String.equal(y, x)));
    let* (e, leaf) = gen_use(scope);
    let* (e', leaf') = gen_use(scope);
    return((
      Printf.sprintf("let (%s, %s) = (%s, %s)", x, x', e, e'),
      [
        Value(
          x',
          Leaf({
            ...leaf',
            called: false,
          }),
        ),
        Value(
          x,
          Leaf({
            ...leaf,
            called: false,
          }),
        ),
      ],
    ));
  };
  let gen_type = {
    let* t = oneof_list(type_names);
    let* ty = oneof_list([Int, Bool]);
    let* def = oneof_list([Is(ty), Has_T(ty)]);
    return(("type " ++ t ++ " = " ++ def_text(def), [Type(t, def)]));
  };
  let gen_module = {
    let* m = oneof_list(["M", "T"]);
    let* (text, entries) = gen_items(~depth=depth - 1, scope);
    return((
      "module " ++ m ++ " = { " ++ text ++ " }",
      [Value(m, Module(entries))],
    ));
  };
  /* At a path, a value that only the right type has. */
  let gen_at =
    switch (types_in(scope)) {
    | [] => []
    | types => [
        (
          4,
          {
            let* x = oneof_list(value_names);
            let* (path, ty) = oneof_list(types);
            let v = ty_value(ty);
            return((
              Printf.sprintf("let %s : %s = %s", x, path, v),
              [
                Value(
                  x,
                  Leaf({
                    text: v,
                    ty: ty_text(ty),
                    called: false,
                  }),
                ),
              ],
            ));
          },
        ),
      ]
    };
  oneof_weighted(
    [(3, gen_let), (3, gen_two), (3, gen_type)]
    @ (depth > 0 ? [(3, gen_module)] : [])
    @ gen_at,
  );
}
/* Some items after each other, and what they define. */
and gen_items = (~sep="; ", ~depth, scope): Gen.t((string, list(entry))) => {
  open Gen;
  let rec go = (n, texts, entries) =>
    if (n == 0) {
      return((String.concat(~sep, List.rev(texts)), entries));
    } else {
      let* (text, added) = gen_item(~depth, entries @ scope);
      go(n - 1, [text, ...texts], added @ entries);
    };
  let* n = int_range(1, QuickAndSlow.is_quick_run ? 2 : 5);
  go(n, [], []);
};

/* A module among other bindings, and the leaves that it has. */
type drawn = {
  outer: string,
  items: string,
  leaves: list((string, leaf)),
};

let gen_drawn: Gen.t(drawn) = {
  open Gen;
  let* (outer, scope) = gen_items(~sep=" in ", ~depth=1, []);
  let* (items, entries) = gen_items(~depth=1, scope);
  let leaves =
    leaves_in([Value("Q", Module(entries))])
    /* Those of the modules in it as well. */
    @ (
      leaves_in(entries)
      |> List.filter(~f=((e, _)) => String.contains(e, '.'))
      |> List.map(~f=((e, leaf)) => ("Q." ++ e, leaf))
    )
    |> List.dedup_and_sort(~compare=Poly.compare);
  return({
    outer,
    items,
    leaves,
  });
};

let of_leaves = (drawn, ~last, f) =>
  tuple(List.map(drawn.leaves, ~f) @ [last]);
/* The leaves of the module [m], and what they are. */
let leaves_of = (drawn, m) =>
  Printf.sprintf(
    "module Q = %s in let r : %s = %s in r",
    m,
    of_leaves(drawn, ~last="Int", ((_, leaf)) => leaf.ty),
    of_leaves(drawn, ~last="0", fst),
  );
let expected = drawn =>
  of_leaves(drawn, ~last="0", ((_, leaf)) => leaf.text);
/* [body] where the module is, at [z]. */
let among = (~z, drawn, body) =>
  Printf.sprintf(
    "(fun (z : Int) -> fun (g : String -> Int) -> %s in %s)(%s)(string_length)",
    drawn.outer,
    body,
    z,
  );
let program_of = drawn =>
  among(~z="x", drawn, leaves_of(drawn, "{ " ++ drawn.items ++ " }"));
let show_drawn = drawn => program_of(drawn) ++ "\nis " ++ expected(drawn);

let builtins = lazy(Builtins.ctx_init(Some(Int)));
let errors = exp => {
  let (map, _) = Statics.mk(CoreSettings.on, Lazy.force(builtins), exp);
  Haz3lcore.ErrorPrint.all(map);
};
/* The one that is meant to be: `x` is bound nowhere. */
let free = lazy(errors(parse_exp("x")));

let without_ascriptions = exp =>
  String.substr_replace_all(
    printed_with_ascriptions(exp),
    ~pattern="x:Int",
    ~with_="x",
  );

let check_errors = (what, exp) =>
  switch (
    List.filter(errors(exp), ~f=e =>
      !List.mem(Lazy.force(free), e, ~equal=String.equal)
    )
  ) {
  | [] => ()
  | found =>
    fail(
      String.concat(
        ~sep="\n",
        ["errors of", what, printed_with_ascriptions(exp), ...found],
      ),
    )
  };

/* [single_step], with the builtins to call. */
let next_step = exp =>
  switch (
    EvaluatorStep.get_status(
      ~settings=CoreSettings.on,
      exp,
      Builtins.env_init,
    )
  ) {
  | AutoStep(step)
  | AvailableSteps([step, ..._]) => EvaluatorStep.take_step(step)
  | AvailableSteps([]) => None
  };

let is_as_modeled = drawn => {
  let program = program_of(drawn);
  let expected = expected(drawn);
  let source = parse_exp(program);
  check_errors("the source", source);
  let exp = elaborate(source);
  check(
    string,
    program ++ ", evaluated",
    expected,
    without_ascriptions(evaluate(exp)),
  );
  let rec steps = (fuel, exp) => {
    check_errors("a step", exp);
    switch (next_step(exp)) {
    | None => exp
    | Some(_) when fuel == 0 => fail("too many steps: " ++ program)
    | Some(next) => steps(fuel - 1, next)
    };
  };
  check(
    string,
    program ++ ", stepped",
    expected,
    without_ascriptions(steps(500, exp)),
  );
  true;
};

/* What is printed of the module's value is a module of the same members: a name
   in a function there still means what it did, even at a member of its name. */
let reads_back = drawn => {
  /* With no free variable, few are renamed. */
  let z = "5";
  let printed =
    printed_with_ascriptions(
      evaluate(
        elaborate(
          parse_exp(among(~z, drawn, "({ " ++ drawn.items ++ " })")),
        ),
      ),
    );
  let program = leaves_of(drawn, printed);
  let source = parse_exp(program);
  check(list(string), "errors of " ++ program, [], errors(source));
  check(
    string,
    program ++ ", evaluated",
    String.substr_replace_all(expected(drawn), ~pattern="x", ~with_=z),
    printed_with_ascriptions(evaluate(elaborate(source))),
  );
  true;
};

/* A module cast through `?` to a signature, with what is wrong between them. */
type cast = {
  /* Name and value; the types are what the values are. */
  members: list((string, ty)),
  types: list((string, ty)),
  /* The place of a hole item among the types and then the members. */
  hole: option(int),
  /* What the signature has of them, and has beside them. */
  sig_members: list((string, ty)),
  sig_types: list((string, ty)),
};

let gen_cast: Gen.t(cast) = {
  open Gen;
  let gen_ty = oneof_list([Int, Bool]);
  let gen_all = names => {
    let* tys = list_size(return(List.length(names)), gen_ty);
    return(List.zip_exn(names, tys));
  };
  let some = all => {
    let* keep = list_size(return(List.length(all)), int_bound(5));
    return(
      List.filter_map(List.zip_exn(all, keep), ~f=((one, n)) =>
        n > 0 ? Some(one) : None
      ),
    );
  };
  let* members = gen_all(["x", "y", "string_length"]);
  let* types = gen_all(["T", "U"]);
  let* sig_members = some(members) >>= shuffle_list;
  let* sig_types = {
    let* others = gen_all(["T", "U"]);
    let* other = int_bound(3);
    some(other == 0 ? others : types);
  };
  let* members = some(members);
  let* types = some(types);
  let* hole = option(int_bound(List.length(types) + List.length(members)));
  return({
    members,
    types,
    hole,
    sig_members,
    sig_types,
  });
};

let cast_program = (~module_, c) => {
  let braces = items =>
    List.is_empty(items)
      ? "{}" : "{ " ++ String.concat(~sep="; ", items) ++ " }";
  let types =
    List.map(~f=((t, ty)) => "type " ++ t ++ " = " ++ ty_text(ty));
  if (module_) {
    let items =
      types(c.types)
      @ List.map(c.members, ~f=((x, ty)) =>
          "let " ++ x ++ " = " ++ ty_value(ty)
        );
    (
      braces(
        switch (c.hole) {
        | Some(i) => List.take(items, i) @ ["?"] @ List.drop(items, i)
        | None => items
        },
      ),
      braces(
        types(c.sig_types)
        @ List.map(c.sig_members, ~f=((x, ty)) =>
            "let " ++ x ++ ":" ++ ty_text(ty)
          ),
      ),
    );
  } else {
    /* Give even an empty module a tuple to compare with. The extra
       entry must have a fresh label too. With any positional entries
       the tuple need not allow a permutation of the named ones. */
    let entries = (text, all) =>
      "("
      ++ String.concat(
           ~sep=", ",
           List.map(all @ [("pad", Int)], ~f=((x, ty)) =>
             x ++ "=" ++ text(ty)
           ),
         )
      ++ ")";
    (entries(ty_value, c.members), entries(ty_text, c.sig_members));
  };
};
let show_cast = c => {
  let (m, s) = cast_program(~module_=true, c);
  Printf.sprintf("(%s : ?) : %s", m, s);
};

/* It goes through where each member is there, after the hole item if there is one,
   which could be another item of its name, and no type member is another type. */
let cast_results = program => {
  let exp = elaborate(parse_exp(program));
  let stepped =
    switch (full_small_step_reduction(exp)) {
    | LimitedCompleted((exp, _)) => exp
    | StepLimitExceeded => fail("too many steps: " ++ program)
    };
  [
    printed_with_ascriptions(evaluate(exp)),
    printed_with_ascriptions(stepped),
  ];
};

let check_view = (fits, program) => {
  let results = cast_results(program);
  List.iter(results, ~f=result =>
    if (fits) {
      check(string, program, "1", result);
    } else {
      check(
        bool,
        program ++ " gave " ++ result,
        true,
        String.is_suffix(result, ~suffix=").x"),
      );
    }
  );
};

/* Scalar, unary and binary declarations. A hidden member gives up
   its definition but still takes the same number of parameters. */
let hidden_arity = () => {
  let shapes = [("T", "Int"), ("T(a)", "[a]"), ("T(a,b)", "(a,b)")];
  List.iteri(shapes, ~f=(i, (own, def)) =>
    List.iteri(
      shapes,
      ~f=(j, (wanted, other)) => {
        let apply = (seal, show) => {
          let before = seal ? ":{type " ++ own ++ ";let x:Int}" : "";
          let after = show ? wanted ++ "=" ++ other : wanted;
          check_view(
            i == j,
            Printf.sprintf(
              "module A%s={type %s=%s;let x=1} in ((A:?):{type %s;let x:Int}).x",
              before,
              own,
              def,
              after,
            ),
          );
        };
        apply(false, false);
        apply(true, false);
        apply(true, true);
      },
    )
  );
  /* Selecting a ready member of a pending seal checks the same kind. */
  check_view(
    false,
    "let r : {type T(a);let x:Int;let y:Int} = {type T(a)=[a];let x=1;let y=2;let ?=0} in (r:{type T;let x:Int}).x",
  );
};

/* Hiding a sibling erases only the positions that depend on
   it. A later view still has to agree with every public refinement,
   in the evaluator and after every step. */
let partial_equations = () => {
  List.iter(
    /* The programs below have a tuple. */

      [Printf.sprintf("+ Entry(%s, %s) + Next(V)")]
      @ QuickAndSlow.in_full_run([
          Printf.sprintf("(%s, %s)"),
          Printf.sprintf("[%s -> %s]"),
          Printf.sprintf("(a=%s, label=%s)"),
          Printf.sprintf("poly a -> (%s, %s)"),
          Printf.sprintf("{ let a:%s; let b:%s }"),
          Printf.sprintf("+ A(%s) + B(%s)"),
        ]),
      ~f=shape => {
        let view = shape("T", "?");
        let own = shape("Int", "String");
        let ask = (fits, ty) =>
          check_view(
            fits,
            Printf.sprintf(
              "type S1={type T;type V=%s;let x:Int} in type S2={type T;type V=%s;let x:Int} in module A:S1={type T=Int;type V=%s;let x=1} in let d:?=A in let b:S2=d in b.x",
              view,
              shape("T", ty),
              own,
            ),
          );
        ask(true, "String");
        ask(false, "Bool");
      },
    );
  List.iter(
    [
      {|module M : { type T; type U = (T, ?); let x : Int } = { type T = Int; type U = (T, Int); let x = 1 } in
((M : ?) : { type T = ?; type U = (?, Bool); let x : Int }).x|},
      {|type S1 = { type T(a); type V = (T(Int), ?); let x : Int } in
type S2 = { type T(a); type V = (T(Int), Bool); let x : Int } in
module A : S1 = { type T(a) = a; type V = (Int, String); let x = 1 } in
let d : ? = A in let b : S2 = d in b.x|},
      {|type S1 = { type T; type V(a) = (T, ?); let x : Int } in
type S2 = { type T; type V(a) = (T, Bool); let x : Int } in
module A : S1 = { type T = Int; type V(b) = (Int, b); let x = 1 } in
let d : ? = A in let b : S2 = d in b.x|},
    ]
    @ QuickAndSlow.in_full_run([
        {|type S1 = { module I:{type T}; type V = (I.T, ?); let x : Int } in
type S2 = { module I:{type T}; type V = (I.T, Bool); let x : Int } in
module A : S1 = { module I = {type T=Int}; type V = (Int, String); let x = 1 } in
let d : ? = A in let b : S2 = d in b.x|},
        {|type S1 = { type T; type V = {let w:T;let x:?}; let x : Int } in
type S2 = { type T; type V = {let x:Bool;let w:T}; let x : Int } in
module A : S1 = { type T = Int; type V = {let x:String;let w:Int}; let x = 1 } in
let d : ? = A in let b : S2 = d in b.x|},
      ]),
    ~f=check_view(false),
  );
};

let cast_is_as_modeled = c => {
  let (m, s) = cast_program(~module_=true, c);
  let has = (all, name) => List.Assoc.find(all, name, ~equal=String.equal);
  let after_hole = i => Option.for_all(c.hole, ~f=hole => i >= hole);
  let place = (all, name) =>
    List.findi(all, ~f=(_, (x, _)) => String.equal(x, name))
    |> Option.map(~f=fst);
  let fits =
    List.for_all(c.sig_members, ~f=((x, _)) =>
      Option.exists(place(c.members, x), ~f=i =>
        after_hole(List.length(c.types) + i)
      )
    )
    && List.for_all(c.sig_types, ~f=((t, ty)) =>
         Option.exists(place(c.types, t), ~f=after_hole)
         && Option.equal(Poly.equal, has(c.types, t), Some(ty))
       );
  /* The cast to `{ ? }` stays with a hole item, and shows. */
  let shown_module = Option.is_some(c.hole) ? m ++ ":{ ? }" : m;
  let results = cast_results;
  let both = expected => [expected, expected];
  let member = (x, ty) =>
    switch (has(c.members, x)) {
    | Some(ty) => ty_value(ty)
    | None => "?:" ++ ty_text(ty)
    };
  let whole =
    fits
      ? "{ "
        ++ String.concat(
             ~sep="; ",
             List.map(c.sig_types, ~f=((t, ty)) =>
               "type " ++ t ++ " = " ++ ty_text(ty)
             )
             @ List.map(c.sig_members, ~f=((x, ty)) =>
                 "let " ++ x ++ " = " ++ member(x, ty)
               ),
           )
        ++ " }"
      : shown_module ++ ":" ++ s;
  let whole = String.is_prefix(whole, ~prefix="{  }") ? "{}" : whole;
  check(
    list(string),
    show_cast(c),
    both(whole),
    results("(" ++ show_cast(c) ++ ")"),
  );
  /* Each member of it. */
  List.iter(
    c.sig_members,
    ~f=((x, ty)) => {
      let program = "(" ++ show_cast(c) ++ ")." ++ x;
      check(
        list(string),
        program,
        both(
          fits ? member(x, ty) : "(" ++ shown_module ++ ":" ++ s ++ ")." ++ x,
        ),
        results(program),
      );
    },
  );
  /* Of values alone, it goes through where the labeled tuple does. */
  if (Option.is_none(c.hole)
      && List.is_empty(c.types)
      && List.is_empty(c.sig_types)) {
    let (e, t) = cast_program(~module_=false, c);
    let all_there =
      List.length(c.members) == List.length(c.sig_members) && fits;
    let through = printed => !String.is_substring(printed, ~substring=":");
    let tuple = results("((" ++ e ++ " : ?) : " ++ t ++ ")");
    /* A tuple of more entries does not fit; a module of more members does. */
    if (all_there || !fits) {
      check(
        list(bool),
        "tuple of " ++ show_cast(c),
        both(fits),
        List.map(tuple, ~f=through),
      );
    };
  };
  true;
};

/* A module with a hole item, and what an item in its place may change. */
type with_hole = {
  /* The items before the hole, and those after it: a name and its text. */
  before: list((string, string)),
  after: list((string, string)),
  /* Where the module goes, as `$`, and what is asked of it there. */
  use: string,
  /* What is asked of the module once it is `m`. */
  asked: string,
  /* Whether it goes through `?` on the way. */
  through_unknown: bool,
};

let gen_literal_item: Gen.t((string, string)) = {
  open Gen;
  let* name = oneof_list(["x", "y", "T"]);
  let* n = int_bound(9);
  let* ty = oneof_list([Int, Bool]);
  return((
    name,
    String.equal(name, "T")
      ? "type T = " ++ ty_text(ty)
      : "let "
        ++ name
        ++ " = "
        ++ (
          switch (ty) {
          | Int => Int.to_string(n)
          | Bool => Bool.to_string(n > 4)
          }
        ),
  ));
};

/* A signature of some of the members. */
let gen_sig: Gen.t(string) = {
  open Gen;
  let* names = shuffle_list(["x", "y", "T"]);
  let* n = int_range(1, 2);
  let* tys =
    list_size(
      return(n),
      oneof_list_weighted([(3, "Int"), (2, "Bool"), (1, "?")]),
    );
  let* hole = int_bound(5);
  let items =
    List.map2_exn(List.take(names, n), tys, ~f=(name, ty) =>
      String.equal(name, "T")
        ? "type T = " ++ ty : "let " ++ name ++ " : " ++ ty
    )
    @ (hole == 0 ? ["?"] : []);
  return("{ " ++ String.concat(~sep="; ", items) ++ " }");
};

/* How a module gets to where it is `m`. What is never run is `?`, or its type would be
   expected of the module. */
let through_unknown_ways_before = [
  "let m : ? = $ in ",
  "let m = ($ : ?) in ",
  "let n = $ in let m : ? = n in ",
  "let n = $ in let m = (n : ?) in ",
  "let (u, m) : (Int, ?) = (0, $) in ",
  "let f : ? = fun u -> $ in let m = f(0) in ",
  "let g = fun u -> $ in let f : ? = g in let m = f(0) in ",
  "let q : ? = { let i = $ } in let m = q.i in ",
  "let q : { let i : ? } = { let i = $ } in let m = q.i in ",
  "let m = (typfun a -> fun (z : a) -> z)@<?>($) in ",
  "let m = (if true then ($ : ?) else (0 : ?)) in ",
  "type S = + A(?) + B in let m = case (A($) : S) | A(m) => m | B => (0 : ?) end in ",
  /* beside a member that is left out */
  "let q = { module I = $; let k = 3 } in let r : { module I : ? } = q in let m = r.I in ",
  "let r : { module I : ? } = { let k = 3; module I = $ } in let m = r.I in ",
];
/* The same, where `*` is what is done with it. */
let through_unknown_around = [
  "(fun m -> *)($)",
  "(fun (m : ?) -> *)($)",
  "(fun (u, m) -> *)(0, $)",
  "(let f = fun m -> * in f($))",
  "(case ([$] : [?]) | [m] => * | _ => (0 : ?) end)",
  "(case ((0, $) : ?) | (_, m) => * end)",
  "(case (0, $) | ((_, m) : ?) => * end)",
  "(type S = + A(?) + B in case (A($) : S) | A(m) => * | B => (0 : ?) end)",
  "(type S = + A(?) + B(Int) in let s : S = A($) in case s | A(m) => * | B(_) => (0 : ?) end)",
  "(type S = + A(?) + B(?) in let s : ? = (A($) : S) in case (s : S) | A(m) => * | B(_) => (0 : ?) end)",
];
let known = [
  "let m = $ in ",
  "let n = $ in let m = n in ",
  "let q = { let i = $ } in let m = q.i in ",
  "let f = fun u -> $ in let m = f(0) in ",
  "let l = [$] in case l | [m] => * | _ => (0 : ?) end",
];

let gen_hole_use = (~short): Gen.t(with_hole) => {
  open Gen;
  let gen_literal_items =
    list_size(int_bound(short ? 1 : 2), gen_literal_item);
  let* before = gen_literal_items;
  let* after = gen_literal_items;
  let* s = gen_sig;
  let* s' = gen_sig;
  let* x = oneof_list(["x", "y"]);
  let* asked =
    short
      ? return("m." ++ x)
      : oneof_list([
          "m." ++ x,
          "(m : " ++ s ++ ")",
          "(m : " ++ s ++ ")." ++ x,
          "((m : " ++ s ++ ") : " ++ s' ++ ")",
          "(let k : " ++ s ++ " = m in k)",
          "(let k : " ++ s ++ " = m in 0)",
          "(let k : ? = (m : " ++ s ++ ") in (k : " ++ s' ++ "))",
          "([m] : [" ++ s ++ "])",
          "(m, 0)",
        ]);
  let* through_unknown = oneof_list_weighted([(4, true), (1, false)]);
  let* way =
    short
      ? return(through_unknown ? "let m : ? = $ in " : "let m = $ in ")
      : through_unknown
          ? oneof_list(
              List.map(through_unknown_ways_before, ~f=w => w ++ "*")
              @ through_unknown_around,
            )
          : oneof_list(known);
  return({
    before,
    after,
    use:
      (String.contains(way, '*') ? way : way ++ "*")
      |> String.substr_replace_all(~pattern="*", ~with_=asked),
    asked,
    through_unknown,
  });
};

let gen_with_hole = gen_hole_use(~short=false);

let with_hole_filled = ({ before, after, use, _ }, item) =>
  String.substr_replace_all(
    use,
    ~pattern="$",
    ~with_=
      "{ "
      ++ String.concat(
           ~sep="; ",
           List.map(before, ~f=snd) @ [item] @ List.map(after, ~f=snd),
         )
      ++ " }",
  );

let without_hole = ({ before, after, use, _ }) =>
  String.substr_replace_all(
    use,
    ~pattern="$",
    ~with_=
      switch (before @ after) {
      /* `{ }` is one with a hole. */
      | [] => "{}"
      | items =>
        "{ " ++ String.concat(~sep="; ", List.map(items, ~f=snd)) ++ " }"
      },
  );

/* What a program without errors evaluates to and steps to, which is the same. */
let result_of =
    (~although_marked=false, ~as_shown=Fn.id, program: string)
    : option(string) => {
  let source = parse_exp(program);
  switch (errors(source)) {
  | [_, ..._] when !although_marked => None
  | _ =>
    let exp = elaborate(source);
    let evaluated = printed_with_ascriptions(evaluate(exp));
    switch (full_small_step_reduction(exp)) {
    | LimitedCompleted((stepped, _)) =>
      check(
        string,
        program ++ ", evaluated and stepped",
        evaluated,
        printed_with_ascriptions(stepped),
      )
    | StepLimitExceeded => fail("too many steps: " ++ program)
    };
    Some(printed_with_ascriptions(as_shown(evaluate(exp))));
  };
};

/* An item in the hole's place: of a name that is there or not, of the same type or
   another. */
let fills = [
  ("x", "let x = 20"),
  ("x", "let x = true"),
  ("y", "let y = 20"),
  ("y", "let y = true"),
  ("T", "type T = Int"),
  ("T", "type T = Bool"),
  ("z", "let z = 20"),
  ("U", "type U = Int"),
];

/* As for a label hole (Test_LabelSoundness): what a program gives that has nothing
   more to wait for, it gives with any item in the hole's place. Where the module
   does not go through `?`, statics has said what its members are, and the item is
   one of another name. The items name no others: what they mean is settled in the
   module, whatever becomes of it. */
/* A hole, a cast or a selection is left. */
let waits =
  String.exists(~f=c => List.mem(['?', ':', '.'], c, ~equal=Char.equal));
/* Count actual comparisons, including the several fillings of one hole. */
let comparison_law =
    (~slow_cases=?, ~quick, ~count, ~enough, name, cases, holds) => {
  let checked = QuickAndSlow.aim(~minimum=enough, "comparisons");
  QuickAndSlow.law(
    ~slow_cases?,
    ~quick,
    ~count,
    ~aims=[checked],
    name,
    cases,
    holds(checked),
  );
};
let filled_gives_the_same = (checked, drawn) => {
  let program = with_hole_filled(drawn, "?");
  switch (result_of(program)) {
  | Some(result) when !waits(result) =>
    let names = List.map(drawn.before @ drawn.after, ~f=fst);
    List.iter(fills, ~f=((name, item)) =>
      if (drawn.through_unknown || !List.mem(names, name, ~equal=String.equal)) {
        let filled = with_hole_filled(drawn, item);
        switch (result_of(filled)) {
        | None => ()
        | Some(result') =>
          QuickAndSlow.reach(checked);
          check(string, program ++ ", and " ++ filled, result, result');
        };
      }
    );
  | Some(_)
  | None => ()
  };
  true;
};

/* Giving a hole its item kind can settle a selection: a type cannot
   rebind a value. What is settled then must still hold on filling the
   name, and what was already settled for a whole item cannot change.
   As in filled_gives_the_same, only through ? may a filling shadow a
   name already there. */
let holes_in_items = [
  ("let ? = 20", ["x", "y", "z"], false),
  ("let (?, _) = (20, 1)", ["x", "y", "z"], false),
  ("module ? = { let z = 20 }", ["x", "y", "z"], false),
  ("type (?) = Int", ["T", "U"], false),
  ("type ?(a) = Int", ["T", "U"], true),
];
let fills_a_hole_binder = (checked, drawn) => {
  let program = with_hole_filled(drawn, "?");
  let result = result_of(program);
  let present = List.map(drawn.before @ drawn.after, ~f=fst);
  List.iter(
    holes_in_items,
    ~f=((item, names, needs_name)) => {
      let bound = with_hole_filled(drawn, item);
      /* A parameterized alias needs a name even to check. Its type
         item still runs, so compare its value too. */
      let although_marked = needs_name && Option.is_some(result);
      switch (result_of(~although_marked, bound)) {
      | None => ()
      | Some(bound_result) =>
        check(
          bool,
          bound ++ " also checks with a whole hole",
          true,
          Option.is_some(result),
        );
        if (!waits(bound_result)) {
          Option.iter(result, ~f=before =>
            if (!waits(before)) {
              QuickAndSlow.reach(checked);
              check(
                string,
                program ++ ", and " ++ bound,
                before,
                bound_result,
              );
            }
          );
          List.iter(names, ~f=name =>
            if (drawn.through_unknown
                || !List.mem(present, name, ~equal=String.equal)) {
              let filled =
                with_hole_filled(
                  drawn,
                  String.substr_replace_all(item, ~pattern="?", ~with_=name),
                );
              Option.iter(
                result_of(filled),
                ~f=value => {
                  QuickAndSlow.reach(checked);
                  check(
                    string,
                    bound ++ ", and " ++ filled,
                    bound_result,
                    value,
                  );
                },
              );
            }
          );
        };
      };
    },
  );
  true;
};

/* A module without a hole never waits: what is asked of it gives through `?` what it
   gives where nothing does. */
let whole_modules_do_not_wait = (checked, drawn) => {
  let through = without_hole(drawn);
  let direct =
    without_hole({
      ...drawn,
      use: "let m = $ in " ++ drawn.asked,
    });
  switch (result_of(direct)) {
  /* The question is wrong. */
  | None => ()
  | Some(result) =>
    QuickAndSlow.reach(checked);
    check(
      option(string),
      direct ++ ", and " ++ through,
      Some(result),
      result_of(through),
    );
  };
  true;
};

/* A module that may be stuck in the middle, among values of the same names as its
   own: on a pattern, an expression, or not at all. */
let gen_stuck: Gen.t(string) = {
  open Gen;
  let rec gen_items = depth =>
    list_size(int_range(1, 5), gen_item(depth))
    |> map(String.concat(~sep="; "))
  and gen_item = depth => {
    let* x = oneof_list(["x", "y"]);
    let* y = oneof_list(["x", "y", "2"]);
    let* ty = oneof_list(["T", "U"]);
    let* inner = depth > 0 ? gen_items(depth - 1) : return("let x = 3");
    oneof_list_weighted([
      (3, "let " ++ x ++ " = " ++ y),
      (1, "let " ++ x ++ " = " ++ y ++ " + 1"),
      (1, "let " ++ x ++ " = fun u -> " ++ y ++ " + u"),
      (2, "let (" ++ x ++ ", b) = ?"),
      (1, "let (" ++ x ++ ", b) = (" ++ y ++ ", 4)"),
      (1, "let " ++ x ++ " = ? + " ++ y),
      (3, "type " ++ ty ++ " = Int"),
      (2, y),
      (1, "?"),
      (2, "module M = { " ++ inner ++ " }"),
      (1, "let " ++ x ++ " = { " ++ inner ++ " }.x"),
    ]);
  };
  let* items = gen_items(1);
  let* around =
    oneof_list([
      "$",
      "$.x",
      "let m = $ in (m, x)",
      "($ : ?)",
      "(fun x -> $)(7)",
      "let y = 8 in $",
      "{ module N = $; let x = 9 }",
    ]);
  return(
    "let x = 5 in let y = 6 in "
    ++ String.substr_replace_all(
         around,
         ~pattern="$",
         ~with_="{ " ++ items ++ " }",
       ),
  );
};
let evaluates_as_it_steps = (checked, program) => {
  switch (result_of(program)) {
  | Some(_) => QuickAndSlow.reach(checked)
  | None => ()
  };
  true;
};

/* Declarations of `M`, modules and types, each with a type of its own if it has
   one: what `M.T` is, is the same in a program, in a module, in a signature, and in
   an expression of a type. */
let own_types = {
  let basic = [
    /* No literal: a Float can be written as one. */
    ("Int", {|string_length("a")|}),
    ("Bool", "true"),
    ("String", {|"a"|}),
    ("Float", "1.5"),
  ];
  let in_lists =
    List.map(~f=((ty, v)) => ("[" ++ ty ++ "]", "[" ++ v ++ "]"));
  basic @ in_lists(basic) @ in_lists(in_lists(basic));
};
/* Those that a declaration drawn from 0 on has. */
let first_types = List.take(own_types, 5);
type declaration =
  | A_module(string)
  | A_type(string);
/* An alias [outer] to all of them can have the name of one: a type among them
   means the alias before that one, and the declared type after it. With [faulty],
   some are wrong. */
type declarations = {
  outer: list(declaration),
  declared: list(declaration),
  /* A path to one of their types. */
  asked: string,
};
let with_member_T = ty => "{ type T = " ++ ty ++ " }";
let gen_declarations = (~from=0, ~faulty=false, ()): Gen.t(declarations) => {
  open Gen;
  let* n = int_range(1, 4);
  let type_at = i => fst(List.nth_exn(own_types, from + i));
  let type_T = i => with_member_T(type_at(i));
  let gen = i => {
    let ty = type_at(i);
    let with_T = type_T(i);
    oneof_list_weighted(
      [
        (4, A_module(with_T)),
        (3, A_type("M = " ++ with_T)),
        (2, A_type("M = " ++ ty)),
        (2, A_type("M(a) = { type T = a }")),
        (2, A_type("M = A")),
        (1, A_type("M = M")),
        (1, A_type("M = + N + C(M)")),
        (2, A_type("A = " ++ with_T)),
        (1, A_type("A = " ++ ty)),
      ]
      @ (
        faulty
          ? [
            (2, A_type("Int(a) = (a, " ++ ty ++ ")")),
            (2, A_type("M = A(M)")),
            (2, A_type("A(a, a) = [M]")),
            (2, A_type("A = [Q]")),
          ]
          : []
      ),
    );
  };
  let* outer =
    oneof_list_weighted([
      (2, []),
      (3, [A_type("M = " ++ type_T(3))]),
      (1, [A_type("M = " ++ type_at(3))]),
    ]);
  let* first =
    oneof_list(["A = " ++ type_at(4), "A = " ++ type_T(4), "B = M"]);
  /* The second set of declarations in prints_as_it_reads needs types
     distinct from the first. Otherwise B = M can bind a new B to the
     very same outer M, and a type check can't tell the two Bs apart. */
  let outer =
    from > 0 && List.is_empty(outer) && String.equal(first, "B = M")
      ? [A_type("M = " ++ type_T(3))] : outer;
  let* rest = flatten_list(List.map(List.range(0, n), ~f=gen));
  let* asked =
    oneof_list(
      String.is_prefix(first, ~prefix="B")
        ? ["B..T", "M.T", "M..T"] : ["M.T", "M..T"],
    );
  return({
    outer,
    declared: [A_type(first), ...rest],
    asked,
  });
};
let show_declarations = (~module_, ~sep, ds) =>
  String.concat(
    List.map(
      ds,
      ~f=
        fun
        | A_module(s) => "module M" ++ module_(s) ++ sep
        | A_type(def) => "type " ++ def ++ sep,
    ),
  );
let in_program = show_declarations(~module_=s => " = " ++ s, ~sep=" in ");
let as_items = show_declarations(~module_=s => " = " ++ s, ~sep="; ");
let as_members = show_declarations(~module_=s => " : " ++ s, ~sep="; ");
let program_text = ({ outer, declared, _ }) => in_program(outer @ declared);
/* A signature has one member of a name and kind. */
let are_members = ds =>
  !
    List.contains_dup(
      List.map(
        ds,
        ~f=
          fun
          | A_module(_) => "module"
          | A_type(def) => String.prefix(def, 1),
      ),
      ~compare=String.compare,
    );
let means_the_same_everywhere = (checked, { outer, declared, asked } as ds) => {
  /* The types that [asked] is, of those there are. */
  let meanings = program =>
    List.filter_map(first_types, ~f=((ty, v)) =>
      List.is_empty(errors(parse_exp(program(ty, v)))) ? Some(ty) : None
    );
  let expected =
    meanings((_, v) =>
      program_text(ds) ++ "let r : " ++ asked ++ " = " ++ v ++ " in 0"
    );
  if (!List.is_empty(expected)) {
    QuickAndSlow.reach(checked);
  };
  let same = (what, program) => {
    let program = (ty, v) => in_program(outer) ++ program(ty, v);
    check(
      list(string),
      what ++ " " ++ program("$", "$"),
      expected,
      meanings(program),
    );
  };
  same("in a module", (_, v) =>
    "{ " ++ as_items(declared) ++ "let r : " ++ asked ++ " = " ++ v ++ " }"
  );
  same("in a theorem", (_, v) =>
    "theorem t = "
    ++ in_program(declared)
    ++ "(("
    ++ v
    ++ " : "
    ++ asked
    ++ "), 0) == ("
    ++ v
    ++ ", 0) in 0"
  );
  if (are_members(declared)) {
    same("in a signature", (ty, _) =>
      "type S = { "
      ++ as_members(declared)
      ++ "let r : "
      ++ asked
      ++ " } in fun (m : S) -> (m.r : "
      ++ ty
      ++ ")"
    );
  };
  true;
};

let reported = program => {
  let (map, _) =
    Statics.mk(CoreSettings.on, Lazy.force(builtins), parse_exp(program));
  List.sort(Haz3lcore.ErrorPrint.all(map), ~compare=String.compare);
};
/* The type of the expression that [program] puts something around, as an error
   shows it. */
let shown_type = (program: (string => string) => string): option(string) =>
  List.find_map(
    errors(parse_exp(program(e => "(" ++ e ++ " : Int -> Int)"))),
    ~f=text => {
      let before = "inconsistent type ";
      String.substr_index(text, ~pattern=before)
      |> Option.map(~f=i =>
           String.drop_prefix(text, i + String.length(before))
           |> String.split_lines
           |> List.hd_exn
         );
    },
  );

/* The types that a signature, as shown, names before it declares a member of that
   name: they are others, which nobody can see. */
let names_of_later_members = (shown: string): list(string) =>
  switch (parse_exp("(? : " ++ shown ++ ")") |> Exp.strip_wrappers) {
  | { term: Asc(_, { term: Sig(s), _ }), _ } =>
    let items = Sig.items(s);
    let declares = (item: Sig.t) =>
      switch (item.term) {
      | SigType(tp, _) =>
        TPat.alias_head(tp)
        |> Option.map(~f=((x, _, _)) => TyVar.written(x))
      | _ => None
      };
    List.concat_mapi(
      items,
      ~f=(i, item) => {
        let later = List.filter_map(List.drop(items, i + 1), ~f=declares);
        Sig.typ_of_item(item)
        |> Option.value_map(~default=[], ~f=Typ.free_vars)
        |> List.map(~f=TyVar.written)
        |> List.filter(~f=List.mem(later, ~equal=String.equal));
      },
    );
  | _ => fail("not a signature: " ++ shown)
  };

/* What is wrong with the declarations, and what is odd, is said of each wherever
   it is written. */
let is_reported_the_same = (checked, { outer, declared, _ } as ds) => {
  let expected = reported(program_text(ds) ++ "0");
  if (!List.is_empty(expected)) {
    QuickAndSlow.reach(checked);
  };
  let same = (what, body) => {
    let program = in_program(outer) ++ body;
    check(
      list(string),
      what ++ " " ++ program,
      expected,
      reported(program),
    );
  };
  same("in a module", "{ " ++ as_items(declared) ++ "0 }");
  if (are_members(declared)) {
    same(
      "in a signature",
      "fun (m : { " ++ as_members(declared) ++ "let r : Int }) -> 0",
    );
    let shown =
      shown_type(around =>
        in_program(outer)
        ++ "fun (m : { "
        ++ as_members(declared)
        ++ "let r : Int }) -> "
        ++ around("m")
      )
      |> Option.value_exn;
    check(list(string), shown, [], names_of_later_members(shown));
  };
  true;
};

let only_itself = [
  "Error in term:\n  T\nNature of error: "
  ++ Haz3lcore.ErrorPrint.only_itself("T"),
];
let declarations_reported =
  List.map(
    [
      ("type T = T in 1", only_itself),
      ("{ type T = T; let x = 1 }", only_itself),
      ("fun (m : { type T = T; let x : Int }) -> m.x", only_itself),
      (
        "type Int(a) = (a, a) in 1",
        ["Error in term:\n  Int\nNature of error: Can't shadow type Int"],
      ),
    ],
    ~f=((program, expected)) =>
    test_case("What is said of the declaration in " ++ program, `Quick, () =>
      check(list(string), program, expected, reported(program))
    )
  );

/* Both Bs name the same M. Rechecking alone cannot tell whether
   the printer confused them. The type M is still in scope beside
   module M. Only a second type M hides the last name. */
let same_definition =
  test_case(
    "A shadowed alias of the same type is written out",
    `Quick,
    () => {
      let with_member = (extra, around) =>
        "type M = { type T = Float } in type B = M in "
        ++ "module M = { type T = Int } in module M = { type T = Bool } in "
        ++ "let v : B..T = 1.5 in "
        ++ "let bad = { type B = M; module M = { type T = [Bool] }; "
        ++ extra
        ++ "let r = v } in "
        ++ around("bad");
      let program = with_member("");
      check(
        string,
        "The type M is available beside the module M",
        "{ type B = M; module M:{ type T = [Bool] }; let r:M..T }",
        Option.value_exn(shown_type(program)),
      );
      check(
        string,
        "When B and M are both hidden, the type is written out",
        "{ type B = { type T = Float }; module M:{ type T = [Bool] }; type M = Bool; let r:Float }",
        Option.value_exn(shown_type(with_member("type M=Bool; "))),
      );
      check(
        list(string),
        "Both Bs name the same type",
        [],
        errors(
          parse_exp(
            program(e =>
              "("
              ++ e
              ++ " : { type B = M; module M : { type T = [Bool] }; let r : B..T })"
            ),
          ),
        ),
      );
    },
  );

/* A type is printed as it would be written where it is shown: read there, it is the
   same type, and what would be read as another has a tag. Try the
   same declarations both around the use and as members of its module.
   Naming the type at the use and naming it in a signature can require
   different paths, even under the same shadowing. */
let check_shown_type = (checked, ((ds, values), ds'), in_module) => {
  let around = program_text(ds) ++ "let v : " ++ ds.asked ++ " = $ in ";
  let here = e =>
    in_module
      ? in_program(ds'.outer)
        ++ "let bad = { "
        ++ as_items(ds'.declared)
        ++ "let r = v } in "
        ++ e("bad")
      : program_text(ds') ++ e("v");
  List.iter(
    values,
    ~f=((_, v)) => {
      let program = body =>
        String.substr_replace_all(around, ~pattern="$", ~with_=v)
        ++ here(body);
      if (List.is_empty(errors(parse_exp(program(e => e))))) {
        let shown = shown_type(program) |> Option.value_exn;
        let has_tag = String.contains(shown, '~');
        let as_written =
          Str.global_replace(Str.regexp("~[0-9a-f]+"), "", shown);
        let reads_as_it_is =
          List.is_empty(
            errors(
              parse_exp(
                program(e =>
                  "let w : " ++ as_written ++ " = " ++ e ++ " in w"
                ),
              ),
            ),
          );
        QuickAndSlow.reach(checked);
        check(
          bool,
          program(e => e) ++ " shows " ++ shown,
          !has_tag,
          reads_as_it_is,
        );
      };
    },
  );
};

let prints_as_it_reads = (checked, draw) => {
  List.iter([false, true], ~f=check_shown_type(checked, draw));
  true;
};

/* A module with members that its signature does not list, the signature, and the
   module that has only those listed. The members left out are used by others, in
   values and in types, and some modules in it have them as well, at times by a
   signature of their own, [own], that lists them all. A value may be a hole, and
   so may an item, which is left out with the members. */
type wide = {
  signature: string,
  own: string,
  wide: string,
  exact: string,
};

let gen_wide: Gen.t(wide) = {
  open Gen;
  /* Of a scope's values: the text, the type and what it is. Of its types: the
     name and the type. */
  let gen_value = values => {
    let* (ty, v) =
      oneof_list([(Int, "1"), (Int, "2"), (Bool, "true"), (Int, "?")]);
    oneof_weighted(
      [(1, return((v, ty, v)))]
      @ (List.is_empty(values) ? [] : [(3, oneof_list(values))]),
    );
  };
  let in_braces = items =>
    switch (items) {
    /* `{ }` has a hole. */
    | [] => "{}"
    | items => "{ " ++ String.concat(~sep="; ", items) ++ " }"
    };
  let rec gen_module = (~depth, values, types) => {
    let* n = int_range(1, 5);
    /* One at least is left out. */
    let* left_out_at = int_bound(n - 1);
    let rec go = (i, values, types, own) =>
      if (i == n) {
        return(List.rev(own));
      } else {
        let name = kind => kind ++ Int.to_string(depth) ++ Int.to_string(i);
        let* is_left_out = i == left_out_at ? return(true) : bool;
        let item = (signature, wide, exact) =>
          `Member((is_left_out, signature, wide, exact));
        let* kind =
          oneof_weighted([
            (4, return(`Value)),
            (2, return(`Type)),
            (depth > 0 ? 2 : 0, return(`Module)),
            /* A name bound again: the last counts. */
            (1, return(`Twice)),
            (i == left_out_at ? 0 : 1, return(`Hole)),
          ]);
        switch (kind) {
        | (`Value | `Twice) as kind =>
          let x = name("x");
          let* (text, ty, v) = gen_value(values);
          /* At a type in scope that is the value's, if there is one. */
          let* at =
            oneof_list([
              "",
              ...List.filter_map(types, ~f=((name, ty')) =>
                   Poly.equal(ty, ty') ? Some(" : " ++ name) : None
                 ),
            ]);
          let before =
            switch (kind) {
            | `Twice => "let " ++ x ++ " = (3, true); "
            | `Value => ""
            };
          go(
            i + 1,
            [(x, ty, v), ...values],
            types,
            [
              item(
                "let " ++ x ++ " : " ++ ty_text(ty),
                before ++ "let " ++ x ++ at ++ " = " ++ text,
                "let " ++ x ++ " = " ++ v,
              ),
              ...own,
            ],
          );
        | `Type =>
          let t = name("T");
          let* ty = oneof_list([Int, Bool]);
          let text = "type " ++ t ++ " = " ++ ty_text(ty);
          go(
            i + 1,
            values,
            [(t, ty), ...types],
            [item(text, text, text), ...own],
          );
        | `Hole => go(i + 1, values, types, [`Hole, ...own])
        | `Module =>
          let m = name("M");
          let* (inner: wide) = gen_module(~depth=depth - 1, values, types);
          let* by_own = bool;
          go(
            i + 1,
            values,
            types,
            [
              item(
                "module " ++ m ++ " : " ++ inner.signature,
                "module "
                ++ m
                ++ (by_own ? " : " ++ inner.own : "")
                ++ " = "
                ++ inner.wide,
                "module " ++ m ++ " = " ++ inner.exact,
              ),
              ...own,
            ],
          );
        };
      };
    let+ items = go(0, values, types, []);
    let members =
      List.filter_map(
        items,
        ~f=
          fun
          | `Member(member) => Some(member)
          | `Hole => None,
      );
    let listed =
      List.filter(members, ~f=((is_left_out, _, _, _)) => !is_left_out);
    {
      signature: in_braces(List.map(listed, ~f=((_, s, _, _)) => s)),
      own: in_braces(List.map(members, ~f=((_, s, _, _)) => s)),
      wide:
        in_braces(
          List.map(
            items,
            ~f=
              fun
              | `Member(_, _, w, _) => w
              | `Hole => "?",
          ),
        ),
      exact: in_braces(List.map(listed, ~f=((_, _, _, e)) => e)),
    };
  };
  gen_module(~depth=1, [], []);
};

/* Programs with a module `$` that is written out, where `S` is expected. */
let literal_at = [
  "let r : S = $ in r",
  "module R : S = $ in R",
  "($ : S)",
  "let r : S = (($)) in r",
  "(fun (m : S) -> m)($)",
  "let r : [S] = [$, $] in r",
  "let r : S = if false then $ else $ in r",
  "let f : Int -> S = fun n -> $ in f(0)",
  "let r : (S, Int) = ($, 1) in r",
  "let r : S = (let k = 1 in $) in r",
];
/* With a variable `w` for the module, at which `S` is written, */
let written_at = [
  "let r : S = w in r",
  "module R : S = w in R",
  "(w : S)",
  "let r : S = ((w)) in r",
  "(fun (m : S) -> m)((w : S))",
  "let r : [S] = [(w : S)] in r",
  "module P = { module I = w } in let r : S = P.I in r",
  "let f = fun (n : Int) -> w in (f(0) : S)",
  "let p = { module I = w } in let r : { module I : S } = p in r.I",
  "module R : { module I : S } = { module I = w } in R.I",
];
/* and at which it is not. */
let not_written_at = [
  "(fun (m : S) -> m)(w)",
  "let r : [S] = [w] in r",
  "let r : S = if true then w else w in r",
  "let f : Int -> S = fun n -> w in f(0)",
  "let r : (S, Int) = (w, 1) in r",
  "(fun (m : { module I : S }) -> m)({ module I = w })",
];

let gen_wide_use = {
  open Gen;
  let* wide = gen_wide;
  let* by_name = bool;
  let use = (program, m) => {
    let program = String.substr_replace_all(program, ~pattern="$", ~with_=m);
    by_name
      ? "type S = " ++ wide.signature ++ " in " ++ program
      : String.substr_replace_all(
          program,
          ~pattern="S",
          ~with_=wide.signature,
        );
  };
  let bound = (program, m) => use("let w = $ in " ++ program, m);
  let* literal = oneof_list(literal_at);
  let* written = oneof_list(written_at);
  let+ not_written = oneof_list(not_written_at);
  (wide, use(literal), bound(written), bound(not_written));
};

/* The types of each module before its values, as a cast that leaves members out puts
   them (Ascriptions.seal). One that leaves out nothing is no cast, and the module
   keeps its order, in which nothing lies. A hole that such a cast goes through is
   at the member's type, which says no more than the signature. */
let as_the_exact_one =
  Exp.map_term(~f_exp=(cont, e) =>
    switch (e.term) {
    | Module(items) =>
      let (types, others) =
        List.partition_tf(items, ~f=(item: Mod.t) =>
          switch (item.term) {
          | ModType(_) => true
          | ModLet(_)
          | ModRenamed(_)
          | ModImport(_)
          | ModuleMod(_)
          | ModVal(_)
          | ModExp(_)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => false
          }
        );
      cont({
        ...e,
        term: Module(types @ others),
      });
    | Asc({ term: EmptyHole, _ } as hole, _) => hole
    | _ => cont(e)
    }
  );
let members_left_out = (checked, (wide, literal, written, not_written)) => {
  List.iter(
    [literal, written],
    ~f=program => {
      let result_of = result_of(~as_shown=as_the_exact_one);
      let expected = result_of(program(wide.exact));
      check(bool, program(wide.exact), true, Option.is_some(expected));
      QuickAndSlow.reach(checked);
      check(
        option(string),
        program(wide.wide) ++ ", and " ++ program(wide.exact),
        expected,
        result_of(program(wide.wide)),
      );
    },
  );
  check(
    bool,
    "an error in " ++ not_written(wide.wide),
    true,
    !List.is_empty(errors(parse_exp(not_written(wide.wide)))),
  );
  true;
};

/* How often the items of a module of 2n are looked at while it runs: the term
   of each is read from the object each time, as in test/Test_TypWalk.re. */
let looks_running = (n: int): int => {
  let looks = ref(0);
  let counted = (item: Mod.t): Mod.t => {
    open Js_of_ocaml;
    let term = item.term;
    ignore(
      Js.Unsafe.meth_call(
        Js.Unsafe.get(Js.Unsafe.global, "Object"),
        "defineProperty",
        [|
          Js.Unsafe.inject(item),
          /* The first field of the record. */
          Js.Unsafe.inject(1),
          Js.Unsafe.obj([|
            (
              "get",
              Js.Unsafe.inject(
                Js.wrap_callback(() => {
                  incr(looks);
                  term;
                }),
              ),
            ),
          |]),
        |],
      ),
    );
    item;
  };
  let items =
    List.concat_map(
      List.range(0, n),
      ~f=i => {
        let name = Int.to_string(i);
        [
          Mod.fresh(
            ModType(
              TPat.fresh(Var(TyVar.of_written("T" ++ name))),
              Typ.temp(Atom(Int)),
            ),
          ),
          Mod.fresh(
            ModLet(
              Pat.fresh(Var("x" ++ name)),
              Exp.fresh(Atom(Bool(true))),
            ),
          ),
        ]
        |> List.map(~f=counted);
      },
    );
  ignore(evaluate(Exp.fresh(Module(items))));
  looks^;
};
let test_running_is_linear =
  test_case(
    "Running a module looks at each item as often in a longer one",
    `Quick,
    () => {
      let (once, twice) = (looks_running(100), looks_running(200));
      check(
        bool,
        Printf.sprintf("%d looks, and at twice the size %d", once, twice),
        true,
        once > 0 && twice <= 2 * once + 10,
      );
    },
  );

/* The full law tries each possible value at the path it drew. For a
   quick comparison, draw a single declaration of M.T with its value,
   and another declaration to shadow it. */
let shown_cases = (~short) => {
  let group = from => {
    Gen.(
      if (short) {
        let* (ty, _) as value =
          oneof_list(List.take(List.drop(own_types, from), 5));
        let t = with_member_T(ty);
        let+ member = oneof_list([A_module(t), A_type("M = " ++ t)]);
        (
          {
            outer: [],
            declared: [member],
            asked:
              switch (member) {
              | A_module(_) => "M.T"
              | A_type(_) => "M..T"
              },
          },
          [value],
        );
      } else {
        let+ ds = gen_declarations(~from, ());
        (ds, first_types);
      }
    );
  };
  QCheck.make(
    Gen.pair(group(0), Gen.map(fst, group(5))), ~print=(((ds, _), ds')) =>
    program_text(ds) ++ "let v : " ++ ds.asked ++ " in " ++ program_text(ds')
  );
};

/* Reuse the module model's definitions, shadowing, functions and nested
   paths. Include one type and two distinct values even for a draw without
   leaves, so order and splitting always have something to compare. */
module Imports = {
  let draw = {
    open Gen;
    let* d = gen_drawn;
    let+ n = int_range(1, 9);
    let leaves =
      List.map(d.leaves, ~f=((path, _)) => String.drop_prefix(path, 2));
    let names =
      List.map(leaves, ~f=path =>
        List.hd_exn(String.split_on_chars(path, ~on=['(', '.']))
      )
      |> List.dedup_and_sort(~compare=String.compare);
    let items =
      Printf.sprintf(
        "%s; type Number = Int; let first = %d; let second = 11",
        d.items,
        n,
      );
    let module_ = {
      ...d,
      items,
    };
    let body = q =>
      tuple([
        q ++ "first - " ++ q ++ "second",
        "(1 : " ++ q ++ "Number)",
        ...List.map(leaves, ~f=path => q ++ path),
      ]);
    (
      module_,
      ["Number", "first", "second", ...names],
      body("Q."),
      body(""),
    );
  };

  let header = names =>
    "import Q.(" ++ String.concat(~sep=", ", names) ++ ") in ";
  let program = (d, body) =>
    among(~z="3", d, "module Q = { " ++ d.items ++ " } in " ++ body);
  let observe = (d, body) => {
    let text = program(d, body);
    let exp = parse_exp(text);
    let (map, elab) =
      Statics.mk(CoreSettings.on, Lazy.force(builtins), exp);
    check(list(string), text, [], Haz3lcore.ErrorPrint.all(map));
    (
      Typ.pretty_print(elaborated_type(map, exp)),
      printed_with_ascriptions(evaluate(elab)),
    );
  };

  let same = check(pair(string, string));
  /* Writing the paths gives the same type and result. */
  let paths = (expected, actual) => same("paths", expected, actual);
  /* The written order cannot decide which member is meant. */
  let order = (expected, actual) => same("reversed list", expected, actual);
  /* One import for each part of a list has the same scope. */
  let split = (expected, actual) => same("split list", expected, actual);
  /* Asking for Bool at an imported integer still marks one type mismatch. */
  let mismatch = (d, start, name) => {
    let text = program(d, start ++ "(" ++ name ++ " : Bool)");
    let (m, _) =
      Statics.mk(CoreSettings.on, Lazy.force(builtins), parse_exp(text));
    switch (Statics.Map.error_ids(m)) {
    | [id] =>
      switch (Info.marks_of(Option.value_exn(Statics.Map.lookup(id, m)))) {
      | [ExpectationMismatch(_)] => ()
      | _ => fail("Expected a type mismatch in " ++ text)
      }
    | _ => fail("Expected one error in " ++ text)
    };
  };

  let holds = ((d, names, qualified, body)) => {
    let run = observe(d);
    let imported = run(header(names) ++ body);
    paths(run(qualified), imported);
    order(imported, run(header(List.rev(names)) ++ body));
    let (left, right) = List.split_n(names, 2);
    let two = header(left) ++ header(right);
    split(imported, run(two ++ body));
    mismatch(d, "", "Q.first");
    List.iter([header(names), header(List.rev(names)), two], ~f=start =>
      mismatch(d, start, "first")
    );
    true;
  };

  let example = (text, expected) =>
    test_case(text, `Quick, () =>
      check(option(string), text, Some(expected), result_of(text))
    );
  let marked = (text, expected) =>
    test_case(
      text,
      `Quick,
      () => {
        let (map, _) =
          Statics.mk(
            CoreSettings.on,
            Lazy.force(builtins),
            parse_exp(text),
          );
        let sites =
          Statics.Map.error_ids(map)
          |> List.map(~f=id =>
               switch (Statics.Map.lookup(id, map)) {
               | Some(
                   InfoLabel({ user_term: { term: Label(name), _ }, _ }),
                 ) => name
               | Some(InfoExp({ user_term: { term: Var(name), _ }, _ })) => name
               | Some(InfoExp({ user_term: { term: Import(_), _ }, _ })) => "import"
               | _ => "other"
               }
             );
        check(list(string), text, expected, sites);
      },
    );

  let tests =
    [
      example(
        "module M = { module M = {let x = 2}; let x = 1 } in import M.(M, x) in M.x + x",
        "3",
      ),
      example(
        "module M = { type T = Int; module T = { let n = 6 } } in import M.(T) in let x : T = T.n in x",
        "6",
      ),
      example(
        "module M = {let x = 3} in module N = { import M.(x); let y = x + 1 } in N.y",
        "4",
      ),
      example(
        "module M = {let x = 3; ?} in import M.(unknown, x) in x + 1",
        "4",
      ),
      example(
        "module M = {type T = + A(Int)} in import M.(A) in case A(7) | A(x) => x end",
        "7",
      ),
      marked("module M = {let x = 3} in import M.(x, bad) in x", ["bad"]),
      test_case(
        "Only the second x is a duplicate",
        `Quick,
        () => {
          let e = parse_exp("module M = {let x = 3} in import M.(x, x) in x");
          let (m, _) = Statics.mk(CoreSettings.on, Lazy.force(builtins), e);
          let id = List.hd_exn(Statics.Map.error_ids(m));
          switch (Statics.Map.parent_ci_of(m, id)) {
          | Some(
              InfoLabel({ user_term: { term: Many([_, second]), _ }, _ }),
            ) =>
            check(
              bool,
              "second label",
              true,
              Id.equal(id, Label.rep_id(second)),
            )
          | _ => fail("Expected a duplicate on the list")
          };
          check(
            int,
            "no other errors",
            1,
            List.length(Statics.Map.error_ids(m)),
          );
        },
      ),
      marked("module M = {} in import M in 0", ["import"]),
      marked("let m = 1 in import m.(x, y) in x + y", ["m"]),
      marked(
        "module M = {let x = 3} in module N = {import M.(x)} in N.x",
        ["x"],
      ),
      test_case(
        "An unresolved import waits exactly as its path does",
        `Quick,
        () => {
          let prefix = "module M = {let x = 3; ?} in ";
          let direct = result_of(prefix ++ "M.b");
          check(bool, "the path checks", true, Option.is_some(direct));
          check(
            option(string),
            "imported b",
            direct,
            result_of(prefix ++ "import M.(b) in b"),
          );
        },
      ),
      example(
        "type U = + A(Int) in module M = {type T = + A(Bool)} in import M.(T) in case A(7) | A(x) => x end",
        "7",
      ),
      example(
        "module M = {type T = Int; let x = 5} in module N = {import M.(T,x); let y : T = x} in N.y + 2",
        "7",
      ),
      example(
        "module M = {module A = {let n = 2}; type T = + A(Int)} in import M.(A) in case A(7) | A(x) => x + A.n end",
        "9",
      ),
      example(
        "let make = fun (n, k) -> {let n = n + 1; let k = k + n} in let n = 1 in let k = 10 in import make(n, k).(n, k) in k",
        "12",
      ),
      example(
        "let make = fun (n, k) -> {let n = n + 1; let k = k + n} in let n = 1 in let k = 10 in module N = { import make(n, k).(n, k); let out = k } in N.out",
        "12",
      ),
      example(
        "module M = { module M = { type T = Bool }; type T = Int; let x : T = 1 } in import M.(M, T, x) in (x : T)",
        "1",
      ),
      example(
        "let import_receiver = 10 in module M = {let x = 1} in import M.(x) in import_receiver + x",
        "11",
      ),
      example(
        "module M = {let import_receiver = 1; let x = 2} in import M.(import_receiver, x) in import_receiver + x",
        "3",
      ),
      marked(
        "module M = {let x = 1} in import M.(x) in import_receiver",
        ["import_receiver"],
      ),
      example(
        "module M = {type T(a) = + A(a)} in import M.(A) in case A(7) | A(x) => x end",
        "7",
      ),
      example(
        "module M = {let x = 1} in module N = import M.(x) in {let y = x} in N.y",
        "1",
      ),
      test_case(
        "Import diagnostics report the exact reason without cascading",
        `Quick,
        () => {
          let marks_of = text => {
            let (map, _) =
              Statics.mk(
                CoreSettings.on,
                Lazy.force(builtins),
                parse_exp(text),
              );
            Statics.Map.error_ids(map)
            |> List.concat_map(~f=id =>
                 Option.value_map(
                   Statics.Map.lookup(id, map),
                   ~default=[],
                   ~f=Info.marks_of,
                 )
               );
          };
          /* A receiver that already carries a mark does not also get ImportError. */
          switch (marks_of("import case 1 | 1 => 1 end.(x) in 0")) {
          | [InexhaustiveMatch(_, _)] => ()
          | ms =>
            fail(
              "expected only InexhaustiveMatch, got "
              ++ String.concat(~sep=", ", List.map(ms, ~f=Mark.show)),
            )
          };
          /* Quoted labels with whitespace are not valid imported names. */
          switch (marks_of("module M = {let x = 1} in import M.(`a b`) in 0")) {
          | [BadLabel(_)] => ()
          | ms =>
            fail(
              "expected BadLabel on quoted name, got "
              ++ String.concat(~sep=", ", List.map(ms, ~f=Mark.show)),
            )
          };
          /* Importing a constructor or type from an unpathed module literal requires a path. */
          List.iter(
            [
              "import {type T = + A}.(A) in 0",
              "import {type T = Int}.(T) in 0",
            ],
            ~f=text =>
            switch (marks_of(text)) {
            | [TypWantPath] => ()
            | ms =>
              fail(
                text
                ++ ": expected TypWantPath, got "
                ++ String.concat(~sep=", ", List.map(ms, ~f=Mark.show)),
              )
            }
          );
          /* An empty import list and a member list outside import are both BadLabel. */
          List.iter(
            [
              "module M = {let x = 1} in import M.() in 0",
              "module M = {let x = 1} in M.(x)",
            ],
            ~f=text =>
            switch (marks_of(text)) {
            | [BadLabel(_)] => ()
            | ms =>
              fail(
                text
                ++ ": expected BadLabel, got "
                ++ String.concat(~sep=", ", List.map(ms, ~f=Mark.show)),
              )
            }
          );
        },
      ),
    ]
    @ QuickAndSlow.law(
        ~quick=1,
        ~parts=7,
        ~count=70,
        "Imports agree with paths, reversal and splitting",
        QCheck.make(draw, ~print=((d, names, _, body)) =>
          program(d, header(names) ++ body)
        ),
        holds,
      );
};

let tests = (
  "Evaluator.ModuleLaws",
  List.concat([
    Imports.tests,
    [
      test_case("The cast may permute all the named entries", `Quick, () =>
        ignore(
          cast_is_as_modeled({
            members: [("x", Bool), ("y", Int)],
            sig_members: [("y", Int), ("x", Bool)],
            types: [],
            sig_types: [],
            hole: None,
          }),
        )
      ),
      test_case(
        "A seal preserves the arity of a hidden member",
        `Quick,
        hidden_arity,
      ),
      test_case(
        "An unknown beside a hidden type keeps its refinement",
        `Quick,
        partial_equations,
      ),
      test_running_is_linear,
      same_definition,
      ...declarations_reported,
    ],
    QuickAndSlow.law(
      ~quick=1,
      ~count=100,
      "A module's members are what a model says, at each step",
      QCheck.make(gen_drawn, ~print=show_drawn),
      is_as_modeled,
    ),
    QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      "A module's value reads back as it is printed",
      QCheck.make(gen_drawn, ~print=show_drawn),
      reads_back,
    ),
    QuickAndSlow.law(
      ~quick=5,
      ~count=200,
      "A module cast through ? goes through where it fits",
      QCheck.make(gen_cast, ~print=show_cast),
      cast_is_as_modeled,
    ),
    comparison_law(
      ~quick=5,
      ~count=300,
      ~enough=100,
      "What a program gives around a hole item, it gives with any item there",
      QCheck.make(gen_with_hole, ~print=with_hole_filled(_, "?")),
      filled_gives_the_same,
    ),
    comparison_law(
      ~quick=5,
      ~count=300,
      ~enough=100,
      "A module that gets stuck evaluates as it steps",
      QCheck.make(gen_stuck, ~print=Fn.id),
      evaluates_as_it_steps,
    ),
    comparison_law(
      ~quick=1,
      ~count=100,
      ~enough=20,
      "A path means the same in a program, a module, a signature and a type's expression",
      QCheck.make(gen_declarations(), ~print=program_text),
      means_the_same_everywhere,
    ),
    comparison_law(
      ~quick=10,
      ~count=1000,
      ~enough=500,
      "A type declaration is reported the same in a program, a module and a signature",
      QCheck.make(gen_declarations(~faulty=true, ()), ~print=program_text),
      is_reported_the_same,
    ),
    comparison_law(
      ~quick=1,
      ~count=100,
      ~enough=50,
      "A type that is shown reads as it is, or has a tag",
      ~slow_cases=shown_cases(~short=false),
      shown_cases(~short=true),
      QuickAndSlow.count_applicable(prints_as_it_reads),
    ),
    comparison_law(
      ~quick=1,
      ~count=150,
      ~enough=300,
      "Members that a signature leaves out change nothing, and are an error where it is not written",
      QCheck.make(
        gen_wide_use, ~print=((wide, literal, written, not_written)) =>
        String.concat(
          ~sep="\n",
          [literal(wide.wide), written(wide.wide), not_written(wide.wide)],
        )
      ),
      members_left_out,
    ),
    comparison_law(
      ~quick=5,
      ~count=300,
      ~enough=40,
      "A module without a hole gives through ? what it gives directly",
      QCheck.make(gen_with_hole, ~print=without_hole),
      whole_modules_do_not_wait,
    ),
    comparison_law(
      ~quick=1,
      ~count=100,
      ~enough=100,
      "Filling a hole for a member name preserves a settled result",
      ~slow_cases=
        QCheck.make(gen_with_hole, ~print=with_hole_filled(_, "?")),
      QCheck.make(
        gen_hole_use(~short=true),
        ~print=with_hole_filled(_, "?"),
      ),
      QuickAndSlow.count_applicable(fills_a_hole_binder),
    ),
  ]),
);

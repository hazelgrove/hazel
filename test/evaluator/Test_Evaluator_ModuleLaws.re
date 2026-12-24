/* Modules drawn at random, against a model of what they are.

   The names are few, so that they meet: a pattern binds two at once, a member
   has the name of a builtin, of a variable outside or of a renamed member, and a
   type has the name of a module beside it or of one outside. */
open Alcotest;
open Language;
open Test_Evaluator_Prelude;
module Gen = QCheck.Gen;

/* A value and its type, as written. */
type leaf = {
  text: string,
  ty: string,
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
let newest_named = (scope, name) =>
  List.find(
    scope,
    ~f=
      fun
      | Value(x, _)
      | Type(x, _) => String.equal(x, name),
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
          | Some(Leaf(leaf)) => Some((prefix ++ x, leaf))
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

/* Each type in scope, by its name or a path. Of a module and a type of one name,
   the later is where a path starts. */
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
  @ List.concat_map(type_names, ~f=name =>
      switch (newest_named(scope, name)) {
      | Some(Value(_, Module(entries))) =>
        named(~prefix=name ++ ".", entries)
      | Some(Type(_, Has_T(ty))) => [(name ++ ".T", ty)]
      | Some(Value(_, Leaf(_)) | Type(_, Is(_)))
      | None => []
      }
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
    let* (e, leaf) = gen_use(scope);
    return(("let " ++ x ++ " = " ++ e, [Value(x, Leaf(leaf))]));
  };
  let gen_two = {
    let* x = oneof_list(value_names);
    let* x' =
      oneof_list(List.filter(value_names, ~f=y => !String.equal(y, x)));
    let* (e, leaf) = gen_use(scope);
    let* (e', leaf') = gen_use(scope);
    return((
      Printf.sprintf("let (%s, %s) = (%s, %s)", x, x', e, e'),
      [Value(x', Leaf(leaf')), Value(x, Leaf(leaf))],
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
  let* n = int_range(1, 5);
  go(n, [], []);
};

/* A program and what it is: the leaves of a module among other bindings. */
let gen_program: Gen.t((string, string)) = {
  open Gen;
  let* (outer, scope) = gen_items(~sep=" in ", ~depth=1, []);
  let* (items, entries) = gen_items(~depth=1, scope);
  let scope = [Value("Q", Module(entries))];
  /* Those of the modules in it as well. */
  let leaves =
    leaves_in(scope)
    @ (
      leaves_in(entries)
      |> List.filter(~f=((e, _)) => String.contains(e, '.'))
      |> List.map(~f=((e, leaf)) => ("Q." ++ e, leaf))
    )
    |> List.dedup_and_sort(~compare=Poly.compare);
  let of_leaves = f => tuple(List.map(leaves, ~f) @ ["0"]);
  return((
    Printf.sprintf(
      "(fun (z : Int) -> fun (g : String -> Int) -> %s in module Q = { %s } in let r : %s = %s in r)(x)(string_length)",
      outer,
      items,
      tuple(List.map(leaves, ~f=((_, leaf)) => leaf.ty) @ ["Int"]),
      of_leaves(fst),
    ),
    of_leaves(((_, leaf)) => leaf.text),
  ));
};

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

let is_as_modeled = ((program, expected)) => {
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

/* A module cast through `?` to a signature, with what is wrong between them. */
type cast = {
  /* Name and value; the types are what the values are. */
  members: list((string, ty)),
  types: list((string, ty)),
  hole: bool,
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
  let* hole = bool;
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
    (
      braces(
        types(c.types)
        @ List.map(c.members, ~f=((x, ty)) =>
            "let " ++ x ++ " = " ++ ty_value(ty)
          )
        @ (c.hole ? ["?"] : []),
      ),
      braces(
        types(c.sig_types)
        @ List.map(c.sig_members, ~f=((x, ty)) =>
            "let " ++ x ++ ":" ++ ty_text(ty)
          ),
      ),
    );
  } else {
    let entries = (sep, text, all) =>
      tuple(List.map(all, ~f=((x, ty)) => x ++ sep ++ text(ty)) @ ["0"]);
    (
      entries("=", ty_value, c.members),
      entries("=", ty_text, c.sig_members)
      |> String.substr_replace_all(~pattern="0", ~with_="Int"),
    );
  };
};
let show_cast = c => {
  let (m, s) = cast_program(~module_=true, c);
  Printf.sprintf("(%s : ?) : %s", m, s);
};

/* It goes through where each member is there, or can be the hole item, and no
   type member is another type. */
let cast_is_as_modeled = c => {
  let (m, s) = cast_program(~module_=true, c);
  let has = (all, name) => List.Assoc.find(all, name, ~equal=String.equal);
  let fits =
    List.for_all(c.sig_members, ~f=((x, _)) =>
      c.hole || Option.is_some(has(c.members, x))
    )
    && List.for_all(c.sig_types, ~f=((t, ty)) =>
         switch (has(c.types, t)) {
         | Some(ty') => Poly.equal(ty, ty')
         | None => c.hole
         }
       );
  let results = program => {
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
      : m ++ ":" ++ s;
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
        both(fits ? member(x, ty) : "(" ++ m ++ ":" ++ s ++ ")." ++ x),
        results(program),
      );
    },
  );
  /* Of values alone, it goes through where the labeled tuple does. */
  if (!c.hole && List.is_empty(c.types) && List.is_empty(c.sig_types)) {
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

let tests = (
  "Evaluator.ModuleLaws",
  [
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="A module's members are what a model says, at each step",
        ~count=100,
        QCheck.make(gen_program, ~print=((program, expected)) =>
          program ++ "\nis " ++ expected
        ),
        is_as_modeled,
      ),
    ),
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="A module cast through ? goes through where it fits",
        ~count=200,
        QCheck.make(gen_cast, ~print=show_cast),
        cast_is_as_modeled,
      ),
    ),
  ],
);

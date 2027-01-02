open Util;
open Language;

/* An environment is a chain of variables and facts. This is what was put into
   it, the latest first. */
type entry =
  | Variable(Var.t, int)
  | Fact(Id.t, int);

let names = ["x", "y", "z"];
let facts = List.init(3, ~f=_ => Id.mk());

let environment =
  List.fold_right(~init=Environment.empty, ~f=(entry, env) =>
    switch (entry) {
    | Variable(x, value) => Environment.extend(env, (x, value))
    | Fact(id, statement) => Environment.extend_fact(env, (id, statement))
    }
  );

/* Everything that can be read from `env` is what `entries` say. */
let holds = (entries, env) => {
  let variables =
    List.filter_map(
      entries,
      ~f=
        fun
        | Variable(x, value) => Some((x, value))
        | Fact(_) => None,
    );
  let statements =
    List.filter_map(
      entries,
      ~f=
        fun
        | Fact(id, statement) => Some((id, statement))
        | Variable(_) => None,
    );
  List.for_all(names, ~f=x =>
    Option.equal(
      Int.equal,
      List.Assoc.find(variables, x, ~equal=String.equal),
      Environment.lookup(env, x),
    )
  )
  && List.for_all(facts, ~f=id =>
       Option.equal(
         Int.equal,
         List.Assoc.find(statements, id, ~equal=Id.equal),
         Environment.lookup_fact(env, id),
       )
     )
  && List.equal(
       ((x, a), (y, b)) => String.equal(x, y) && Int.equal(a, b),
       List.rev(variables),
       Environment.fold(List.cons, [], env),
     );
};

let add = (n, entries) =>
  List.map(
    entries,
    ~f=
      fun
      | Variable(x, value) => Variable(x, value + n)
      | Fact(id, statement) => Fact(id, statement + n),
  );

let show =
  List.to_string(
    ~f=
      fun
      | Variable(x, value) => Printf.sprintf("%s = %d", x, value)
      | Fact(id, statement) =>
        Printf.sprintf("%s: %d", Id.to_string(id), statement),
  );

let saved_environments = {
  let entry =
    QCheck.Gen.(
      oneof([
        map2((x, n) => Variable(x, n), oneof_list(names), nat_small),
        map2((id, n) => Fact(id, n), oneof_list(facts), nat_small),
      ])
    );
  let both = QuickAndSlow.aim("with a variable and a fact");
  /* The worker's messages write each shared environment once. */
  let (to_shared, of_shared) =
    StructureShareSexp.structure_share_in(
      Environment.sexp_of_t(Int.sexp_of_t),
      Environment.t_of_sexp(Int.t_of_sexp),
    );
  let ways = [
    ("as it is", Fn.id),
    (
      "through JSON",
      env =>
        env
        |> Environment.yojson_of_t(n => `Int(n))
        |> Environment.t_of_yojson(Yojson.Safe.Util.to_int),
    ),
    (
      "through an s-expression",
      env =>
        env
        |> Environment.sexp_of_t(Int.sexp_of_t)
        |> Environment.t_of_sexp(Int.t_of_sexp),
    ),
    ("through a shared s-expression", env => of_shared(to_shared(env))),
  ];
  QuickAndSlow.law(
    ~quick=100,
    ~count=2000,
    ~aims=[both],
    "A saved environment has its variables and facts",
    QCheck.make(
      ~print=show,
      ~shrink=QCheck.Shrink.list_spine,
      QCheck.Gen.(list_size(int_bound(8), entry)),
    ),
    entries => {
      let is_fact =
        fun
        | Fact(_) => true
        | Variable(_) => false;
      if (List.exists(entries, ~f=is_fact)
          && !List.for_all(entries, ~f=is_fact)) {
        QuickAndSlow.reach(both);
      };
      let env = environment(entries);
      List.for_all(
        ways,
        ~f=((way, load)) => {
          let loaded = load(env);
          Environment.id_equal(env, loaded)
          && holds(entries, loaded)
          && holds(add(1, entries), Environment.map(n => n + 1, loaded))
          || QCheck.Test.fail_reportf("not %s", way);
        },
      );
    },
  );
};

let tests = ("Environment", saved_environments);

/* Laws of the type arguments that a program leaves out (docs/type-inference.md),
   on the programs of Test_ImplicitQuantificationLaws, which writes them out:
   here they are left out of applied functions and constructors. The two programs
   have the same ids, so that they are compared term by term. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

module Written = Test_ImplicitQuantificationLaws;

/* What each `f@<...>` that was left out was, by the id of `f`, which is now its
   instance. */
let leave_out =
    (~constructors_only=false, e: Exp.t): (Exp.t, Id.Map.t(Id.t)) => {
  let left_out = ref(Id.Map.empty);
  let rec bare = (e: Exp.t): Exp.t =>
    switch (e.term) {
    | TypAp(f, _) => bare(f)
    /* the function itself */
    | _ => e
    };
  let e =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | TypAp({ term: Constructor(_), _ } as f, _) =>
            left_out :=
              Id.Map.set(left_out^, ~key=Exp.rep_id(f), ~data=Exp.rep_id(e));
            continue(f);
          | Ap(direction, { term: TypAp(_), _ } as instance, arg)
              when !constructors_only =>
            let f = bare(instance);
            left_out :=
              Id.Map.set(
                left_out^,
                ~key=Exp.rep_id(f),
                ~data=Exp.rep_id(instance),
              );
            continue({
              ...e,
              term: Ap(direction, f, arg),
            });
          /* Keep other explicit instances used as values. */
          | _ => continue(e)
          },
      e,
    );
  (e, left_out^);
};

let checked = (e: Exp.t): (Statics.Map.t, Exp.t) =>
  Statics.mk(CoreSettings.on, Written.ctx, e);

type program = {
  written: Exp.t,
  left_out: Exp.t,
  instances: Id.Map.t(Id.t),
};
let program_of = (p: Written.src): program => {
  let written = AtOnce.exp(p.implicit);
  let (left_out, instances) = leave_out(written);
  {
    written,
    left_out,
    instances,
  };
};

let marks_by_id = (map: Statics.Map.t): list((Id.t, Mark.t)) =>
  Id.Map.fold(map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
    List.map(Info.marks_of(info), ~f=mark => (id, mark)) @ acc
  );

/* The type of a value or a pattern. */
let type_at = (map: Statics.Map.t, id: Id.t): option((Ctx.t, Typ.t)) =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ typ_ctx, syn_ty, _ })) => Some((typ_ctx, syn_ty))
  | Some(InfoPat({ ctx, syn_ty, _ })) => Some((ctx, syn_ty))
  /* nothing else has the type of a value */
  | _ => None
  };

let is_not_found = (mark: Mark.t): bool =>
  switch (mark) {
  | TypeArgumentsNotFound(_) => true
  /* another error */
  | _ => false
  };

/* Each term for which [holds] does not, given its types in the two programs.
   The function of an application that leaves out is its instance in the other,
   but one whose type arguments are not found is none. */
let types_that_differ = (~instances, ~holds, left_out, written): list(string) =>
  List.filter_map(
    Id.Map.to_alist(left_out),
    ~f=((id, info)) => {
      let id' = Id.Map.find(instances, id) |> Option.value(~default=id);
      switch (type_at(left_out, id), type_at(written, id')) {
      | (Some((ctx, ty)), Some((_, ty')))
          when
            !holds(ctx, ty, ty')
            && !List.exists(Info.marks_of(info), ~f=is_not_found) =>
        Some(
          Printf.sprintf(
            "%s, and written %s",
            Typ.pretty_print(ty),
            Typ.pretty_print(ty'),
          ),
        )
      | (Some(_) | None, Some(_) | None) => None
      };
    },
  );

let none = (what: string, found: list(string)): bool =>
  List.is_empty(found)
  || QCheck.Test.fail_reportf(
       "%s:\n%s",
       what,
       String.concat(found, ~sep="\n"),
     );

/* [ty] is [ty'], but that it has a `?` where the program does not say: `[]` is a
   `[?]`, also as the argument of an `f@<[Int]>`. */
let is_up_to_unknowns = (ctx, ty, ty') =>
  switch (Typ.meet(ctx, ty, ty')) {
  | Some(both) => Typ.equal_up_to_aliases(ctx, both, ty')
  | None => false
  };

/* The type variables that the parameters of a polymorphic function tell. */
let rec told_by_parameters = (ctx: Ctx.t, ty: Typ.t): list(string) =>
  switch (Typ.weak_head_normalize(ctx, ty).term) {
  | Poly(_, body) => told_by_parameters(ctx, body)
  | Arrow(param, result) =>
    List.map(Typ.free_vars(Typ.normalize(ctx, param)), ~f=TyVar.written)
    @ told_by_parameters(ctx, result)
  /* no more parameters */
  | _ => []
  };

/* Whether [mark] says no more than that the program does not determine a type
   argument, and it does not: no parameter has it in its type. */
let is_undetermined = (map: Statics.Map.t, (id, mark: Mark.t)): bool =>
  switch (mark) {
  | TypeArgumentsNotFound({ syn, arguments, _ }) =>
    let told =
      told_by_parameters(Info.ctx_of(Id.Map.find_exn(map, id)), syn);
    List.for_all(List.concat(arguments), ~f=({ name, missing, _ }) =>
      switch (missing) {
      | None => true
      | Some(Unsaid) => !List.mem(told, name, ~equal=String.equal)
      | Some(SaidTwice(_) | InItself | OutOfScope(_) | NotReached) => false
      }
    );
  /* an error that leaving them out brought */
  | _ => false
  };

let show_marks = List.map(~f=((_, mark)) => Mark.show(mark));

/* The type arguments that statics found, by the id of what they are for. Those
   of a constructor are recorded in the same way. */
let found_in = (elaborated: Exp.t): Id.Map.t(list(Typ.t)) => {
  let found = ref(Id.Map.empty);
  let rec groups = (e: Exp.t): list(Typ.t) =>
    switch (e.term) {
    | TypAp(f, args) when ImplicitQuantification.is_implicit_typap(e) =>
      groups(f) @ [args]
    /* what they are applied to */
    | _ => []
    };
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (groups(e)) {
          | [] => ()
          | [_, ..._] as groups =>
            /* The outermost application comes first, and has the id. */
            found := Id.Map.set(found^, ~key=Exp.rep_id(e), ~data=groups)
          };
          continue(e);
        },
      elaborated,
    );
  found^;
};

/* A name that nothing binds is a `?` in a type, which keeps the name. */
let as_written =
  Typ.map_term(~f_typ=(continue, ty) =>
    switch (ty.term) {
    | Unknown(_) => Typ.fresh(Unknown(Hole(EmptyHole)))
    /* what it says */
    | _ => continue(ty)
    }
  );

/* [e] with these written, and the instance that each was written into. */
let write = (found: Id.Map.t(list(Typ.t)), e: Exp.t) => {
  let instances = ref(Id.Map.empty);
  let e =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (Id.Map.find(found, Exp.rep_id(e))) {
          | Some(groups) =>
            let instance =
              List.fold(groups, ~init=continue(e), ~f=(f, args) =>
                Exp.fresh(TypAp(f, as_written(args)))
              );
            instances :=
              Id.Map.set(
                instances^,
                ~key=Exp.rep_id(e),
                ~data=Exp.rep_id(instance),
              );
            instance;
          | None => continue(e)
          },
      e,
    );
  (e, instances^);
};

/* A constructor's value keeps its type, where `[]` says less than what is
   written. */
let same_result =
  Alcotest.equal(
    Test_Evaluator_Prelude.testable_exp(~ignore_constructor_types=true, ()),
  );

let same_marks = (left_out: Statics.Map.t, written: Statics.Map.t): bool =>
  Written.same_lines(Written.marks(left_out), Written.marks(written));

let found_can_be_written = p => {
  let { left_out, _ } = program_of(p);
  let (map, elaborated) = checked(left_out);
  let (written, instances) = write(found_in(elaborated), left_out);
  let (map', elaborated') = checked(written);
  same_marks(map, map')
  && none(
       "types that differ",
       types_that_differ(
         ~instances,
         ~holds=Typ.equal_up_to_aliases,
         map,
         map',
       ),
     )
  /* A function without its type arguments is stuck, and its value is code. */
  && (
    List.exists(marks_by_id(map), ~f=((_, mark)) => is_not_found(mark))
    || same_result(Written.result(elaborated), Written.result(elaborated'))
  );
};

let fresh_ids_change_nothing = (~compare_elab=(_, _) => true, p) => {
  let { left_out, _ } = program_of(p);
  /* Both anew, as a term of several ids gets one, and an error is found by each. */
  let (map, el) = checked(Exp.replace_all_ids(left_out));
  let (map', el') = checked(Exp.replace_all_ids(left_out));
  compare_elab(el, el')
  && same_marks(map, map')
  && Written.same_lines(
       Written.types_of_names(map),
       Written.types_of_names(map'),
     );
};

/* The definitions of [e], each with the program that ends after it. */
let cut_after_each = (e: Exp.t): list((Exp.t, Exp.t)) =>
  List.map(Written.lets(e), ~f=((_, def)) =>
    (
      def,
      Exp.map_term(
        ~f_exp=
          (continue, e) =>
            switch (e.term) {
            | Let(p, d, _) when Id.equal(Exp.rep_id(d), Exp.rep_id(def)) => {
                ...e,
                term: Let(p, d, Exp.fresh(EmptyHole)),
              }
            /* the program around */
            | _ => continue(e)
            },
        e,
      ),
    )
  );

let code_after_changes_nothing = p => {
  let { left_out, _ } = program_of(p);
  let (map, _) = checked(left_out);
  List.for_all(
    cut_after_each(left_out),
    ~f=((def, cut)) => {
      let (map', _) = checked(cut);
      let at_def = map =>
        Info.ctx_of(Id.Map.find_exn(map, Exp.rep_id(def)));
      /* modules, too */
      let types_used = map =>
        List.filter_map(Exp.free_names(def), ~f=x =>
          Ctx.lookup_var(at_def(map), x)
          |> Option.map(~f=({ typ, _ }: Ctx.var_entry) => typ)
        );
      /* A parameter without an annotation has the type that all of its function
         gives it, and that is the type with which a definition in the function
         begins. */
      let begins_the_same =
        List.equal(
          Typ.equal_up_to_aliases(at_def(map)),
          types_used(map),
          types_used(map'),
        );
      !begins_the_same
      || List.for_all(
           Test_Exp.ids_of_exp(def),
           ~f=id => {
             let marks = map =>
               Id.Map.find(map, id)
               |> Option.value_map(~default=[], ~f=Info.marks_of);
             List.equal(equal_mark, marks(map), marks(map'))
             && (
               switch (type_at(map, id), type_at(map', id)) {
               | (Some((ctx, ty)), Some((_, ty'))) =>
                 Typ.equal_up_to_aliases(ctx, ty, ty')
               | (None, None) => true
               | (Some(_), None)
               | (None, Some(_)) => false
               }
             );
           },
         );
    },
  );
};

/* Checked again, what was elaborated has the types it has, and no error. */
let elaborated_is_as_written = p => {
  let { written, left_out, _ } = program_of(p);
  let (map, elaborated) = checked(left_out);
  let (again, elaborated_again) = checked(elaborated);
  let (_, as_written) = checked(written);
  let (written_again, _) = checked(as_written);
  !List.is_empty(marks_by_id(map))
  || none("errors", show_marks(marks_by_id(again)))
  && none("errors as written", show_marks(marks_by_id(written_again)))
  && (
    switch (
      type_at(map, Exp.rep_id(left_out)),
      type_at(again, Exp.rep_id(elaborated)),
    ) {
    | (Some((ctx, ty)), Some((_, ty'))) =>
      Typ.equal_up_to_aliases(ctx, ty, ty')
    | (None, _)
    | (_, None) => false
    }
  )
  && same_result(
       Written.result(elaborated),
       Written.result(elaborated_again),
     );
};

let means_what_is_written = p => {
  let { written, left_out, instances } = program_of(p);
  let (map, elaborated) = checked(left_out);
  let (map', elaborated') = checked(written);
  let marks = marks_by_id(map);
  none(
    "errors",
    show_marks(List.filter(marks, ~f=mark => !is_undetermined(map, mark))),
  )
  && none(
       "types that differ",
       types_that_differ(~instances, ~holds=is_up_to_unknowns, map, map'),
     )
  && (
    !List.is_empty(marks)
    || same_result(Written.result(elaborated), Written.result(elaborated'))
  );
};

/* The same terms are in error, each with the same kinds of mark. */
let same_errors = (~instances, left_out, written): bool => {
  let kinds = (~of_=Fn.id, map) =>
    List.map(marks_by_id(map), ~f=((id, mark)) =>
      Id.to_string(of_(id)) ++ " " ++ Mark.Variants.to_name(mark)
    )
    |> List.sort(~compare=String.compare);
  let instance_of = id =>
    Id.Map.find(instances, id) |> Option.value(~default=id);
  Written.same_lines(kinds(~of_=instance_of, left_out), kinds(written));
};

/* The program says every type but the type arguments (Written.env), so that
   there is one way to leave out no more than those. */
let is_as_written = p => {
  let { written, left_out, instances } = program_of(p);
  let (map, elaborated) = checked(left_out);
  let (map', elaborated') = checked(written);
  same_errors(~instances, map, map')
  && none(
       "types that differ",
       types_that_differ(
         ~instances,
         ~holds=Typ.equal_up_to_aliases,
         map,
         map',
       ),
     )
  && (
    !List.is_empty(marks_by_id(map))
    || same_result(Written.result(elaborated), Written.result(elaborated'))
  );
};

/* What stands for a type argument while it is looked for is in no type that
   statics gives (Grammar.type_provenance): not in an info, nor in what is in
   scope there, nor in the elaboration. */
let nothing_is_open = p => {
  let { left_out, _ } = program_of(p);
  let (map, elaborated) = checked(left_out);
  let types = ref([]);
  let _: Exp.t =
    Exp.map_term(
      ~f_typ=
        (_, ty) => {
          types := [ty, ...types^];
          ty;
        },
      elaborated,
    );
  let in_scope = (ctx: Ctx.t) =>
    List.filter_map(List.take(ctx.entries, 5), ~f=(entry: Ctx.entry) =>
      switch (entry) {
      | VarEntry({ typ, _ })
      | ConstructorEntry({ typ, _ }) => Some(typ)
      | TVarEntry(_)
      | LivelitEntry(_) => None
      }
    );
  let of_info = info =>
    (type_at(map, Info.id_of(info)) |> Option.to_list |> List.map(~f=snd))
    @ in_scope(Info.ctx_of(info));
  none(
    "open types",
    types^
    @ List.concat_map(Id.Map.data(map), ~f=of_info)
    |> List.filter(~f=Typ.is_open)
    |> List.map(~f=Typ.pretty_print),
  );
};

let id = "let id : a -> a = fun x -> x in ";
let ap = "let ap : (a -> b, a) -> b = fun (f, x) -> f(x) in ";
let mk = "let mk : a -> [b] = fun _ -> [] in ";
let pair = "let pair : (a, a) -> [a] = fun (x, y) -> [x, y] in ";

/* What a program without errors is. */
let examples = [
  ("let f : ? = Some in f@<Int>(3)", "Some@<Int>(3)"),
  (id ++ "id(1)", "1"),
  (id ++ "1 |> id", "1"),
  (id ++ "(id)(1)", "1"),
  (id ++ "id(id)(1)", "1"),
  (id ++ "id(id(id(1)))", "1"),
  (id ++ "id(?)", "?"),
  ("let one : [a] -> Int = fun _ -> 1 in one(?)", "1"),
  /* also where another use is found to make it, and the type is not a part. */
  (
    id
    ++ "type C(x, y) = x in let one : C(Int, a) -> Int = fun _ -> 1 in one(id(?))",
    "1",
  ),
  (id ++ "id(fun x -> x + 1)(1)", "2"),
  (id ++ "id(fun (x, y) -> [x, y])(1, 2)", "[1, 2]"),
  (id ++ "let h : (Int -> Int) -> Int = fun f -> f(1) in h(id)", "1"),
  ("(typfun a -> fun (x : a) -> x)(1)", "1"),
  (
    "let k : poly a -> poly b -> a -> b -> a = typfun a -> typfun b -> fun x -> fun y -> x in k(1)(true)",
    "1",
  ),
  ("let fst : (a, b) -> a = fun (x, y) -> x in fst(_, 2)(true)", "true"),
  ("module M = { let id : a -> a = fun x -> x } in M.id(1)", "1"),
  /* A value that is lifted into a tuple of one label. */
  (id ++ "let (l=x) : (l=Int) = id(1) in x", "1"),
  (id ++ "let (l=f) : (l=(Int -> Int)) = id in f(1)", "1"),
  /* What a function takes says what its parameter is, */
  (ap ++ "ap(fun x -> x + 1, 3)", "4"),
  (ap ++ "ap(fun r -> r.l, (l=1, m=true))", "1"),
  (ap ++ "let g : Int -> Int = fun x -> x in ap(fun f -> f(1), g)", "1"),
  /* what is expected fills in what is not given, */
  (mk ++ "let l : [Int] = mk(true) in l", "[]"),
  (mk ++ "mk(true) :: [[2]]", "[[], [2]]"),
  /* and so does what stands beside. */
  (mk ++ "if true then mk(1) else [1]", "[]"),
  (mk ++ "[mk(1), [1]]", "[[], [1]]"),
  (mk ++ "case mk(1) | [] => 0 | x :: _ => x end", "0"),
  (mk ++ "mk(1) == [1]", "false"),
  /* A definition's uses are solved in it, */
  (id ++ "let a = (let b = id(1) in id(b)) in id(a + 1)", "2"),
  (id ++ "let f = fun (x : Int) -> id(x) in f(3)", "3"),
  /* also where the function calls itself, also at another type. */
  (
    "let len : [a] -> Int = fun l -> case l | [] => 0 | _ :: xs => 1 + len(xs) end in len([1, 2])",
    "2",
  ),
  (
    "let nest : (Int, a) -> Int = fun (n, x) -> if n < 1 then 0 else 1 + nest(n - 1, [x]) in nest(3, true)",
    "3",
  ),
  (
    id
    ++ "let sum = fun n -> if n < 1 then id(0) else id(n) + sum(id(n) - 1) in sum(3)",
    "6",
  ),
];

let at_types = "; apply it to type arguments, e.g. ";
/* The errors of a program. */
let errors = [
  (
    mk ++ "mk(1)",
    [
      "Type argument b is not determined by this use"
      ++ at_types
      ++ "mk@<Int, Int>",
    ],
  ),
  (
    pair ++ "pair(1, true)",
    [
      "Type argument a would be both Int and Bool" ++ at_types ++ "pair@<Int>",
    ],
  ),
  /* Only of the use whose arguments disagree, */
  (
    id ++ pair ++ "pair(id(1), true)",
    [
      "Type argument a would be both Int and Bool" ++ at_types ++ "pair@<Int>",
    ],
  ),
  (
    id ++ pair ++ "pair((1, 2), (id(true), 3))",
    [
      "Type argument a would be both (Int, Int) and ((Bool), Int)"
      ++ at_types
      ++ "pair@<(Int, Int)>",
    ],
  ),
  (
    ap
    ++ "let twice : (a -> a, a) -> a = fun (f, x) -> f(f(x)) in twice(fun x -> [x], 1)",
    ["Type argument a would contain itself" ++ at_types ++ "twice@<Int>"],
  ),
  (
    "let poke : ((a -> Int) -> Int) -> Int = fun _ -> 1 in poke(fun k -> (let g : b -> Int = fun y -> k(y) in 1))",
    [
      "Type argument a would be b, which is not in scope here"
      ++ at_types
      ++ "poke@<Int>",
    ],
  ),
  /* What comes after a definition says nothing of what is in it. */
  (
    mk ++ "let l = mk(1) in l :: [[2]]",
    [
      "Type argument b is not determined by this use"
      ++ at_types
      ++ "mk@<Int, Int>",
    ],
  ),
  /* The passes for the type alone find it, too. */
  (
    id
    ++ "let g = fun n -> if n < 1 then id(1) else g(n - 1) in let b : Bool = g(1) in b",
    ["Expecting type Bool but got inconsistent type Int"],
  ),
  /* What is taken from what another use makes is known with that, by a pattern */
  (
    id ++ {|case id([1]) | x :: _ => id(x) ++ "a" | [] => "" end|},
    ["Expecting type String but got inconsistent type Int"],
  ),
  (
    id
    ++ "let f = fun (o : Option(Int)) -> (case id(o) | Some(x) => [id(x)] | None => [] end) in let s : [String] = f(None) in s",
    ["Expecting type [String] but got inconsistent type [Int]"],
  ),
  (
    id
    ++ pair
    ++ "let o : Option(Int) = Some(1) in case id(o) | Some(h) => pair(h, true) | None => [] end",
    [
      "Type argument a would be both Int and Bool" ++ at_types ++ "pair@<Int>",
    ],
  ),
  /* and in a module, whose type then changes from walk to walk. */
  (
    id
    ++ ap
    ++ {|ap(fun x -> (module M = { let v = x } in let y = id(M.v) in y ++ "a"), 3)|},
    ["Expecting type String but got inconsistent type Int"],
  ),
  /* The function is written without a type. */
  (
    "let f = fun x -> x in f@<Int>(1)",
    [
      "Expecting type poly ? -> ? but got inconsistent type ? -> ?; a function is polymorphic only where its type is written, e.g. f : a -> a",
    ],
  ),
  /* As with `@<Int>`: what is given counts, and not what is expected. */
  (
    id ++ "let b : Bool = id(1) in b",
    ["Expecting type Bool but got inconsistent type Int"],
  ),
  /* A later step's. */
  (
    id ++ "map([1], id)",
    [
      "Type argument a is not determined by this use" ++ at_types ++ "id@<Int>",
    ],
  ),
];

/* An extra walk at each level would multiply with the depth: 8 times the work at
   6 levels that there is at 3. */
let nested = [
  (
    "definitions",
    (i, inner) => Printf.sprintf("let x%d = (%s) in id(x%d)", i, inner, i),
  ),
  (
    "functions that are arguments",
    (i, inner) =>
      Printf.sprintf(
        "ap(fun x%d -> (let y = (%s) in y + x%d), 1)",
        i,
        inner,
        i,
      ),
  ),
  /* The passes for the type alone leave out the second operand of `+`, and with
     it a use. */
  (
    "recursive functions without an annotation",
    (i, inner) =>
      Printf.sprintf(
        "let g%d = fun n -> if n < 1 then id(1) else (%s) + g%d(id(n) - 1) in g%d(2)",
        i,
        inner,
        i,
        i,
      ),
  ),
];

/* Compare with the program written at the type shown here, including the
   errors on the very same terms. The examples without an application check
   the rules we rely on when there is no type argument to find. */
let tuple_examples = {
  let point = "(a=Int, b=Int)";
  let apply = "let apply : (a, a -> b) -> b = fun (x, f) -> f(x) in ";
  let map_def = "let map : ([a], a -> b) -> [b] = fun (xs, f) -> case xs | [] => [] | x :: ys => f(x) :: map@<a, b>(ys, f) end in ";
  let sub = "let sub : " ++ point ++ " -> Int = fun (a=x, b=y) -> x - y in ";
  let single = "let f : (a=Int) -> Int = fun (a=x) -> x in ";
  let deep = "let deep : (a=(b=Int)) -> Int = fun (a=(b=x)) -> x in ";
  let p = "let p = (a=1, b=2) in ";
  let q = "let q = (b=1) in ";
  let n = "let n = 5 in ";
  let c = "let c = true in ";
  let nest =
    sub
    ++ single
    ++ "let nest : (u="
    ++ point
    ++ ", v=(a=Int)) -> Int = fun (u=x, v=y) -> sub(x) + f(y) in ";
  let member = sub ++ "module M = { let minus = sub } in ";
  let named =
    sub ++ "type Point = " ++ point ++ " in let diff : Point -> Int = sub in ";
  let on_point = "apply@<" ++ point ++ ",Int>";
  let over_points = "map@<" ++ point ++ ",Int>";
  let points = "id@<[" ++ point ++ "]>";
  let keep = "let keep : [a] -> [a] = fun xs -> xs in ";
  let mixed = "id@<[?]>";
  [
    (
      id ++ "id@<[Option(Int)]>([None@<Int>,Some@<Int>(1)])",
      Ok("[None@<Int>,Some@<Int>(1)]"),
    ),
    (apply ++ sub ++ on_point ++ "((10,3),sub)", Ok("7")),
    (map_def ++ sub ++ over_points ++ "([(10,3)],sub)", Ok("[7]")),
    (
      map_def ++ sub ++ over_points ++ "([(10,3),(b=1,a=2)],sub)",
      Ok("[7,1]"),
    ),
    (
      map_def ++ sub ++ over_points ++ "([(b=1,a=2),(10,3)],sub)",
      Ok("[1,7]"),
    ),
    (map_def ++ single ++ n ++ "map@<(a=Int),Int>([n],f)", Ok("[5]")),
    (id ++ p ++ points ++ "([(10,3),p])", Ok("[(a=10,b=3),(a=1,b=2)]")),
    (id ++ p ++ points ++ "([p,(10,3)])", Ok("[(a=1,b=2),(a=10,b=3)]")),
    (
      id ++ mixed ++ "([(10,3),(b=1,a=2),(a=1,b=2)])",
      Error("List literal: NoMeet"),
    ),
    (
      id ++ mixed ++ "([(a=1,b=2),(10,3),(b=1,a=2)])",
      Error("List literal: NoMeet"),
    ),
    (
      id ++ mixed ++ "([(b=1,a=2),(a=1,b=2),(10,3)])",
      Error("List literal: NoMeet"),
    ),
    (
      map_def ++ sub ++ over_points ++ "([(10,3,4)],sub)",
      Error("Tuple literal: ExpectationMismatch"),
    ),
    ("let t : (a=(b=Int)) = (b=1) in t", Error("Label: InvalidLabel")),
    (
      apply ++ deep ++ "apply@<(a=(b=Int)),Int>((b=1),deep)",
      Error("Label: InvalidLabel"),
    ),
    (apply ++ deep ++ q ++ "apply@<(a=(b=Int)),Int>(q,deep)", Ok("1")),
    ("(a=1,b=2) :: [(10,3)]", Ok("[(a=1,b=2),(a=10,b=3)]")),
    (
      sub
      ++ c
      ++ "let g = fun f -> f(if c then (10,3) else (a=1,b=2)) in g(sub)",
      Error("If expression: NoMeet"),
    ),
    (
      sub
      ++ c
      ++ "let g = fun (f : (a=Int, b=Int) -> Int) -> f(if c then (10,3) else (a=1,b=2)) in g(sub)",
      Ok("7"),
    ),
    (
      "let f = fun x -> [(x,3),(true,4)] in f(1)",
      Error("Number literal: ExpectationMismatch"),
    ),
    (
      apply ++ sub ++ c ++ on_point ++ "((if c then (10,3) else (b=1,a=2)),sub)",
      Ok("7"),
    ),
    (
      apply ++ sub ++ on_point ++ "((if false then (10,3) else (b=1,a=2)),sub)",
      Ok("1"),
    ),
    (
      id ++ p ++ c ++ "id@<(a=Int, b=Int)>(if c then (10,3) else p)",
      Ok("(a=10,b=3)"),
    ),
    (
      id ++ c ++ "id@<?>(if c then (10,3) else (a=1,b=2))",
      Error("If expression: NoMeet"),
    ),
    (
      apply
      ++ sub
      ++ p
      ++ c
      ++ on_point
      ++ "((case c | true => (10,3) | false => p end),sub)",
      Ok("7"),
    ),
    (
      id
      ++ p
      ++ c
      ++ "id@<(a=Int, b=Int)>(case c | true => (10,3) | false => p end)",
      Ok("(a=10,b=3)"),
    ),
    (
      apply
      ++ nest
      ++ "apply@<(u=(a=Int, b=Int),v=(a=Int)),Int>(((10,3),5),nest)",
      Ok("12"),
    ),
    (
      apply
      ++ nest
      ++ "apply@<(u=(a=Int, b=Int),v=(a=Int)),Int>((v=5,u=(b=3,10)),nest)",
      Ok("12"),
    ),
    (
      map_def
      ++ p
      ++ n
      ++ nest
      ++ "map@<(u=(a=Int, b=Int),v=(a=Int)),Int>([((10,3),n),(v=2,u=p)],nest)",
      Ok("[12,1]"),
    ),
    (apply ++ sub ++ on_point ++ "((b=3,10),sub)", Ok("7")),
    (apply ++ sub ++ on_point ++ "((a=10,3),sub)", Ok("7")),
    (apply ++ sub ++ on_point ++ "((3,a=10),sub)", Ok("7")),
    (apply ++ sub ++ on_point ++ "((b=3,a=10),sub)", Ok("7")),
    (apply ++ member ++ on_point ++ "((10,3),M.minus)", Ok("7")),
    (map_def ++ member ++ over_points ++ "([(10,3)],M.minus)", Ok("[7]")),
    (apply ++ named ++ "apply@<Point,Int>((10,3),diff)", Ok("7")),
    (
      map_def ++ named ++ "map@<Point,Int>([(10,3),(b=1,a=2)],diff)",
      Ok("[7,1]"),
    ),
    (
      apply ++ sub ++ "apply@<(b=Int,a=Int),Int>((10,3),sub(b=_,a=_))",
      Ok("-7"),
    ),
    (
      map_def ++ sub ++ "map@<(b=Int,a=Int),Int>([(10,3)],sub(b=_,a=_))",
      Ok("[-7]"),
    ),
    (
      map_def ++ single ++ n ++ "map@<(a=Int),Int>([5,(a=3),n],f)",
      Ok("[5,3,5]"),
    ),
    (
      map_def ++ deep ++ q ++ "map@<(a=(b=Int)),Int>([q,(a=(b=2))],deep)",
      Ok("[1,2]"),
    ),
    (apply ++ deep ++ "apply@<(a=(b=Int)),Int>(1,deep)", Ok("1")),
    (
      id ++ "let t : (a=Int, b=Int) = id@<(a=Int, b=Int)>(10,3) in t",
      Ok("(a=10,b=3)"),
    ),
    (
      id
      ++ "let t : [(a=Int, b=Int)] = id@<[(a=Int, b=Int)]>([(10,3),(a=2,b=1)]) in t",
      Ok("[(a=10,b=3),(a=2,b=1)]"),
    ),
    (
      map_def ++ sub ++ over_points ++ "([(true,3)],sub)",
      Error("Boolean literal: ExpectationMismatch"),
    ),
    (
      apply ++ sub ++ on_point ++ "((10,false),sub)",
      Error("Boolean literal: ExpectationMismatch"),
    ),
    (id ++ "id@<[(Int, Int)]>([(10,3),(4,2)])", Ok("[(10,3),(4,2)]")),
    (id ++ points ++ "([(a=1,b=2),(a=3,b=4)])", Ok("[(a=1,b=2),(a=3,b=4)]")),
    (
      p ++ pair ++ "pair@<(a=Int, b=Int)>((10,3),p)",
      Ok("[(a=10,b=3),(a=1,b=2)]"),
    ),
    (
      id ++ p ++ points ++ "([(10,3),(b=1,a=2),p])",
      Ok("[(a=10,b=3),(a=2,b=1),(a=1,b=2)]"),
    ),
    (
      id ++ p ++ "id@<[[(a=Int, b=Int)]]>([[p],[(10,3)]])",
      Ok("[[(a=1,b=2)],[(a=10,b=3)]]"),
    ),
    (
      id ++ mixed ++ "([(10,3),(a=1,b=2),(b=1,a=2)])",
      Error("List literal: NoMeet"),
    ),
    (
      id ++ mixed ++ "([(a=1,b=2),(b=1,a=2),(10,3)])",
      Error("List literal: NoMeet"),
    ),
    (
      id ++ mixed ++ "([(b=1,a=2),(10,3),(a=1,b=2)])",
      Error("List literal: NoMeet"),
    ),
    (
      "let f = fun x -> [(a=x,b=3),(a=true,b=4)] in f(1)",
      Error("Number literal: ExpectationMismatch"),
    ),
    (
      "let f = fun x -> case (x,3) | _ => (true,4) end in f(1)",
      Ok("(true,4)"),
    ),
    (keep ++ "keep@<?>([(1,2),(a=2,b=1)])", Error("List literal: NoMeet")),
    (
      keep ++ p ++ "keep@<" ++ point ++ ">([(1,2),p])",
      Ok("[(a=1,b=2),(a=1,b=2)]"),
    ),
    (
      id ++ p ++ points ++ "([(1,2),id@<" ++ point ++ ">(p)])",
      Ok("[(a=1,b=2),(a=1,b=2)]"),
    ),
    (
      id ++ p ++ "id@<[((a=Int,b=Int),Int)]>([((1,2),1),(p,2)])",
      Ok("[((a=1,b=2),1),((a=1,b=2),2)]"),
    ),
    (
      id ++ n ++ "let p = (a=1) in id@<(a=Int)>(if true then n else p)",
      Ok("(a=5)"),
    ),
    (
      "let f = fun x -> [((x,3),1),((true,4),2)] in f(1)",
      Error("Number literal: ExpectationMismatch"),
    ),
  ];
};
let check_tuple = ((src, expected)) => {
  let { written, left_out, instances } = program_of(Written.same(src));
  let (m, el) = checked(left_out);
  let (m', _) = checked(written);
  check(bool, src, true, same_errors(~instances, m, m'));
  check(
    list(string),
    src,
    [],
    types_that_differ(~instances, ~holds=Typ.equal_up_to_aliases, m, m'),
  );
  switch (expected) {
  | Ok(value) =>
    check(list(string), src, [], messages(m));
    check(
      Test_Evaluator_Prelude.testable_exp(),
      src,
      Written.result(snd(checked(AtOnce.exp(value)))),
      Written.result(el),
    );
  | Error(mark) =>
    check(
      list(string),
      src,
      [mark],
      List.dedup_and_sort(Written.marks(m), ~compare=String.compare),
    )
  };
};

/* Inference.apply always bundles a group of arguments. The parser
   leaves a group of one unbundled. */
let single_arg =
  Exp.map_term(~f_typ=(continue, ty) =>
    switch (ty.term) {
    | TypTuple([t]) => continue(t)
    | _ => continue(ty)
    }
  );
/* Keep casts, tuple order, labels and the types carried by lists. */
let same_program =
  Equality.equality({
    ...Equality.semantic_settings,
    ignore_list_types: false,
    ignore_explicit_unlabelling: false,
  }).
    exp;

let as_written_program = ({ written, left_out, instances }) => {
  let (m, el) = checked(left_out);
  let (m', el') = checked(written);
  same_errors(~instances, m, m')
  && none(
       "different types",
       types_that_differ(~instances, ~holds=Typ.equal_up_to_aliases, m, m'),
     )
  && (
    same_program(single_arg(el), single_arg(el'))
    || QCheck.Test.fail_reportf(
         "different elaborations\n%s\n%s",
         Test_Evaluator_Prelude.printed_with_ascriptions(el),
         Test_Evaluator_Prelude.printed_with_ascriptions(el'),
       )
  )
  && (
    !List.is_empty(marks_by_id(m))
    || same_result(Written.result(el), Written.result(el'))
  );
};

let tuples_as_written = p => as_written_program(program_of(p));

/* docs/constructor-inference.md, in order. Use the written program as
   the reference for every term. Check missing arguments separately,
   including what was learned about the other parameters. */
type outcome =
  | Same
  | Mismatch
  | Missing(list(string))
  | Schema
  | Shadowed;

let constructors = {
  let result = "type Result(e,a) = + Error(e) + Ok(a) in ";
  let choice = "type Choice(a,b) = + Left(a) + Right(b) in ";
  let ghost = "type Ghost(a) = + Tag(Int) in ";
  let chain = "type Chain(a) = + Nil + Cons(a, Chain(a)) in ";
  let tree = "type Tree(a) = + Leaf + Node(Tree(a),a,Tree(a)) in ";
  let point = "let p : Option((a=Int,b=Int)) = Some@<(a=Int,b=Int)>(a=1,b=2) in ";
  let box = "type Pair(a) = + Box(x=a,y=a) in ";
  let pack = "module M = { type T(a) = + Pack(a) } in type Box = M.T in ";
  let map = "let map : ([a],a -> b) -> [b] = fun (xs,f) -> case xs | [] => [] | x :: ys => f(x) :: map@<a,b>(ys,f) end in ";
  let shared = "type First(a) = + Shared(a) + One in type Second(a) = + Shared(a) + Two in ";
  [
    ("Some@<Int>(3)", Same),
    ("Some@<Int>(3) + 1", Mismatch),
    ("None@<Int>", Schema),
    ("[None@<Int>, Some@<Int>(3)]", Same),
    ("[Some@<Int>(3), None@<Int>]", Same),
    ("if true then None@<Int> else Some@<Int>(3)", Same),
    ("let f : Option(Int) -> Int = fun _ -> 1 in f(None@<Int>)", Same),
    ("let x : Option(Int) = None@<Int> in x", Same),
    ("case None@<Int> | None => 0 | Some(x) => x end", Same),
    ("case Some@<Int>(3) | None => 0 | Some(x) => x end", Same),
    (result ++ "Error@<Bool,Int>(true)", Missing(["Bool", "a"])),
    (result ++ "[Error@<Bool,Int>(true), Ok@<Bool,Int>(1)]", Same),
    (
      result ++ "if false then Error@<Bool,Int>(true) else Ok@<Bool,Int>(1)",
      Same,
    ),
    (
      result
      ++ "let f : Result(Bool,Int) -> Int = fun _ -> 1 in f(Error@<Bool,Int>(true))",
      Same,
    ),
    (
      result ++ "let x : Result(Bool,Int) = Error@<Bool,Int>(true) in x",
      Same,
    ),
    (
      result
      ++ "case Error@<Bool,Int>(true) | Error(b) => b | Ok(_) => false end",
      Missing(["Bool", "a"]),
    ),
    (choice ++ "Left@<Int,Bool>(1)", Missing(["Int", "b"])),
    (choice ++ "[Right@<Int,Bool>(true),Left@<Int,Bool>(1)]", Same),
    (choice ++ "let x : Choice(Int,?) = Left@<Int,?>(1) in x", Same),
    (ghost ++ "Tag@<Bool>(1)", Missing(["a"])),
    (ghost ++ "let x : Ghost(Bool) = Tag@<Bool>(1) in x", Same),
    (chain ++ "Cons@<Int>(1,Nil@<Int>)", Same),
    (chain ++ "Cons@<Int>(1,Cons@<Int>(2,Nil@<Int>))", Same),
    (chain ++ "[Nil@<Int>,Cons@<Int>(1,Nil@<Int>)]", Same),
    (tree ++ "Node@<Int>(Leaf@<Int>,1,Leaf@<Int>)", Same),
    (
      tree ++ "Node@<Int>(Node@<Int>(Leaf@<Int>,2,Leaf@<Int>),1,Leaf@<Int>)",
      Same,
    ),
    (point ++ "p == Some@<(a=Int,b=Int)>((1,2))", Same),
    (point ++ "Some@<(a=Int,b=Int)>((1,2)) == p", Same),
    (point ++ "[p,Some@<(a=Int,b=Int)>((1,2))]", Same),
    (box ++ "Box@<Int>(1,2)", Same),
    (box ++ "Box@<Int>(y=2,x=1)", Same),
    (pack ++ "Pack@<Int>(3)", Same),
    (pack ++ "let x : M.T(Int) = Pack@<Int>(3) in x", Same),
    ("map([1,2],Some@<Int>)", Missing(["a"])),
    (map ++ "map@<Int,Option(Int)>([1,2],Some@<Int>)", Same),
    (shared ++ "Shared@<Int>(1)", Same),
    (shared ++ "let x : First(Int) = Shared@<Int>(1) in x", Shadowed),
    ("Some@<?>(?)", Same),
    ("[None@<Int>,?,Some@<Int>(3)]", Same),
    (
      point ++ "[Some@<(a=Int,b=Int)>(1,2),Some@<(a=Int,b=Int)>(1,2),p]",
      Same,
    ),
    (
      "type T = rec R -> rec S -> abs a -> + Leaf + Two(S(a)) in let x : T(Int) = Two@<Int>(Leaf@<Int>) in x",
      Same,
    ),
    (
      "type T = rec R -> abs a -> rec S -> + Leaf + One(R(a)) + Two(S) in let x : T(Int) = Two@<Int>(Leaf@<Int>) in x",
      Same,
    ),
    (
      "type P(a) = + E(Int) + F(P((a,a))) in let w : P(Int) = E(1) in [E@<Int>(1),w]",
      Same,
    ),
    ("type P(a) = + E(Int) in let w : P(Int) = E(1) in [w,E@<Int>(1)]", Same),
    (
      "type A(k) = + X(A(k)) + E in let a : A(Int) = E@<Int> in if true then a else E@<Int>",
      Same,
    ),
    ("let p : Option((x=Int)) = Some(x=1) in Some@<(x=Int)>(1) == p", Same),
    (
      "[(x=Some@<Int>(1),y=None@<Bool>),(x=None@<Int>,y=Some@<Bool>(true))]",
      Same,
    ),
    /* A constructor is a use even when no join can ask for it. */
    ("None@<Int> :: [Some@<Int>(1)]", Same),
    ("let xs : [Option(Int)] = [Some@<Int>(1)] in None@<Int> :: xs", Same),
    ("[Some@<Int>(1)] @ [None@<Int>]", Same),
    ("[None@<Int>] @ [Some@<Int>(1)]", Same),
    ("[[None@<Int>], [Some@<Int>(1)], []]", Same),
    ("if true then [None@<Int>] else [Some@<Int>(1)]", Same),
    ("[None@<Int>] == [Some@<Int>(1)]", Same),
    (
      "[Some@<Option(Int)>(None@<Int>), Some@<Option(Int)>(Some@<Int>(1))]",
      Same,
    ),
    (
      "Some@<Option(Int)>(None@<Int>) == Some@<Option(Int)>(Some@<Int>(1))",
      Same,
    ),
    (
      result
      ++ "[Ok@<String,Option(Int)>(None@<Int>), Error@<String,Option(Int)>(\"x\"), Ok@<String,Option(Int)>(Some@<Int>(1))]",
      Same,
    ),
    (
      "[Some@<(Option(Int),Int)>((None@<Int>,1)), Some@<(Option(Int),Int)>((Some@<Int>(2),3))]",
      Same,
    ),
    (
      "let f = if true then fun (x : Int) -> None@<Int> else fun (x : Int) -> Some@<Int>(x) in f(2)",
      Same,
    ),
    (
      chain
      ++ "Cons@<Option(Int)>(None@<Int>, Cons@<Option(Int)>(Some@<Int>(1), Nil@<Option(Int)>))",
      Same,
    ),
    (
      id
      ++ "let r : (Option(String), Bool) = id(id((None@<String>, false))) in r",
      Same,
    ),
    (
      "let fold : ([a], b, (b, a) -> b) -> b = fun (xs, z, f) -> case xs | [] => z | x :: r => fold(r, f(z, x), f) end in fold([1, 5, 2], None@<Int>, fun (acc : Option(Int), x : Int) -> Some@<Int>(x))",
      Same,
    ),
    (
      tree
      ++ "let get : (Option(a), a) -> a = fun (o, fallback) -> case o | None => fallback | Some(x) => x end in let r : Tree(Bool) = get(Some@<Tree(Bool)>(Node@<Bool>(Leaf@<Bool>,false,Leaf@<Bool>)),Leaf@<Bool>) in r",
      Same,
    ),
  ];
};

let check_constructor = ((src, expected)) => {
  let written = AtOnce.exp(src);
  let (left_out, instances) = leave_out(~constructors_only=true, written);
  let (m, el) = checked(left_out);
  let marks = marks_by_id(m);
  switch (expected) {
  | Same
  | Mismatch =>
    check(
      bool,
      src,
      true,
      as_written_program({
        written,
        left_out,
        instances,
      }),
    );
    switch (expected) {
    | Same => check(list(string), src, [], messages(m))
    | _ =>
      check(
        list(string),
        src,
        ["Expecting type Int but got inconsistent type Option(Int)"],
        messages(m),
      )
    };
  | Missing(args) =>
    switch (marks) {
    | [(_, TypeArgumentsNotFound({ arguments, _ }))] =>
      check(
        list(string),
        src,
        args,
        List.map(List.concat(arguments), ~f=({ name, found, missing }) =>
          switch (found, missing) {
          | (Some(ty), None) => Typ.pretty_print(ty)
          | (None, Some(Unsaid)) => name
          | _ => fail(src)
          }
        ),
      )
    | _ => fail(src ++ String.concat(show_marks(marks)))
    }
  | Schema =>
    check(list(string), src, [], messages(m));
    check(
      string,
      src,
      "poly a -> Option(a)",
      Typ.pretty_print(
        snd(Option.value_exn(type_at(m, Exp.rep_id(left_out)))),
      ),
    );
  | Shadowed =>
    check(list(string), src, [], messages(m));
    check(int, src, 1, List.length(messages(fst(checked(written)))));
    check(
      bool,
      src,
      true,
      same_result(Written.result(el), AtOnce.exp("Shared(1)")),
    );
  };
};

/* The list has the same elements after a permutation. Compare by the ids
   they kept, including the names and places of entries inside them. */
let list_order = p => {
  let { left_out, _ } = program_of(p);
  let other =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | ListLit((xs, ty)) =>
            continue({
              ...e,
              term: ListLit((List.rev(xs), ty)),
            })
          | _ => continue(e)
          },
      left_out,
    );
  let (m, _) = checked(left_out);
  let (m', _) = checked(other);
  let labels = (info: Info.exp) => (
    info.inferred_label,
    switch (info.label_inference) {
    | Some(SingletonLabelInference({ label, _ })) => ([label], [])
    | Some(MultiLabelInference({ introduced_labels, matched, _ })) => (
        introduced_labels,
        matched,
      )
    | None => ([], [])
    },
  );
  same_errors(~instances=Id.Map.empty, m, m')
  && Id.Map.for_alli(m, ~f=(~key as id, ~data as info) =>
       switch (info) {
       | InfoExp(info) =>
         Statics.Map.lookup_exp(id, m')
         |> Option.exists(~f=other =>
              Poly.equal(labels(info), labels(other))
              && Typ.equal_up_to_aliases(
                   info.typ_ctx,
                   info.syn_ty,
                   other.syn_ty,
                 )
            )
       | _ => true
       }
     );
};

let tuple_law = (~quick, name, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count=300,
    name,
    QCheck.make(
      rs =>
        QCheck.Gen.int_bound(4, rs) == 0
          ? Written.gen_constructors(rs)
          : Written.gen_tuples(~ill=QCheck.Gen.bool(rs), rs),
      ~print=(p: Written.src) => p.implicit,
    ),
    holds,
  );

/* The other tuple tells what type x has. No label can come from it:
   both literals already have the very same labels in the same places. */
let joined = rs => {
  module Gen = QCheck.Gen;
  let labels = Written.tuple_names(rs);
  let fields =
    List.map(labels, ~f=l =>
      List.length(labels) == 1 || Gen.bool(rs) ? l ++ "=" : ""
    );
  let i = Gen.int_bound(List.length(fields) - 1, rs);
  let tuple = value =>
    "("
    ++ String.concat(
         List.mapi(fields, ~f=(j, l) => l ++ (i == j ? value : "0")),
         ~sep=", ",
       )
    ++ ")";
  let (a, b) =
    Gen.bool(rs)
      ? (tuple("x"), tuple("true")) : (tuple("true"), tuple("x"));
  let (a, b) =
    Gen.bool(rs) ? ("(" ++ a ++ ",1)", "(" ++ b ++ ",2)") : (a, b);
  let body =
    Gen.oneof_list(
      [
        "[" ++ a ++ ", " ++ b ++ "]",
        "if true then " ++ a ++ " else " ++ b,
        "case false | true => " ++ a ++ " | false => " ++ b ++ " end",
      ],
      rs,
    );
  "let f = fun x -> " ++ body ++ " in f(1)";
};
let joined_entries = src => {
  let (m, _) = checked(AtOnce.exp(src));
  Written.same_lines(
    Written.marks(m),
    ["Number literal: ExpectationMismatch"],
  );
};

/* Neither another literal, nor the meet of identical literals in
   branches, gives a type to read the other argument against. Ordinary
   list arguments must still disagree at the use too. */
let disagreement = rs => {
  module Gen = QCheck.Gen;
  let (prefix, a, b) =
    if (Gen.bool(rs)) {
      ("let ys = [true] in ", "[1]", "ys");
    } else {
      let names =
        Gen.shuffle_list(["a", "b", "c", "d"], rs)
        |> List.take(_, 2 + Gen.int_bound(2, rs));
      let tuple = f =>
        "(" ++ String.concat(~sep=",", List.map(names, ~f)) ++ ")";
      let labeled = tuple(n => n ++ "=1");
      (
        "",
        tuple(_ => "1"),
        "(if true then " ++ labeled ++ " else " ++ labeled ++ ")",
      );
    };
  let (a, b) = Gen.bool(rs) ? (a, b) : (b, a);
  pair ++ prefix ++ "pair(" ++ a ++ "," ++ b ++ ")";
};
let tests = (
  "Inference",
  List.concat([
    [
      test_case("programs without type arguments run", `Quick, () =>
        List.iter(
          examples,
          ~f=((src, expected)) => {
            let (map, elaborated) = checked(AtOnce.exp(src));
            check(list(string), src, [], messages(map));
            check(
              Test_Evaluator_Prelude.testable_exp(
                ~ignore_constructor_types=true,
                (),
              ),
              src,
              Written.result(snd(checked(AtOnce.exp(expected)))),
              Written.result(elaborated),
            );
          },
        )
      ),
      test_case("the errors where they are not found", `Quick, () =>
        List.iter(errors, ~f=((src, expected)) =>
          check(
            list(string),
            src,
            expected,
            Test_Statics_ImplicitQuantification.messages(src),
          )
        )
      ),
      test_case("a type is found with the names that it has", `Quick, () =>
        List.iter(
          [
            /* a `None` in a list, of a type that the list itself tells */
            "let o = id([(if true then [] else None :: [])]) in o",
            "let o = id([None, Some(None)]) in o",
          ],
          ~f=src =>
          check(bool, src, true, nothing_is_open(Written.same(id ++ src)))
        )
      ),
      test_case(
        "a constructor beside a value of its type has that type",
        `Quick,
        () => {
          let src = "let f : a -> Int = fun x -> 1 in let z : Option(Int) = None in f([z, None])";
          let (map, _) = checked(AtOnce.exp(src));
          let nones =
            Id.Map.fold(map, ~init=[], ~f=(~key as _, ~data as info, acc) =>
              switch ((info: Info.t)) {
              | InfoExp({
                  user_term: { term: Constructor("None", _), _ },
                  syn_ty,
                  _,
                }) => [
                  Typ.pretty_print(syn_ty),
                  ...acc,
                ]
              /* not a `None` */
              | _ => acc
              }
            );
          check(list(string), src, ["Option(Int)", "Option(Int)"], nones);
        },
      ),
    ],
    [
      /* Each use is known by the one before, as that gives a `poly`. */
      test_case(
        "a use that waits for too many others",
        `Quick,
        () => {
          let src =
            id
            ++ "id"
            ++ String.concat(List.init(100, ~f=_ => "(id)"))
            ++ "(1)";
          check(
            list(string),
            src,
            [
              "Type argument a was not looked for, as this use depends on too many others"
              ++ at_types
              ++ "e@<Int>",
            ],
            Test_Statics_ImplicitQuantification.messages(src),
          );
        },
      ),
    ],
    List.map(nested, ~f=((what, level)) =>
      Test_TypWalk.at_once(
        ~count=IdTagged.built,
        ~n=3,
        ~growth=6,
        "nested " ++ what,
        depth => {
          let src =
            List.fold_right(List.init(depth, ~f=Fn.id), ~init="1", ~f=level);
          check(
            list(string),
            src,
            [],
            messages(fst(checked(AtOnce.exp(id ++ ap ++ src)))),
          );
        },
      )
    ),
    [
      /* Each use is given a part of what the one before makes. A walk for each
         would make it four times the work. */
      Test_TypWalk.at_once(
        ~count=IdTagged.built,
        ~n=10,
        ~growth=3,
        "uses after patterns in patterns",
        depth => {
          let levels = List.init(depth, ~f=Fn.id);
          let src =
            Printf.sprintf(
              "let f = fun (x0 : %sInt%s) -> %s in 1",
              String.make(depth, '['),
              String.make(depth, ']'),
              List.fold_right(levels, ~init="0", ~f=(i, inner) =>
                Printf.sprintf(
                  "case id(x%d) | x%d :: _ => %s | [] => 0 end",
                  i,
                  i + 1,
                  inner,
                )
              ),
            );
          check(
            list(string),
            src,
            [],
            messages(fst(checked(AtOnce.exp(id ++ src)))),
          );
        },
      ),
    ],
    List.mapi(List.chunks_of(tuple_examples, ~length=5), ~f=(i, examples) =>
      test_case("tuple arguments " ++ Int.to_string(i), `Quick, () =>
        List.iter(examples, ~f=check_tuple)
      )
    ),
    List.mapi(List.chunks_of(constructors, ~length=4), ~f=(i, cases) =>
      test_case("constructor arguments " ++ Int.to_string(i), `Quick, () =>
        List.iter(cases, ~f=check_constructor)
      )
    ),
    tuple_law(
      ~quick=2,
      "leaving out tuple arguments preserves the program",
      tuples_as_written,
    ),
    tuple_law(~quick=4, "list order preserves errors and labels", list_order),
    tuple_law(
      ~quick=2,
      "code after a tuple definition changes nothing in it",
      code_after_changes_nothing,
    ),
    tuple_law(
      ~quick=4,
      "tuple arguments do not depend on ids",
      fresh_ids_change_nothing(~compare_elab=same_program),
    ),
    QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "equal tuple labels join entries",
      QCheck.make(joined, ~print=Fn.id),
      joined_entries,
    ),
    QuickAndSlow.law(
      ~quick=5,
      ~count=100,
      "a disagreement between arguments stays at the use",
      QCheck.make(disagreement, ~print=Fn.id),
      src =>
      Written.same_lines(
        Written.marks(fst(checked(AtOnce.exp(src)))),
        ["Variable reference: TypeArgumentsNotFound"],
      )
    ),
    Written.law(
      ~quick=7,
      "a program means what it does with its type arguments written out",
      ~ill=false,
      means_what_is_written,
    ),
    Written.law(
      ~quick=7,
      ~is_said=true,
      "a program that says all other types is the one with its type arguments",
      ~ill=false,
      is_as_written,
    ),
    Written.law(
      ~quick=6,
      "no type has an unknown that is looked for",
      ~ill=true,
      nothing_is_open,
    ),
    Written.law(
      ~quick=6,
      "the type arguments that are found can be written",
      ~ill=true,
      found_can_be_written,
    ),
    Written.law(~quick=5, "no type argument depends on an id", ~ill=true, p =>
      fresh_ids_change_nothing(p)
    ),
    Written.law(
      ~quick=3,
      /* A program is checked once for each of its definitions. */
      ~count=300,
      "code after a definition changes nothing in it",
      ~ill=true,
      code_after_changes_nothing,
    ),
    Written.law(
      ~quick=6,
      "an elaborated program is checked as the program was",
      ~ill=false,
      elaborated_is_as_written,
    ),
    [
      test_case(
        "a long chain discovers all its constructor uses together",
        `Slow,
        () => {
          let src =
            String.concat(List.init(120, ~f=_ => "if false then None else "))
            ++ "Some(1)";
          let (m, _) = checked(AtOnce.exp(src));
          check(list(string), src, [], messages(m));
        },
      ),
      test_case(
        "only the join asks for the instance of a function",
        `Quick,
        () => {
          let src = id ++ "[id, fun (x:Int) -> x]";
          let (m, _) = checked(AtOnce.exp(src));
          check(list(string), src, [], messages(m));
        },
      ),
    ],
    [
      test_case(
        "KNOWN: writing the inferred argument of id removes an error on f",
        `Quick,
        () => {
          let src = "let id : b -> b = fun x -> x in let f : (a -> Bool) -> a -> Int = fun _ -> fun _ -> 0 in f(id(fun x -> false))((?,1))";
          let e = AtOnce.exp(src);
          let (m, elab) = checked(e);
          let (written, _) = write(found_in(elab), e);
          check(
            list(string),
            src,
            ["Variable reference: TypeArgumentsNotFound"],
            Written.marks(m),
          );
          check(
            list(string),
            "after writing the arguments",
            [],
            Written.marks(fst(checked(written))),
          );
        },
      ),
    ],
  ]),
);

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
    (~values=false, ~constructors_only=false, e: Exp.t)
    : (Exp.t, Id.Map.t(Id.t)) => {
  let left_out = ref(Id.Map.empty);
  let rec bare = (e: Exp.t): Exp.t =>
    switch (e.term) {
    | TypAp(f, _) => bare(f)
    /* the function itself */
    | _ => e
    };
  let use = instance => {
    let f = bare(instance);
    left_out :=
      Id.Map.set(left_out^, ~key=Exp.rep_id(f), ~data=Exp.rep_id(instance));
    f;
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
            continue({
              ...e,
              term: Ap(direction, use(instance), arg),
            })
          | DeferredAp({ term: TypAp(_), _ } as instance, args)
              when !constructors_only =>
            continue({
              ...e,
              term: DeferredAp(use(instance), args),
            })
          | TypAp(_) when values => continue(use(e))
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
let program_of = (~values=false, p: Written.src): program => {
  let written = AtOnce.exp(p.implicit);
  let (left_out, instances) = leave_out(~values, written);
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
  none("errors", show_marks(marks_by_id(map)))
  && none(
       "types that differ",
       types_that_differ(~instances, ~holds=is_up_to_unknowns, map, map'),
     )
  && same_result(Written.result(elaborated), Written.result(elaborated'));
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

/* The types that the error of a use without its type arguments has. */
let types_in_error = (mark: Mark.t): list(Typ.t) =>
  switch (mark) {
  | TypeArgumentsNotFound({ ana, syn, arguments }) =>
    [ana, syn]
    @ List.concat_map(List.concat(arguments), ~f=({ found, missing, _ }) =>
        Option.to_list(found)
        @ (
          switch (missing) {
          | Some(SaidTwice(ty1, ty2)) => [ty1, ty2]
          | Some(OutOfScope(ty)) => [ty]
          | Some(InItself | NotReached)
          | None => []
          }
        )
      )
  /* another error */
  | _ => []
  };

/* What stands for a type argument while it is looked for is in no type that
   statics gives (Grammar.type_provenance): not in an info, nor in its errors,
   nor in what is in scope there, nor in the elaboration. */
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
    @ List.concat_map(Info.marks_of(info), ~f=types_in_error)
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
  ("length([None, None])", "2"),
  ("None == None", "true"),
  ("(None,None) == (Some(1),None)", "false"),
  ("let f = fun x -> x == None in (f(None), f(Some(1)))", "(true,false)"),
  (
    "let f = fun o -> case o | None => true | _ => false end in f(None)",
    "true",
  ),
  ("let f = fun x -> if true then x else None in f(Some(1))", "Some(1)"),
  ("let f = fun g -> if false then None else g(1) in f(Some)", "Some(1)"),
  ("let f = fun xs -> case xs | [None] => 1 | _ => 0 end in f([None])", "1"),
  (
    "let f = fun p -> case p | (None, n) => n | _ => 100 end in f((None, 1))",
    "1",
  ),
  (
    "module M = { type T(a) = + Pack(a) + E; let e = E; let mk = fun x -> Pack(x) } in [M.e, M.mk(true)]",
    "type T(a) = + Pack(a) + E in [E@<?>, Pack@<?>(true)]",
  ),
  (
    "let e = (type T(a) = + Pack(a) + E in E) in let mk = (type T(a) = + Pack(a) + E in fun x -> Pack(x)) in [mk(1),e]",
    "type T(a) = + Pack(a) + E in [Pack@<?>(1), E@<?>]",
  ),
  ("let n = None in case n | None => 0 | Some(x) => x end", "0"),
  (
    "let r = (name=\"a\", age=None) in case r.age | None => 0 | Some(x) => x end",
    "0",
  ),
  (
    "let f = fun (x : Int) -> None in case f(3) | None => 0 | Some(x) => x end",
    "0",
  ),
  ("case (None, Some(1)) | (None, Some(y)) => y | _ => 0 end", "1"),
  (
    "type Result(e,a) = + Error(e) + Ok(a) in let fail = fun m -> Error(m) in if false then Ok(1) else fail(\"neg\")",
    "Error(\"neg\")",
  ),
  ("let n = (None) in n@<Int>", "None@<Int>"),
  ("let f : ? = Some in f@<Int>(3)", "Some@<Int>(3)"),
  (id ++ "id(1)", "1"),
  (id ++ "1 |> id", "1"),
  (id ++ "(id)(1)", "1"),
  (id ++ "id(id)(1)", "1"),
  (id ++ "id(id(id(1)))", "1"),
  (id ++ "id(?)", "?"),
  (id ++ "id([])", "[]"),
  (mk ++ "mk(1)", "[]"),
  (mk ++ "let l = mk(1) in l :: [[2]]", "[[],[2]]"),
  (id ++ "map([1], id)", "[1]"),
  (
    "let prefix : ([a],Int) -> [a] = fun (xs,n) -> if n == 0 then [] else (case xs | [] => [] | x :: ys => x :: prefix(ys,n - 1) end) in let first3 = prefix(_,3) in first3([1,2,3,4])",
    "[1,2,3]",
  ),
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
  /* What is found in a module's scope is read outside of it. */
  (
    id
    ++ ap
    ++ "ap(fun x -> (module M : { type T = Int; let b : T } = { type T = Int; let b = 1 } in id(M.b)), true)",
    "1",
  ),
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
    pair ++ "pair(1, true)",
    [
      "Type argument a would be both Int and Bool" ++ at_types ++ "pair@<Int>",
    ],
  ),
  /* A type of a name that nothing binds is given as a `?`. */
  (
    "let f : [C(a)] -> Int = fun _ -> 1 in let l : [C(Int)] = [] in f(l)",
    ["Type variable C is not bound", "Type variable C is not bound"],
  ),
  /* The parts of an argument that fit say what they have, and the error is at
     the argument, */
  (
    "let f : (a, Int) -> a = fun (x, y) -> x in let p = (1, true) in f(p)",
    ["Expecting type (Int, Int) but got inconsistent type (Int, Bool)"],
  ),
  (
    "let f : ([(a, Int)], a) -> a = fun (_, x) -> x in let l = [(1, true)] in f(l, true)",
    ["Type argument a would be both Int and Bool" ++ at_types ++ "f@<Int>"],
  ),
  /* Only of the use whose arguments disagree, */
  (
    id ++ pair ++ "pair(id(1), true)",
    [
      "Type argument a would be both Int and Bool" ++ at_types ++ "pair@<Int>",
    ],
  ),
  /* In a function that calls itself, whose parts are walked repeatedly
     while the type of x is open. */
  (
    pair
    ++ "let run : (a -> b) -> (a -> b) = fun f -> f in run(fun x -> let f = fun y -> if pair(1, true) == [1] then x else f(y) in f(0))",
    [
      "Type argument a would be both Int and Bool" ++ at_types ++ "pair@<Int>",
    ],
  ),
  /* The parameter is written by an alias of the argument's name. */
  (
    "type Q(u) = + Q(Int) in type P(u) = Q(u) in let usep : P(u) -> [u] = fun _ -> [] in let a : Q(Int) = Q(1) in 1 + usep(a)",
    ["Expecting type Int but got inconsistent type [Int]"],
  ),
  /* The type of id's argument still contains a ?. Once it settles,
     the first branch is wrong and there is no conflict at p. */
  (
    id
    ++ "let p : (a, Int) -> a -> Int = fun _ -> fun _ -> 1 in p(if true then ((true,None),1) else id(((1,None),1)))(1,None)",
    ["Expecting type Int but got inconsistent type Bool"],
  ),
  /* A type that is found has no parentheses that it does not need. */
  (
    id
    ++ "let one : a -> [a] = fun x -> [x] in let n : Int = one((id(true), 3)) in n",
    ["Expecting type Int but got inconsistent type [(Bool, Int)]"],
  ),
  (
    id ++ pair ++ "pair((1, 2), (id(true), 3))",
    [
      "Type argument a would be both (Int, Int) and (Bool, Int)"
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
  (
    id ++ "type Wrap(t) = + W(t) in case id(W(2)) | W(x) => id(x) ++ \"!\" end",
    ["Expecting type String but got inconsistent type Int"],
  ),
  (
    id
    ++ "case id(Some(Some(1))) | Some(Some(x)) => id(x) ++ \"!\" | _ => \"\" end",
    ["Expecting type String but got inconsistent type Int"],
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
let point = "(a=Int, b=Int)";
let apply = "let apply : (a, a -> b) -> b = fun (x, f) -> f(x) in ";
let map_def = "let map : ([a], a -> b) -> [b] = fun (xs, f) -> case xs | [] => [] | x :: ys => f(x) :: map@<a, b>(ys, f) end in ";
let sub = "let sub : " ++ point ++ " -> Int = fun (a=x, b=y) -> x - y in ";
let p = "let p = (a=1, b=2) in ";
let tuple_examples = {
  let get = "let f : (Option(a), a) -> a = fun (_,x) -> x in ";
  let single = "let f : (a=Int) -> Int = fun (a=x) -> x in ";
  let deep = "let deep : (a=(b=Int)) -> Int = fun (a=(b=x)) -> x in ";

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
  let fields = "let p = (a=1,2) in let q = (b=p) in ";
  [
    (
      id ++ "id@<[Option(Int)]>([None@<Int>,Some@<Int>(1)])",
      Ok("[None@<Int>,Some@<Int>(1)]"),
    ),
    (
      "let f : (a,Int) -> a = fun (x,_) -> x in let p = f@<(x=Int)>(_,1)(x=1) in (p :: [1]) == [p,p]",
      Ok("true"),
    ),
    (
      "let f : (Int,a) -> a = fun (_,x) -> x in f@<(x=Int,y=Int)>(1,_)(x=3,y=2)",
      Ok("(x=3,y=2)"),
    ),
    /* The singleton type of q cannot put a label around p. */
    (id ++ fields ++ mixed ++ "([p,q])", Ok("[(a=1,2),(b=(a=1,2))]")),
    (id ++ fields ++ mixed ++ "([q,p])", Ok("[(b=(a=1,2)),(a=1,2)]")),
    (fields ++ "Some@<[?]>([p,q])", Ok("Some@<[?]>([(a=1,2),(b=(a=1,2))])")),
    (fields ++ "Some@<[?]>([q,p])", Ok("Some@<[?]>([(b=(a=1,2)),(a=1,2)])")),
    /* A module has members and no tuple labels. */
    (
      id ++ "let q = (b={}) in id@<[(b={})]>([{},q])",
      Ok("[(b={}), (b={})]"),
    ),
    /* Seed 101. An outer use can get its argument from the payload,
       or give it one when the payload is absent or needs labels. */
    (
      get ++ {|f@<(Int,Int)>(Some@<(Int,Int)>((1,2)), ("s",2))|},
      Error("String literal: ExpectationMismatch"),
    ),
    (get ++ "f@<(Int,Int)>(None@<(Int,Int)>, (1,2))", Ok("(1,2)")),
    (
      get ++ p ++ "f@<" ++ point ++ ">(Some@<" ++ point ++ ">((1,2)), p)",
      Ok("(a=1,b=2)"),
    ),
    (apply ++ sub ++ on_point ++ "((10,3),sub)", Ok("7")),
    /* Learning the first argument of f moves the error from g to true. */
    (
      "let f : a -> (a, Int) -> Int = fun x -> fun p -> 0 in "
      ++ "let g : a -> a -> a = fun x -> fun y -> x in "
      ++ "f@<Int>(1)(g@<(Int,Int)>((1,2))((true,3)))",
      Error("Boolean literal: ExpectationMismatch"),
    ),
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
      Ok("[(10,3),(b=1,a=2),(a=1,b=2)]"),
    ),
    (
      id ++ mixed ++ "([(a=1,b=2),(10,3),(b=1,a=2)])",
      Ok("[(a=1,b=2),(10,3),(b=1,a=2)]"),
    ),
    (
      id ++ mixed ++ "([(b=1,a=2),(a=1,b=2),(10,3)])",
      Ok("[(b=1,a=2),(a=1,b=2),(10,3)]"),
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
    (
      apply ++ deep ++ q ++ "apply@<(a=(b=Int)),Int>(q,deep)",
      Error("Variable reference: ExpectationMismatch"),
    ),
    (apply ++ deep ++ q ++ "apply@<(a=(b=Int)),Int>((a=q),deep)", Ok("1")),
    (p ++ "p :: [(10,3)]", Ok("[(a=1,b=2),(a=10,b=3)]")),
    (id ++ mixed ++ "((a=1,b=2) :: [(10,3)])", Ok("[(a=1,b=2),(10,3)]")),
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
      Error("Variable reference: ExpectationMismatch"),
    ),
    (
      map_def ++ deep ++ q ++ "map@<(a=(b=Int)),Int>([(a=q),(a=(b=2))],deep)",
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
      Ok("[(10,3),(a=1,b=2),(b=1,a=2)]"),
    ),
    (
      id ++ mixed ++ "([(a=1,b=2),(b=1,a=2),(10,3)])",
      Ok("[(a=1,b=2),(b=1,a=2),(10,3)]"),
    ),
    (
      id ++ mixed ++ "([(b=1,a=2),(10,3),(a=1,b=2)])",
      Ok("[(b=1,a=2),(10,3),(a=1,b=2)]"),
    ),
    (
      "let f = fun x -> case (x,3) | _ => (true,4) end in f(1)",
      Ok("(true,4)"),
    ),
    (keep ++ "keep@<?>([(1,2),(a=2,b=1)])", Ok("[(1,2),(a=2,b=1)]")),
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
  ];
};
/* The written programs serve as the reference for the omitted calls. */
let local_aliases = [
  "let f : (a -> Int) -> Int = fun _ -> 1 in f@<Int>(fun x -> type T = Int in (x : T))",
  "let f : (a -> Int) -> Int = fun _ -> 1 in f@<Int>(fun x -> module M = { type T = Int } in type U = M.T in (x : U))",
  id ++ "id@<Int>((type T = Int in (1 : T)))",
  map_def ++ "map@<Int,Int>([1], (type T = Int in fun (x : T) -> x))",
  id ++ "id@<(+ A(Int))>((type T = + A(Int) in (A(1) : T)))",
  id ++ "id@<[Int]>((type T = Int in [(1 : T)]))",
  id ++ "id@<" ++ point ++ ">((type T = " ++ point ++ " in ((8,9) : T)))",
];
let inner_uses = [
  id ++ p ++ "id@<[Option(" ++ point ++ ")]>([Some((1,2)),Some(p)])",
  apply
  ++ sub
  ++ id
  ++ "apply@<"
  ++ point
  ++ ",Int>(id@<"
  ++ point
  ++ ">((10,3)),sub)",
];
let nested_examples = {
  let f = "let f : [?] -> Int = fun x -> 1 in ";
  [
    "let f : rec t -> poly a -> a -> [t] = fun x -> [] in f@<Int>(1)",
    "type R = poly a -> a -> [R] in let f : R = fun x -> [] in 1 |> f@<Int>",
    "type R = poly a -> a -> [R] in let f : R = typfun a -> fun (x:a) -> [] in f@<Bool>(true)",
    id
    ++ "let o : Option((a=Int,b=Int)) = id@<Option((a=Int,b=Int))>(Some(b=3,a=1)) in o",
    id
    ++ "let o : Option((a=Int,b=Int)) = id@<Option((a=Int,b=Int))>(id@<Option((a=Int,b=Int))>(Some(3,1))) in o",
    pair ++ "pair@<(x=Int)>((x=1),?)",
    pair ++ "pair@<(x=Int)>(?,(x=1))",
    pair ++ "pair@<(Int,Int)>((1,2),?)",
    id ++ "id@<[Bool]>([id@<Bool>(false)])",
    id ++ "id@<[[Int]]>([id@<[Int]>(5 :: [])])",
    "case Some@<[?]>(([] : [?])) | Some(x) => (1::x,true::x) | _ => ([],[]) end",
    "case Some@<[?]>(([] : [?])) | Some(x) => (true::x,1::x) | _ => ([],[]) end",
    "case Some@<[[?]]>([([] : [?])]) | Some(x) => ([true]::x,[1]::x) | _ => ([],[]) end",
    "case Some@<[[?]]>(([] : [[?]])) | Some(x) => ([1]::x,[true]::x) | _ => ([],[]) end",
    "case Some@<Option(?)>((None@<?> : Option(?))) | Some(Some(x)) => (x+1,x ++ \"a\") | _ => (0,\"\") end",
    id ++ "let xs = id@<[?]>(([] : [?])) in (1::xs, true::xs)",
    "type T(a) = + E(Int) in let w : T(Int) = E@<Int>(1) in E@<Int>(2) :: [w]",
    id ++ "id@<[?]>([(a=1,b=2),3])",
    id ++ "id@<[?]>([(a=1,b=2),id@<Int>(3)])",
    id ++ "id@<[?]>([id@<Int>(3),true])",
    id ++ "id@<[?]>([1,true])",
    id ++ p ++ "id@<[?]>([p,3])",
    id ++ p ++ "id@<[?]>([p,true])",
    id ++ "let r = (a=1) in id@<[?]>([r,true])",
    id ++ "let r = (a=1) in id@<[?]>([true,r])",
    id ++ "let r = (a=1) in id@<[?]>([[r],[true]])",
    id ++ "let r = (a=1) in id@<[?]>([(r,1),(true,2)])",
    id ++ "let r = (a=1) in id@<[(a=Int)]>([r,5])",
    id ++ p ++ "let w = (a=p) in id@<[?]>([(a=3,b=4),w])",
    id ++ p ++ "let w = (a=p) in id@<[?]>([(w,0),((b=4,a=3),1)])",
    id ++ p ++ "let w = (a=p) in id@<[?]>([(3,b=4),w])",
    id ++ p ++ "let w = (a=p) in id@<[(a=" ++ point ++ ")]>([(3,4),w])",
    id ++ p ++ "let w = (a=p) in id@<[?]>([(if true then p else p),w])",
    id ++ p ++ "id@<[?]>([p,(true,3)])",
    id ++ p ++ "id@<[?]>([p,(1,2,3)])",
    id ++ p ++ "let t = (p,0) in let u = (1,2) in id@<[?]>([(u,1),t])",
    id ++ p ++ "let t = (x=p,y=0) in let u = (1,2) in id@<[?]>([(u,1),t])",
    id
    ++ p
    ++ "let t = (x=p,y=0) in id@<[(x="
    ++ point
    ++ ",y=Int)]>([((1,2),1),t])",
    id ++ p ++ "let t = (x=[p],y=0) in id@<[?]>([([(true,3),(1,2)],1),t])",
    id ++ p ++ "let t = [p] in let u = (1,2) in id@<[?]>([[u],t])",
    id ++ "let u = (1,2) in id@<[?]>([u,true])",
    id ++ p ++ "let q = (b=1,a=2) in id@<[?]>([p,q])",
    "let xs : [?] = [(a=1,b=2),(b=2,a=1)] in xs",
    f ++ "f([(a=1,b=2),true])",
    f ++ "f([(a=1,b=2),(b=2,a=1)])",
    "let xs : (c=[?]) = (c=[(a=1),(b=1)]) in xs",
    f ++ "f([1,true])",
    f ++ "f([(1,2),(true,3,4)])",
    id ++ p ++ "id@<[" ++ point ++ "]>((10,3) :: [p])",
    id ++ p ++ "id@<[" ++ point ++ "]>(p :: [(10,3)])",
    map_def ++ sub ++ "map@<" ++ point ++ ",Int>((10,3) :: [],sub)",
    map_def ++ sub ++ "map@<" ++ point ++ ",Int>([(10,3)] @ [],sub)",
    id ++ p ++ "id@<[((" ++ point ++ ",Int),Int)]>([(((1,2),0),3),((p,0),4)])",
    id ++ p ++ "id@<[([" ++ point ++ "],Int)]>([([(1,2)],3),([p],4)])",
    id
    ++ p
    ++ "id@<[("
    ++ point
    ++ ",Int)]>([(if true then (1,2) else (3,4),3),(p,4)])",
    id
    ++ p
    ++ "case id@<[(("
    ++ point
    ++ ",Int),Int)]>([(((1,2),0),3),((p,0),4)]) | ((r,_),_) :: _ => r.a | _ => 0 end",
    pair ++ p ++ "pair@<(" ++ point ++ ",x=Int)>(((1,2),x=3),(p,x=4))",
    id ++ p ++ "id@<[(" ++ point ++ ",x=Int)]>([((1,2),x=3),(p,x=4)])",
    id ++ p ++ "id@<[(Int,x=Int," ++ point ++ ")]>([(0,x=3,(1,2)),(1,x=4,p)])",
    pair ++ p ++ "pair@<[" ++ point ++ "]>([(1,2)],[p])",
    pair ++ p ++ "pair@<(" ++ point ++ ",Int)>(((1,2),3),(p,4))",
    id ++ p ++ "id@<(" ++ point ++ ",Int)>(if true then ((1,2),3) else (p,4))",
    "let f = fun x -> [x,true] in f(1)",
    "let f = fun (x,y) -> [(x,3),(true,4)] in f(1,0)",
    "let f = fun y -> let x = y in [(x,3),(true,4)] in f(1)",
    pair ++ p ++ "pair@<[[" ++ point ++ "]]>([[(8,9)]],[[p]])",
    pair ++ p ++ "pair@<([" ++ point ++ "],Int)>(([(8,9)],0),([p],1))",
    pair ++ p ++ "pair@<((" ++ point ++ ",Int),Int)>((((8,9),0),1),((p,1),2))",
    id ++ p ++ "id@<[([" ++ point ++ "],Int)]>([([(8,9)] @ [],0),([p],1)])",
    id ++ p ++ "id@<[([" ++ point ++ "],Int)]>([((8,9) :: [],0),([p],1)])",
    id ++ p ++ "id@<[" ++ point ++ "]>([(8,9)] @ [p])",
    id ++ p ++ "id@<[" ++ point ++ "]>([p] @ [(8,9)])",
    id ++ p ++ "id@<[" ++ point ++ "]>((b=9,a=8) :: [p])",
    id ++ p ++ "id@<[" ++ point ++ "]>(if true then [(8,9)] else [p])",
    id
    ++ p
    ++ "id@<["
    ++ point
    ++ "]>(case true | true => [(8,9)] | false => [p] end)",
    id
    ++ p
    ++ "id@<[("
    ++ point
    ++ ",Int)]>([((case true | true => (8,9) | false => (3,4) end),0),(p,1)])",
    pair
    ++ p
    ++ "pair@<("
    ++ point
    ++ ","
    ++ point
    ++ ")>((p,(8,9)),((4,3),p))",
    id ++ p ++ "let t = (p,0) in id@<[(" ++ point ++ ",Int)]>([((8,9),1),t])",
    id ++ p ++ "let xs = [p] in id@<[[" ++ point ++ "]]>([[(8,9)],xs])",
    id ++ p ++ "id@<[" ++ point ++ "]>([(b=8,a=9),p])",
    id ++ p ++ "id@<[?]>([true,p,3])",
    pair ++ p ++ "pair@<[" ++ point ++ "]>((8,9) :: [],[p])",
    pair ++ p ++ "pair@<[" ++ point ++ "]>([(8,9)] @ [],[p])",
    id ++ p ++ "id@<[(" ++ point ++ ",Int)]>([(p,0),((8,9),1)])",
    id ++ p ++ "id@<[" ++ point ++ "]>([(if true then (8,9) else p),p])",
    id
    ++ "let f : [Option(a)] -> a -> a = fun xs -> fun x -> x in "
    ++ "f@<(Int,Int)>(id@<[Option((Int,Int))]>([]))((1,2))",
    id
    ++ p
    ++ "let f : [a] -> a -> a = fun xs -> fun x -> x in f@<"
    ++ point
    ++ ">(id@<["
    ++ point
    ++ "]>([p]))((1,2))",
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
    /* All other types, including larger groups, have the same form. */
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

let as_written_program =
    (~well_typed=false, { written, left_out, instances }) => {
  let (m, el) = checked(left_out);
  let (m', el') = checked(written);
  /* When both programs acquire the same spurious error (as at [?]),
     comparing their marks alone cannot tell. */
  (!well_typed || none("errors in written program", messages(m')))
  && same_errors(~instances, m, m')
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

let tuples_as_written = (~well_typed=false, p) =>
  as_written_program(~well_typed, program_of(p));

/* See docs/constructor-inference.md. Use the written program as
   the reference for every term. Write ? for a parameter without evidence. */
type outcome =
  | Same
  | Mismatch
  | Schema;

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
    (result ++ "Error@<Bool,?>(true)", Same),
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
      result ++ "case Error@<Bool,?>(true) | Error(b) => b | Ok(_) => false end",
      Same,
    ),
    (choice ++ "Left@<Int,?>(1)", Same),
    (choice ++ "[Right@<Int,Bool>(true),Left@<Int,Bool>(1)]", Same),
    (choice ++ "let x : Choice(Int,?) = Left@<Int,?>(1) in x", Same),
    (ghost ++ "Tag@<?>(1)", Same),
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
    ("map([1,2],Some@<?>)", Same),
    (map ++ "map@<Int,Option(Int)>([1,2],Some@<Int>)", Same),
    (shared ++ "Shared@<Int>(1)", Same),
    (shared ++ "let x : First(Int) = Shared@<Int>(1) in x", Same),
    (shared ++ "let x : Int -> First(Int) = Shared@<Int> in x(1)", Same),
    (
      "type A(a) = + N + S(a) in type B(a) = + N + P(a) in let z : A(Int) = N@<Int> in z",
      Same,
    ),
    (
      "module M = { type T(a) = + Pack(a) } in let x : M.T(Int) = Pack@<Int>(3) in x",
      Same,
    ),
    (
      "type X(a) = + Pack(a) + Also in module M = { type T(a) = + Pack(a) } in let x : M.T(Int) = Pack@<Int>(3) in x",
      Same,
    ),
    (
      "type S = { type T(a) = + Pack(a) } in let x:S..T(Int) = Pack@<Int>(3) in x",
      Same,
    ),
    (
      "module M = { type T(a) = + Pack(a) } in type P(u) = M.T([u]) in let x:P(Int) = Pack@<[Int]>([3]) in x",
      Same,
    ),
    (
      "module M = { type T(a) = + Z + Pack(Int) } in let x:M.T(Bool) = Z@<Bool> in x",
      Same,
    ),
    (
      "module M = { type T(a) = + Z + Pack(Int) } in let x:M.T(Bool) = Pack@<Bool>(3) in x",
      Same,
    ),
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
  let (m, _) = checked(left_out);
  let instance = errors => {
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
    check(list(string), src, errors, messages(m));
  };
  switch (expected) {
  | Same => instance([])
  | Mismatch =>
    instance(["Expecting type Int but got inconsistent type Option(Int)"])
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
          | ListLit(([x, ...xs], ty)) =>
            continue({
              ...e,
              term: ListLit((xs @ [x], ty)),
            })
          | ListConcat(l, r, ty) =>
            continue({
              ...e,
              term: ListConcat(r, l, ty),
            })
          | Cons(x, { term: ListLit(([y, ...ys], t)), _ } as tail, ty) =>
            let tail: Exp.t = {
              ...tail,
              term: ListLit(([x, ...ys], t)),
            };
            continue({
              ...e,
              term: Cons(y, tail, ty),
            });
          /* Recurse through everything else to permute the lists inside. */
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
       /* The permutation moves expressions. Only their labels and
          entry order are compared here. */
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
      rs => {
        let ill = QCheck.Gen.bool(rs);
        QCheck.Gen.int_bound(4, rs) == 0
          ? (true, Written.gen_constructors(rs))
          : (!ill, Written.gen_tuples(~ill, rs));
      },
      ~print=((_, p: Written.src)) => p.implicit,
    ),
    holds,
  );

/* The join casts the occurrence in the tuple. Other uses of x must
   still see the argument that was passed to the function. */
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
  let fn = "fun x -> (" ++ body ++ "); x + 1";
  Gen.bool(rs)
    ? "let f = " ++ fn ++ " in f(1)" : "(fun f -> f(1))(" ++ fn ++ ")";
};
let joined_entries = src => {
  let (m, elab) = checked(AtOnce.exp(src));
  none("errors", messages(m))
  && same_result(Written.result(elab), AtOnce.exp("2"));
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
  let use = "pair(" ++ a ++ "," ++ b ++ ")";
  let recursive =
    "let run : (a -> b) -> (a -> b) = fun f -> f in run(fun x -> let f = fun z -> if true then "
    ++ use
    ++ " else f(x) in f(x))";
  pair
  ++ prefix
  ++ Gen.oneof_list([use, use ++ " : (x=?)", "-" ++ use, recursive], rs);
};

/* A definition that has no use of its own, or stands where nothing is walked
   again, with such as have one inside of it, or one whose use says what those
   inside are given. An extra walk at each level would be 32 times the work at 10
   levels that there is at 5. */
let nested_without_uses = [
  (
    "definitions, each without a use around one with a use",
    (i, inner) =>
      Printf.sprintf(
        "let v%d = (let u : Int -> Int = fun n -> (let x = (%s) in id(x)) in u(1)) in v%d",
        i,
        inner,
        i,
      ),
  ),
  (
    "theorems, each in the scope of the one before",
    (i, inner) =>
      Printf.sprintf("theorem t%d = id(%d) == 1 in %s", i, i, inner),
  ),
  (
    "functions, each given what the one around it is given",
    (i, inner) =>
      Printf.sprintf(
        "ap(fun x%d -> (let y = (%s) in y), %s)",
        i,
        inner,
        i == 0 ? "1" : "x" ++ Int.to_string(i - 1),
      ),
  ),
];

/* The contexts and calls have no annotations. The library supplies the
   polymorphic values. Some can also be made without a signature at all. */
let callback = rs => {
  open QCheck.Gen;
  let atom = Int.to_string(int_bound(100, rs));
  let (library, arg) =
    oneof_list(
      [
        ("let f = typfun a -> Some@<a> in ", atom),
        ("let f : poly a -> a -> Option(a) = Some in ", atom),
        ("let f : a -> a = fun x -> x in ", atom),
        ("let f : [a] -> [a] = fun xs -> xs in ", "[" ++ atom ++ "]"),
        ("let f : (a,b) -> b = fun (_,y) -> y in ", "(1," ++ atom ++ ")"),
      ],
      rs,
    );
  let call = bool(rs) ? "g(" ++ arg ++ ")" : arg ++ " |> g";
  let body =
    oneof_list(
      [
        call,
        "let g = g in " ++ call,
        "case Some(g) | Some(g) => " ++ call ++ " | None => ? end",
        "case [g] | g :: _ => " ++ call ++ " | [] => ? end",
        "(" ++ call ++ ", " ++ call ++ ")",
      ],
      rs,
    );
  let apply = library ++ "let run = fun g -> " ++ body ++ " in run";
  if (int_bound(3, rs) == 0) {
    let form =
      oneof_list(
        [
          "%s :: [fun (x:Int) -> x]",
          "[%s] @ [fun (x:Int) -> x]",
          "[%s, fun (x:Int) -> x]",
        ],
        rs,
      );
    let run = f =>
      id
      ++ "case ("
      ++ String.substr_replace_all(form, ~pattern="%s", ~with_=f)
      ++ ") | g :: _ => g("
      ++ atom
      ++ ") | [] => 0 end";
    (run("id"), run("(fun (x:Int) -> id(x))"));
  } else {
    (apply ++ "(f)", apply ++ "(fun x -> f(x))");
  };
};

let len = "let len : [a] -> Int = fun xs -> 7 in ";
let through_unknown = {
  let append = "let app : ([a],[a]) -> [a] = fun (xs,ys) -> xs @ ys in ";
  let rev = "let rev : [a] -> [a] = fun xs -> reverse(xs) in ";
  [
    (
      len ++ map_def ++ "let run = fun xss -> map(xss,len) in run([[1]])",
      "[7]",
    ),
    (
      "type Either(a,b) = + Left(a) + Right(b) in let left : a -> Either(a,b) = fun x -> Left(x) in "
      ++ map_def
      ++ "map([1],left)",
      "[Left(1)]",
    ),
    (len ++ "let apply = fun f -> f([1,2]) in apply(len)", "7"),
    (len ++ "let apply = fun f -> f([1,2]) in len |> apply", "7"),
    (
      "let hd : [a] -> a = fun xs -> case xs | x :: _ => x | [] => ? end in let apply = fun (f,xs) -> f(xs) in apply(hd,[1,2])",
      "1",
    ),
    (
      len
      ++ rev
      ++ "let compose = fun (f,g) -> fun x -> f(g(x)) in compose(len,rev)([1,2])",
      "7",
    ),
    (
      "let tl : [a] -> [a] = fun xs -> case xs | _ :: ys => ys | [] => [] end in let twice = fun f -> fun x -> f(f(x)) in twice(tl)([1,2,3])",
      "[3]",
    ),
    (
      append ++ "let flip = fun f -> fun (x,y) -> f(y,x) in flip(app)([1],[2])",
      "[2,1]",
    ),
    (
      len
      ++ "let mymap = fun (f,xs) -> case xs | [] => [] | x :: ys => f(x) :: mymap(f,ys) end in mymap(len,[[1],[2]])",
      "[7,7]",
    ),
    (
      append
      ++ "let myfold = fun (f,z,xs) -> case xs | [] => z | x :: ys => myfold(f,f(z,x),ys) end in myfold(app,[],[[1],[2]])",
      "[1,2]",
    ),
    (
      "let empty : [a] -> Bool = fun xs -> case xs | [] => true | _ => false end in let count = fun (xs,p) -> length(filter(xs,p)) in count([[],[1],[]],empty)",
      "2",
    ),
    (rev ++ "let f : ? = rev in f([1,2])", "[2,1]"),
    (len ++ "type T = + H(?) in case H(len) | H(f) => f([1]) end", "7"),
    (len ++ "case Some(len) | Some(f) => f([1]) | None => 0 end", "7"),
    (
      len ++ "let fs : [?] = [len] in case fs | f :: _ => f([1]) | [] => 0 end",
      "7",
    ),
    (len ++ "let (f,xs) : (?,?) = (len,[1]) in f(xs)", "7"),
    (len ++ "module M = { let run = fun f -> f([1]) } in M.run(len)", "7"),
    (id ++ "let f : ? = id in f@<Int>(3)", "3"),
    (
      "let k : poly a -> poly b -> a -> b -> a = typfun a -> typfun b -> fun x -> fun y -> x in let f : ? = k in f(1)(true)",
      "1",
    ),
  ];
};

/* The error must be on the same expression and say the same thing
   as with the unknown arguments written. */
let bad_argument = src => {
  let { written, left_out, instances } = program_of(Written.same(src));
  let (m, _) = checked(left_out);
  let (m', _) = checked(written);
  !List.is_empty(marks_by_id(m'))
  && same_errors(~instances, m, m')
  && Written.same_lines(messages(m), messages(m'));
};

let bad_calls = [
  len ++ "len@<?>(3)",
  len ++ "3 |> len@<?>",
  "let f : Int -> [a] -> Int = fun _ -> fun _ -> 0 in f@<?>(1)(3)",
  "let hd : [a] -> a = fun xs -> ? in hd@<?>((1,2))",
  "let first : (a,b) -> a = fun (x,_) -> x in first@<?,?>(1,2,3)",
  map_def ++ "map@<?,?>(fun x -> x + 1, [1,2])",
  map_def ++ "map@<?,?>([1],fun x -> x,3)",
  "let fold : ([a], b, (b,a) -> b) -> b = fun (_,z,_) -> z in fold@<?,?>([1,2],fun (a,b) -> a + b)",
];

/* The type variable can be inside a parameter or only in the result.
   Put a non-list where a list is required, at varying tuple positions. */
let misapplied = rs => {
  open QCheck.Gen;
  let bad = oneof_list(["1", "false", "(1,2)", "fun x -> x"], rs);
  let at = int_bound(3, rs);
  let n = at + int_bound(3, rs) + 1;
  let tuple = (other, here) =>
    List.init(n, ~f=i => i == at ? here : other) |> String.concat(~sep=",");
  let ty = tuple("Int", bool(rs) ? "[a]" : "[Int]");
  "let f : ("
  ++ ty
  ++ ") -> [a] = fun _ -> [] in f@<?>("
  ++ tuple("2", bad)
  ++ ")";
};

/* A normal form can share an argument between its name and its
   expansion, as in type L(a) = [a]. Filling an unknown must keep
   this sharing at every level. */
let shared_arguments = () => {
  let outer = Id.mk();
  let inner = Id.mk();
  let hole = id => Typ.temp(Unknown(Open(id, [])));
  let ctx = Written.ctx;
  let name = Typ.temp(Var(TyVar.of_written("L")));
  let rec nest = n =>
    if (n == 0) {
      hole(inner);
    } else {
      let arg = nest(n - 1);
      IdTagged.with_called(
        [
          {
            name,
            args: [arg],
          },
        ],
        Typ.temp(List(arg)),
      );
    };
  let ask = (id): Solver.unknown => {
    id,
    ctx,
  };
  let given = (id, given): Solver.fact =>
    Fits({
      ctx,
      expected: hole(id),
      given,
      source: Value,
    });
  let rec shared = (ty: Typ.t) =>
    switch (ty.term, Typ.names_of(ty)) {
    | (List(element), [{ args: [arg], _ }]) =>
      check(
        bool,
        "the name and the body share their argument",
        true,
        phys_equal(element, arg),
      );
      shared(element);
    | (Atom(Int), _) => ()
    | _ => fail("missing argument")
    };
  switch (
    Solver.solve(
      ~settle=false,
      [ask(outer), ask(inner)],
      [given(outer, nest(6)), given(inner, Typ.temp(Atom(Int)))],
    )
  ) {
  | [Found(ty), _] => shared(ty)
  | _ => fail("unsolved")
  };
};

/* The body of Q does not mention u. Compare the inferred applications
   themselves, since equality up to aliases cannot tell the arguments apart. */
let named_arguments = rs => {
  open QCheck.Gen;
  let ty = oneof_list(["Int", "Bool", "String", "[Int]"], rs);
  let prefix =
    "type Q(u) = + Q(Int) in let add : (Q(u), Q(u)) -> Q(u) = fun (x,y) -> x in let a : Q("
    ++ ty
    ++ ") = Q(1) in ";
  let (binding, arg) =
    oneof_list(
      [
        ("", "a,a"),
        ("let p = (a,a) in ", "p"),
        ("", "if true then a else a,a"),
        ("type Alias = Q(" ++ ty ++ ") in let b : Alias = a in ", "b,b"),
      ],
      rs,
    );
  let (formal, actual) = bool(rs) ? ("u", ty) : ("[u]", "[" ++ ty ++ "]");
  Written.same(
    oneof_list(
      [
        prefix ++ binding ++ "add@<" ++ ty ++ ">(" ++ arg ++ ")",
        "module M = { type Q(u) = Int } in let f : M.Q(a) -> [a] = fun _ -> [] in f@<"
        ++ ty
        ++ ">(1:M.Q("
        ++ ty
        ++ "))",
        "module M = { type Q(u) = Int } in module N = M in let f : M.Q(a) -> [a] = fun _ -> [] in f@<"
        ++ ty
        ++ ">(1:N.Q("
        ++ ty
        ++ "))",
        "type S = { type Q(u) = Int } in let f : S..Q(a) -> [a] = fun _ -> [] in f@<"
        ++ ty
        ++ ">(1:S..Q("
        ++ ty
        ++ "))",
        "module M = { type Q(u) = Int } in type P(u) = M.Q("
        ++ formal
        ++ ") in let f : P(u) -> [u] = fun _ -> [] in f@<"
        ++ ty
        ++ ">(1:M.Q("
        ++ actual
        ++ "))",
        "module M = { type Q(u) = + Q(Int); let x:Q("
        ++ ty
        ++ ") = Q(1) } in let f : M.Q(a) -> [a] = fun _ -> [] in f@<"
        ++ ty
        ++ ">(M.x)",
        /* Equal bodies do not give one declaration the other's arguments. */
        "module M = { type Q(u) = Int } in module N = { type Q(u) = Int } in let f : M.Q(a) -> [a] = fun _ -> [] in f@<?>(1:N.Q("
        ++ ty
        ++ "))",
        "module M = { type Q(u) = Int } in let f : M.Q(a) -> [a] = fun _ -> [] in module M = { type Q(u) = Int } in f@<?>(1:M.Q("
        ++ ty
        ++ "))",
        "type Q(u) = + Q(Int) in let useq : [Q("
        ++ formal
        ++ ")] -> Int = fun _ -> 1 in let a : Q("
        ++ actual
        ++ ") = Q(1) in useq@<"
        ++ ty
        ++ ">([a])",
        /* The parameter is written by an alias of the argument's name. */
        "type Q(u) = + Q(Int) in type P(u) = Q("
        ++ formal
        ++ ") in let usep : P(u) -> [u] = fun _ -> [] in let a : Q("
        ++ actual
        ++ ") = Q(1) in usep@<"
        ++ ty
        ++ ">(a)",
        /* The body of Q allows the first argument at Q(Bool). */
        "type Q(u) = + Q(Int) in let second : (Q(u), u) -> u = fun (_,x) -> x in let a : Q("
        ++ ty
        ++ ") = Q(1) in second@<Bool>(a,true)",
      ],
      rs,
    ),
  );
};

/* The arguments here are written before statics runs. A second walk of
   its own answer would miss a change of meaning in both walks. */
let module_instance = rs => {
  open QCheck.Gen;
  let random_int = () => Int.to_string(int_bound(100, rs));
  let (t, v) =
    oneof_list(
      [
        ("Int", random_int()),
        ("Bool", Bool.to_string(bool(rs))),
        ("String", "\"path\""),
        ("[Int]", "[" ++ random_int() ++ "]"),
        ("(left=Int,right=Bool)", "(left=" ++ random_int() ++ ",right=true)"),
        ("Option(Int)", "Some@<Int>(" ++ random_int() ++ ")"),
      ],
      rs,
    );
  let name = oneof_list(["T", "Entry", "Item"], rs);
  let member =
    "{ type "
    ++ name
    ++ " = "
    ++ t
    ++ "; let x : "
    ++ name
    ++ " = "
    ++ v
    ++ " }";
  let (scope, path) =
    oneof_list(
      [
        ("module M = " ++ member ++ " in ", "M"),
        ("module M = " ++ member ++ " in module N = M in ", "N"),
        ("module M = { module N = " ++ member ++ " } in ", "M.N"),
        (
          "module N = " ++ member ++ " in module M = { module P = N } in ",
          "M.P",
        ),
      ],
      rs,
    );
  let ty = path ++ "." ++ name;
  let x = path ++ ".x";
  let make = "let make : Int -> [a] = fun _ -> [] in ";
  let f = "let f : (a -> Int) -> [a] = fun _ -> [] in ";
  oneof_list(
    [
      /* A checked module path supplies the argument, with and without
         a second name for the module. */
      scope ++ id ++ "id@<" ++ ty ++ ">(" ++ x ++ ")",
      scope
      ++ "let box : a -> [a] = fun x -> [x] in box@<"
      ++ ty
      ++ ">("
      ++ x
      ++ ")",
      scope ++ "Some@<" ++ ty ++ ">(" ++ x ++ ")",
      scope
      ++ id
      ++ "let y = id@<"
      ++ ty
      ++ ">("
      ++ x
      ++ ") in (y, "
      ++ x
      ++ ")",
      /* Only a member's signature supplies the result argument. */
      scope
      ++ make
      ++ "module Box : { let xs : ["
      ++ ty
      ++ "] } = { let xs = make@<"
      ++ ty
      ++ ">(0) } in Box.xs",
      scope
      ++ make
      ++ "module Box : { let ys : Int; let xs : ["
      ++ ty
      ++ "] } = { let xs = make@<"
      ++ ty
      ++ ">(1); let ys = 0 } in Box",
      scope
      ++ "module Box : { let opt : Option("
      ++ ty
      ++ ") } = { let opt = None@<"
      ++ ty
      ++ "> } in Box.opt",
      /* Each path is local to the argument. It has to be exported to
         the scope of the call, even when a sibling alias is used. */
      id ++ "id@<" ++ t ++ ">((" ++ scope ++ x ++ "))",
      id ++ "id@<[" ++ t ++ "]>((" ++ scope ++ "[" ++ x ++ "]))",
      f
      ++ "f@<"
      ++ t
      ++ ">(fun z -> "
      ++ scope
      ++ "type U = "
      ++ ty
      ++ " in let w : U = z in 0)",
      f
      ++ "f@<"
      ++ t
      ++ ">(fun z -> "
      ++ scope
      ++ "let w : "
      ++ ty
      ++ " = z in 0)",
    ],
    rs,
  );
};

/* Observe the argument found at a join as well as the result. Reverse
   the order and split at different entries without changing the type
   arguments. Construct the expected values apart from the expressions. */
let list_instances = rs => {
  open QCheck.Gen;
  let field = oneof_list(["x", "a", "sum", "key"], rs);
  let n = Int.to_string(int_range(3, 40, rs));
  let shape = "(" ++ field ++ "=Int,Int)";
  let tuple = value => "(" ++ field ++ "=" ++ value ++ ",2)";
  let p = "let p=" ++ tuple("1") ++ " in ";
  let mixed = bool(rs);
  let opt = bool(rs);
  let item = (ty, e, v) =>
    opt ? ("Some@<" ++ ty ++ ">" ++ "(" ++ e ++ ")", "Some" ++ v) : (e, v);
  let (a, b, c) =
    mixed
      ? (
        item("(Int,Int)", "(" ++ n ++ ",2)", "(" ++ n ++ ",2)"),
        item(shape, tuple("1"), tuple("1")),
        item(shape, tuple("7"), tuple("7")),
      )
      : (
        item(shape, "(" ++ n ++ ",2)", tuple(n)),
        item(shape, "p", tuple("1")),
        item(shape, "(7,2)", tuple("7")),
      );
  let (entries, ty) =
    switch (int_bound(4, rs)) {
    | 0 =>
      /* No order of the two payloads can settle the nullary one. */
      let (other, value) =
        bool(rs)
          ? ("Bool", Bool.to_string(bool(rs))) : ("[Int]", "[" ++ n ++ "]");
      (
        [
          ("Some@<Int>(" ++ n ++ ")", "Some(" ++ n ++ ")"),
          (
            "Some@<" ++ other ++ ">(" ++ value ++ ")",
            "Some(" ++ value ++ ")",
          ),
          ("None@<?>", "None"),
        ],
        "?",
      );
    | 1 =>
      /* A label on the outside can never be inferred around p. */
      let q = "(b=" ++ tuple("1") ++ ")";
      ([("p", tuple("1")), ("(b=p)", q), ("(b=p)", q)], "?");
    | 2 =>
      /* Two incompatible orders cannot label a third payload. */
      (
        [
          ("Some@<" ++ shape ++ ">(p)", "Some" ++ tuple("1")),
          ("Some@<(b=Int,Int)>(q)", "Some(b=1,2)"),
          ("Some@<(Int,Int)>(" ++ n ++ ",2)", "Some(" ++ n ++ ",2)"),
        ],
        "?",
      )
    | _ => ([a, b, c], mixed ? "?" : opt ? "Option(" ++ shape ++ ")" : shape)
    };
  let entries = shuffle_list(entries, rs);
  let prefix = id ++ p ++ "let q=(b=1,2) in id@<[" ++ ty ++ "]>(";
  let spell = entries => {
    let (exps, values) = List.unzip(entries);
    let (a, b, c) = (
      List.nth_exn(exps, 0),
      List.nth_exn(exps, 1),
      List.nth_exn(exps, 2),
    );
    let expected = "[" ++ String.concat(~sep=",", values) ++ "]";
    List.map(
      [
        "[" ++ a ++ "," ++ b ++ "," ++ c ++ "]",
        a ++ " :: [" ++ b ++ "," ++ c ++ "]",
        "[" ++ a ++ "," ++ b ++ "] @ [" ++ c ++ "]",
        "[" ++ a ++ "] @ [" ++ b ++ "," ++ c ++ "]",
        a ++ " :: " ++ b ++ " :: [" ++ c ++ "]",
      ],
      ~f=expr =>
      (prefix ++ expr ++ ")", expected)
    );
  };
  spell(entries) @ spell(List.rev(entries));
};

let progress_and_preservation = (~order=?, exp) => {
  let (info, elab) = checked(exp);
  switch (
    fst(
      Test_TypeSafety.run(
        ~prev=IncrEval.empty,
        ~order?,
        ~max_steps=Test_TypeSafety.step_limit,
        info,
        exp,
        elab,
      ),
    )
  ) {
  | Safe({ endpoint: Finished, evaluated: true, _ }) => true
  | Safe(_) =>
    QCheck.Test.fail_report(
      "the generated call did not finish within the step and size bounds",
    )
  | Breaks(why) => QCheck.Test.fail_report(why)
  };
};

let omitted = src => program_of(Written.same(src));
let means_the_same = (~order=?, src) => {
  let p = omitted(src);
  !Id.Map.is_empty(p.instances)
  && as_written_program(~well_typed=true, p)
  && progress_and_preservation(~order?, p.left_out);
};

let tests = (
  "Inference",
  List.concat([
    QuickAndSlow.law(
      ~quick=8,
      ~count=120,
      "module arguments agree at use, at a signature and after leaving scope",
      QCheck.make(
        rs => (QCheck.Gen.int_bound(1_000_000, rs), module_instance(rs)),
        ~print=
          ((order, src)) =>
            Printf.sprintf("step choices from %d\n%s", order, src),
      ),
      ((order, src)) =>
      means_the_same(~order, src)
    ),
    QuickAndSlow.law(
      ~quick=2,
      ~count=40,
      "a list keeps its instances and values in either order, through :: and @",
      QCheck.make(list_instances, ~print=cases =>
        String.concat(~sep="\n", List.map(cases, ~f=fst))
      ),
      cases =>
      List.for_all(
        cases,
        ~f=((src, value)) => {
          let p = omitted(src);
          let (m, el) = checked(p.left_out);
          as_written_program(~well_typed=true, p)
          && none("marks", messages(m))
          && (
            same_result(
              Written.result(el),
              Written.result(snd(Written.checked(value))),
            )
            || QCheck.Test.fail_reportf(
                 "wrong result in %s\n%s",
                 src,
                 Test_Evaluator_Prelude.printed_with_ascriptions(
                   Written.result(el),
                 ),
               )
          )
          && progress_and_preservation(p.left_out);
        },
      )
    ),
    List.concat_map([false, true], ~f=ill =>
      Written.law(
        ~quick=2,
        ~count=70,
        ill
          ? "progress and preservation with omitted arguments and errors"
          : "progress and preservation with omitted arguments",
        ~ill,
        source => {
          let { left_out, instances, _ } = program_of(source);
          QCheck.assume(!Id.Map.is_empty(instances));
          progress_and_preservation(left_out);
        },
      )
    ),
    QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "a conflict in a callback is reported once at the conflicting use",
      QCheck.make(
        Written.gen_callbacks(~conflict=true), ~print=(p: Written.src) =>
        p.implicit
      ),
      p => {
        let (map, _) = checked(program_of(p).left_out);
        switch (marks_by_id(map)) {
        | [
            (
              id,
              TypeArgumentsNotFound({
                arguments: [[{ missing: Some(SaidTwice(_)), _ }]],
                _,
              }),
            ),
          ] =>
          switch (Id.Map.find(map, id)) {
          | Some(InfoExp({ user_term: { term: Var("pair"), _ }, _ })) =>
            true
          /* No other term supplies conflicting arguments. */
          | _ => false
          }
        /* A missing, extra or different error. */
        | _ => false
        };
      },
    ),
    QuickAndSlow.law(
      ~quick=3,
      ~count=30,
      "an argument named by a phantom parameter can be written",
      QCheck.make(named_arguments, ~print=(p: Written.src) => p.implicit),
      tuples_as_written(~well_typed=true),
    ),
    [
      test_case(
        "lists do not cast across a disagreement",
        `Quick,
        () => {
          let check_list = (~marked=false, src, expected) => {
            let p = omitted(src);
            let (m, elab) = checked(p.left_out);
            check(
              bool,
              src,
              true,
              as_written_program(~well_typed=!marked, p),
            );
            let marks = marks_by_id(m);
            if (marked) {
              switch (marks) {
              | [(_, NoMeet(List, _))] => ()
              | _ =>
                fail(
                  src
                  ++ " expected one list conflict, found "
                  ++ String.concat(~sep=", ", messages(m)),
                )
              };
            };
            check(
              Test_Evaluator_Prelude.testable_exp(
                ~ignore_constructor_types=true,
                (),
              ),
              src,
              Written.result(snd(Written.checked(expected))),
              Written.result(elab),
            );
            check(bool, src, true, progress_and_preservation(p.left_out));
          };
          check_list("(1 :: [true]) : [?]", "[1,true]");
          check_list(
            "(Some@<Int>(1) :: [Some@<Bool>(true)]) : [?]",
            "[Some(1),Some(true)]",
          );
          check_list(
            "Some@<[?]>((a=1,2) :: [(3,4)])",
            "Some@<[?]>([(a=1,2),(3,4)])",
          );
          check_list(
            id ++ "id@<[?]>([(1,2),(a=3,4)] @ [(a=5,6)])",
            "[(1,2),(a=3,4),(a=5,6)]",
          );
          let i = "Some@<Int>(1)";
          let b = "Some@<Bool>(true)";
          let n = "None@<?>";
          List.iter(
            [(i, b), (b, i)],
            ~f=((x, y)) => {
              let xy = "[" ++ x ++ "," ++ y ++ "]";
              let all = "[" ++ n ++ "," ++ x ++ "," ++ y ++ "]";
              check_list(~marked=true, x ++ " :: [" ++ y ++ "]", xy);
              check_list(~marked=true, n ++ " :: " ++ xy, all);
              check_list(~marked=true, "[" ++ n ++ "] @ " ++ xy, all);
              check_list(
                ~marked=true,
                "[" ++ n ++ "," ++ x ++ "] @ [" ++ y ++ "]",
                all,
              );
              check_list(
                ~marked=true,
                n ++ " :: " ++ x ++ " :: [" ++ y ++ "]",
                all,
              );
              check_list(
                ~marked=true,
                x ++ " :: [" ++ n ++ "," ++ y ++ "]",
                "[" ++ x ++ "," ++ n ++ "," ++ y ++ "]",
              );
              check_list(
                ~marked=true,
                "[" ++ x ++ "] @ [" ++ y ++ "," ++ n ++ "]",
                "[" ++ x ++ "," ++ y ++ "," ++ n ++ "]",
              );
              check_list(
                ~marked=true,
                xy ++ " @ [" ++ n ++ "]",
                "[" ++ x ++ "," ++ y ++ "," ++ n ++ "]",
              );
            },
          );
        },
      ),
      test_case(
        "only supplied fields give an order to a neighboring payload",
        `Quick,
        () => {
          let before = "let p=(a=1,2) in ";
          let written = "Some@<(a=Int,Int)>";
          let a = written ++ "(3,4)";
          let b = written ++ "(p)";
          List.iter([(a, b), (b, a)], ~f=((x, y)) =>
            List.iter(
              [
                "[" ++ x ++ "," ++ y ++ "]",
                "[" ++ x ++ "] @ [" ++ y ++ "]",
                x ++ " :: [" ++ y ++ "]",
                id ++ "id@<[Option((a=Int,Int))]>([" ++ x ++ "," ++ y ++ "])",
                "if true then " ++ x ++ " else " ++ y,
                "case true | true => " ++ x ++ " | false => " ++ y ++ " end",
              ],
              ~f=expr =>
              check(bool, expr, true, means_the_same(before ++ expr))
            )
          );
        },
      ),
      test_case(
        "a neighboring field cannot specialize a supplied unknown",
        `Quick,
        () => {
          let prefix = id ++ "let q = Some(b=(a=1)) in ";
          List.iter(
            [
              "Some@<?>((a=1):?) == q",
              "q == Some@<?>((a=1):?)",
              "[Some@<?>((a=1):?),q]",
              "[q,Some@<?>((a=1):?)]",
              "Some@<?>((a=1):?) :: [q]",
              "[q] @ [Some@<?>((a=1):?)]",
              "if true then Some@<?>((a=1):?) else q",
              "let v : ? = (a=1) in Some@<?>(v) == q",
              "Some@<?>(id@<?>((a=1):?)) == q",
              "id@<?>((a=1):?) == (b=(a=1))",
            ],
            ~f=body => {
              let src = prefix ++ body;
              check(bool, src, true, means_the_same(src));
            },
          );
        },
      ),
      test_case(
        "repeated labels leave each entry in place when instantiated",
        `Quick,
        () => {
          let repeated = (written, value) => {
            let p = omitted(written);
            let (map, el) = checked(p.left_out);
            check(bool, written, true, as_written_program(p));
            check(int, written, 2, List.length(marks_by_id(map)));
            check(
              Test_Evaluator_Prelude.testable_exp(),
              written,
              Written.result(snd(Written.checked(value))),
              Written.result(el),
            );
            check(
              bool,
              written,
              true,
              progress_and_preservation(p.left_out),
            );
          };
          repeated("Some@<(Int,Int)>(a=1,a=2)", "Some@<(Int,Int)>(1,2)");
          repeated(
            "Some@<(Int,Int,Int)>(a=1,2,a=3)",
            "Some@<(Int,Int,Int)>(1,2,3)",
          );
          repeated(id ++ "id@<(Int,Int)>(a=1,a=2)", "(1,2)");
          repeated(
            "(Some@<(a=Int,b=Int)>(a=1,a=2) : Option((a=Int,b=Int)))",
            "Some@<(a=Int,b=Int)>(a=1,b=2)",
          );
        },
      ),
      test_case("each result has a type and a reason to stop", `Quick, () =>
        List.iter(
          [
            "{}",
            id ++ "id({ type T = Int; let y : T = 2 })",
            id ++ "module M={ type T = Int; let x : T = 1 } in id(M)",
            id ++ "let t:(?,?)=id(1,2) in let (a=_,_)=t in 1",
            id ++ "let t:((?,?),Int)=id((1,2),3) in let ((a=_,_),_)=t in 1",
            id ++ "let t:(?,?)=id(1,2) in module M = { let (a=x,_)=t } in M.x",
            "[Some(1),Some(true):?]",
            "[Some(a=1),Some(b=1):?]",
            "let q = Some(b=(a=1)) in [Some((a=2):?),q]",
            "case [Some(1),Some(true)] @ [None] | Some(_) :: _ => 1 | _ => 0 end",
            "let i : a -> a = fun x -> x in let t = i({let y=2}) in (fun m -> [(m,0),({},0)]; m.y)(t)",
          ],
          ~f=src =>
          check(bool, src, true, progress_and_preservation(AtOnce.exp(src)))
        )
      ),
      test_case(
        "a singleton expectation reaches a polymorphic neighbor once",
        `Quick,
        () =>
        List.iter(
          [
            "[(typfun a -> ?),(x=1)]",
            "(x=1) :: [(typfun a -> ?)]",
            "[(typfun a -> ?)] @ [(x=1)]",
            "if true then (typfun a -> ?) else (x=1)",
            "case false | true => (x=1) | false => (typfun a -> ?) end",
            "(typfun a -> ?) == (x=1)",
          ],
          ~f=src =>
          check(bool, src, true, Test_Statics_ElabTypes.holds(src))
        )
      ),
      test_case(
        "a tuple pattern can get its field types from the list",
        `Quick,
        () => {
          let points = "[(x=1,y=true)]";
          let select = "fun (x=a,y=b) -> b";
          let map = "map@<(x=Int,y=Bool),Bool>";
          let f = "let f : (x=a,y=b) -> b = fun (x=u,y=v) -> v";
          List.iter(
            [
              map ++ "(" ++ points ++ "," ++ select ++ ")",
              points ++ " |> " ++ map ++ "(_," ++ select ++ ")",
              map ++ "([(1,true)]," ++ select ++ ")",
              map ++ "([(y=true,x=1)]," ++ select ++ ")",
              map ++ "([(1,y=true)]," ++ select ++ ")",
              map ++ "(" ++ points ++ ",fun (a,b) -> b)",
              map ++ "(" ++ points ++ ",fun p -> p.y)",
              f ++ " in " ++ map ++ "(" ++ points ++ ",f@<Int,Bool>)",
              "module M={"
              ++ f
              ++ "} in "
              ++ map
              ++ "("
              ++ points
              ++ ",M.f@<Int,Bool>)",
            ],
            ~f=call => {
              let src = map_def ++ call;
              let p = program_of(~values=true, Written.same(src));
              check(
                bool,
                src,
                true,
                as_written_program(~well_typed=true, p),
              );
              check(bool, src, true, progress_and_preservation(p.left_out));
            },
          );
        },
      ),
      test_case(
        "a use can leave a polymorphic result",
        `Quick,
        () => {
          let f = "let f : poly a -> poly b -> a -> [b] = fun x -> [] in ";
          let first = "let first : poly a -> poly b -> (a,b) -> a = fun (x,_) -> x in ";
          List.iter(
            [
              f
              ++ "let g : Int -> [b] = f@<Int> in let xs : [Bool] = g@<Bool>(1) in xs",
              f
              ++ "let g : poly c -> Int -> [c] = f@<Int> in let xs : [String] = g@<String>(3) in xs",
              first
              ++ "module M : { let g : (Int,b) -> Int } = { let g = first@<Int> } in M.g@<Bool>(1,true)",
              first
              ++ "let call : (poly c -> (Int,c) -> Int) -> Int = fun g -> g@<Bool>(3,true) in call(first@<Int>)",
              "let f : poly a,b -> poly c -> (a,b,c) -> a = fun (x,_,_) -> x in let g : (Int,Bool,c) -> Int = f@<Int,Bool> in g@<String>(1,true,\"s\")",
              "let f : poly a -> poly b -> poly c -> (a,b,c) -> c = fun (_,_,z) -> z in let g : (Int,Bool,c) -> c = f@<Int>@<Bool> in g@<Int>(1,true,2)",
              "type R = poly a -> a -> [R] in let f:R = fun x -> [] in let g : Int -> [R] = f@<Int> in g(1)",
            ],
            ~f=src =>
            check(
              bool,
              src,
              true,
              as_written_program(
                ~well_typed=true,
                program_of(~values=true, Written.same(src)),
              ),
            )
          );
        },
      ),
      test_case(
        "a bad member leaves the evidence in its siblings",
        `Quick,
        () => {
          let check_call = (input, value, ty) => {
            let src =
              "let pick : "
              ++ input
              ++ " -> a = fun m -> m.x in "
              ++ "let p = "
              ++ value
              ++ " in let b : Bool = pick@<"
              ++ ty
              ++ ">(p) in b";
            let p = program_of(Written.same(src));
            let (m, _) = checked(p.written);
            check(
              bool,
              src ++ ", both the argument and result differ",
              true,
              List.length(messages(m)) >= 2,
            );
            check(bool, src, true, as_written_program(~well_typed=false, p));
          };
          let shape = "{ let x : a; let y : Int }";
          List.iter(
            [
              "{ let x = 1; let y = true }",
              "{ let y = true; let x = 1 }",
              "{ let x = 1 }",
              "{ type T = Int; let x : T = 1; let y = true }",
            ],
            ~f=value =>
            check_call(shape, value, "Int")
          );
          check_call(
            "{ type T = Bool; let x : a }",
            "{ type T = Int; let x : T = 1 }",
            "Int",
          );
          check_call(
            "{ let x : a; let y : { let t : Int } }",
            "{ let y = { let t = false }; let x = 1 }",
            "Int",
          );
        },
      ),
      test_case(
        "an open argument differs from a given ?",
        `Quick,
        () => {
          let ctx = Written.ctx;
          let open_arg: Solver.unknown = {
            ctx,
            id: Id.mk(),
          };
          let supplied: Solver.unknown = {
            ctx,
            id: Id.mk(),
          };
          let fact: Solver.fact =
            Fits({
              ctx,
              source: Value,
              expected: Typ.temp(Unknown(Open(supplied.id, []))),
              given: Typ.temp(Unknown(Internal)),
            });
          switch (Solver.solve(~settle=true, [open_arg, supplied], [fact])) {
          | [Nothing, Found(ty)] when Typ.is_unknown(ty) => ()
          | _ => fail("only the second argument was given a ?")
          };
        },
      ),
      test_case(
        "a ? beside an argument counts after the sum leaves its scope",
        `Quick,
        () => {
          let ctx = Written.ctx;
          let arg: Solver.unknown = {
            ctx,
            id: Id.mk(),
          };
          let pack = t =>
            Typ.temp(
              Sum([
                ConstructorMap.Variant(
                  "Pack",
                  ConstructorMap.empty_variant_ann,
                  Some(t),
                ),
              ]),
            );
          let open_sum = pack(Typ.temp(Unknown(Open(arg.id, []))));
          let given = pack(Typ.temp(Unknown(Internal)));
          List.iter([(open_sum, given), (given, open_sum)], ~f=((a, b)) =>
            switch (
              Solver.solve(
                ~settle=true,
                [arg],
                [Alike(ctx, [(Value, a), (Value, b)])],
              )
            ) {
            | [Found(t)] when Typ.is_unknown(t) => ()
            /* A concrete payload would have replaced the supplied ?. */
            | _ => fail("the unknown payload was supplied")
            }
          );
        },
      ),
      test_case(
        "filling a shared argument keeps it shared",
        `Quick,
        shared_arguments,
      ),
    ],
    List.mapi(List.chunks_of(bad_calls, ~length=4), ~f=(i, calls) =>
      test_case(
        "bad calls report the ordinary argument error " ++ Int.to_string(i),
        `Quick,
        () =>
        List.iter(calls, ~f=src => check(bool, src, true, bad_argument(src)))
      )
    ),
    QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "a parameter no instance fits has the ordinary error",
      QCheck.make(misapplied, ~print=Fn.id),
      bad_argument,
    ),
    List.mapi(
      List.chunks_of(through_unknown @ examples, ~length=5), ~f=(i, examples) =>
      test_case(
        "programs without type arguments run " ++ Int.to_string(i), `Quick, () =>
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
      )
    ),
    List.mapi(List.chunks_of(errors, ~length=5), ~f=(i, errors) =>
      test_case(
        "errors with omitted type arguments " ++ Int.to_string(i), `Quick, () =>
        List.iter(errors, ~f=((src, expected)) =>
          check(
            list(string),
            src,
            expected,
            Test_Statics_ImplicitQuantification.messages(src),
          )
        )
      )
    ),
    [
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
      test_case("an error names no unknown that is looked for", `Quick, () =>
        List.iter(
          [
            mk ++ pair ++ "pair(mk(1), true)",
            mk ++ pair ++ "pair(true, mk(1))",
          ],
          ~f=src => {
            let (map, _) = checked(AtOnce.exp(src));
            let said =
              List.concat_map(marks_by_id(map), ~f=((_, mark)) =>
                types_in_error(mark)
              );
            check(bool, src ++ " names types", false, List.is_empty(said));
            check(bool, src, false, List.exists(said, ~f=Typ.is_open));
          },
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
            ++ String.concat(List.init(50, ~f=_ => "(id)"))
            ++ "(1)";
          check(
            list(string),
            src,
            [
              "Type argument a was not looked for, as this use depends on too many others"
              ++ at_types
              ++ "e@<Int>",
            ],
            messages(fst(checked(AtOnce.exp(src)))),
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
    List.map(nested_without_uses, ~f=((what, level)) =>
      Test_TypWalk.at_once(
        ~count=IdTagged.built,
        ~n=5,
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
            messages(fst(checked(AtOnce.exp(id ++ ap ++ src)))),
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
    [
      test_case(
        "written arguments inside other uses",
        `Quick,
        () => {
          let waits =
            id
            ++ ap
            ++ {|ap@<Int,Int>(fun x -> (let y = id@<Int>(x) in id@<Int>(y)), if true then 0 else "ill")|};
          check(
            bool,
            waits,
            true,
            found_can_be_written(Written.same(waits)),
          );
          List.iter(inner_uses, ~f=src =>
            check(
              list(string),
              src,
              [],
              messages(fst(checked(AtOnce.exp(src)))),
            )
          );
        },
      ),
    ],
    List.mapi(
      List.chunks_of(local_aliases @ nested_examples, ~length=4),
      ~f=(i, examples) =>
      test_case("nested arguments " ++ Int.to_string(i), `Quick, () =>
        List.iter(examples, ~f=src => {
          check(
            bool,
            src,
            true,
            tuples_as_written(~well_typed=true, Written.same(src)),
          )
        })
      )
    ),
    tuple_law(
      ~quick=2,
      "leaving out tuple arguments preserves the program",
      ((well_typed, p)) =>
      tuples_as_written(~well_typed, p)
    ),
    tuple_law(~quick=4, "list order preserves errors and labels", ((_, p)) =>
      list_order(p)
    ),
    tuple_law(
      ~quick=2,
      "code after a tuple definition changes nothing in it",
      ((_, p)) =>
      code_after_changes_nothing(p)
    ),
    tuple_law(~quick=4, "tuple arguments do not depend on ids", ((_, p)) =>
      fresh_ids_change_nothing(~compare_elab=same_program, p)
    ),
    QuickAndSlow.law(
      ~quick=5,
      ~count=300,
      "inferring labels preserves acceptance of mixed lists",
      QCheck.make(Written.gen_nested(~mixed=true), ~print=(p: Written.src) =>
        p.implicit
      ),
      p => {
        let { written, left_out, _ } = program_of(p);
        !List.is_empty(messages(fst(checked(written))))
        || none(
             "errors after inferring labels",
             messages(fst(checked(left_out))),
           );
      },
    ),
    [
      test_case("a tuple join cannot narrow the parameter", `Quick, () =>
        List.iter(
          [
            ("(fun m -> [(m,0),({},0)]; m.y)({let y=2})", Ok("2")),
            ("(fun f -> f(1))(fun x -> [(x,0),(true,0)]; x + 1)", Ok("2")),
            (
              "let f = fun x -> [(a=x,b=3),(a=true,b=4)]; x in f(1)",
              Ok("1"),
            ),
            (
              "let f = fun x -> [((x,3),1),((true,4),2)]; x in f(1)",
              Ok("1"),
            ),
            (
              "let f=fun x->[(x,0),((a=1,b=2),0)] in let p=(b=3,a=4) in f(p)",
              Ok("[((a=4,b=3),0),((a=1,b=2),0)]"),
            ),
          ],
          ~f=check_tuple,
        )
      ),
    ],
    QuickAndSlow.law(
      ~quick=6,
      ~count=200,
      "inferring constructor arguments preserves acceptance and value at ?",
      QCheck.make(Written.gen_unknown_constructor, ~print=Fn.id),
      src => {
        let written = AtOnce.exp(src);
        let (left_out, _) = leave_out(~constructors_only=true, written);
        let (before, el) = checked(written);
        let (after, el') = checked(left_out);
        none("errors at ?", messages(before))
        && none("errors after inference", messages(after))
        && same_result(Written.result(el), Written.result(el'));
      },
    ),
    QuickAndSlow.law(
      ~quick=4,
      ~count=100,
      "a tuple entry is cast only where it is used",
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
    QuickAndSlow.law(
      ~quick=2,
      ~count=100,
      "passing a polymorphic function agrees with passing its expansion",
      QCheck.make(callback, ~print=((a, b)) => a ++ "\n" ++ b),
      ((a, b)) => {
        let exp = AtOnce.exp(a);
        let (m, e) = checked(exp);
        let (m', e') = Written.checked(b);
        Test_Evaluator_Properties.check_incremental_against_fresh(
          ~msg=a,
          ~require_comparison=true,
          exp,
          ProgramEdits.apply(Number(0, false), exp),
        );
        none("errors", messages(m) @ messages(m'))
        && none("elaboration", Test_Statics_ElabTypes.differing(m, e))
        && same_result(Written.result(e), Written.result(e'));
      },
    ),
    Written.law(
      ~quick=2,
      "a program means what it does with its type arguments written out",
      ~ill=false,
      means_what_is_written,
    ),
    Written.law(
      ~quick=2,
      ~is_said=true,
      "a program that says all other types is the one with its type arguments",
      ~ill=false,
      is_as_written,
    ),
    Written.law(
      ~quick=4,
      "no type has an unknown that is looked for",
      ~ill=true,
      nothing_is_open,
    ),
    Written.law(
      ~quick=3,
      "the type arguments that are found can be written",
      ~ill=true,
      found_can_be_written,
    ),
    Written.law(~quick=3, "no type argument depends on an id", ~ill=true, p =>
      fresh_ids_change_nothing(p)
    ),
    Written.law(
      ~quick=2,
      /* A program is checked once for each of its definitions. */
      ~count=300,
      "code after a definition changes nothing in it",
      ~ill=true,
      code_after_changes_nothing,
    ),
    Written.law(
      ~quick=2,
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
        "only the join asks for the instance of a function", `Quick, () => {
        List.iter(
          [
            "[id, fun (x:Int) -> x]",
            "id :: [fun (x:Int) -> x]",
            "[id] @ [fun (x:Int) -> x]",
            "[fun (x:Int) -> x] @ [id]",
          ],
          ~f=expr => {
            let src = id ++ expr;
            let (m, _) = checked(AtOnce.exp(src));
            check(list(string), src, [], messages(m));
          },
        )
      }),
      test_case(
        "a polymorphic head beside another type is as in a list literal",
        `Quick,
        () => {
          let in_list = "let xs : [?] = [id, 1] in xs";
          let consed = "let xs : [?] = id :: [1] in xs";
          let run = src => {
            let (m, el) = checked(AtOnce.exp(id ++ src));
            check(list(string), src, [], messages(m));
            Written.result(el);
          };
          check(
            bool,
            consed,
            true,
            same_result(run(consed), run(in_list)),
          );
          /* Without the annotation both have the error. */
          List.iter(["[id, 1]", "id :: [1]"], ~f=src =>
            check(
              int,
              src,
              1,
              List.length(messages(fst(checked(AtOnce.exp(id ++ src))))),
            )
          );
        },
      ),
    ],
    [
      /* In the first case the list has no common type. In the second,
         x + 1 asks for Int and the string operation cannot use it.
         With an explicit None@<?> both uses would be allowed. */
      test_case(
        "conflicting payloads and conflicting pattern uses", `Quick, () =>
        List.iter(
          [
            {|[Some(1), Some("a")]|},
            {|case None | Some(x) => (x + 1, x ++ "a") | None => (0, "") end|},
          ],
          ~f=src =>
          check(
            bool,
            src,
            false,
            List.is_empty(messages(fst(checked(AtOnce.exp(src))))),
          )
        )
      ),
      test_case(
        "a conflicting branch keeps its error when arguments are written",
        `Quick,
        () =>
        List.iter(
          [
            id ++ {|(id(if true then id((3,6)) else ("ill",6)) : (Int,Int))|},
            id ++ {|(id(if false then ("ill",6) else id((3,6))) : (Int,Int))|},
          ],
          ~f=src => {
            check(
              list(string),
              src,
              ["String literal: ExpectationMismatch"],
              Written.marks(fst(checked(AtOnce.exp(src)))),
            );
            check(bool, src, true, found_can_be_written(Written.same(src)));
          },
        )
      ),
      test_case(
        "writing the inferred argument of id preserves the call to f",
        `Quick,
        () => {
          let src = "let id : b -> b = fun x -> x in let f : (a -> Bool) -> a -> Int = fun _ -> fun _ -> 0 in f(id(fun x -> false))((?,1))";
          let e = AtOnce.exp(src);
          let (m, elab) = checked(e);
          let (written, _) = write(found_in(elab), e);
          check(list(string), src, [], Written.marks(m));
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

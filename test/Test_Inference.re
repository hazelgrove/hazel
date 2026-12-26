/* Laws of the type arguments that a program leaves out (docs/type-inference.md),
   on the programs of Test_ImplicitQuantificationLaws, which writes them out:
   here they are left out of every function that is applied. The two programs
   have the same ids, so that they are compared term by term. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

module Written = Test_ImplicitQuantificationLaws;

/* What each `f@<...>` that was left out was, by the id of `f`, which is now its
   instance. */
let leave_out = (e: Exp.t): (Exp.t, Id.Map.t(Id.t)) => {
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
          | Ap(direction, { term: TypAp(_), _ } as instance, arg) =>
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
          /* only what is applied says what its type arguments are */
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
   of a constructor it finds by another rule, and can be `?`. */
let found_in = (elaborated: Exp.t): Id.Map.t(list(Typ.t)) => {
  let found = ref(Id.Map.empty);
  let rec groups = (e: Exp.t): list(Typ.t) =>
    switch (e.term) {
    | TypAp(f, args) when ImplicitQuantification.is_implicit_typap(e) =>
      groups(f) @ [args]
    /* what they are applied to */
    | _ => []
    };
  let rec is_of_constructor = (e: Exp.t): bool =>
    switch (e.term) {
    | TypAp(f, _) => is_of_constructor(f)
    | Constructor(_) => true
    /* a value of another kind */
    | _ => false
    };
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (is_of_constructor(e) ? [] : groups(e)) {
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

let fresh_ids_change_nothing = p => {
  let { left_out, _ } = program_of(p);
  /* Both anew, as a term of several ids gets one, and an error is found by each. */
  let (map, _) = checked(Exp.replace_all_ids(left_out));
  let (map', _) = checked(Exp.replace_all_ids(left_out));
  same_marks(map, map')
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
      Id.to_string(of_(id))
      ++ " "
      ++ List.hd_exn(String.split(Mark.show(mark), ~on='('))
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
          | Some(Unsaid | InItself | NotReached)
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
    Written.law(
      ~quick=5,
      "no type argument depends on an id",
      ~ill=true,
      fresh_ids_change_nothing,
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
  ]),
);

open Language;
open Test_Statics_Kinds;
module E = Entries;

/* One graph of fields, one field to use. The same application is written
   folded, unfolded once at its actual argument, with both binders renamed,
   and under other types. Only the generator constructs these equalities. */
type sample = {
  graph: E.t,
  index: int,
  extra: (list(item), ty),
  outer: ty,
  bad: bool,
};

let draw = (~most, rs) => {
  open QCheck.Gen;
  let graph = E.gen(~circles=Gen.one_in(4, rs), ~most, rs);
  let index = int_bound(List.length(graph.entries) - 1, rs);
  let record = E.at(graph, Var("A"), Int);
  let form =
    oneof_list(
      Gen.[AliasName, Application, Member, Field, Extension, RecursiveEntry],
      rs,
    );
  {
    graph,
    index,
    extra: Gen.spell(form, 0, Entry(record, E.label(index)), rs),
    outer: Gen.recursive_entry(record, rs),
    bad: bool(rs),
  };
};

/* A witness, also a pattern that it matches, by following the generator's
   edges. Going to a sibling in a family grows its argument by one list.
   Any list, including one whose elements lead back here, admits []. */
let witness = ({ graph: { entries, family, _ }, index, _ }) => {
  let rec go = (i, arg) =>
    switch (List.nth_exn(entries, i)) {
    | Given => arg
    | Same(j) => go(j, family ? "[]" : arg)
    | Lists(js) =>
      List.map(js, ~f=_ => "[]")
      |> List.reduce_exn(~f=(a, b) => "(" ++ a ++ ", " ++ b ++ ")")
    };
  go(index, "42");
};

let programs = ({ graph, index, extra: (ds, extra), outer, bad } as sample) => {
  let folded = E.at(graph, Var("A"), Int);
  let unrolled = E.body(graph, Var("A"), Int);
  let body = E.body(graph, Var("R"), graph.family ? Var("u") : Int);
  let renamed =
    E.at(graph, Rec("R", graph.family ? Abs(["u"], body) : body), Int);
  let field = t => Entry(t, E.label(index));
  let def = E.definition(graph);
  /* Write every edge of the graph under a binder, or select it from
     another recursive type and then enter a binder. This changes the
     way into the next entry even on a circle without a witness. */
  let through = t =>
    Entry(
      Rec(
        "Via",
        Record([("item", Rec("U", t)), ("tail", List(Var("Via")))]),
      ),
      "item",
    );
  /* Passing an edge through a parameter and taking it back preserves the
     edge, including when it leads back to the entry being defined.
     Return it directly or via another recursive type that captures it. */
  let through_argument = give => {
    let pass = (name, i, t) =>
      Entry(Ap(Var(name), [Some(t)]), E.label(i));
    if (graph.family) {
      let i = List.length(graph.entries);
      let via = pass("A", i);
      let body = E.body(~via, graph, Var("A"), Var("t"));
      [
        Alias({
          name: "A",
          params: ["t"],
          def: Extend(body, Record([(E.label(i), give(Var("t")))])),
          kind: TypKind.arrows([Type], Type),
        }),
      ];
    } else {
      let relay =
        Alias({
          name: "Relay",
          params: ["u"],
          def:
            Record([
              (E.label(0), give(Var("u"))),
              ("tail", List(Ap(Var("Relay"), [Some(Var("u"))]))),
            ]),
          kind: TypKind.arrows([Type], Type),
        });
      [relay, E.definition(~via=pass("Relay", 0), graph)];
    };
  };
  let alias =
    Alias({
      name: "Alias",
      params: [],
      def: folded,
      kind: Type,
    });
  let circles = E.circles(graph);
  let use = (decls, box, typ) => {
    let prefix = String.concat(~sep=" ", List.map(decls, ~f=Print.item));
    let annotation = box ++ "(" ++ Print.typ(typ) ++ ")";
    let test =
      if (List.is_empty(circles)) {
        let v = witness(sample);
        "let x : "
        ++ annotation
        ++ " = Put("
        ++ (bad ? "false" : v)
        ++ ") in case x | Put(y) => case y | "
        ++ v
        ++ " => 1 | _ => 2 end end";
      } else {
        "fun (x : " ++ annotation ++ ") -> x";
      };
    "type Box(a) = + Put(a) in type B = Box in " ++ prefix ++ " " ++ test;
  };
  let members = E.module_items(graph);
  let member = E.at(graph, ModuleEntry("M", E.label(index)), Int);
  [
    use([def], "B", field(folded)),
    use([Module("M", members)], "Box", member),
    use([Module("M", List.rev(members))], "Box", member),
    use([def], "Box", field(unrolled)),
    use([], "B", field(renamed)),
    use([def, alias], "Box", field(Var("Alias"))),
    use([def], "B", field(outer)),
    use([def, ...ds], "Box", extra),
    use(
      [E.definition(~via=t => Rec("U", t), graph)],
      "Box",
      field(folded),
    ),
    use([E.definition(~via=through, graph)], "B", field(folded)),
    use(through_argument(Fn.id), "Box", field(folded)),
    use(through_argument(through), "B", field(folded)),
  ];
};

let cases = most =>
  QCheck.make(
    draw(~most),
    ~shrink=
      sample =>
        QCheck.Iter.map(
          graph =>
            {
              ...sample,
              graph,
            },
          E.shrink(sample.graph),
        ),
    ~print=sample => String.concat(~sep="\n", programs(sample)),
  );

let marks = Test_Statics_AlphaRenaming.errors_in;
let accepted = QuickAndSlow.aim(~minimum=1, "evaluated");
let rejected = QuickAndSlow.aim(~minimum=1, "wrong payload");
let circular = QuickAndSlow.aim(~minimum=1, "circular");
let growing = QuickAndSlow.aim(~minimum=1, "growing arguments");
let self = QuickAndSlow.aim(~minimum=1, "self references");
let mutual = QuickAndSlow.aim(~minimum=1, "mutual references");

/* Count direct edges in both directions, even below a list. */
let references = (graph: E.t, i) =>
  switch (List.nth_exn(graph.entries, i)) {
  | Given => []
  | Same(j) => [j]
  | Lists(js) => js
  };

/* Check both constructor uses. The pattern obtains its argument from
   the scrutinee and the expression from the expected type. */
let payloads = (src, m) =>
  Id.Map.fold(m, ~init=[], ~f=(~key as id, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoExp({
        user_term: { term: Constructor("Put", _), _ },
        syn_ty,
        ctx,
        _,
      })
    | InfoPat({
        user_term: { term: Constructor("Put", _), _ },
        syn_ty,
        ctx,
        _,
      })
        when Id.equal(id, Info.id_of(info)) =>
      switch (MatchedTyp.arrow(ctx, syn_ty)) {
      | Some((payload, _)) =>
        let typ = Typ.normalize(ctx, payload);
        if (Typ.has_unknown(typ) || Typ.has_unknown(Typ.head(ctx, payload))) {
          QCheck.Test.fail_reportf(
            "unknown payload at %s\n%s",
            Typ.pretty_print(payload),
            src,
          );
        };
        [typ, ...acc];
      | None => QCheck.Test.fail_reportf("Put has no argument\n%s", src)
      }
    /* Only the expression and pattern using Put are observations. */
    | _ => acc
    }
  );

let same_entry = ({ graph, index, bad, _ } as sample) => {
  let circles = E.circles(graph);
  let sound = List.is_empty(circles);
  QuickAndSlow.reach(sound ? bad ? rejected : accepted : circular);
  let points_back = j =>
    List.mem(references(graph, j), index, ~equal=Int.equal);
  if (sound && points_back(index)) {
    QuickAndSlow.reach(self);
  };
  if (sound
      && List.exists(references(graph, index), ~f=j =>
           j != index && points_back(j)
         )) {
    QuickAndSlow.reach(mutual);
  };
  if (graph.family
      && List.exists(
           graph.entries,
           ~f=
             fun
             | Same(_) => true
             | Given
             | Lists(_) => false,
         )) {
    QuickAndSlow.reach(growing);
  };
  let inspect = src => {
    let e = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
    let (m, elab) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);
    let errors = marks(m);
    let fail = what =>
      QCheck.Test.fail_reportf(
        "%s\n%s\n%s",
        what,
        src,
        String.concat(~sep=", ", errors),
      );
    if (!sound) {
      if (!one_mark_per_circle(graph, m)) {
        fail("expected one error on each circle");
      };
      /* A circle in a module is marked on a type definition and the
         same circle in a product at a projection. [one_mark_per_circle]
         has checked every location, kind and count. */
      let kinds =
        Id.Map.data(m)
        |> List.concat_map(~f=Info.marks_of)
        |> List.map(~f=Mark.Variants.to_name);
      (kinds, []);
    } else {
      let expected = bad ? ["Boolean literal: ExpectationMismatch"] : [];
      if (!List.equal(String.equal, expected, errors)) {
        fail(bad ? "expected a wrong payload" : "expected no errors");
      };
      let payloads = payloads(src, m);
      if (List.length(payloads) != 2) {
        fail("expected two uses of Put");
      };
      if (!bad) {
        let result =
          Test_Evaluator_Prelude.evaluate(elab) |> QCheck_Util.show_core_exp;
        if (!String.equal(result, "1")) {
          fail("expected 1, got " ++ result);
        };
      };
      (errors, payloads);
    };
  };
  /* Always compare the tuple and the module. Rotate the other spellings
     in quick runs. */
  let ways = programs(sample);
  let more =
    QuickAndSlow.share(
      ~quick=1,
      ~key=List.hd_exn(ways),
      List.drop(ways, 2),
    );
  let results = List.map(List.take(ways, 2) @ more, ~f=inspect);
  let (errors, _) = List.hd_exn(results);
  List.for_all(results, ~f=((other, _)) =>
    List.equal(String.equal, errors, other)
  )
  && (
    switch (List.concat_map(results, ~f=snd)) {
    | [] => !sound
    | [t, ...rest] =>
      List.for_all(rest, ~f=other =>
        Typ.equal_up_to_aliases(Ctx.empty, t, other)
        || QCheck.Test.fail_reportf(
             "different payloads\n%s\n%s",
             Typ.pretty_print(t),
             Typ.pretty_print(other),
           )
      )
    }
  );
};

/* An extra field always uses the parameter. It matters to the selected
   field precisely if there is a path to a use. Wrapping the argument in
   another list at every edge makes unrolling until it repeats impossible.
   A second record leaves out the extra field and renames both binders. */
let arguments_program = ((graph: E.t, index)) => {
  let at = arg => "A(" ++ arg ++ ").." ++ E.label(index);
  let shorter = {
    ...graph,
    entries: List.drop_last_exn(graph.entries),
  };
  let body = E.body(~grow=true, shorter, Var("R"), Var("u"));
  let other = E.at(shorter, Rec("R", Abs(["u"], body)), Int);
  Print.item(E.definition(~grow=true, graph))
  ++ " let x : ("
  ++ Print.commas(List.map(["Int", "Bool", "?"], ~f=at))
  ++ ", "
  ++ Print.typ(Entry(other, E.label(index)))
  ++ ") = ? in 0";
};
let arguments = most => {
  let gen = rs => {
    let graph = E.gen(~circles=false, ~most, rs);
    let index = QCheck.Gen.int_bound(List.length(graph.entries) - 1, rs);
    (
      {
        ...graph,
        family: true,
        entries: graph.entries @ [Given],
      },
      index,
    );
  };
  QCheck.make(gen, ~print=arguments_program, ~shrink=((graph, index)) =>
    QCheck.Iter.map(graph => (graph, index), E.shrink(graph))
  );
};

let used = QuickAndSlow.aim(~minimum=1, "parameter used");
let unused = QuickAndSlow.aim(~minimum=1, "parameter unused");
let uses_argument = ((graph: E.t, index) as case) => {
  let rec reaches = (seen, i) =>
    !List.mem(seen, i, ~equal=Int.equal)
    && (
      switch (List.nth_exn(graph.entries, i)) {
      | Given => true
      | Same(_)
      | Lists(_) =>
        List.exists(references(graph, i), ~f=reaches([i, ...seen]))
      }
    );
  let matters = reaches([], index);
  QuickAndSlow.reach(matters ? used : unused);
  let (ctx, ty) =
    Test_Statics_TypeLoops.annotation(arguments_program(case));
  switch (Typ.written_term(Typ.head(ctx, ty))) {
  | Prod([Unlabeled(a), Unlabeled(b), Unlabeled(h), Unlabeled(other)]) =>
    Typ.equal_up_to_aliases(ctx, a, other)
    && Typ.equal_up_to_aliases(ctx, other, a)
    && Bool.equal(Typ.equal_up_to_aliases(ctx, a, b), !matters)
    && Bool.equal(Typ.is_consistent(ctx, a, b), !matters)
    && Bool.equal(Typ.equal_up_to_aliases(ctx, a, h), !matters)
    && Typ.is_consistent(ctx, a, h)
  /* The test writes exactly these four fields. */
  | _ => QCheck.Test.fail_report("expected four uses")
  };
};

/* The anonymous field of an extension has no label to project. A mismatch
   there, or after meeting the extension with another tuple, should print
   just what it would after writing the tuple out. */
let extended = ((graph: E.t, index, first, meet)) => {
  let at = E.at(graph, Var("A"));
  let body = arg =>
    Extend(
      Tuple(Entry(at(arg), E.label(index)), Int),
      E.body(graph, Var("A"), arg),
    );
  let decl =
    Print.decl({
      name: "A",
      params: graph.family ? ["t"] : [],
      def: body(graph.family ? Var("t") : Int),
      kind: graph.family ? TypKind.arrows([Type], Type) : Type,
    });
  let beside = (fields, extra) =>
    Print.commas(first ? fields @ [extra] : [extra, ...fields]);
  let blank = (value, hole) => {
    let named = label => label ++ " = " ++ hole;
    let fields = List.mapi(graph.entries, ~f=(i, _) => named(E.label(i)));
    beside([value, hole, ...fields], named("extra"));
  };
  let program = t => {
    let extra = Record([("extra", Int)]);
    let typ = Print.typ(first ? Extend(t, extra) : Extend(extra, t));
    if (meet) {
      decl
      ++ " in let p : "
      ++ typ
      ++ " = ? in let q : ("
      ++ blank("?", "?")
      ++ ") = ? in let ("
      ++ blank("u", "_")
      ++ ") = if true then p else q in let _ : Bool = u in 0";
    } else {
      let markers = List.map(graph.entries, ~f=_ => "?");
      decl
      ++ " in let x : "
      ++ typ
      ++ " = ("
      ++ beside(["true", "1", ...markers], "0")
      ++ ") in x";
    };
  };
  (program(at(Int)), program(body(Int)));
};

let extensions = most => {
  let gen = rs => {
    let graph = E.gen(~circles=false, ~most, rs);
    (
      graph,
      QCheck.Gen.int_bound(List.length(graph.entries) - 1, rs),
      QCheck.Gen.bool(rs),
      QCheck.Gen.bool(rs),
    );
  };
  QCheck.make(
    gen,
    ~print=
      sample => {
        let (one, other) = extended(sample);
        one ++ "\n" ++ other;
      },
    ~shrink=
      ((graph, i, first, meet)) =>
        QCheck.Iter.map(g => (g, i, first, meet), E.shrink(graph)),
  );
};

/* The one error of each program is of the same kind, at the same term, and between
   the same types. A message calls a type as the program does, so it can say
   `Int` of the one and `A(Int)..x1` of the other. */
let same_error = ((_, _, _, meet) as sample) => {
  let expected_mark =
    meet
      ? "Variable reference: ExpectationMismatch"
      : "Boolean literal: ExpectationMismatch";
  let types = src => {
    let m =
      Test_Statics_Prelude.statics(
        Test_Statics_ParameterizedTypes.parse_menhir_exp(src),
      );
    switch (marks(m), Haz3lcore.ErrorPrint.all(m)) {
    | ([mark], [_]) when String.equal(mark, expected_mark) => ()
    /* Only the single expected mismatch should be reported. */
    | _ => QCheck.Test.fail_reportf("expected one mismatch in %s", src)
    };
    Id.Map.data(m)
    |> List.filter_map(~f=(info: Info.t) =>
         switch (info) {
         | InfoExp({
             user_term: { term: Var("u") | Atom(Bool(_)), _ },
             ctx,
             ana,
             elab_syn_ty,
             _,
           }) =>
           Some(
             List.map([ana, elab_syn_ty], ~f=ty =>
               Typ.pretty_print(Typ.normalize(ctx, ty))
             ),
           )
         /* The error is at no other term. */
         | _ => None
         }
       );
  };
  let (one, other) = extended(sample);
  let sorted = types =>
    List.sort(types, ~compare=List.compare(String.compare))
    |> List.map(~f=String.concat(~sep=" / "))
    |> String.concat(~sep=", ");
  let (a, b) = (sorted(types(one)), sorted(types(other)));
  String.equal(a, b) || QCheck.Test.fail_reportf("%s\n%s", a, b);
};

let tests = (
  "Statics.EntrySpellings",
  QuickAndSlow.law(
    ~quick=1,
    ~count=250,
    ~aims=[accepted, rejected, circular, growing, self, mutual],
    "spelling_an_entry_preserves_its_type_errors_and_result",
    cases(3),
    ~slow_cases=cases(7),
    same_entry,
  )
  @ QuickAndSlow.law(
      ~quick=8,
      ~count=250,
      ~aims=[used, unused],
      "the_argument_matters_iff_the_entry_reaches_a_use",
      arguments(3),
      ~slow_cases=arguments(7),
      uses_argument,
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=150,
      "an_unlabeled_field_in_an_extension_keeps_its_diagnostic",
      extensions(3),
      ~slow_cases=extensions(7),
      same_error,
    ),
);

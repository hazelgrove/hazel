/* Coverage of the slicing tests: corpus buckets (C1), slicer rules invoked (C2), rules the tests depend on (C3). */
open Language;
module P = Slicing_Harness;
module Q = Slicing_Queries;

let cover_min = P.cover_min;

let excluded = [
  "Projector",
  "Closure",
  "Dynamic error hole",
  "Livelit",
  "Theorem",
  "Proof",
  "Forall",
  "Derivation",
  "Synthetic type",
  "Internal type",
  "Built-in Function",
  "Invalid module",
  "Broken module",
  "Broken label",
];

let form = (c: Cls.t): option(string) =>
  switch (c) {
  | Exp(BinOp(_)) => Some("binary operator")
  | Exp(UnOp(_)) => Some("unary operator")
  | Exp(Atom(_)) => Some("literal")
  | Pat(Atom(_)) => Some("literal pattern")
  | Exp(_)
  | Pat(_)
  | Typ(_)
  | TPat(_)
  | Mod(_)
  | Sig(_)
  | Label(_) =>
    let s = Cls.show(c);
    List.exists(excluded, ~f=x => String.is_substring(s, ~substring=x))
      ? None : Some(s);
  | _ => None
  };

let form_of_info = (i: Info.t): option(string) =>
  switch (i) {
  | InfoExp({ user_term: { term: Parens(_), _ }, _ }) =>
    Some("Parenthesized expression")
  | InfoTPat({ user_term: { term: Parens(_), _ }, _ }) =>
    Some("Parenthesized type pattern")
  | _ => form(Info.cls_of(i))
  };

let forms: list(string) =
  List.filter_map(Cls.all, ~f=form)
  |> List.dedup_and_sort(~compare=String.compare);

let up = (p: P.prog, from: Id.t): list(Id.t) =>
  switch (Id.Map.find(p.sm.map, from)) {
  | None => [from]
  | Some(info) => [
      from,
      ...List.filter(Info.ancestors_of(info), ~f=a => !Id.equal(a, from)),
    ]
  };

let chain = (p: P.prog, from: Id.t, upto: Id.t): list(Info.t) => {
  let b = up(p, upto);
  let shared = id => List.mem(b, id, ~equal=Id.equal);
  let rec take =
    fun
    | [] => []
    | [x, ...rest] => shared(x) ? [x] : [x, ...take(rest)];
  let a = take(up(p, from));
  let rec until = l =>
    fun
    | [] => []
    | [x, ...rest] => Id.equal(x, l) ? [] : [x, ...until(l, rest)];
  let b' =
    switch (List.last(a)) {
    | Some(l) when shared(l) => until(l, b)
    | _ => []
    };
  a @ b' |> List.filter_map(~f=Id.Map.find(p.sm.map));
};

let user_ids = P.table();

let full_slices = P.table();

let full_slice = (p: P.prog, c: P.check) =>
  P.memo(full_slices, c.probe, () => P.slice_at(p, Full, c.probe));

let reached = (p: P.prog, c: P.check): list(Info.t) => {
  let s = full_slice(p, c);
  let written =
    switch (Stdlib.Hashtbl.find_opt(user_ids, p.root)) {
    | Some(ids) => ids
    | None =>
      let ids = SliceMap.present_ids(p.e);
      Stdlib.Hashtbl.replace(user_ids, p.root, ids);
      ids;
    };
  let parent_present = info =>
    switch (
      List.find(Info.ancestors_of(info), ~f=a =>
        !Id.equal(a, Info.id_of(info)) && Id.Set.mem(written, a)
      )
    ) {
    | Some(a) =>
      Id.Set.mem(s.present, a)
      || Option.exists(Id.Map.find(p.sm.map, a), ~f=i =>
           Id.Set.mem(s.present, Info.id_of(i))
         )
    | None => true
    };
  Id.Map.fold(p.sm.map, ~init=[], ~f=(~key, ~data, acc) =>
    Id.equal(key, Info.id_of(data))
    && (Id.Set.mem(s.present, key) || parent_present(data))
      ? [data, ...acc] : acc
  );
};

let on_paths = (p: P.prog, c: P.check): list(Info.t) =>
  (
    switch (c.focus) {
    | Some(f) =>
      List.concat_map(f.sources, ~f=((src, _)) => chain(p, src, f.at))
    | None => Id.Map.find(p.sm.map, c.probe.id) |> Option.to_list
    }
  )
  @ reached(p, c);

let is_builtin_use = (i: Info.t) =>
  switch (i) {
  | InfoExp({ user_term: { term: Var(name), _ }, ctx, _ }) =>
    switch (Ctx.lookup_var(ctx, name)) {
    | Some(entry) => Id.equal(entry.id, Id.invalid)
    | None => false
    }
  | _ => false
  };

type path = {
  infos: list(Info.t),
  names: Stdlib.Hashtbl.t(string, unit),
};

let form_memo = P.table();

let path_of = (infos: list(Info.t)): path => {
  let names = Stdlib.Hashtbl.create(64);
  List.iter(
    infos,
    ~f=i => {
      let id = Info.id_of(i);
      let f =
        switch (Stdlib.Hashtbl.find_opt(form_memo, id)) {
        | Some(f) => f
        | None =>
          let f = form_of_info(i);
          Stdlib.Hashtbl.replace(form_memo, id, f);
          f;
        };
      Option.iter(f, ~f=n => Stdlib.Hashtbl.replace(names, n, ()));
    },
  );
  {
    infos,
    names,
  };
};

let has_cls = (path: path, name) => Stdlib.Hashtbl.mem(path.names, name);

let is_ill = (p: P.prog, c: P.check) =>
  switch (p.truth, c.focus) {
  | (Some({ ill: Some(i), _ }), Some(f)) => Id.equal(i.at, f.at)
  | _ => false
  };

let on_exp = (f: Info.exp => bool, _: P.prog, _: P.check, path: path) =>
  List.exists(
    path.infos,
    ~f=
      fun
      | Info.InfoExp(i) => f(i)
      | _ => false,
  );

let on_term = (f: Exp.term => bool) => on_exp(i => f(i.user_term.term));

let on_ana = (f: Info.exp => bool) =>
  on_exp(i => !Slicer.is_unknown(i.ana) && f(i));

let entry_names = (es: list(TupleEntry.t('e))) =>
  List.filter_map(es, ~f=TupleEntry.known_label_name);

let rec occurrences = (x: TyVar.t, ty: Typ.t): int =>
  switch (ty.term) {
  | Var(y) => TyVar.equal(x, y) ? 1 : 0
  | Rec(tp, _)
  | Poly(tp, _)
  | TypAbs(tp, _) when List.mem(TPat.tyvars_of(tp), x, ~equal=TyVar.equal) => 0
  | _ => List.sum((module Int), TypWalk.parts(ty), ~f=occurrences(x))
  };

let type_applications = (n: int => bool, p: P.prog, _: P.check, path: path) =>
  List.exists(
    path.infos,
    ~f=
      fun
      | Info.InfoExp({ user_term: { term: TypAp(f, _), _ }, _ }) =>
        switch (Id.Map.find(p.sm.map, Exp.rep_id(f))) {
        | Some(InfoExp({ elab_syn_ty, ctx, _ })) =>
          switch (MatchedTyp.head(ctx, elab_syn_ty).term) {
          | Poly(tp, body) =>
            List.exists(TPat.tyvars_of(tp), ~f=x => n(occurrences(x, body)))
          | _ => false
          }
        | _ => false
        }
      | _ => false,
  );

let recursive_through_tuple =
    (~annotated: bool, p: P.prog, _: P.check, path: path) => {
  let annotates = (pat: Pat.t) =>
    switch (Pat.term_of(Pat.strip_wrappers(pat))) {
    | Asc(_) => true
    | _ => false
    };
  let recursions = SliceMap.joint_recursions(p.sm.map);
  List.exists(path.infos, ~f=info =>
    Id.Map.mem(recursions, Info.id_of(info))
    && List.exists(Info.ancestors_of(info), ~f=a =>
         switch (Id.Map.find(p.sm.map, a)) {
         | Some(InfoExp({ user_term: { term: Let(pat, _, _), _ }, _ })) =>
           Bool.equal(annotates(pat), annotated)
         | _ => false
         }
       )
  );
};

let recursive_arm_first = (p: P.prog, _: P.check, path: path) => {
  let definitions = SliceMap.unannotated_definitions(p.sm.map);
  List.exists(path.infos, ~f=info =>
    switch (info) {
    | Info.InfoExp({ user_term: { term: If(_, a, _), _ }, _ }) =>
      SliceMap.rests_on_itself(
        p.sm.map,
        definitions,
        ~case=Info.id_of(info),
        Exp.rep_id(a),
      )
    | _ => false
    }
  );
};

let recursive_use = (~annotated: bool, p: P.prog, _: P.check, path: path) =>
  List.exists(
    path.infos,
    ~f=
      fun
      | Info.InfoExp({ user_term: { term: Var(x), _ }, ctx, _ } as i) =>
        switch (Ctx.lookup_var(ctx, x)) {
        | None => false
        | Some(entry) =>
          List.exists(i.ancestors, ~f=a =>
            switch (Id.Map.find(p.sm.map, a)) {
            | Some(
                InfoExp({ user_term: { term: Let(pat, def, _), _ }, _ }),
              ) =>
              let has_annotation =
                switch (Pat.term_of(Pat.strip_wrappers(pat))) {
                | Asc(_) => true
                | _ => false
                };
              let binder =
                Pat.rep_id(Pat.strip_wrappers(Pat.unannotated(pat)));
              Bool.equal(annotated, has_annotation)
              && Id.equal(entry.id, binder)
              && List.mem(i.ancestors, Exp.rep_id(def), ~equal=Id.equal);
            | _ => false
            }
          )
        }
      | _ => false,
  );

let informative = (p: P.prog, ids: list(Id.t)): list(Typ.t) =>
  List.filter_map(ids, ~f=id =>
    P.syn(p.sm, id) |> Option.map(~f=TypGap.known)
  )
  |> List.filter(~f=t => !TypGap.is_gap(t));

let joins =
    (
      parts: Exp.term => option(list(Exp.t)),
      p: P.prog,
      _: P.check,
      path: path,
    ) =>
  List.exists(
    path.infos,
    ~f=
      fun
      | Info.InfoExp({ user_term, _ }) =>
        parts(user_term.term)
        |> Option.exists(~f=es =>
             List.length(informative(p, List.map(es, ~f=Exp.rep_id))) >= 2
           )
      | _ => false,
  );

let arms: Exp.term => option(list(Exp.t)) =
  fun
  | Match(_, rules) => Some(List.map(rules, ~f=snd))
  | If(_, a, b) => Some([a, b])
  | _ => None;

let arm_pairs =
    (
      relation: (Ctx.t, Typ.t, Typ.t) => bool,
      p: P.prog,
      c: P.check,
      path: path,
    ) =>
  !TypGap.is_gap(TypSlice.typ(c.probe.query))
  && List.exists(
       path.infos,
       ~f=
         fun
         | Info.InfoExp({ user_term, ctx, _ }) =>
           switch (arms(user_term.term)) {
           | Some(es) =>
             switch (informative(p, List.map(es, ~f=Exp.rep_id))) {
             | [a, b, ..._] => relation(ctx, a, b)
             | _ => false
             }
           | None => false
           }
         | _ => false,
     );

let rec depth = (p: Pat.t): int => {
  let deepest = ps =>
    1
    + (
      List.map(ps, ~f=depth)
      |> List.max_elt(~compare=Int.compare)
      |> Option.value(~default=0)
    );
  switch (Pat.term_of(p)) {
  | Parens(p)
  | Asc(p, _) => depth(p)
  | Tuple(es) => deepest(List.map(es, ~f=TupleEntry.value))
  | ListLit(ps) => deepest(ps)
  | Cons(a, b)
  | Ap(a, b) => deepest([a, b])
  | _ => 0
  };
};

let patterns: Exp.term => list(Pat.t) =
  fun
  | Match(_, rules) => List.map(rules, ~f=fst)
  | Let(p, _, _)
  | Fun(p, _, _, _) => [p]
  | _ => [];

let variables_demanded = (p: P.prog, c: P.check, path: path) =>
  List.exists(
    path.infos,
    ~f=
      fun
      | Info.InfoExp({ user_term, _ }) =>
        List.exists(
          patterns(user_term.term),
          ~f=pat => {
            let present = full_slice(p, c).present;
            List.count(Pat.bindings(pat), ~f=(b: Binding.t) =>
              Id.Set.mem(present, b.id)
            )
            >= 2;
          },
        )
      | _ => false,
  );

let implicit = (is: Info.t => bool, p: P.prog, c: P.check, path: path) => {
  let ids = Id.Set.of_list(List.map(path.infos, ~f=Info.id_of));
  ignore(c);
  Id.Map.exists(p.sm.map, ~f=info =>
    is(info)
    && List.exists(Info.all_ancestors_of(info), ~f=Id.Set.mem(ids))
  );
};

let head = (i: Info.exp): Typ.t => MatchedTyp.head(i.ctx, i.ana);

let situations: list((string, (P.prog, P.check, path) => bool)) = [
  (
    "implicit quantifier of an annotation or header",
    implicit(
      fun
      | InfoTPat({ user_term, _ }) =>
        ImplicitQuantification.is_implicit_tpat(user_term)
      | _ => false,
    ),
  ),
  (
    "omitted typfun",
    on_ana(i =>
      switch (head(i).term, i.user_term.term) {
      | (Poly(_), Fun(_)) => true
      | _ => false
      }
    ),
  ),
  (
    "several type arguments",
    on_term(
      fun
      | TypAp(_, t) => List.length(TypDeferral.slots(t)) > 1
      | _ => false,
    ),
  ),
  (
    "deferred type argument",
    (_, _, path) =>
      List.exists(
        path.infos,
        ~f=
          fun
          | Info.InfoTyp({ user_term: { term: TypParamAp(_, arg), _ }, _ }) =>
            TypDeferral.has_deferral(arg)
          | _ => false,
      ),
  ),
  (
    "named partial application",
    on_term(
      fun
      | DeferredAp(_, args) => !List.is_empty(entry_names(args))
      | _ => false,
    ),
  ),
  (
    "positional partial application",
    on_term(
      fun
      | DeferredAp(_, args) => List.is_empty(entry_names(args))
      | _ => false,
    ),
  ),
  (
    "list pattern item typed by its neighbour and from outside",
    (_, _, path) =>
      List.exists(
        path.infos,
        ~f=
          fun
          | Info.InfoPat({
              user_term: { term: ListLit(ps), _ },
              ana,
              ctx,
              _,
            }) => {
              let typed = (p: Pat.t) =>
                switch (Pat.term_of(Pat.strip_wrappers(p))) {
                | Var(_)
                | Wild
                | EmptyHole => false
                | _ => true
                };
              List.exists(ps, ~f=typed)
              && !List.for_all(ps, ~f=typed)
              && !Slicer.is_unknown(MatchedTyp.list_tolerant(ctx, ana));
            }
          | _ => false,
      ),
  ),
  (
    "signature members in another order",
    on_ana(i =>
      switch (i.user_term.term) {
      | Module(items) =>
        let written =
          List.map(
            ModuleHelpers.value_exports(items),
            ~f=(e: ModuleHelpers.value_export) =>
            e.name
          );
        let expected =
          Slicer.labels(head(i))
          |> List.filter(~f=List.mem(written, _, ~equal=String.equal));
        !
          List.equal(
            String.equal,
            expected,
            List.filter(
              written,
              ~f=List.mem(expected, _, ~equal=String.equal),
            ),
          );
      | _ => false
      }
    ),
  ),
  (
    "signature line of unknown type",
    (_, _, path) =>
      List.exists(
        path.infos,
        ~f=
          fun
          | Info.InfoExp({ user_term: { term: Module(_), _ }, ctx, ana, _ }) =>
            List.exists(TypGap.entries(MatchedTyp.head(ctx, ana)), ~f=e =>
              Slicer.labelled(e) && Slicer.is_unknown(TupleEntry.value(e))
            )
          | _ => false,
      ),
  ),
  ("recursive use, annotated", recursive_use(~annotated=true)),
  ("recursive use, not annotated", recursive_use(~annotated=false)),
  (
    "recursive use through a tuple, annotated",
    recursive_through_tuple(~annotated=true),
  ),
  (
    "recursive use through a tuple, not annotated",
    recursive_through_tuple(~annotated=false),
  ),
  ("recursive branch before the others", recursive_arm_first),
  ("type variable that occurs nowhere", type_applications(n => n == 0)),
  ("type variable that occurs once", type_applications(n => n == 1)),
  ("type variable that occurs often", type_applications(n => n >= 2)),
  (
    "labels in another order",
    on_ana(i =>
      switch (i.user_term.term) {
      | Tuple(es) =>
        let written = entry_names(es);
        let expected = Slicer.labels(head(i));
        List.length(written) >= 2
        && List.length(written) == List.length(expected)
        && !List.equal(String.equal, written, expected);
      | _ => false
      }
    ),
  ),
  (
    "label put around a value",
    (p, _, path) =>
      List.exists(path.infos, ~f=i =>
        SliceMap.given_label(p.sm.map, Info.id_of(i))
      ),
  ),
  (
    "label inferred in a tuple",
    on_exp(i =>
      switch (i.label_inference) {
      | Some(MultiLabelInference(_)) => true
      | _ => false
      }
    ),
  ),
  (
    "explicit absence of a label",
    on_term(
      fun
      | Tuple(es) => List.exists(es, ~f=TupleEntry.is_explicit_nonlabel)
      | _ => false,
    ),
  ),
  (
    "hole typed by its context",
    on_ana(i =>
      switch (i.user_term.term) {
      | EmptyHole => !Slicer.is_unknown(i.elab_syn_ty)
      | _ => false
      }
    ),
  ),
  (
    "arms that overlap",
    arm_pairs((ctx, a, b) => !TypGap.is_gap(TypGap.slice_meet(ctx, a, b))),
  ),
  (
    "arms that each add a part",
    arm_pairs((ctx, a, b) =>
      !TypGap.leq(ctx, a, b) && !TypGap.leq(ctx, b, a)
    ),
  ),
  (
    "cons of two known parts",
    joins(
      fun
      | Cons(a, b, _) => Some([a, b])
      | _ => None,
    ),
  ),
  (
    "concat of two known parts",
    joins(
      fun
      | ListConcat(a, b, _) => Some([a, b])
      | _ => None,
    ),
  ),
  (
    "nested pattern",
    on_term(t => List.exists(patterns(t), ~f=p => depth(p) >= 2)),
  ),
  ("pattern with two demanded variables", variables_demanded),
  (
    "function sugar",
    on_term(
      fun
      | Let(p, _, _) => Option.is_some(FunctionSugar.detect(p))
      | _ => false,
    ),
  ),
  (
    "constructor of a parameterised type",
    on_exp(i =>
      switch (i.user_term.term) {
      | Constructor(_) =>
        switch (
          Ctx.result_head_name_of(i.elab_syn_ty)
          |> Option.bind(~f=Ctx.lookup_alias(i.ctx))
          |> Option.map(~f=t => TypGap.unparen(t).term)
        ) {
        | Some(TypAbs(_) | Rec(_, { term: TypAbs(_), _ })) => true
        | _ => false
        }
      | _ => false
      }
    ),
  ),
];

let type_form = (ty: Typ.t): option(string) =>
  switch (TypGap.unparen(ty).term) {
  | Atom(_) => Some("base")
  | Arrow(_) => Some("function")
  | Prod([]) => Some("unit")
  | Prod(_) =>
    Some(
      List.exists(TypGap.entries(ty), ~f=e =>
        Option.is_some(TypGap.entry_name(e))
      )
        ? "labelled tuple" : "tuple",
    )
  | List(_) => Some("list")
  | Sum(_) => Some("sum")
  | Rec(_) => Some("recursive")
  | Poly(_) => Some("quantified")
  | Var(_) => Some("name")
  | TypParamAp(_) => Some("applied name")
  | Unknown(_) => Some("unknown")
  | _ => None
  };

let holding = [
  "function",
  "labelled tuple",
  "tuple",
  "list",
  "sum",
  "recursive",
  "quantified",
  "applied name",
];

let held = [
  "base",
  "unit",
  "function",
  "labelled tuple",
  "tuple",
  "list",
  "quantified",
  "name",
  "applied name",
  "unknown",
];

let nested_forms = (ctx: Ctx.t, whole: Typ.t): list(string) => {
  let found = String.Hash_set.create();
  let rec go = (~unfoldings, ty: Typ.t) => {
    let ty = TypGap.unparen(ty);
    List.iter(
      TypGap.children(ty),
      ~f=child => {
        Option.iter(
          Option.both(type_form(ty), type_form(child)),
          ~f=((outer, inner)) =>
          Hash_set.add(found, inner ++ " in " ++ outer)
        );
        go(~unfoldings, child);
      },
    );
    switch (ty.term) {
    | Var(_)
    | TypParamAp(_) when unfoldings > 0 =>
      go(~unfoldings=unfoldings - 1, Typ.weak_head_normalize(ctx, ty))
    | _ => ()
    };
  };
  go(~unfoldings=2, whole);
  Hash_set.to_list(found);
};

let type_buckets = {
  let unusual = [
    ("sum", "applied name"),
    ("recursive", "base"),
    ("recursive", "unit"),
    ("recursive", "function"),
    ("recursive", "labelled tuple"),
    ("recursive", "tuple"),
    ("recursive", "list"),
    ("recursive", "quantified"),
    ("recursive", "name"),
    ("recursive", "applied name"),
    ("recursive", "unknown"),
  ];
  List.concat_map(holding, ~f=outer =>
    List.filter_map(held, ~f=inner =>
      List.mem(unusual, (outer, inner), ~equal=Poly.equal)
        ? None : Some("type " ++ inner ++ " in " ++ outer)
    )
  )
  @ ["type sum in recursive"];
};

let rec bare = (p: Pat.t): Pat.t =>
  switch (Pat.term_of(p)) {
  | Parens(p)
  | Projector(_, p) => bare(p)
  | _ => p
  };

let entry_values = (es: list(TupleEntry.t(Pat.t))) =>
  List.map(es, ~f=TupleEntry.value);

let pattern_form = (p: Pat.t): option((string, list(Pat.t))) =>
  switch (Pat.term_of(bare(p))) {
  | Var(_) => Some(("variable", []))
  | Wild => Some(("wildcard", []))
  | EmptyHole => Some(("hole", []))
  | Atom(Int(_)) => Some(("integer", []))
  | Atom(Float(_)) => Some(("float", []))
  | Atom(Bool(_)) => Some(("boolean", []))
  | Atom(String(_)) => Some(("string", []))
  | Constructor(_) => Some(("constructor", []))
  | Ap(_, arg) => Some(("applied constructor", [arg]))
  | Tuple(es) =>
    Some((
      List.exists(es, ~f=e => Option.is_some(TupleEntry.known_label_name(e)))
        ? "labelled tuple" : "tuple",
      entry_values(es),
    ))
  | ListLit(ps) => Some(("list", ps))
  | Cons(a, b) => Some(("cons", [a, b]))
  | Asc(p, _) => Some(("annotated", [p]))
  | _ => None
  };

let always_matches = [
  "variable",
  "wildcard",
  "hole",
  "tuple",
  "labelled tuple",
  "annotated",
];

let sometimes_matches = [
  "integer",
  "float",
  "boolean",
  "string",
  "constructor",
  "applied constructor",
  "list",
  "cons",
];

let pattern_forms = always_matches @ sometimes_matches;

let pattern_buckets =
  List.concat_map(["a function", "a let"], ~f=place =>
    List.map(always_matches, ~f=form => "pattern " ++ form ++ " of " ++ place)
  )
  @ List.map(pattern_forms, ~f=form => "pattern " ++ form ++ " of a case")
  @ List.concat_map(
      [
        "tuple",
        "labelled tuple",
        "annotated",
        "applied constructor",
        "list",
        "cons",
      ],
      ~f=outer =>
      List.map(pattern_forms, ~f=form => "pattern " ++ form ++ " in " ++ outer)
    );

let patterns_in = (p: P.prog): list(string) => {
  let rec go = (place, pat) =>
    switch (pattern_form(pat)) {
    | None => []
    | Some((form, parts)) => [
        "pattern " ++ form ++ place,
        ...List.concat_map(parts, ~f=go(" in " ++ form)),
      ]
    };
  Id.Map.fold(p.sm.map, ~init=[], ~f=(~key, ~data, acc) =>
    switch (data) {
    | InfoExp({ user_term, _ }) when Id.equal(key, Exp.rep_id(user_term)) =>
      (
        switch (user_term.term) {
        | Fun(p, _, _, _) => go(" of a function", p)
        | Let(p, _, _) => go(" of a let", p)
        | Match(_, rules) =>
          List.concat_map(rules, ~f=((p, _)) => go(" of a case", p))
        | _ => []
        }
      )
      @ acc
    | _ => acc
    }
  );
};

let buckets: list((string, (P.prog, P.check, path) => bool)) =
  List.map(forms, ~f=name =>
    ("form " ++ name, (_, _, path) => has_cls(path, name))
  )
  @ situations
  @ [
    ("alias query", (_, c: P.check, _) => Poly.equal(c.family, Q.Alias)),
    ("rec unrolling", (_, c: P.check, _) => Poly.equal(c.family, Q.Unroll)),
    (
      "joined sources",
      (_, c: P.check, _) =>
        Poly.equal(c.family, Q.Source)
        && Option.value_map(c.focus, ~default=false, ~f=f =>
             List.length(f.sources) >= 2
           ),
    ),
    ("case split", (_, _, path) => has_cls(path, "Case expression")),
    ("if join", (_, _, path) => has_cls(path, "If expression")),
    ("list join", (_, _, path) => has_cls(path, "List literal")),
    ("type application", (_, _, path) => has_cls(path, "Type application")),
    ("module member", (_, _, path) => has_cls(path, "Dot operator")),
    ("labels", (_, _, path) => has_cls(path, "Label")),
    (
      "builtin use",
      (_, _, path) => List.exists(path.infos, ~f=is_builtin_use),
    ),
    ("ill-typed", (p, c: P.check, _) => is_ill(p, c)),
  ]
  @ List.map(TypedGen.injected_kinds, ~f=kind =>
      (
        "ill-typed " ++ kind,
        (p: P.prog, c: P.check, _) =>
          is_ill(p, c)
          && Option.value_map(p.truth, ~default=false, ~f=t =>
               List.mem(t.features, "inject:" ++ kind, ~equal=String.equal)
             ),
      )
    );

let checks_per_program = TypedGen.env_int("SLICING_COVER_CHECKS", 12);

let bucket_names = List.map(buckets, ~f=fst) @ type_buckets @ pattern_buckets;

let c1 =
  Alcotest.test_case(
    "C1 every slicing bucket is reached",
    `Slow,
    () => {
      let counts = Stdlib.Hashtbl.create(64);
      let generated = Stdlib.Hashtbl.create(64);
      let bump = (tbl, name) =>
        Stdlib.Hashtbl.replace(
          tbl,
          name,
          1 + Option.value(Stdlib.Hashtbl.find_opt(tbl, name), ~default=0),
        );
      let count = (tbl, name) =>
        Option.value(Stdlib.Hashtbl.find_opt(tbl, name), ~default=0);
      let under = (least, tbl) =>
        List.filter(bucket_names, ~f=name => count(tbl, name) < least);
      let use = ref(P.no_usage);
      let patterns = ref(0);
      let features = String.Hash_set.create();
      let unseen = () =>
        List.filter(TypedGen.all_features, ~f=f =>
          !Hash_set.mem(features, f)
        );
      let classify = (p: P.prog) => {
        let (ill, rest) = List.partition_tf(P.checks(p), ~f=is_ill(p));
        List.iter(
          ill
          @ Test_Joint.in_turn(~cap=checks_per_program, TypedGen.seed, rest),
          ~f=c => {
            let key = JointLive.key(c.probe);
            nested_forms(
              SliceMap.ctx_at(p.sm, c.probe.id),
              TypSlice.typ(JointLive.whole(p.sm, key)),
            )
            |> List.iter(~f=nested => {
                 bump(counts, "type " ++ nested);
                 if (Option.is_some(p.truth)) {
                   bump(generated, "type " ++ nested);
                 };
               });
            let path = path_of(on_paths(p, c));
            List.iter(buckets, ~f=((name, f)) =>
              if (f(p, c, path)) {
                bump(counts, name);
                if (Option.is_some(p.truth)) {
                  bump(generated, name);
                };
              }
            );
          },
        );
      };
      let programs =
        P.each(
          ~random=3000,
          ~until=
            () =>
              List.is_empty(under(cover_min, counts))
              && List.is_empty(under(cover_min, generated))
              && List.is_empty(unseen()),
          "C1",
          p => {
            Option.iter(p.truth, ~f=t =>
              List.iter(t.features, ~f=Hash_set.add(features))
            );
            classify(p);
            List.iter(
              patterns_in(p),
              ~f=name => {
                bump(counts, name);
                if (Option.is_some(p.truth)) {
                  bump(generated, name);
                };
              },
            );
            if (!p.unit_test) {
              use := P.add_usage(use^, P.usage(p));
              patterns :=
                List.count(patterns_in(p), ~f=s =>
                  !String.is_prefix(s, ~prefix="pattern variable")
                )
                + patterns^;
            };
            P.report_progress(
              "C1 still short: "
              ++ String.concat(
                   ~sep=", ",
                   under(cover_min, counts)
                   @ under(cover_min, generated)
                   @ unseen()
                   |> List.dedup_and_sort(~compare=String.compare),
                 ),
            );
          },
        );
      List.iter(bucket_names, ~f=name =>
        Printf.printf(
          "  %-48s %6d %6d generated\n",
          name,
          count(counts, name),
          count(generated, name),
        )
      );
      Printf.printf("  %d programs\n", programs);
      let u = use^;
      let rates = [
        ("expressions that are variables", u.uses, u.exps, 0.15),
        ("variables that are used", u.variables_used, u.variables, 0.5),
        ("type names that are used", u.aliases_used, u.aliases, 0.5),
        (
          "patterns that are not a variable",
          patterns^,
          patterns^ + u.variables,
          0.4,
        ),
      ];
      let rate = ((_, n, of_, _)) =>
        Float.of_int(n) /. Float.of_int(Int.max(1, of_));
      List.iter(rates, ~f=((name, _, _, least) as r) =>
        Printf.printf(
          "  %-48s %3.0f%%, at least %2.0f%%\n",
          name,
          100. *. rate(r),
          100. *. least,
        )
      );
      if (!List.is_empty(unseen())) {
        Alcotest.failf(
          "generator features no program has (seed %d): %s",
          TypedGen.seed,
          String.concat(~sep=", ", unseen()),
        );
      };
      let rare =
        List.filter(rates, ~f=((_, _, _, least) as r) =>
          Float.(rate(r) < least)
        );
      if (!List.is_empty(rare)) {
        Alcotest.failf(
          "too rare in random programs (seed %d): %s",
          TypedGen.seed,
          String.concat(
            ~sep=", ",
            List.map(rare, ~f=((name, _, _, _)) => name),
          ),
        );
      };
      let empty =
        List.filter(bucket_names, ~f=name =>
          count(counts, name) < cover_min
          || count(generated, name) < cover_min
        );
      if (!List.is_empty(empty)) {
        Alcotest.failf(
          "buckets under %d hits, total or generated (seed %d): %s",
          cover_min,
          TypedGen.seed,
          String.concat(~sep=", ", empty),
        );
      };
    },
  );

let pending_rules: list(string) = [];

let observed = (~override=?, ~repairs=?, p: P.prog, c: P.check, seen) => {
  let st =
    JointLive.create(
      ~observe=n => seen(P.node_name(p.sm, n)),
      ~override?,
      ~repairs?,
      p.sm,
    );
  JointLive.pin(st, c.probe);
  JointLive.omitted(st);
};

let expected_nodes = (p: P.prog): list((string, JointLive.node)) =>
  P.reps(p)
  |> List.concat_map(~f=((id, info: Info.t)) =>
       switch (info) {
       | InfoExp(_)
       | InfoPat(_) => [(id, Slicer.Syn), (id, Ana)]
       | InfoTyp(_) => [(id, Syn)]
       | _ => []
       }
     )
  |> List.filter(~f=n =>
       !
         TypSlice.is_bot(
           TypSlice.of_typ(
             TypGap.known(TypSlice.typ(JointLive.whole(p.sm, n))),
           ),
         )
     )
  |> List.map(~f=n => (P.node_name(p.sm, n), n));

let own_checks = (p: P.prog, nodes, name): list(P.check) =>
  List.filter_map(nodes, ~f=((other, n)) =>
    String.equal(name, other) ? Some(n) : None
  )
  |> Slicing_Queries.sample(3, Id.Map.length(p.sm.map))
  |> List.concat_map(~f=n => List.take(P.checks_at(p, n), P.node_queries));

let names_of = nodes =>
  List.map(nodes, ~f=fst) |> List.dedup_and_sort(~compare=String.compare);

let c2 =
  Alcotest.test_case(
    "C2 every slicer rule is invoked",
    `Slow,
    () => {
      let counts = Stdlib.Hashtbl.create(64);
      let bump = name =>
        Stdlib.Hashtbl.replace(
          counts,
          name,
          1 + Option.value(Stdlib.Hashtbl.find_opt(counts, name), ~default=0),
        );
      let expected = Stdlib.Hashtbl.create(64);
      let count = n =>
        Option.value(Stdlib.Hashtbl.find_opt(counts, n), ~default=0);
      let _ =
        P.each(
          ~random=1500,
          ~until=
            () =>
              Stdlib.Hashtbl.length(expected) > 0
              && Stdlib.Hashtbl.fold(
                   (n, (), ok) => ok && count(n) >= cover_min,
                   expected,
                   true,
                 ),
          "C2",
          p => {
            let nodes = expected_nodes(p);
            List.iter(
              names_of(nodes),
              ~f=name => {
                Stdlib.Hashtbl.replace(expected, name, ());
                if (count(name) < cover_min) {
                  List.iter(own_checks(p, nodes, name), ~f=c =>
                    ignore(observed(p, c, bump))
                  );
                };
              },
            );
          },
        );
      let names =
        Stdlib.Hashtbl.fold((n, (), acc) => [n, ...acc], expected, [])
        |> List.sort(~compare=String.compare);
      List.iter(names, ~f=n => Printf.printf("  %-40s %d\n", n, count(n)));
      let missing =
        List.filter(names, ~f=n =>
          count(n) < cover_min
          && !List.mem(pending_rules, n, ~equal=String.equal)
        );
      let landed = List.filter(pending_rules, ~f=n => count(n) >= cover_min);
      if (!List.is_empty(missing) || !List.is_empty(landed)) {
        Alcotest.failf(
          "rules invoked under %d times: %s; pending rules now covered: %s",
          cover_min,
          String.concat(~sep=", ", missing),
          String.concat(~sep=", ", landed),
        );
      };
    },
  );

let same_out = (a: Slicer.out, b: Slicer.out) =>
  Id.Set.equal(a.kept, b.kept)
  && List.equal(
       ((i, x), (j, y)) =>
         Id.equal(i, j)
         && TypSlice.equal(TypSlice.of_typ(x), TypSlice.of_typ(y)),
       a.gamma,
       b.gamma,
     );

let asked: Slicer.out = {
  kept: Id.Set.singleton(Id.invalid),
  gamma: [],
};

let inert: Slicer.engine = {
  query: (_, _, _) => asked,
  demand: (_, _, _) => (),
  probed: _ => false,
  named: (_, q) => q,
  annotation: (_, _) => asked,
  split: (~case as _, ~whole as _, arms, _) => List.map(arms, ~f=snd),
};

let below = (p: P.prog, (id, _) as n): Slicer.fn =>
  (_, q) => {
    let leaf = Slicer.leaf(id, q);
    same_out(SliceMap.slicer(p.sm, n, inert, q), leaf) ? Slicer.gap : leaf;
  };

let noticed = (p: P.prog, nodes, name) => {
  let override = n =>
    String.equal(P.node_name(p.sm, n), name) ? Some(below(p, n)) : None;
  List.exists(own_checks(p, nodes, name), ~f=(c: P.check) =>
    JointMinimise.satisfied(
      p.sm,
      [c.probe],
      observed(~repairs=false, p, c, _ => ()),
    )
    && !
         JointMinimise.satisfied(
           p.sm,
           [c.probe],
           observed(~override, ~repairs=false, p, c, _ => ()),
         )
  );
};

let c3 =
  Alcotest.test_case(
    "C3 every slicer rule is load-bearing",
    `Slow,
    () => {
      let unnoticed = String.Hash_set.create();
      let noticed_already = String.Hash_set.create();
      let _ =
        P.each(
          ~random=600,
          "C3",
          p => {
            let nodes = expected_nodes(p);
            List.iter(names_of(nodes), ~f=name =>
              if (!Hash_set.mem(noticed_already, name)) {
                Hash_set.add(unnoticed, name);
                if (noticed(p, nodes, name)) {
                  Hash_set.remove(unnoticed, name);
                  Hash_set.add(noticed_already, name);
                };
              }
            );
          },
        );
      let survivors = Hash_set.to_list(unnoticed);
      if (!List.is_empty(survivors)) {
        Alcotest.failf(
          "rules no validity check notices when cut below their slicer: %s",
          String.concat(~sep=", ", survivors),
        );
      };
    },
  );

let tests = ("Slicing.Coverage", [c1, c2, c3]);

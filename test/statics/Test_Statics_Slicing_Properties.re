// Slicing property tests
open Language;
open Test_Statics_Slicing_Prelude;

let all_ids = (e: Exp.t): list(Id.t) =>
  collect_exp_ids(_ => true, e) @ collect_pat_ids(_ => true, e);

let focus_at = (e: Exp.t, k: int): Id.t =>
  switch (all_ids(e)) {
  | [] => whole(e)
  | ids => List.nth(ids, k mod List.length(ids))
  };

let last_typechecked: ref(option((Exp.t, bool))) = ref(None);
let typechecks = (e: Exp.t): bool =>
  switch (last_typechecked^) {
  | Some((seen, ok)) when seen === e => ok
  | _ =>
    let ok =
      switch (Statics.mk(CoreSettings.on, base_ctx(), e)) {
      | _ => true
      | exception _ => false
      };
    last_typechecked := Some((e, ok));
    ok;
  };

let safe_slice = (~focus, ~direction, e: Exp.t, query: Typ.t) =>
  !typechecks(e)
    ? None
    : (
      switch (
        Statics.slice(
          ~ctx=base_ctx(),
          ~focus=Some(focus),
          ~direction,
          e,
          query,
        )
      ) {
      | result => Some(result)
      | exception (
                    S.Focus_not_found(_) | S.Wrong_focus_sort |
                    S.Incompatible_query(_)
                  ) =>
        None
      }
    );

module WellNamed = {
  open MenhirParser.AST;

  let counter = ref(0);
  let fresh = prefix => {
    incr(counter);
    prefix ++ string_of_int(counter^);
  };
  let distinct = (prefix, seen, x) =>
    if (List.mem(x, seen^)) {
      fresh(prefix);
    } else {
      seen := [x, ...seen^];
      x;
    };

  let rec tpat = (seen, tp) =>
    switch (tp) {
    | VarTPat(x) => VarTPat(distinct("t", seen, x))
    | TupleTPat(tps) => TupleTPat(List.map(tpat(seen), tps))
    | ParamTPat(head, params) =>
      seen := [head, ...seen^];
      ParamTPat(head, List.map(tpat(seen), params));
    | other => other
    };
  let binder = tp => tpat(ref([]), tp);

  let rec typ = t =>
    switch (t) {
    | SumTyp(entries) =>
      let seen = ref([]);
      SumTyp(
        List.map(
          fun
          | Variant(c, arg) =>
            Variant(distinct("C", seen, c), Option.map(typ, arg))
          | BadEntry(t) => BadEntry(typ(t)),
          entries,
        ),
      );
    | TupleType(ts) =>
      let seen = ref([]);
      TupleType(
        List.map(
          fun
          | TupLabelType(LabelType(l), t) =>
            TupLabelType(LabelType(distinct("l", seen, l)), typ(t))
          | t => typ(t),
          ts,
        ),
      );
    | ArrayType(t) => ArrayType(typ(t))
    | ArrowType(a, b) => ArrowType(typ(a), typ(b))
    | TypParamAp(a, b) => TypParamAp(typ(a), typ(b))
    | TypTuple(ts) => TypTuple(List.map(typ, ts))
    | PolyType(tp, t) => PolyType(binder(tp), typ(t))
    | TypFunType(tp, t) => TypFunType(binder(tp), typ(t))
    | RecType(tp, t) => RecType(binder(tp), typ(t))
    | ProofOfType(e) => ProofOfType(exp(e))
    | TupLabelType(l, t) => TupLabelType(l, typ(t))
    | IndicationTyp(t) => IndicationTyp(typ(t))
    | ProdProjection(a, b) => ProdProjection(typ(a), typ(b))
    | ProdExtension(a, b) => ProdExtension(typ(a), typ(b))
    | Sig(items) =>
      Sig(
        List.map(
          fun
          | SigItemLet(p) => SigItemLet(bind(p))
          | SigItemType(tp, t) => SigItemType(binder(tp), typ(t)),
          items,
        ),
      )
    | other => other
    }
  and pat = (seen, p) =>
    switch (p) {
    | VarPat(x) => VarPat(distinct("v", seen, x))
    | AscPat(p, t) => AscPat(pat(seen, p), typ(t))
    | ConstructorPat(c, Some(Some(t))) =>
      ConstructorPat(c, Some(Some(typ(t))))
    | TuplePat(ps) =>
      let labels = ref([]);
      TuplePat(
        List.map(
          fun
          | TupLabelPat(LabelPat(l), p) =>
            TupLabelPat(LabelPat(distinct("l", labels, l)), pat(seen, p))
          | p => pat(seen, p),
          ps,
        ),
      );
    | ConsPat(a, b) => ConsPat(pat(seen, a), pat(seen, b))
    | ListPat(ps) => ListPat(List.map(pat(seen), ps))
    | ApPat(a, b) => ApPat(pat(seen, a), pat(seen, b))
    | TupLabelPat(l, p) => TupLabelPat(l, pat(seen, p))
    | IndicationPat(p) => IndicationPat(pat(seen, p))
    | other => other
    }
  and bind = p => pat(ref([]), p)
  and exp = e =>
    switch (e) {
    | Constructor(c, Some(Some(t))) => Constructor(c, Some(Some(typ(t))))
    | ListExp(es) => ListExp(List.map(exp, es))
    | TupleExp(es) =>
      let labels = ref([]);
      TupleExp(
        List.map(
          fun
          | TupLabel(Label(l), e) =>
            TupLabel(Label(distinct("l", labels, l)), exp(e))
          | e => exp(e),
          es,
        ),
      );
    | BinExp(a, op, b) => BinExp(exp(a), op, exp(b))
    | UnOp(op, e) => UnOp(op, exp(e))
    | Let(p, a, b) => Let(bind(p), exp(a), exp(b))
    | Theorem(p, a, b) => Theorem(bind(p), exp(a), exp(b))
    | ProofObject(e) => ProofObject(exp(e))
    | Fun(p, e, name) => Fun(bind(p), exp(e), name)
    | ForallExp(p, e) => ForallExp(bind(p), exp(e))
    | CaseExp(e, rules) =>
      CaseExp(exp(e), List.map(((p, e)) => (bind(p), exp(e)), rules))
    | TupLabel(l, e) => TupLabel(l, exp(e))
    | Dot(a, b) => Dot(exp(a), b)
    | ApExp(a, b) => ApExp(exp(a), exp(b))
    | FixF(p, e) => FixF(bind(p), exp(e))
    | Asc(e, t) => Asc(exp(e), typ(t))
    | Filter(f, a, b) => Filter(f, exp(a), exp(b))
    | Seq(a, b) => Seq(exp(a), exp(b))
    | Test(e) => Test(exp(e))
    | HintedTest(a, b) => HintedTest(exp(a), exp(b))
    | TypAbs(tp, e) => TypAbs(binder(tp), exp(e))
    | Cons(a, b) => Cons(exp(a), exp(b))
    | ListConcat(a, b) => ListConcat(exp(a), exp(b))
    | If(a, b, c) => If(exp(a), exp(b), exp(c))
    | TypAp(e, t) => TypAp(exp(e), typ(t))
    | DynamicErrorHole(e, s) => DynamicErrorHole(exp(e), s)
    | TyAlias(tp, t, e) => TyAlias(binder(tp), typ(t), exp(e))
    | Use(t, e) => Use(typ(t), exp(e))
    | IndicationExp(e) => IndicationExp(exp(e))
    | TupleExtension(a, b) => TupleExtension(exp(a), exp(b))
    | Module(items) => Module(List.map(item, items))
    | ModuleExp(p, a, b) => ModuleExp(bind(p), exp(a), exp(b))
    | other => other
    }
  and item =
    fun
    | ModItemLet(p, e) => ModItemLet(bind(p), exp(e))
    | ModItemType(tp, t) => ModItemType(binder(tp), typ(t))
    | ModItemExp(e) => ModItemExp(exp(e))
    | ModItemModule(p, e) => ModItemModule(bind(p), exp(e));

  let naming_marks = (e: Exp.t): list(Mark.t) =>
    switch (Statics.mk(CoreSettings.on, base_ctx(), e)) {
    | (m, _) =>
      Id.Map.fold(
        (_, info, acc) =>
          List.filter(
            fun
            | Mark.Free(_)
            | FreeConstructor(_)
            | TypFreeTypeVariable(_)
            | TypDuplicateConstructor(_)
            | TypDuplicateLabels(_)
            | DuplicateLabel(_)
            | DuplicateVar(_) => true
            | TupleLabelError({duplicate_labels, _}) => duplicate_labels != []
            | _ => false,
            Info.marks_of(info),
          )
          @ acc,
        m,
        [],
      )
    | exception _ => []
    };

  let unbound = (marks: list(Mark.t)) => {
    let collect = f => List.sort_uniq(compare, List.filter_map(f, marks));
    (
      collect(
        fun
        | Mark.Free(x) => Some(x)
        | _ => None,
      ),
      collect(
        fun
        | Mark.TypFreeTypeVariable(x) => Some(x)
        | _ => None,
      ),
      collect(
        fun
        | Mark.FreeConstructor(c) => Some(c)
        | _ => None,
      ),
    );
  };

  let close = (e: exp): exp => {
    let (vars, tvars, ctrs) =
      unbound(
        naming_marks(
          MenhirParser.Conversion.Exp.of_menhir_ast(e)
          |> Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh()),
        ),
      );
    let e =
      List.fold_right((x, e) => Let(VarPat(x), EmptyHole, e), vars, e);
    let e =
      ctrs == []
        ? e
        : TyAlias(
            VarTPat(fresh("s")),
            SumTyp(List.map(c => Variant(c, None), ctrs)),
            e,
          );
    List.fold_right(
      (a, e) => TyAlias(VarTPat(a), UnknownType(EmptyHole), e),
      tvars,
      e,
    );
  };

  let repair = (e: exp): exp => close(exp(e));
};

let shrink_budget = 300;

let arb_exp = {
  let arb =
    QCheck_Util.arb_exp(~repair=WellNamed.repair, ~minimal_idents=true, 50);
  let left = ref(shrink_budget);
  let arb =
    QCheck.set_gen(
      QCheck.Gen.map(
        e => {
          left := shrink_budget;
          e;
        },
        arb.gen,
      ),
      arb,
    );
  switch (arb.shrink) {
  | None => arb
  | Some(shrink) =>
    QCheck.set_shrink(
      (e, yield) =>
        shrink(e, smaller =>
          if (left^ > 0) {
            decr(left);
            yield(smaller);
          }
        ),
      arb,
    )
  };
};
let arb_typ = QCheck_Util.arb_typ(~minimal_idents=true, 10);

let direction_name =
  fun
  | `Syn => "syn"
  | `Ana => "ana";

let sort_name =
  fun
  | `Exp => "exp"
  | `Pat => "pat";

let variant_name = ((direction, sort)) =>
  direction_name(direction) ++ "/" ++ sort_name(sort);

let variants = [(`Syn, `Exp), (`Ana, `Exp), (`Syn, `Pat), (`Ana, `Pat)];

let nth_or_root = (e: Exp.t, ids: list(Id.t), k: int): Id.t =>
  switch (ids) {
  | [] => whole(e)
  | ids => List.nth(ids, k mod List.length(ids))
  };

let focus_of = (sort, e: Exp.t, k: int): Id.t =>
  switch (sort) {
  | `Exp => nth_or_root(e, collect_exp_ids(_ => true, e), k)
  | `Pat => nth_or_root(e, collect_pat_ids(_ => true, e), k)
  };

let lookup_info = (sort, id: Id.t, m: Statics.Map.t): option(Info.t) =>
  switch (sort) {
  | `Exp => Statics.Map.lookup_exp(id, m) |> Option.map(i => Info.InfoExp(i))
  | `Pat => Statics.Map.lookup_pat(id, m) |> Option.map(i => Info.InfoPat(i))
  };

let info_ty = (direction, info: Info.t): Typ.t =>
  switch (direction, info) {
  | (`Syn, InfoExp(i)) => i.elab_syn_ty
  | (`Ana, InfoExp(i)) => i.ana
  | (`Syn, InfoPat(i)) => i.elab_syn_ty
  | (`Ana, InfoPat(i)) => i.ana
  | _ => S.gap
  };

let omit_at = (id: Id.t, t: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=(continue, t) => Typ.rep_id(t) == id ? S.gap : continue(t),
    t,
  );

let typ_node_ids = (t: Typ.t): list(Id.t) => {
  let acc = ref([]);
  let _ =
    Typ.map_term(
      ~f_typ=
        (continue, t) => {
          if (!S.is_gap(t)) {
            acc := [Typ.rep_id(t), ...acc^];
          };
          continue(t);
        },
      t,
    );
  acc^;
};

// A descending chain of queries
let descending_chain = (t: Typ.t): list(Typ.t) => {
  let (rev_chain, _) =
    List.fold_left(
      ((acc, cur), id) => {
        let next = omit_at(id, cur);
        ([next, ...acc], next);
      },
      ([t], t),
      typ_node_ids(t),
    );
  List.rev(rev_chain);
};

let synth_type = (e: Exp.t): option(Typ.t) =>
  switch (Statics.mk(CoreSettings.on, base_ctx(), e)) {
  | (m, _) =>
    switch (Statics.Map.lookup_exp(whole(e), m)) {
    | Some({ty, _}) => Some(ty)
    | None => None
    }
  | exception _ => None
  };

// Omitting a node omits its whole subtree, so coverage includes every id that
// vanishes from the reconstruction (an omitted root subsumes its descendants)
let omitted_cover = (omitted: Id.Set.t, e: Exp.t): Id.Set.t => {
  let all = Id.Set.of_list(all_term_ids(e));
  let present = Id.Set.of_list(all_term_ids(reconstruct(omitted, e)));
  Id.Set.union(omitted, Id.Set.diff(all, present));
};

let subtree_subset = (a: Id.Set.t, b: Id.Set.t, e: Exp.t): bool =>
  Id.Set.subset(omitted_cover(a, e), omitted_cover(b, e));

let id_set_size = (ids: Id.Set.t): int => List.length(Id.Set.elements(ids));

let short_ids = (ids: Id.Set.t): string =>
  ids
  |> Id.Set.elements
  |> List.map(id => {
       let s = Id.to_string(id);
       String.length(s) > 8 ? String.sub(s, 0, 8) : s;
     })
  |> String.concat(",");

let slice_ctx = (result: S.result): Ctx.t =>
  Ctx.concat(result.gamma, base_ctx());

let statics_map = (ctx: Ctx.t, e: Exp.t): option(Statics.Map.t) =>
  switch (Statics.mk(CoreSettings.on, ctx, e)) {
  | (m, _) => Some(m)
  | exception _ => None
  };

/* Binder names and parentheses carry no precision: a holed type-parameter
   binder is still a binder, so the engine may hole an unused one. */
let strip_parens_deep = (t: Typ.t): Typ.t =>
  Typ.map_term(
    ~f_typ=
      (continue, t) =>
        switch (Typ.term_of(t)) {
        | Parens(inner)
        | Projector(_, inner) => continue(inner)
        | _ => continue(t)
        },
    ~f_tpat=
      (continue, tp) =>
        switch (tp.term) {
        | Var(_) => continue(TPat.fresh(EmptyHole))
        | _ => continue(tp)
        },
    t,
  );

let precision_geq = (ctx: Ctx.t, ty: Typ.t, query: Typ.t): bool =>
  switch (Typ.slice_meet(ctx, ty, query)) {
  | Some(met) =>
    Typ.fast_equal(met, ty)
    || Typ.fast_equal(strip_parens_deep(met), strip_parens_deep(ty))
  | None => false
  | exception _ => true
  };

let exp_focus_at = (e: Exp.t, k: int): Id.t =>
  switch (collect_exp_ids(_ => true, e)) {
  | [] => whole(e)
  | ids => List.nth(ids, k mod List.length(ids))
  };

let tally: Hashtbl.t((string, string), int) = Hashtbl.create(16);
let note = (direction, outcome) => {
  let key = (direction, outcome);
  Hashtbl.replace(
    tally,
    key,
    1 + Option.value(~default=0, Hashtbl.find_opt(tally, key)),
  );
};
let tally_of = (direction, outcome) =>
  Option.value(~default=0, Hashtbl.find_opt(tally, (direction, outcome)));

let validity_check = ((direction, sort) as variant, (e, k, j)): bool => {
  let dir = variant_name(variant);
  let ty_of = info_ty(direction);
  let skip = reason => {
    note(dir, reason);
    true;
  };
  let focus = focus_of(sort, e, k);
  switch (statics_map(base_ctx(), e)) {
  | None => skip("statics failed on program")
  | Some(m) =>
    switch (lookup_info(sort, focus, m)) {
    | None => skip("focus has no info")
    | Some(info) when Info.marks_of(info) != [] => skip("focus marked")
    | Some(InfoExp({user_term: {term: Label(_), _}, _})) =>
      skip("focus is a label")
    | Some(info) =>
      let chain = descending_chain(ty_of(info));
      let query = List.nth(chain, j mod List.length(chain));
      switch (safe_slice(~focus, ~direction, e, query)) {
      | None => skip("slice declined")
      | Some(result) =>
        let omitted =
          direction == `Ana
            ? Id.Set.remove(focus, result.omitted) : result.omitted;
        let sliced = reconstruct(omitted, e);
        let ctx = slice_ctx(result);
        switch (statics_map(ctx, sliced)) {
        | None => skip("statics failed on slice")
        | Some(sliced_m) =>
          let (sliced_ty, presence) =
            switch (lookup_info(sort, focus, sliced_m)) {
            | Some(sliced_info) => (ty_of(sliced_info), "focus present")
            | None => (S.gap, "focus absent")
            };
          note(dir, "checked, " ++ presence);
          precision_geq(ctx, sliced_ty, query)
            ? true
            : {
              note(dir, "FAILED");
              QCheck.Test.fail_reportf(
                "slice loses query precision (%s)\nprogram: %s\nfocus: %s\nfocus type: %s\nquery: %s\npsi: %s\nsliced: %s\nsliced focus type: %s\nmeet: %s",
                presence,
                show_exp_src(e),
                switch (find_any(focus, e)) {
                | Some(a) => render_any(a)
                | None => "<root>"
                },
                render_any(Typ(ty_of(info))),
                render_any(Typ(query)),
                render_any(Typ(result.psi)),
                show_exp_src(sliced),
                render_any(Typ(sliced_ty)),
                switch (Typ.slice_meet(ctx, sliced_ty, query)) {
                | Some(met) => render_any(Typ(met))
                | None => "<inconsistent>"
                | exception _ => "<exception>"
                },
              );
            };
        };
      };
    }
  };
};

let validity_coverage =
  Alcotest.test_case(
    "validity checks are not vacuous",
    `Quick,
    () => {
      let reasons = Hashtbl.fold((key, _, acc) => [key, ...acc], tally, []);
      List.sort_uniq(compare, reasons)
      |> List.iter(((dir, reason)) =>
           Printf.printf(
             "  %s  %-28s %d\n",
             dir,
             reason,
             tally_of(dir, reason),
           )
         );
      List.iter(
        dir => {
          let checked =
            tally_of(dir, "checked, focus present")
            + tally_of(dir, "checked, focus absent");
          if (checked < 500) {
            Alcotest.failf(
              "%s validity checked only %d slices; the property is mostly vacuous",
              dir,
              checked,
            );
          };
        },
        List.map(variant_name, variants),
      );
    },
  );

// Slicing the focus at a query drawn from its own type keeps enough of the
// program that the reconstruction still carries a type at least as precise
let case_budget = 5.0;

let timed = (law, input) => {
  let started = Sys.time();
  let verdict = law(input);
  let took = Sys.time() -. started;
  took > case_budget
    ? QCheck.Test.fail_reportf(
        "timeout: case took %.1fs, budget %.1fs",
        took,
        case_budget,
      )
    : verdict;
};

let random_validity = variant =>
  QCheck.Test.make(
    ~name="random slicing is valid (" ++ variant_name(variant) ++ ")",
    ~count=3000,
    ~max_fail=3000,
    QCheck.triple(arb_exp, QCheck.small_nat, QCheck.small_nat),
    timed(validity_check(variant)),
  );

// Down a descending query chain (maximal type to gap), omissions monotonically grow
let focus_type = (direction, sort, e: Exp.t, focus: Id.t): option(Typ.t) =>
  switch (statics_map(base_ctx(), e)) {
  | None => None
  | Some(m) => lookup_info(sort, focus, m) |> Option.map(info_ty(direction))
  };

let monotonicity = ((direction, sort) as variant) =>
  QCheck.Test.make(
    ~name=
      "omissions grow monotonically down a query chain ("
      ++ variant_name(variant)
      ++ ")",
    ~count=3000,
    QCheck.pair(arb_exp, QCheck.small_nat),
    timed(((e, k)) => {
      let focus = focus_of(sort, e, k);
      switch (focus_type(direction, sort, e, focus)) {
      | None => true
      | Some(tau) =>
        let step = q =>
          switch (safe_slice(~focus, ~direction, e, q)) {
          | Some(r) => Some((q, r.omitted, omitted_cover(r.omitted, e)))
          | None => None
          };
        let steps = List.filter_map(step, descending_chain(tau));
        let rec find_violation = prev => (
          fun
          | [] => None
          | [(q, omit, cover), ...rest] =>
            switch (prev) {
            | Some((_, _, pcover)) when !Id.Set.subset(pcover, cover) =>
              Some((prev, q, omit, cover))
            | _ => find_violation(Some((q, omit, cover)), rest)
            }
        );
        switch (find_violation(None, steps)) {
        | None => true
        | Some((prev, q, _, cover)) =>
          let pq =
            switch (prev) {
            | Some((pq, _, _)) => pq
            | None => tau
            };
          let missing =
            switch (prev) {
            | Some((_, _, pcover)) => Id.Set.diff(pcover, cover)
            | None => Id.Set.empty
            };
          let line = ((q, omit, cover)) =>
            Printf.sprintf(
              "  query %-24s raw=%-3d cover=%-3d raw_ids=[%s] cover_ids=[%s]\n      %s",
              render_any(Typ(q)),
              id_set_size(omit),
              id_set_size(cover),
              short_ids(omit),
              short_ids(cover),
              show_exp_src(reconstruct(omit, e)),
            );
          QCheck.Test.fail_reportf(
            "omissions not monotone from precise query %s to less precise query %s\nprogram: %s\ninferred type: %s\nmissing covered ids at failing step: [%s]\nchain:\n%s",
            render_any(Typ(pq)),
            render_any(Typ(q)),
            show_exp_src(e),
            render_any(Typ(tau)),
            short_ids(missing),
            String.concat("\n", List.map(line, steps)),
          );
        };
      };
    }),
  );

let focus_path = (focus: Id.t, e: Exp.t): list(Id.t) => {
  let stack = ref([]);
  let found = ref([]);
  let visit: 'a. (Id.t, unit => 'a) => 'a =
    (id, descend) => {
      if (id == focus) {
        found := stack^;
      };
      stack := [id, ...stack^];
      let r = descend();
      stack := List.tl(stack^);
      r;
    };
  let _ =
    Exp.map_term(
      ~f_exp=(continue, x) => visit(Exp.rep_id(x), () => continue(x)),
      ~f_pat=(continue, x) => visit(Pat.rep_id(x), () => continue(x)),
      e,
    );
  let path = found^;
  let labels = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, x) => {
          switch (Exp.term_of(x)) {
          | TupLabel(label, _) when List.mem(Exp.rep_id(x), path) =>
            labels := [Exp.rep_id(label), ...labels^]
          | _ => ()
          };
          continue(x);
        },
      ~f_pat=
        (continue, x) => {
          switch (Pat.term_of(x)) {
          | TupLabel(label, _) when List.mem(Pat.rep_id(x), path) =>
            labels := [Pat.rep_id(label), ...labels^]
          | _ => ()
          };
          continue(x);
        },
      e,
    );
  path @ labels^;
};

let kept_ids = (omitted: Id.Set.t, e: Exp.t): list(Id.t) => {
  let original = all_ids(e);
  List.filter(
    id => !Id.Set.mem(id, omitted) && List.mem(id, original),
    all_ids(reconstruct(omitted, e)),
  );
};

let pure_is_empty = ((direction, sort) as variant) =>
  QCheck.Test.make(
    ~name=
      "pure-? slice is the bare focus path (" ++ variant_name(variant) ++ ")",
    ~count=500,
    QCheck.pair(arb_exp, QCheck.small_nat),
    timed(((e, k)) => {
      let focus = focus_of(sort, e, k);
      switch (
        safe_slice(~focus, ~direction, e, S.gap),
        statics_map(base_ctx(), e),
      ) {
      | (None, _)
      | (_, None) => true
      | (Some(result), Some(_)) =>
        let path = focus_path(focus, e);
        let allowed =
          direction == `Ana && focus != whole(e) ? [focus, ...path] : path;
        let stray =
          List.filter(
            id => !List.mem(id, allowed),
            kept_ids(result.omitted, e),
          );
        stray == []
          ? true
          : QCheck.Test.fail_reportf(
              "pure-? slice keeps more than the focus path\nprogram: %s\nfocus: %s\nsliced: %s\nstray: %s",
              show_exp_src(e),
              switch (find_any(focus, e)) {
              | Some(a) => render_any(a)
              | None => "<root>"
              },
              show_exp_src(reconstruct(result.omitted, e)),
              String.concat(
                ", ",
                List.map(
                  id =>
                    switch (find_any(id, e)) {
                    | Some(a) => render_any(a)
                    | None => Id.to_string(id)
                    },
                  stray,
                ),
              ),
            );
      };
    }),
  );

let tests = (
  "Statics.Slicing.Properties",
  []
  @ List.map(
      QCheck_alcotest.to_alcotest,
      List.concat_map(
        variant =>
          [
            pure_is_empty(variant),
            random_validity(variant),
            monotonicity(variant),
          ],
        variants,
      ),
    )
  @ [validity_coverage],
);

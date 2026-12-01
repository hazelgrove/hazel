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

let monotone_check = ((direction, sort), (e, k)): bool => {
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
};

let monotonicity = variant =>
  QCheck.Test.make(
    ~name=
      "omissions grow monotonically down a query chain ("
      ++ variant_name(variant)
      ++ ")",
    ~count=3000,
    QCheck.pair(arb_exp, QCheck.small_nat),
    timed(monotone_check(variant)),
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

let pure_check = ((direction, sort), (e, k)): bool => {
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
};

let pure_is_empty = variant =>
  QCheck.Test.make(
    ~name=
      "pure-? slice is the bare focus path (" ++ variant_name(variant) ++ ")",
    ~count=500,
    QCheck.pair(arb_exp, QCheck.small_nat),
    timed(pure_check(variant)),
  );

type law =
  | Validity
  | Monotone
  | Pure;

let regressions = [
  (
    Monotone,
    (`Ana, `Exp),
    {|type s219443 = + A + B in fix((([]:((+ A((()))))):: [(x:(String)), 9]):: "vbosi") -> if true @ "ehy" || (fun _ -> B) then [false, ?, "yvkrygmfnieaiksajgwuairrbvjhmvulgvechqiftceknfivflnqracgdkxhicysvcvripfvnes", ?, A, 43] else (9 @ ?):: (true; (()))|},
    4,
    0,
  ),
  (
    Monotone,
    (`Ana, `Pat),
    {|type s442865 = + B in let x = ? in fix((([]:((+ B((()))))):((rec y -> (poly ? -> Bool. ?)))):: [10, 1224590.885728, B, 0.000001, _, 7, ?, [], []]) -> (fix [0.000004, 95] -> - (type y = Float in (()))); [false, B, (()), [], 0, ?, ?, x]|},
    6,
    0,
  ),
  (
    Validity,
    (`Ana, `Pat),
    {|type s433727 = + A + B in let x = ? in let [?, B, ?, true, ?, B, A, 7.015873, ([]:((+ B)))] = test ! ("tovvwxypykbkhqehwwviiumkcpvhnylmhtfpogunyktkxcvwnmcpnfiuzlkffwnnxykzerskrsmjrnoixiyuktkeadmwydwj", j=B, h=x, m=A, u=6) end:: (fix A(([]:: 1)) -> abs x, t433426 -> fix A -> ?) in (4087.943549:: x).A @< [[(())]] . (rec y -> (poly y -> ?)) >|},
    67,
    9,
  ),
  (
    Validity,
    (`Syn, `Exp),
    {|type s47195 = + A in fix(([A(?), []]:: ((()), "iig", ?)):((+ A(String) + C46892(String) + C46893(?) + ? + B((())) + C46894 + ?))) -> (type x(y, t46890, t46891) = y in A)|},
    2,
    9,
  ),
  (
    Validity,
    (`Syn, `Pat),
    {|let x = ? in case let (false:: (_:: x)) = fix ["uxxn", ?] -> (i=[], w=x, d=?) in ({ module B = []; type x(t265053, y, t265054) = Float }) | (()) => 17059.865596| ((89:: _):: (false:((+ A)))) => "mjerjdg" @< (()) > ++ test true end| false => (()) end|},
    2,
    7,
  ),
  (
    Validity,
    (`Syn, `Pat),
    {|type s261808 = + B in let x = ? in ! (abs ? -> (let B = case ({ module B = ?; type x(y, t261506, t261507) = String }) | 0.001744 => true| x => B| [] => x end(([5, "oxoaleb"; (()), [], "w"])) in (true, true, i=17, v=?, n="", b=B, j=1, w=(()), d=[], a=B, s=true, t=0.531773, l261505=B)))|},
    5,
    5,
  ),
  (
    Validity,
    (`Syn, `Pat),
    {|type s286198 = + A in let x = ? in ((if pause x in A then type x = Bool in 7 else (()).B) != (module A = (()) in let 91.901515 = module B = (()) in ("kl", "lvqkluhab") in ! (! A)))(((fun ((_:(Float)):: (4:: "gahlpvlhu")) -> ({}) @< String. ? >) @< [(s=[(+ A)] . [Float], (+ B), ?, Bool)] >))|},
    2,
    9,
  ),
  (
    Validity,
    (`Syn, `Pat),
    {|type y = + B((+ B)) in fun (B(B):((()))) -> []|},
    3,
    4,
  ),
  (
    Monotone,
    (`Syn, `Exp),
    {|type s12819 = + Q in type x = + ? + B(x) + A((?, Float, h=(()), s=(+ A), ?)) + C12529 + C12530((())) + C12531(String) in if Q then (()) else A|},
    80,
    0,
  ),
  (
    Pure,
    (`Syn, `Exp),
    {|type s353 = + A + B in let y = ? in test debug(let true = ? in ?).x; (if (()) ** (()) then module A = true in test 88 end else ((()), y)) in eval(- ([]:: A)) @< (String, ?, w=Bool) > in fun A((7:(Float))) -> [B, []] @< Bool. (+ A) > end|},
    6,
    0,
  ),
  (
    Pure,
    (`Ana, `Exp),
    {|type s353 = + A + B in let y = ? in test debug(let true = ? in ?).x; (if (()) ** (()) then module A = true in test 88 end else ((()), y)) in eval(- ([]:: A)) @< (String, ?, w=Bool) > in fun A((7:(Float))) -> [B, []] @< Bool. (+ A) > end|},
    6,
    0,
  ),
  (
    Validity,
    (`Syn, `Exp),
    {|type s7728 = + A in let x = ? in let y = ? in debug module B = "" in { let y = []; module B = 25; let x = 5; x; module B = 23711.717764; module A = []; module B = x; ?; type x(y, t7426) = ?; type x(t7427) = (+ A); module B = ? } in fun (()) -> if test type x(t7423, t7424, t7425) = Bool in true end then []; y else - (if [] then A else x)|},
    7,
    6,
  ),
  (
    Validity,
    (`Syn, `Exp),
    {|type s4499 = + B in type x = (+ A((+ A)) + B + ? + C4198((+ B))) -> (poly y, x, t4196, t4197 -> (rec ? -> (()) -> String).x) in abs y -> test pause(test 2251224.431684 * false end, (()) @< Float >) in B end|},
    4,
    2,
  ),
  (
    Validity,
    (`Syn, `Exp),
    {|type s3961 = + A in let x = ? in (fix [0, ?, 5, (())] -> (()).y)((test module B = ? in (debug [] in "dsyx") @ (eval "nmfkilr" in A) end))|},
    7,
    2,
  ),
  (
    Monotone,
    (`Ana, `Pat),
    {|type s53271 = + A in let y = ? in test - test ? > (let (_:: A((6:(Float)))) = test module A = ? in ([]:: 313629.880169, 5) end in (test 2 end, a=y, p="wvoq", 0.000025)) end end|},
    2,
    0,
  ),
  (
    Validity,
    (`Syn, `Exp),
    {|type y = ? in type s26071 = + A in let y = ? in type y(x) = ((poly y -> Bool -> Float). ((rec x -> Bool) -> (+ ?))). (poly ? -> y) in (abs ? -> (module A = 1 in (r=?, y, true ++ ?, y, l26070=27))) ++ (fix [] -> (module B = true in if A then y else A))|},
    8,
    2,
  ),
  (
    Monotone,
    (`Syn, `Exp),
    {|type s107516 = + B in fix(B:: ([y, ?, B, ?]:([(d=(+ A), Float)]))) -> (())|},
    4,
    0,
  ),
  (
    Monotone,
    (`Syn, `Pat),
    {|type x = ? in type s346143 = + A + B in let y = ? in fix((B((())):((x, t=(+ A)))):: (([]:: (())):([(())]))) -> if case A @ [] | 2394840.335264 => A| 0.000016 => A| x => (()) end then abs ? -> (module A = 2217852.077267 in ?).x else (eval false in [])(((q=B, 0.009965, y)))|},
    41,
    0,
  ),
  (
    Monotone,
    (`Ana, `Pat),
    {|type s450819 = + B in let x = ? in module B = x in let ((B([]):((rec y -> (())))):: _) = fix((_:((+ B))):: ([]:: ?)) -> fix [y, (())] -> y == false in if ([] !=. ?).A then [(()), "pghuvroul", 6, ?, (())] else (())(("exlm")) <=. ?:: 1|},
    6,
    0,
  ),
  (
    Validity,
    (`Ana, `Pat),
    {|type s49866 = + A + B in let [(y:(?)), 0.011657, B, [], A, ?, x, 7, ?] = (eval 3050105.773221 in (())):: B @< ? > @ (abs x, y -> ((()), false) @< (()) >) in (type y = Float -> (()) in - false .B) @ test module B = "wl" in (A, p=false) end|},
    8,
    6,
  ),
  (
    Validity,
    (`Ana, `Pat),
    {|let x = ? in (abs x, ? -> test module B = [] in module B = x in fix [[], "vszluvp", false, 0.006839, _, 4] -> ({ module B = ?; type y(x) = (()) }):: (30.373013 && true) end):: ((fix((()):: (?:(Float))) -> (m=7, "macij")) ++ (type y = + B + C49148((+ A)) + ? in let (()) = 2.174762 in ?))|},
    6,
    2,
  ),
  (
    Validity,
    (`Ana, `Pat),
    {|type s44991 = + A + B in fix([false, 5, (()), ?, B, 46, A([])]:: (((?:: A):: A(true)):: [])) -> (module B = "fiktulg" in (())).A|},
    4,
    4,
  ),
  (
    Validity,
    (`Ana, `Pat),
    {|type x = ? in type s48516 = + A + B in let y = ? in fun ([(()), (()), [B, false], 0.403477]:(x)) -> case if [[], 1241.766473, []] then ({ let y = (()); type x(y) = String }) else A.B | (()) => 3| false => y| [] => B| _ => "ziy"| 9 => 2388.588941| true => []| "mrytnitdtuhrcmufmysdnbqvxxowiuffozpygfovimfvvpjkkmvccvtypgoi" => 205.263203| _ => "qoklohy"| ? => B end|},
    70,
    2,
  ),
  (
    Validity,
    (`Syn, `Pat),
    {|type s31137 = + B in case ({ B; true; let y = (()); true }) | y => true| (()) => ! ((()) @ ?)| "" => [] end|},
    0,
    0,
  ),
  (
    Pure,
    (`Syn, `Exp),
    {|type s467 = + B in (fix [_, _, [], B, 5, "cvqbyngcqjcokvabjgmtiisyxtqcnoahngtqkawwzjlopiowmsxxbxjgrpuvbmraocrmgwfayykwcrybp", 8900.130632, ?] -> ({ []; 2.984120; module B = 2; let x = "atnnpue"; true; module B = 0.000325 })) @< (rec x -> ((poly ?, ?, x -> (rec ? -> ((+ B), n=(+ B), x=(()), m=(+ B), q=?, l=?, Bool, ?))) ... (()))) >|},
    6,
    0,
  ),
  (
    Monotone,
    (`Ana, `Exp),
    {|type s23417 = + A + B in fix [(["", [], "chvubk"]:: ((()):: [])), A((())), [75, []], x] -> ({ type x(t23108, t23109, t23110) = String; type y(x) = (+ A); type y(t23111, x, t23112) = (+ A); type x = Bool; type y(t23113, x, t23114) = Float; type y = ?; B; module B = "fspv"; type x = Bool; type x(y, t23115, t23116) = (+ B); (()); type x = Bool; type y = String })|},
    2,
    0,
  ),
  (
    Validity,
    (`Syn, `Exp),
    {|type s7114 = + B in let x = ? in let y = ? in module B = false in abs ? -> [false, 69669.678814, "zxqfrtdq", x, (0.004886, ?), (let [] = abs ?, ? -> false in (y, ?)), "utxnlez"]:: (module A = true in case (fix false -> "aczdz") @ (fix B -> (())) | true => B| true => x| B => ?| 0 => [] end)|},
    6,
    3,
  ),
  (
    Validity,
    (`Ana, `Pat),
    {|fun (B((())):((+ B(Float ... ?)))) -> ""|},
    2,
    0,
  ),
  (
    Validity,
    (`Syn, `Exp),
    {|(type y = String in if false then false else []) @< (+ B(String)) >|},
    1,
    0,
  ),
  (
    Validity,
    (`Syn, `Exp),
    {|let x = ? in ((fun "nlh" -> (()); ?) @ ({}) +. 9; (type y(x) = String. (rec x -> String) in if x then (()) else [])).B|},
    3,
    60,
  ),
  (
    Validity,
    (`Syn, `Exp),
    {|type x = ? in test ! - (module A = "hyxopkusbwmthrgvqekxrmxicoxrhvihxccnzhhf" in if "vd" then fun 23 -> A else (())) @< x > ==. 0.000003 end|},
    7,
    2,
  ),
  (
    Validity,
    (`Syn, `Exp),
    {|type s70313 = + A + B in let x = ? in (if (if [] then B else B).y then (120149.927245 -. []).B else if let 7 = (()) in true then ({}) else if (()) then A else x) @< [?] . ((()).Float) -> (+ ? + B(?) + C70011(String) + C70012(String)) ... (+ A(Float) + C70006(Float) + B(?) + C70007((+ A)) + ? + C70008 + C70009((())) + C70010((())) + ?) >|},
    3,
    6,
  ),
  (
    Validity,
    (`Ana, `Exp),
    {|type y = ? in abs ? -> (abs x -> test (fix(7:(Bool)) -> (module B = (()) in fix true -> 27042.945337)) @< y > end).B|},
    11,
    6,
  ),
  (
    Validity,
    (`Ana, `Pat),
    {|type y = ? in abs ? -> (abs x -> test (fix(7:(Bool)) -> (module B = (()) in fix true -> 27042.945337)) @< y > end).B|},
    4,
    6,
  ),
  (
    Monotone,
    (`Ana, `Pat),
    {|type x = ? in type s516560 = + A in fun ((["stbbz", x, y, A]:((rec ? -> (()) -> Float))):(x)) -> ({ module B = ?; type x = String; type x = Bool; "hnxgcgqfrssmexv"; module A = (()); let y = false; let x = 0.000279; module B = 4 }) >. (w=[], b=A, u=(type y(x, t516559) = (()).Float in x @ 0.000003))|},
    39,
    0,
  ),
];

let regression = ((law, variant, src, k, j)) =>
  Alcotest.test_case(
    variant_name(variant) ++ " " ++ src,
    `Quick,
    () => {
      let e = parse_exp(src);
      let checked = () =>
        tally_of(variant_name(variant), "checked, focus present")
        + tally_of(variant_name(variant), "checked, focus absent");
      let before = checked();
      let snapshot = Hashtbl.copy(tally);
      let outcomes = () =>
        Hashtbl.fold(
          ((_, outcome) as key, n, acc) =>
            n > Option.value(~default=0, Hashtbl.find_opt(snapshot, key))
              ? [outcome, ...acc] : acc,
          tally,
          [],
        )
        |> String.concat(", ");
      switch (
        switch (law) {
        | Validity =>
          validity_check(variant, (e, k, j)) && checked() > before
        | Monotone => monotone_check(variant, (e, k))
        | Pure => pure_check(variant, (e, k))
        }
      ) {
      | true => ()
      | false => Alcotest.fail("regression case was skipped: " ++ outcomes())
      | exception e => Alcotest.fail(Printexc.to_string(e))
      };
    },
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
  @ List.map(regression, regressions)
  @ [validity_coverage],
);

open Alcotest;
open Language;

open Haz3lcore;
open Poly;

let settings = CoreSettings.on;
let ctx = Builtins.ctx_init(Some(Int));

/* Even a replay of an old program must get a fresh answer. */
let whole_check = (~probe_ids, term) =>
  Statics.mk_uncached(~ana=Statics.syn, ~probe_ids, ctx, term);

/* Structural equality on the Node test runner, visiting shared tails
   only once. Each let has an info containing the whole remaining chain
   and all its parents. Comparing those independently is quadratic.
   Compare every slot of each js_of_ocaml block, including its tag, and
   require exact identity for anything other than a block. */
let structural_equality =
  Js_of_ocaml.Js.Unsafe.eval_string(
    {|((left, right) => {
          const paired = new WeakMap(), todo = [left, right];
          while (todo.length) {
            const b = todo.pop(), a = todo.pop();
            if (Object.is(a, b)) continue;
            if (!Array.isArray(a) || !Array.isArray(b) || a.length !== b.length)
              return 0;
            if (paired.get(a) === b) continue;
            paired.set(a, b);
            for (let i = 0; i < a.length; ++i) todo.push(a[i], b[i]);
          }
          return 1;
        })|},
  );
let same_graph = (a: 'a, b: 'a): bool => {
  Js_of_ocaml.(
    Js.Unsafe.fun_call(
      structural_equality,
      [|Js.Unsafe.inject(a), Js.Unsafe.inject(b)|],
    )
  );
};

let exact_term = (a: Exp.t, b: Exp.t) =>
  same_graph(a, b)
  || IncrementalCheck.same(a, b)
  && Exp.sexp_of_t(a) == Exp.sexp_of_t(b);

/* The last semantic parse must still read the pieces under this selection. */
let reads_current_source = (~root, z, st: CachedStatics.t) => {
  let source = MakeTerm.semantic_source(z);
  let (completed, masks) = MakeTerm.semantic_segment(~root, source);
  let whole = IncrementalCheck.whole(~root, ~masks, completed);
  IncrementalCheck.require(
    "the term agrees with a whole read of this zipper",
    exact_term(whole.term, st.term),
  );
};

/* The editor must keep the requested probes and capture what a whole check sees. */
let probes_agree =
    (~settings: CoreSettings.t, ~probe_ids, whole, st: CachedStatics.t) => {
  IncrementalCheck.require(
    "all requested probes and no others",
    Bool.equal(settings.probe_all, st.probe_all)
    && Id.Map.equal(Unit.equal, probe_ids, st.probe_ids),
  );
  let targets =
    CachedStatics.compute_targets(
      ~settings,
      ~term=st.term,
      ~info_map=whole,
      ~probe_ids,
    );
  IncrementalCheck.require(
    "capture targets agree with a whole check",
    Id.Map.equal(Sample.equal_capture_spec, targets, st.targets),
  );
};

/* Only an annotation's id field can contain a freshly minted node id.
   Keys, source addresses and strings in the program remain literal. The
   same numbering spans the elaboration and all infos of a single walk. */
let annotation_ids = fixed => {
  /* The same address occurs in many types and ancestor records.
     Decode a UUID once per answer, including fixed addresses. */
  let names = Hashtbl.create((module String));
  let next = ref(0);
  fun
  | Sexplib.Sexp.Atom(key) as atom =>
    Hashtbl.find_or_add(names, key, ~default=() =>
      if (fixed(Id.t_of_sexp(atom))) {
        atom;
      } else {
        let name = "fresh" ++ Int.to_string(next^);
        incr(next);
        Sexplib.Sexp.Atom(name);
      }
    )
  | List(_) => fail("expected a node id");
};

let normalize = fixed => {
  let name = annotation_ids(fixed);
  let rec go = (bound, s: Sexplib.Sexp.t): Sexplib.Sexp.t =>
    switch (s) {
    | Atom(_) => s
    | List([
        List([Atom("ids"), List(ids)]),
        List([Atom("secondary"), _]) as secondary,
        ...rest,
      ]) =>
      List([
        List([Atom("ids"), List(List.map(ids, ~f=name))]),
        secondary,
        ...List.map(rest, ~f=go(bound)),
      ])
    /* Embedded normal forms may freshen a binder differently. Compare
       each use by the position of its binder, preserving free names,
       shadowing and the rest of the annotation. The same types occur
       inside infos as well as the elaborated expression. */
    | List([
        Atom("Rec" | "Poly" | "TypAbs" | "TypFun") as form,
        List([List([Atom("term"), _]), ..._]) as tp,
        body,
        ...args,
      ]) =>
      let pattern = TPat.t_of_sexp(tp);
      let vars = TPat.tyvars_of(pattern);
      let inside = List.map(vars, ~f=TyVar.sexp_of_t) @ bound;
      List([
        form,
        /* Numbered fresh names can vary. A name qualified by
           a source site must still name the same binding. */
        List(
          List.map(vars, ~f=x =>
            Option.is_some(TyVar.site(x))
              ? TyVar.sexp_of_t(x) : Atom("local")
          ),
        ),
        go([], TPat.sexp_of_t(TPat.to_written(pattern))),
        go(inside, body),
        ...List.map(args, ~f=go(bound)),
      ]);
    | List(
        [
          List([Atom("term"), List([Atom("Var"), x])]),
          List([Atom("annotation"), _]) as annotation,
        ] as xs,
      ) =>
      switch (List.findi(bound, ~f=(_, name) => name == x)) {
      | Some((i, _)) =>
        List([
          Atom("bound"),
          Atom(Int.to_string(i)),
          go(bound, annotation),
        ])
      | None => List(List.map(xs, ~f=go(bound)))
      }
    | List(xs) => List(List.map(xs, ~f=go(bound)))
    };
  go([]);
};

let rec why = (x: Sexplib.Sexp.t, y: Sexplib.Sexp.t) =>
  switch (x, y) {
  | (List(xs), List(ys)) when List.length(xs) == List.length(ys) =>
    List.find_map(List.zip_exn(xs, ys), ~f=((a, b)) =>
      a != b ? Some(why(a, b)) : None
    )
    |> Option.value(~default="")
  | _ => Sexplib.Sexp.to_string(x) ++ " vs " ++ Sexplib.Sexp.to_string(y)
  };

/* Polymorphic comparison equates the two signed zeros. Also register
   ids in equal records, since another record may refer back to one. */
let difference = (left, right, sexp, a, b) => {
  let x = left(sexp(a));
  let y = right(sexp(b));
  x == y ? None : Some(why(x, y));
};

/* The comparison must distinguish literal values even with identical tags. */
let different_literals = (a, b, ()) => {
  let e = Exp.fresh(Atom(a));
  let other: Exp.t = {
    ...e,
    term: Atom(b),
  };
  let pair = () => normalize(Id.equal(Exp.rep_id(e)));
  check(
    bool,
    "two distinct literal values never compare equal",
    true,
    !same_graph(e, other)
    && !exact_term(e, other)
    && Option.is_some(difference(pair(), pair(), Exp.sexp_of_t, e, other)),
  );
};

/* The occurrence and the binder can agree with each other about
   a wrong site. Its source address is still observable. */
let binder_site = () => {
  let binder = TPat.fresh(Var(TyVar.of_written("a")));
  let use = Typ.fresh(Var(TyVar.of_written("a")));
  let original = Typ.fresh(Poly(binder, use));
  let at = site => {
    let name = TyVar.at("a", Binder(site));
    let body: Typ.t = {
      ...use,
      term: Var(name),
    };
    let poly: Typ.t = {
      ...original,
      term: Poly(TPat.rename(name, binder), body),
    };
    normalize(_ => true, Typ.sexp_of_t(poly));
  };
  check(
    bool,
    "the site of a bound name",
    false,
    at(TPat.rep_id(binder)) == at(Id.mk()),
  );
};

/* Two fresh checks can mint different ids, but sharing between
   occurrences is evidence. Neither a split nor a merge may be hidden. */
let fresh_links = () => {
  let (a, b, c) = (Id.mk(), Id.mk(), Id.mk());
  let node = id => IdTagged.mk_internal([id], Atom(Bool(true)): Exp.term);
  let linked = (first, second, ~fixed) => {
    let left = normalize(fixed);
    let right = normalize(fixed);
    List.for_all([first, second], ~f=((x, y)) =>
      Option.is_none(
        difference(left, right, Exp.sexp_of_t, node(x), node(y)),
      )
    );
  };
  let fresh = linked(~fixed=_ => false);
  check(bool, "pair a generated id", true, fresh((a, b), (a, b)));
  check(bool, "no split", false, fresh((a, b), (a, c)));
  check(bool, "no merge", false, fresh((a, b), (c, b)));
  check(bool, "register equal records", false, fresh((a, a), (a, c)));
  check(
    bool,
    "no pairing with an old address",
    false,
    linked(~fixed=Id.equal(b), (a, b), (a, b)),
  );
};

/* Protect the addresses of removed nodes as well. An old address
   cannot legitimately be paired with a new synthetic one. */
let source_ids = terms => {
  let source = ref(Id.Set.empty);
  List.iter(terms, ~f=term =>
    Exp.each_tag(
      tag => List.iter(tag.ids, ~f=id => source := Id.Set.add(source^, id)),
      term,
    )
  );
  source^;
};

let compare_contents =
    (~previous: CachedStatics.t, whole, elab, current: CachedStatics.t) => {
  let source = source_ids([previous.term, current.term]);
  /* Keys are observable addresses even for implicit binders. */
  let fixed = id =>
    Id.equal(id, Id.invalid)
    || Id.equal(id, Id.nullary_ap_flag)
    || Id.is_implicit(id)
    || Id.Set.mem(source, id)
    || Id.Map.mem(whole, id)
    || Id.Map.mem(previous.info_map, id);
  let left = normalize(fixed);
  let right = normalize(fixed);
  let same = (what, sexp, a, b) =>
    Option.iter(difference(left, right, sexp, a, b), ~f=reason =>
      failwith(what ++ " differs: " ++ reason)
    );
  same("elaboration", Exp.sexp_of_t, elab, current.elaborated);
  /* Only the shared builtin tail is cut off. Since contexts are
     serialized without their stored size, check that separately. */
  let without_builtins = Ctx.retail(~from=ctx, ~onto=Ctx.empty);
  let trim = (c: Ctx.t) => {
    IncrementalCheck.require(
      "context length",
      Int.equal(c.size, List.length(c.entries)),
    );
    without_builtins(c);
  };
  let sexp = i =>
    Info.sexp_of_t(Option.value(Info.map_ctx(trim, i), ~default=i));
  Id.Map.iteri(whole, ~f=(~key, ~data) =>
    switch (Id.Map.find(current.info_map, key)) {
    | Some(actual) => same(Info.class_of(data), sexp, data, actual)
    | None =>
      fail(
        "missing " ++ Info.class_of(data) ++ " info at " ++ Id.to_string(key),
      )
    }
  );
};

/* Check all fields. A normal form can choose a different bound name
   when an alias is first expanded in a different scope. Only that
   name may change, never the tag on a binder or any of its uses. */
let compare_walk =
    (~settings=settings, ~previous, ~probe_ids, current: CachedStatics.t) => {
  let (whole, elab) = whole_check(~probe_ids, current.term);
  IncrementalCheck.require(
    "a completed check with an info at the root",
    !current.check_failed
    && !CachedStatics.outdated(current)
    && Id.Map.mem(current.info_map, Exp.rep_id(current.term)),
  );
  probes_agree(~settings, ~probe_ids, whole, current);
  IncrementalCheck.require(
    "same error ids",
    List.equal(Id.equal, Statics.Map.error_ids(whole), current.error_ids),
  );
  IncrementalCheck.require(
    "same warning ids",
    List.equal(
      Id.equal,
      Statics.Map.warning_ids(whole),
      current.warning_ids,
    ),
  );
  if (Id.Map.length(whole) != Id.Map.length(current.info_map)) {
    fail("different numbers of infos");
  };
  /* Only bypass serialization if the complete answer already agrees.
     Pairing a subset loses links between otherwise equal and unequal
     records. Map insertion order may differ. */
  let values = (e, infos) => (e, Id.Map.to_alist(infos));
  if (!
        same_graph(
          values(elab, whole),
          values(current.elaborated, current.info_map),
        )) {
    compare_contents(~previous, whole, elab, current);
  };
};

/* A live or restored answer is judged from the editor's input. */
let check_editor = (~settings, ~root, ~previous, z, st) => {
  reads_current_source(~root, z, st);
  compare_walk(
    ~settings,
    ~previous,
    ~probe_ids=CachedStatics.probe_ids_of_zipper(z),
    st,
  );
};

let step = (~root, previous, z) => {
  let st =
    CachedStatics.init(
      ~previous,
      ~settings,
      ~root,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      z,
    );
  IncrementalCheck.require(
    "the editor kept a walk",
    Option.is_some(st.definitions),
  );
  check_editor(~settings, ~root, ~previous, z, st);
  st;
};

/* A supplied context, an expected type and a displayed result
   each need a check outside the default editor walk. */
let custom_check = (~ctx=?, ~ana=?, ~dynamic=false, previous, z) => {
  let settings = {
    ...settings,
    probe_all: true,
  };
  let st =
    CachedStatics.init(
      ~ctx?,
      ~ana?,
      ~previous,
      ~settings,
      ~root=Exp,
      ~is_dynamic_term=dynamic,
      ~stitch=Fn.id,
      z,
    );
  check(
    bool,
    "no walk outside the editor",
    true,
    Option.is_none(st.definitions),
  );
  st;
};

/* A check in another scope should neither read nor leave the
   unbound x of an ordinary editor. */
let provided_context = () => {
  let z = Zipper.unzip(CorpusUtil.seg_of("let y = 1 in x + y"));
  let base = step(~root=Exp, CachedStatics.empty, z);
  let (extended, _) =
    Typ.bind_var(ctx, ~name="x", ~id=Id.mk(), ~typ=Typ.temp(Atom(Int)), ());
  let provided = custom_check(~ctx=extended, base, z);
  check(bool, "unknown x", false, List.is_empty(base.error_ids));
  check(bool, "provided x", true, List.is_empty(provided.error_ids));
  let restored = step(~root=Exp, provided, z);
  check(
    bool,
    "back to the editor",
    true,
    List.equal(Id.equal, base.error_ids, restored.error_ids),
  );
};

/* Each mode by itself changes what must be returned. */
let other_modes = () => {
  let z = Zipper.unzip(CorpusUtil.seg_of("let y = 1 in y"));
  let base = step(~root=Exp, CachedStatics.empty, z);
  let expected = custom_check(~ana=Typ.temp(Atom(Bool)), base, z);
  let dynamic = custom_check(~dynamic=true, base, z);
  check(bool, "valid as an integer", true, List.is_empty(base.error_ids));
  check(bool, "invalid at Bool", false, List.is_empty(expected.error_ids));
  check(
    bool,
    "there are targets to sample",
    false,
    Id.Map.is_empty(expected.targets),
  );
  check(
    bool,
    "a displayed result has no targets",
    true,
    Id.Map.is_empty(dynamic.targets),
  );
};

let example = (~at=`First, text, needle, repl, assertion, ()) => {
  let seg = CorpusUtil.seg_of(text);
  let (edited, changed) =
    CorpusUtil.edit_token(~at, ~keep_id=true, ~needle, ~repl, seg);
  check(bool, "edited", true, changed);
  let before = step(~root=Exp, CachedStatics.empty, Zipper.unzip(seg));
  let after = step(~root=Exp, before, Zipper.unzip(edited));
  assertion(before, after);
};

let unused = (_, after: CachedStatics.t) => {
  check(int, "one unused binder", 1, List.length(after.warning_ids));
  let info =
    Option.value_exn(
      Statics.Map.lookup_exp(Exp.rep_id(after.term), after.info_map),
    );
  check(
    bool,
    "the let synthesizes Int",
    true,
    Typ.fast_equal(info.syn_ty, Typ.temp(Atom(Int))),
  );
};

/* A definition's program record is built by statics. It stays the
   same object even if the info around it needs a new context. */
let analysis = (id, m) =>
  Option.value_exn(Statics.Map.lookup_exp(id, m)).program;

let reused = (before: CachedStatics.t, after: CachedStatics.t, id) =>
  phys_equal(analysis(id, before.info_map), analysis(id, after.info_map));

let shared = (before: CachedStatics.t, after: CachedStatics.t) => {
  let second = (e: Exp.t) =>
    switch (e.term) {
    | Let(_, _, { term: Let(_, d, _), _ }) => d
    | _ => fail("expected two lets")
    };
  check(
    bool,
    "unchanged elaboration",
    true,
    phys_equal(second(before.elaborated), second(after.elaborated)),
  );
  check(
    bool,
    "unchanged analysis",
    true,
    reused(before, after, Exp.rep_id(second(before.term))),
  );
};

/* Both versions must check all 4,000 bindings and the final use. */
let many_bindings = (previous, seg) => {
  let z =
    Zipper.unzip(~direction=Left, seg)
    |> Zipper.remold_regrout(Left, ~root=Exp);
  let st = step(~root=Exp, previous, z);
  check(int, "no errors", 0, List.length(st.error_ids));
  check(bool, "all bindings", true, Id.Map.length(st.info_map) >= 12001);
  let info =
    Option.value_exn(
      Statics.Map.lookup_exp(Exp.rep_id(st.term), st.info_map),
    );
  check(
    bool,
    "body type",
    true,
    Typ.fast_equal(info.syn_ty, Typ.temp(Atom(Bool))),
  );
  st;
};

/* Enter through the text loader. Building the AST directly would
   miss stack overflows in conversion, completion and item assembly. */
let long = members => {
  let lines =
    List.init(4000, ~f=i => "let x" ++ Int.to_string(i) ++ " = true");
  let src =
    members
      ? "module M = {\n"
        ++ String.concat(~sep=";\n", lines)
        ++ "\n} in M.x3999"
      : String.concat(~sep=" in\n", lines) ++ " in\nx3999";
  let seg = Option.value_exn(FastParse.of_text(~root=Exp, src));
  let (new_seg, changed) =
    CorpusUtil.edit_token(
      ~at=`First,
      ~keep_id=true,
      ~needle="true",
      ~repl="false",
      seg,
    );
  check(bool, "edited", true, changed);
  let before = many_bindings(CachedStatics.empty, seg);
  let after = many_bindings(before, new_seg);
  let (kept, rechecked) =
    Id.Map.fold(after.info_map, ~init=(0, 0), ~f=(~key, ~data, (k, r)) =>
      switch ((data: Info.t)) {
      | InfoExp({ user_term: { term: Atom(Bool(value)), _ }, _ }) =>
        let same = reused(before, after, key);
        if (value && same) {
          (k + 1, r);
        } else if (!value && !same) {
          (k, r + 1);
        } else {
          fail("expected only the changed binding to be rechecked");
        };
      | _ => (k, r)
      }
    );
  check(pair(int, int), "kept, rechecked", (3999, 1), (kept, rechecked));
};

let example_text = "let x = 1 in let f = fun n -> n + x in let y = 3 in f(y)";
let definition_ids = (st: CachedStatics.t) =>
  switch (st.term.term) {
  | Let(_, x, { term: Let(_, f, { term: Let(p, y, _), _ }), _ }) => (
      Exp.rep_id(x),
      Exp.rep_id(f),
      Exp.rep_id(y),
      Pat.rep_id(p),
    )
  | _ => fail("expected x, f and y")
  };

/* The changed x is checked. Only a type change invalidates f. Neither
   edit invalidates y, whose new context still has to mention both. */
let dependency = (same_type, before: CachedStatics.t, after: CachedStatics.t) => {
  let (x, f, y, _) = definition_ids(after);
  let kept = reused(before, after);
  let (fresh, _) = whole_check(~probe_ids=Id.Map.empty, after.term);
  check(
    bool,
    "an independent check builds its own y",
    false,
    phys_equal(analysis(y, before.info_map), analysis(y, fresh)),
  );
  check(bool, "recheck x", false, kept(x));
  check(bool, "keep f exactly when x keeps its type", same_type, kept(f));
  check(bool, "keep y in either case", true, kept(y));
  check(
    bool,
    "only changing x's type gives an error",
    same_type,
    List.is_empty(after.error_ids),
  );
};

let changing_x = same_type =>
  example(
    example_text,
    "1",
    same_type ? "2" : "true",
    dependency(same_type),
  );

/* A lost use changes the warning on y without changing any definition. */
let last_use = (before: CachedStatics.t, after) => {
  let (x, f, y, binder) = definition_ids(after);
  check(
    bool,
    "no unused name before",
    true,
    List.is_empty(before.warning_ids),
  );
  check(
    bool,
    "only y becomes unused",
    true,
    List.equal(Id.equal, after.warning_ids, [binder]),
  );
  check(
    bool,
    "keep all three analyses",
    true,
    List.for_all([x, f, y], ~f=reused(before, after)),
  );
};

/* The written parameter owns its uses, highlights and unused warning,
   including when the checker supplies a label around it. */
let parameter_sites = (binder, use, st: CachedStatics.t) => {
  let id = testable(Id.pp, Id.equal);
  let m = st.info_map;
  check(list(id), "no errors", [], st.error_ids);
  let site = (at, others) => {
    let info = Id.Map.find_exn(m, at);
    check(
      option(id),
      "the written x binds this name",
      Some(binder),
      Statics.Map.symbol_id(m, info),
    );
    check(
      list(id),
      "highlight the other end only",
      others,
      Statics.Map.var_highlight_ids(m, info),
    );
  };
  site(binder, Option.to_list(use));
  Option.iter(use, ~f=id => site(id, [binder]));
  check(
    list(id),
    "bound at the written x",
    [binder],
    List.map(Statics.Map.bound_in(m, binder), ~f=(b: Binding.t) => b.id),
  );
  check(
    list(id),
    "warn exactly on the unused x",
    Option.is_some(use) ? [] : [binder],
    st.warning_ids,
  );
};

/* Erase the last use and bring it back. Each step checks the full
   answer against a fresh run as well as the sites read from the tiles. */
let parameter = text =>
  test_case(
    text,
    `Quick,
    () => {
      let seg = CorpusUtil.seg_of(text);
      let (use, binder) =
        switch (List.rev(Test_Editing.find_tiles_by_label(["x"], seg))) {
        | [use, binder, ..._] => (use.id, binder.id)
        | _ => fail("missing parameter or use")
        };
      let (unused, changed) =
        CorpusUtil.edit_token(
          ~at=`Last,
          ~keep_id=true,
          ~needle="x",
          ~repl="1",
          seg,
        );
      check(bool, "removed use", true, changed);
      let run = (previous, seg, use) => {
        let st = step(~root=Exp, previous, Zipper.unzip(seg));
        parameter_sites(binder, use, st);
        st;
      };
      let first = run(CachedStatics.empty, seg, Some(use));
      let next = run(first, unused, None);
      ignore(run(next, seg, Some(use)));
    },
  );

/* Editing a use below an unchanged type declaration keeps its analysis. */
let kept_declaration = (before: CachedStatics.t, after: CachedStatics.t) => {
  let id =
    switch (before.term.term) {
    | TyAlias(_, ty, _) => Typ.rep_id(ty)
    | _ => fail("expected a type declaration")
    };
  let info = (st: CachedStatics.t) =>
    Option.value_exn(Statics.Map.lookup_typ(id, st.info_map));
  check(
    bool,
    "unchanged type declaration keeps its analysis",
    true,
    phys_equal(info(before), info(after)),
  );
};

/* The context that completion reads, before any cursor action. */
let renamed = (before: CachedStatics.t, after: CachedStatics.t) => {
  let hole = (st: CachedStatics.t) =>
    Id.Map.fold(st.info_map, ~init=None, ~f=(~key as _, ~data, found) =>
      switch ((data: Info.t)) {
      | InfoExp({ user_term: { term: EmptyHole, _ }, ctx, _ }) => Some(ctx)
      | _ => found
      }
    )
    |> Option.value_exn;
  let names = ctx =>
    List.filter(["x", "xyz", "T", "U"], ~f=name =>
      Option.is_some(Ctx.lookup_var(ctx, name))
      || Option.is_some(Ctx.lookup_in_term(ctx, TyVar.of_written(name)))
    );
  let expected =
    switch (before.term.term) {
    | Let(_) =>
      shared(before, after);
      ["xyz"];
    | TyAlias(_) => ["U"]
    | _ => fail("expected a value or type alias")
    };
  check(list(string), "new name only", expected, names(hole(after)));
};

/* Every edit predicts the fate of a particular expression. Name
   it by token and occurrence (counting from one in the original
   program), or take the second definition, which may be a hole. */
type witness =
  | KeepsSecond
  | Keeps(string, int)
  | Rechecks(string, int);

let expect_analysis = (seg, witness) =>
  switch (witness) {
  | KeepsSecond => shared
  | Keeps(token, n)
  | Rechecks(token, n) =>
    let matches = Test_Editing.find_tiles_by_label([token], seg);
    let id = List.nth_exn(matches, n - 1).id;
    (
      (before, after) =>
        check(
          bool,
          "analysis kept at " ++ token,
          witness == Keeps(token, n),
          reused(before, after, id),
        )
    );
  };

let replacements = [
  /* The trial expectation for x is unknown on both walks. It fits
     the first signature only. Reusing the trial loses that decision. */
  (
    "a member fits neither definition of T after the signature changes",
    "module M : { type T = Bool; let x : T } = { type T = Float; let x = true } in M.x",
    "Bool",
    "Int",
    Rechecks("true", 1),
  ),
  ("a use appears", "let a = 1 in let b = 2 in b", "2", "a", Keeps("1", 1)),
  (
    "a constructor becomes bound",
    "type T = + A in let x = B in x",
    "A",
    "B",
    Rechecks("B", 1),
  ),
  (
    "an alias behind a resolved module path",
    "type T = Int in module M = { type U = T } in let a : M.U = 1 in let b = a in b + 1",
    "Int",
    "Bool",
    Rechecks("1", 1),
  ),
  (
    "a type from a shadowed module",
    "module M = { type T = Int } in let a : M.T = 1 in module M = { type T = Bool } in let b = a in b + 1",
    "Int",
    "Float",
    Rechecks("1", 1),
  ),
  (
    "a constructor behind a module",
    "type T = + A in module A = {} in let f = fun A -> 1 in f",
    "A",
    "B",
    Rechecks("1", 1),
  ),
  (
    "a value of the same type",
    "let a = 1 in let f = fun n -> n + a in f(2)",
    "1",
    "2",
    KeepsSecond,
  ),
  (
    "a name that is not used",
    "let a = 1 in let f = ? in f",
    "a",
    "v",
    KeepsSecond,
  ),
  (
    "a type behind two aliases",
    "type T = Int in type U = T in let a : U = 1 in type U = Bool in let b = a in b + 1",
    "Int",
    "Float",
    Rechecks("1", 1),
  ),
  (
    "a member of a nested module",
    "module M = { module N = { let x = 1; let y = x }; let p = N.y } in let b = M.p in b + 1",
    "1",
    "true",
    Rechecks("x", 2),
  ),
  (
    "a named signature",
    "type S = { let x : Int; let y : Int } in module O = { module M : S = { let x = 1; let y = 2 } } in O.M.x",
    "Int",
    "Bool",
    Rechecks("1", 1),
  ),
  (
    "a changed expectation under parentheses",
    "let m = ({let a = 1; let b = a} : {let b : Int}) in m.b",
    "Int",
    "Bool",
    Keeps("1", 1),
  ),
  (
    "a constructor's name",
    "type S = Aa + Bb in let h : S = Aa in case h | Aa => 1 | Bb => 2 end",
    "Bb",
    "Cc",
    Rechecks("Aa", 2),
  ),
  (
    "the mode of operators",
    "use Float in let x = 1.0 + 2.0 in let y = x in y",
    "Float",
    "Int",
    Rechecks("1.0", 1),
  ),
  (
    "a type member",
    "module M = { type T = Int; let x = 1 } in type U = M.T in let y : U = M.x in y",
    "Int",
    "Bool",
    Keeps("1", 1),
  ),
  (
    "a type that only the signature around names",
    "type T = Int in module M : { let x : T } = { let x = 1 } in M.x",
    "Int",
    "Bool",
    Rechecks("1", 1),
  ),
  (
    "a constructor that only a pattern names",
    "type T = + A(Int) in let f = fun A(n) -> n in f",
    "Int",
    "Bool",
    Rechecks("n", 2),
  ),
];

/* The same id survives the edit, restoration and replay. Each
   transition must preserve the whole answer and reuse as predicted. */
let replacement = ((_, program, needle, repl, witness), ()) => {
  let seg = CorpusUtil.seg_of(program);
  let expect = expect_analysis(seg, witness);
  let (new_seg, changed) =
    CorpusUtil.edit_token(~at=`First, ~keep_id=true, ~needle, ~repl, seg);
  if (!changed) {
    failwith(program);
  };
  let (a, b) = (Zipper.unzip(seg), Zipper.unzip(new_seg));
  let first = step(~root=Exp, CachedStatics.empty, a);
  List.fold(
    [b, a, b],
    ~init=first,
    ~f=(before, z) => {
      let after = step(~root=Exp, before, z);
      expect(before, after);
      after;
    },
  )
  |> ignore;
};

/* Keep the pieces, hence the ids, when changing the order of two
   neighbours. Leave the last item (which has no delimiter) in place. */
let items = (~root, seg) =>
  ItemSpans.top(~root, seg) |> ItemSpans.keyed |> List.map(~f=snd);
let move_item = (~root, rand, z) => {
  let items =
    Zipper.unselect_and_zip(~erase_buffer=true, z)
    |> items(~root)
    |> Array.of_list;
  let n = Array.length(items);
  if (n < 3) {
    [];
  } else {
    let i = Stdlib.Random.State.int(rand, n - 2);
    Array.swap(items, i, i + 1);
    [Zipper.unzip(List.concat(Array.to_list(items)))];
  };
};

/* As with caret probes, the set of ids can change in the very edit
   that moves or changes a definition. Replay the same choices on undo. */
let with_probe = (rand, z) => {
  let ids = Segment.ids(Zipper.unselect_and_zip(~erase_buffer=true, z));
  switch (Stdlib.Random.State.int(rand, List.length(ids) + 1)) {
  | 0 => z
  | n =>
    Zipper.update_ephemerals(
      _ =>
        Id.Map.singleton(
          List.nth_exn(ids, n - 1),
          Refractors.mk_entry(Probe),
        ),
      z,
    )
  };
};

let edit = n =>
  switch (n mod 5) {
  | 0 => Test_RoundtripFuzz.label_edit(n / 5)
  | 1 => [
      Action.Select(Resize(Local(Left, ByToken))),
      Paste(n mod 2 == 0 ? "true" : "1"),
    ]
  | _ => [Test_RoundtripFuzz.wide_action_of(n / 5)]
  };

/* The quick draw uses one action group on a short source. The full
   draw keeps all sources, including arbitrary omissions, and all steps. */
let draw = (~root, ~short, seed, rand) => {
  let items = Test_RoundtripFuzz.item_programs(~root);
  let programs =
    if (short) {
      Array.filter(items, ~f=s => String.length(s) <= 32);
    } else {
      let (tokens, gone) = Test_CompletionLaw.Broken.source(~root, seed);
      let broken = Test_CompletionLaw.Broken.text(~without=gone, tokens);
      Array.append(items, [|broken|]);
    };
  let (i, left, actions) =
    QCheck.Gen.generate1(~rand, Test_RoundtripFuzz.edits_of(programs).gen);
  let i = !short && seed mod 4 == 0 ? Array.length(programs) - 1 : i;
  let actions = short ? List.take(actions, 1) : actions;
  (programs[i], left, actions);
};

let revisions = (~root, ~short, seed) => {
  let rand = Stdlib.Random.State.make([|seed|]);
  let (program, left, actions) = draw(~root, ~short, seed, rand);
  let history = ref([]);
  let observe = (_, z) => history := [z, ...history^];
  ignore(
    Test_RoundtripFuzz.edited(
      ~root,
      ~observe,
      [|program|],
      ~edit,
      (0, left, actions),
    ),
  );
  let moved = move_item(~root, rand, List.hd_exn(history^));
  let history = List.map(moved @ history^, ~f=with_probe(rand));
  let forward = List.rev(history);
  /* Walk back and forward with a live cache. Editor undo, which drops
     that cache, has a separate law in Test_Undo. */
  let replay = List.tl_exn(history) @ List.tl_exn(forward);
  (program, forward, replay);
};

module Counts = {
  open QuickAndSlow;
  let compared = aim("whole comparisons");
  let forward = aim("forward steps");
  let changed = aim("forward term changes");
  let probes = aim("forward probe changes");
  let kept =
    aim(~minimum=1, "forward term changes keeping an expression analysis");
  let all = [compared, forward, changed, probes, kept];

  /* The analysis survives a new location or context even when the
     surrounding info needs replacing. Only count expression analyses. */
  let transition = (a: CachedStatics.t, b: CachedStatics.t) => {
    reach(forward);
    if (!Bool.equal(a.probe_all, b.probe_all)
        || !Id.Map.equal(Unit.equal, a.probe_ids, b.probe_ids)) {
      reach(probes);
    };
    if (!exact_term(a.term, b.term)) {
      reach(changed);
      if (Id.Map.existsi(a.info_map, ~f=(~key, ~data) =>
            switch (data: Info.t, Statics.Map.lookup_exp(key, b.info_map)) {
            | (InfoExp(e), Some(f)) => phys_equal(e.program, f.program)
            | _ => false
            }
          )) {
        reach(kept);
      };
    };
  };
};

/* Every revision, even one left unchanged by an inapplicable action,
   agrees with reading and checking it anew. */
let agrees_after_edits = ((short, members, seed)) => {
  let root: Sort.t = members ? Mod : Exp;
  let (program, forward, replay) = revisions(~root, ~short, seed);
  let check = (previous, z) =>
    switch (step(~root, previous, z)) {
    | st =>
      QuickAndSlow.reach(Counts.compared);
      st;
    | exception exn =>
      QCheck.Test.fail_reportf(
        "checking a revision, seed %d, %s\n%s",
        seed,
        program,
        Exn.to_string(exn),
      )
    };
  let initial = check(CachedStatics.empty, List.hd_exn(forward));
  let last =
    List.fold(
      List.tl_exn(forward),
      ~init=initial,
      ~f=(previous, z) => {
        let next = check(previous, z);
        Counts.transition(previous, next);
        next;
      },
    );
  ignore(List.fold(replay, ~init=last, ~f=check));
  true;
};

let histories = (~short) =>
  QCheck.map(
    ~rev=((_, members, seed)) => (members, seed),
    ((members, seed)) => (short, members, seed),
    QCheck.(pair(bool, int_bound(0xffffff))),
  );

let law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=500,
    ~slow_cases=histories(~short=false),
    ~aims=Counts.all,
    "each edit, move and replay agrees with a fresh whole check",
    histories(~short=true),
    agrees_after_edits,
  );

/* Draw a suffix and a name that can already occur in it. The type
   scopes generator can share a type at several sites. These are
   different source occurrences, so give each its own annotation. */
let suffix = {
  open QCheck.Gen;
  module Alpha = Test_Statics_AlphaRenaming;
  module Mentions = Test_UnusedWarnings.Mentions;
  module Labels = Test_LabeledLiteral;
  module Modules = Test_Evaluator_ModuleLaws;
  oneof([
    map(e => ("free", Alpha.term(Left, e)), Alpha.program(~closed=false)),
    map(
      e =>
        (
          TypeScopes.free,
          Grammar.map_exp_annotation(_ => IdTagged.IdTag.fresh(), e),
        ),
      TypeScopes.gen_program(~copies=false),
    ),
    map(
      (p: Mentions.program) => ("A", AtOnce.exp(p.text)),
      Mentions.program,
    ),
    map(l => ("y", AtOnce.exp(Labels.print(l))), Labels.literal),
    map(m => ("x", AtOnce.exp(Modules.program_of(m))), Modules.gen_drawn),
  ]);
};

let scopes = (~short) => {
  let body =
    short
      ? QCheck.Gen.map(
          b => ("x", IdTagged.FreshGrammar.Exp.bool(b)),
          QCheck.Gen.bool,
        )
      : suffix;
  QCheck.make(
    ~print=
      ((is_type, (name, e))) =>
        (is_type ? "type " : "let ")
        ++ name
        ++ " above "
        ++ QCheck_Util.show_core_exp(e),
    QCheck.Gen.pair(QCheck.Gen.bool, body),
  );
};

/* For edits to the term itself, take the probe requests from the
   input too. No syntax conversion lies between these versions. */
let checked_term = (~probes=Test_Evaluator_Prelude.no_probes, previous, term) => {
  let settings = {
    ...settings,
    probe_all: probes.all,
  };
  let probe_ids = Test_Evaluator_Prelude.probe_ids(probes);
  let st =
    CachedStatics.init_from_term(
      ~previous,
      ~settings,
      ~probe_ids,
      ~is_dynamic_term=false,
      term,
    );
  IncrementalCheck.require(
    "checked the given term",
    exact_term(term, st.term),
  );
  IncrementalCheck.require(
    "kept a walk for the next edit",
    Option.is_some(st.definitions),
  );
  compare_walk(~settings, ~previous, ~probe_ids, st);
  st;
};

/* Inserting or deleting a binder changes the paths and contexts below.
   The untouched independent definition must still keep its analysis. */
let keeps_independent = ((is_type, (name, body))) => {
  module G = IdTagged.FreshGrammar;
  let d = G.Exp.int(0);
  let base = G.Exp.let_(G.Pat.var("spare"), d, body);
  let inserted =
    is_type
      ? G.Exp.ty_alias(G.TPat.var(name), G.Typ.int(), base)
      : G.Exp.let_(G.Pat.var(name), G.Exp.bool(true), base);
  let a = checked_term(CachedStatics.empty, base);
  let b = checked_term(a, inserted);
  let c = checked_term(b, base);
  let id = Exp.rep_id(d);
  IncrementalCheck.require("insert keeps spare", reused(a, b, id));
  IncrementalCheck.require("delete keeps spare", reused(b, c, id));
  true;
};

let context_law =
  QuickAndSlow.law(
    ~quick=2,
    ~count=300,
    ~slow_cases=scopes(~short=false),
    "an independent definition survives changing scope with the whole answer intact",
    scopes(~short=true),
    keeps_independent,
  );

/* Exercise the edits used to test incremental evaluation, including
   replacing type arguments, breaking signatures and editing quotations.
   The arbitrary expressions include rule fragments in holes. The
   grammar has two levels here, as in Test_Exp. Each further level
   builds a whole tree of generators before the first draw. */
let program_edits = {
  open QCheck;
  let programs =
    oneof([
      Programs.arb(Programs.running),
      Programs.arb({
        ...Programs.running,
        shadows: true,
        stuck: true,
      }),
      QCheck_Util.arb_exp_full(~size=12, ~fuel=3, ~loose_rules=true, ()),
      QCheck_Util.arb_program(),
      QCheck_Util.arb_program(~root=Mod, ()),
      make(
        Gen.map(Programs.parse, QCheck_Util.gen_shadowing(~quick=false)),
      ),
    ]);
  triple(
    programs,
    list_size(
      Gen.int_range(1, 3),
      make(~print=ProgramEdits.show, ProgramEdits.gen),
    ),
    make(~print=ProgramEdits.show_probing, ProgramEdits.gen_probing),
  )
  |> set_print(((program, edits, probing)) =>
       String.concat(
         ~sep="\n",
         [
           Programs.show(program),
           ProgramEdits.show_probing(probing),
           ...List.map(edits, ~f=ProgramEdits.show),
         ],
       )
     );
};

/* The initial term and every result must agree, including a request
   with no applicable edit, which can still change probes. */
let after_term_edits = ((program, edits, probing)) => {
  let run = (previous, term) => {
    let probes = ProgramEdits.probes_of(term, probing);
    let next = checked_term(~probes, previous, term);
    QuickAndSlow.reach(Counts.compared);
    next;
  };
  let first = checked_term(CachedStatics.empty, program);
  QuickAndSlow.reach(Counts.compared);
  List.fold(
    edits,
    ~init=first,
    ~f=(previous: CachedStatics.t, edit) => {
      let next = run(previous, ProgramEdits.apply(edit, previous.term));
      Counts.transition(previous, next);
      next;
    },
  )
  |> ignore;
  true;
};

let quoted_edit = st => {
  let program =
    Programs.parse("let d = of_alfa_exp 1 end in let a = true in a");
  let edit = ProgramEdits.Number(0, true);
  IncrementalCheck.require(
    "changed a number in a quotation",
    Programs.has_quotation(program)
    && !exact_term(program, ProgramEdits.apply(edit, program)),
  );
  (program, [edit], ProgramEdits.gen_probing(st));
};

let edit_law =
  QuickAndSlow.law(
    ~quick=1,
    ~count=200,
    ~aims=Counts.all,
    ~slow_cases=program_edits,
    "each change of a term and its probes agrees with a fresh check",
    QCheck.make(quoted_edit),
    after_term_edits,
  );

/* Prefer an edit to a type, including within a signature, then a
   term or a name. Try choices on the original pieces so that the
   fixture is independent of the checker's response. */
let item_edit = (~keep_id, ~at, ~program, seg) => {
  let choices = [
    ("Int", "Bool"),
    ("1", "true"),
    ("2", "a"),
    (EditorWork.literal(1), "true"),
    ("a", "arg"),
    ("x", "value"),
  ];
  switch (
    List.find_map(
      choices,
      ~f=((needle, repl)) => {
        let (after, changed) =
          CorpusUtil.edit_token(~keep_id, ~at, ~needle, ~repl, seg);
        changed ? Some(after) : None;
      },
    )
  ) {
  | None => fail("no editable token in " ++ program)
  | Some(s) => s
  };
};

/* Every source, including hidden types, functions over modules and
   quoted judgments, gets a semantic edit under both id policies. */
let every_item = (~root, ()) => {
  let programs = Test_RoundtripFuzz.item_programs(~root);
  check(bool, "item sources", true, Array.length(programs) > 0);
  Array.iter(
    programs,
    ~f=program => {
      let seg =
        MakeTerm.semantic_source(Test_RoundtripFuzz.load(~root, program));
      let first = item_edit(~keep_id=true, ~at=`First, ~program, seg);
      let last = item_edit(~keep_id=false, ~at=`Last, ~program, seg);
      let start = step(~root, CachedStatics.empty, Zipper.unzip(seg));
      List.fold(
        [first, seg, last],
        ~init=start,
        ~f=(previous, s) => {
          let next =
            switch (step(~root, previous, Zipper.unzip(s))) {
            | st => st
            | exception exn => fail(program ++ "\n" ++ Exn.to_string(exn))
            };
          if (exact_term(previous.term, next.term)) {
            fail("no semantic edit in " ++ program);
          };
          next;
        },
      )
      |> ignore;
    },
  );
  print_endline(
    Printf.sprintf("All %d item programs checked", Array.length(programs)),
  );
};

let literals = (st: CachedStatics.t) =>
  Id.Map.fold(st.info_map, ~init=[], ~f=(~key, ~data, acc) =>
    switch ((data: Info.t)) {
    | InfoExp({ user_term: { term: Atom(Int(n)), _ }, _ }) => [
        (key, n),
        ...acc,
      ]
    | _ => acc
    }
  );

/* Moving independent definitions should keep both analyses, even
   though each is now checked under a different set of parents. */
let independent_move = (before, after: CachedStatics.t) => {
  check(int, "no errors after move", 0, List.length(after.error_ids));
  let kept =
    List.count(literals(after), ~f=((id, _)) => reused(before, after, id));
  check(int, "both definitions kept", 2, kept);
};

/* Which of two declarations a path starts at is a matter of their order,
   and neither changes. */
let reordered = (~root=Sort.Exp, ~after=(_, _) => (), program, ()) => {
  let items = items(~root, CorpusUtil.seg_of(~root, program));
  let swapped =
    switch (items) {
    | [a, b, c, ...rest] => [b, a, c, ...rest]
    | _ => fail("expected three items")
    };
  let run = (previous, parts) =>
    step(~root, previous, Zipper.unzip(List.concat(parts)));
  let start = run(CachedStatics.empty, items);
  List.fold(
    [swapped, items],
    ~init=start,
    ~f=(previous, parts) => {
      let next = run(previous, parts);
      check(
        bool,
        "items moved",
        false,
        exact_term(previous.term, next.term),
      );
      after(previous, next);
      next;
    },
  )
  |> ignore;
};

/* No answer at a deleted binding may survive in the next map. */
let remove_binding = () => {
  let seg = CorpusUtil.seg_of("let a = 1 in 2");
  let before = step(~root=Exp, CachedStatics.empty, Zipper.unzip(seg));
  let tail = items(~root=Exp, seg) |> List.tl_exn |> List.concat;
  let after = step(~root=Exp, before, Zipper.unzip(tail));
  check(int, "only the literal remains", 1, Id.Map.length(after.info_map));
};

/* Checking h first changes which fresh name the normal form of T gets. */
let quantified = (program, ()) => {
  let items = items(~root=Exp, CorpusUtil.seg_of(program));
  let without =
    switch (items) {
    | [a, _, ...rest] => [a, ...rest]
    | _ => fail("expected two definitions")
    };
  List.fold(
    [without, items], ~init=CachedStatics.empty, ~f=(previous, items) =>
    step(~root=Exp, previous, Zipper.unzip(List.concat(items)))
  )
  |> ignore;
};

/* Substituting a free a for b must rename the binder of a, keeping
   each occurrence's id. Only b is replaced by the argument's id. */
let capture = () => {
  module F = IdTagged.FreshGrammar;
  let arg = F.Typ.var("a");
  let b = F.Typ.var("b");
  List.iter(
    [F.Typ.poly, F.Typ.rec_, F.Typ.typ_abs],
    ~f=bind => {
      let binder = F.TPat.var("a");
      let use = F.Typ.var("a");
      let ty = bind(binder, F.Typ.arrow(use, b));
      let actual = Typ.subst(arg, F.TPat.var("b"), ty);
      let ids = (p, x, y) => [
        TPat.rep_id(p),
        Typ.rep_id(x),
        Typ.rep_id(y),
      ];
      let found =
        switch (actual.term) {
        | Poly(p, { term: Arrow(x, y), _ })
        | TypAbs(p, { term: Arrow(x, y), _ })
        | Rec(p, { term: Arrow(x, y), _ }) => ids(p, x, y)
        | _ => fail("expected the same binder over an arrow")
        };
      check(
        bool,
        "binder, renamed use and substituted argument keep their ids",
        true,
        List.equal(Id.equal, ids(binder, use, arg), found),
      );
      check(
        list(string),
        "argument stays free",
        ["a"],
        List.map(Typ.free_vars(actual), ~f=TyVar.written),
      );
    },
  );
};

let statement = () => {
  let seg = CorpusUtil.seg_of(~root=Mod, "let a = 1; a + 1; let b = 3");
  let (edited, changed) =
    CorpusUtil.edit_token(~keep_id=true, ~needle="3", ~repl="4", seg);
  check(bool, "edited", true, changed);
  let before = step(~root=Mod, CachedStatics.empty, Zipper.unzip(seg));
  let after = step(~root=Mod, before, Zipper.unzip(edited));
  let expression = (st: CachedStatics.t) =>
    switch (st.elaborated.term) {
    | Module([_, { term: ModExp(e), _ }, ..._]) => e
    | _ => fail("expected a statement")
    };
  check(
    bool,
    "kept statement",
    true,
    phys_equal(expression(before), expression(after)),
  );
};

/* An id under a fold can be hidden from the zipper. Use the
   expression itself to pick this member, even if both read 1. */
let member_targets = (~root, program, ()) => {
  let z = Zipper.unzip(CorpusUtil.seg_of(~root, program));
  let before = step(~root, CachedStatics.empty, z);
  check(int, "well typed", 0, List.length(before.error_ids));
  let members = literals(before);
  check(int, "two identical literals", 2, List.length(members));
  let statics = PageStatics.local(before.info_map);
  List.iter(
    members,
    ~f=((id, _)) => {
      let probe = AutoProbePerform.toplevel_def_body_id(~statics, ~id);
      check(
        bool,
        "probe this literal",
        true,
        Option.equal(Id.equal, Some(id), probe),
      );
    },
  );
};

/* Changing one member must leave its independent neighbour available. */
let keep_member = (~root, program, ()) => {
  let z = Zipper.unzip(CorpusUtil.seg_of(~root, program));
  let before = step(~root, CachedStatics.empty, z);
  let changed = ProgramEdits.apply(Number(0, false), before.term);
  let after = checked_term(before, changed);
  check(int, "well typed after edit", 0, List.length(after.error_ids));
  let remaining =
    List.filter(literals(after), ~f=((_, n)) =>
      Util.Bigint.equal(n, Util.Bigint.one)
    );
  switch (remaining) {
  | [(id, _)] =>
    check(bool, "unchanged member kept", true, reused(before, after, id))
  | _ => fail("expected one remaining literal")
  };
};

let module_paths: list((string, Sort.t, string)) = [
  ("at the module root", Mod, "let a = 1; let b = 1"),
  ("in a bare module", Exp, "{let a = 1; let b = 1}"),
  ("below a let", Exp, "let m = {let a = 1; let b = 1} in m.b"),
  ("under parentheses", Exp, "let m = ({let a = 1; let b = 1}) in m.b"),
  ("under a projector", Exp, "let m = ^^fold({let a = 1; let b = 1}) in m.b"),
  (
    "under an ascription",
    Exp,
    "let m = ({let a = 1; let b = 1} : {let b : Int}) in m.b",
  ),
  (
    "under both wrappers",
    Exp,
    "let m = (^^fold(({let a = 1; let b = 1}) : {let b : Int})) in m.b",
  ),
  ("nested in a member", Mod, "let m = ({let a = 1; let b = 1})"),
  ("as a wrapped statement", Exp, "({let a = 1; let b = 1})"),
  (
    "inside a written signature",
    Exp,
    "module M : {let b : Int} = {let a = 1; let b = 1} in M.b",
  ),
];

let probe = () => {
  let before =
    step(
      ~root=Exp,
      CachedStatics.empty,
      Zipper.unzip(
        CorpusUtil.seg_of("let a = 1 in let f = fun x -> x + a in f(3)"),
      ),
    );
  let (p, d) =
    switch (before.term.term) {
    | Let(p, d, _) => (Pat.rep_id(p), Exp.rep_id(d))
    | _ => fail("expected a binding")
    };
  List.fold(
    [Some(p), Some(d), None],
    ~init=before,
    ~f=(previous, probe) => {
      let probes = {
        ...Test_Evaluator_Prelude.no_probes,
        own: Option.to_list(probe),
      };
      let after = checked_term(~probes, previous, before.term);
      shared(before, after);
      after;
    },
  )
  |> ignore;
};

let expect_a = (~binder, ~probe_all, ids, targets, id) => {
  let explicit = List.mem(ids, id, ~equal=Id.equal);
  let refs: Binding.s =
    explicit
      ? [
        {
          id: binder,
          name: "a",
        },
      ]
      : [];
  let expected: option(Sample.capture_spec) =
    probe_all || explicit
      ? Some({
          refs,
          full: false,
        })
      : None;
  check(
    bool,
    "capture the exact binder only at explicit sites",
    true,
    Option.equal(
      Sample.equal_capture_spec,
      expected,
      Id.Map.find(targets, id),
    ),
  );
};

/* Probe both an occurrence and the pattern that binds it. Only an
   explicit probe asks for the binding, even when all sites are active. */
let probe_references = () => {
  let before =
    step(
      ~root=Exp,
      CachedStatics.empty,
      Zipper.unzip(CorpusUtil.seg_of("let a = 1 in let b = a in b")),
    );
  let (binder, use) =
    switch (before.term.term) {
    | Let(p, _, { term: Let(_, a, _), _ }) => (
        Pat.rep_id(p),
        Exp.rep_id(a),
      )
    | _ => fail("expected a and its use")
    };
  let both = [binder, use];
  List.fold(
    [
      (false, both),
      (true, [use]),
      (true, []),
      (false, []),
      (false, [binder]),
    ],
    ~init=before,
    ~f=(previous, (probe_all, ids)) => {
      let probes = {
        ...Test_Evaluator_Prelude.no_probes,
        all: probe_all,
        own: ids,
      };
      let after = checked_term(~probes, previous, before.term);
      List.iter(both, ~f=expect_a(~binder, ~probe_all, ids, after.targets));
      after;
    },
  )
  |> ignore;
};

/* A lazy input once closed over the pass which held the previous walk.
   Counting fields by walking JS objects would miss that edge. Give each
   walk a private marker and let V8 count the survivors after a full GC.
   Keep the last walk live through the count. */
let walk_counter = () => {
  open Js_of_ocaml;
  let mark =
    Js.Unsafe.eval_string(
      {|(() => {
          class Walk {}
          const key = Symbol();
          return walk => {
            if (walk) { walk[key] = new Walk(); return 0; }
            return process.getBuiltinModule("v8").queryObjects(Walk);
          };
        })()|},
    );
  let count = (walk): int =>
    Js.Unsafe.fun_call(mark, [|Js.Unsafe.inject(walk)|]);
  (walk => ignore(count(walk)), () => count(0));
};
/* Keep changing a's type, then optionally remove it with b left in
   place. An independent b must actually survive the removal. */
let change_type = (~remove, record) => {
  let seg =
    CorpusUtil.seg_of(
      remove ? "let a = 1 in let b = 2 in b" : "let a = 1 in let b = a in b",
    );
  let (changed, did_change) =
    CorpusUtil.edit_token(~keep_id=true, ~needle="1", ~repl="true", seg);
  check(bool, "both versions made", true, did_change);
  let versions = [|Zipper.unzip(seg), Zipper.unzip(changed)|];
  let run = (previous, z) => {
    let st =
      CachedStatics.init(
        ~previous,
        ~settings,
        ~root=Exp,
        ~is_dynamic_term=false,
        ~stitch=Fn.id,
        z,
      );
    record(st);
    st;
  };
  let rec edit = (n, previous) =>
    n == 0 ? previous : edit(n - 1, run(previous, versions[n mod 2]));
  let last = edit(100, CachedStatics.empty);
  if (remove) {
    let rest = items(~root=Exp, seg) |> List.tl_exn |> List.concat;
    let next = run(last, Zipper.unzip(rest));
    switch (next.term.term) {
    | Let(_, d, _) =>
      check(
        bool,
        "kept b after deleting a",
        true,
        reused(last, next, Exp.rep_id(d)),
      )
    | _ => fail("expected the surviving binding")
    };
    next;
  } else {
    last;
  };
};

/* Retaining a map or a single obsolete definition without its walk
   must be visible as well. Both current documents stay live. */
let retained = () => {
  let (mark_walk, walks) = walk_counter();
  let (mark_map, maps) = walk_counter();
  let (mark_program, programs) = walk_counter();
  let record = (st: CachedStatics.t) => {
    mark_walk(Option.value_exn(st.definitions));
    mark_map(st.info_map);
    switch (st.term.term) {
    | Let(_, d, _) => mark_program(analysis(Exp.rep_id(d), st.info_map))
    | _ => fail("expected a binding")
    };
  };
  let dependent = change_type(~remove=false, record);
  let deleted = change_type(~remove=true, record);
  let alive = (walks(), maps(), programs());
  check(
    bool,
    "both walks exist",
    true,
    Option.is_some(dependent.definitions)
    && Option.is_some(deleted.definitions),
  );
  check(
    triple(int, int, int),
    "only the current walks, maps and first definitions",
    (2, 2, 2),
    alive,
  );
};

/* Isolate inputs which usually change together. In particular, swapping
   the same two entries changes whether A reads a module or a constructor.
   And the type behind a constructor, or the target of a module alias,
   can change without changing the entry that mentions it. */
let input_changes = () => {
  let entry = (name, typ): Ctx.var_entry => {
    let id = Id.mk();
    {
      name: TyVar.at(name, Binder(id)),
      id,
      typ,
      custom_statics: None,
      stands_for: None,
    };
  };
  let check_change = (why, e, before, after) => {
    let needs =
      DefinitionInputs.inputs(~ctx=before, ~expected=None, Statement(e));
    check(bool, why, false, DefinitionInputs.same(~before, ~after, needs));
  };
  let t = TyVar.of_written("T");
  let id = Id.mk();
  let scope = atom => Ctx.extend_alias(ctx, t, id, Typ.temp(Atom(atom)));
  let a = IdTagged.FreshGrammar.Exp.constructor("A", None);
  let ctor = Ctx.ConstructorEntry(entry("A", Typ.temp(Var(t))));
  let m = entry("A", Typ.temp(Sig(Closed(ClosedSig.of_items([])))));
  let value = Ctx.VarEntry(m);
  let with_ctor = atom => Ctx.extend(scope(atom), ctor);
  check_change(
    "constructor or module",
    a,
    Ctx.extend(with_ctor(Int), value),
    Ctx.extend(Ctx.extend(scope(Int), value), ctor),
  );
  check_change(
    "type behind the constructor",
    a,
    with_ctor(Int),
    with_ctor(Bool),
  );
  let alias =
    Ctx.VarEntry({
      ...entry("b", m.typ),
      stands_for: Some(Typ.temp(Var(m.name))),
    });
  let via = target => Ctx.extend(Ctx.extend(ctx, target), alias);
  check_change(
    "path behind a module alias",
    IdTagged.FreshGrammar.Exp.var("b"),
    via(value),
    via(
      Ctx.VarEntry({
        ...m,
        typ: Typ.temp(Unknown(Internal)),
      }),
    ),
  );
  check_change(
    "a livelit can read the whole context",
    Exp.fresh(LivelitName("l")),
    ctx,
    scope(Int),
  );
};

let tests = (
  "TypesByDefinition",
  [
    test_case(
      "unused binder and root type",
      `Quick,
      example("let x = 1 in\nlet y = 2 in\ny + 1", "2", "3", unused),
    ),
    test_case(
      "value renamed above a hole",
      `Quick,
      example("let x = 1 in\nlet y = ¿ in\ny", "x", "xyz", renamed),
    ),
    test_case(
      "type renamed above a hole",
      `Quick,
      example("type T = Int in\nlet y = ¿ in\ny", "T", "U", renamed),
    ),
    parameter("let f : (x=Int) -> Int = fun x -> x in f"),
    parameter("let f : (x=(x=Int)) -> Int = fun x -> x in f"),
    parameter("let f : (x=Int) -> Int = fun (x) -> x in f"),
    parameter("let f : (x=Int) -> Int = fun (x=x) -> x in f"),
    parameter("let f : Int -> Int = fun x -> x in f"),
    test_case("same type keeps f and y", `Quick, changing_x(true)),
    test_case(
      "only the use of y is removed",
      `Quick,
      example(~at=`Last, example_text, "y", "3", last_use),
    ),
    test_case(
      "new type invalidates f but keeps y",
      `Quick,
      changing_x(false),
    ),
    test_case(
      "a type and a module of one name change places",
      `Quick,
      reordered(
        "module A = { type T = Int } in type A = (T=Bool) in let f : A.T = 1 in f",
      ),
    ),
    test_case(
      "independent changes to definition inputs",
      `Quick,
      input_changes,
    ),
    test_case(
      "type aliases change places behind a module",
      `Quick,
      reordered(
        "type A = Int in type A = Bool in module A = {} in let x : A = 1 in x",
      ),
    ),
    test_case("a statement at Mod", `Quick, statement),
    test_case(
      "probes capture the named binder while probe_all changes",
      `Quick,
      probe_references,
    ),
    test_case("a probe moves from binder to definition", `Quick, probe),
    /* These larger recursive examples can each exceed the quick
       budget. The reduced recursive T(a) below exposes the same
       lost occurrence id, and runs on every quick check. */
    test_case(
      "type function beside implicit quantification",
      `Slow,
      quantified(
        "type T(a) = Either(a, _)(T(a)) in let h : a -> T = fun y -> 1 in let x : T(Int) = ? in x",
      ),
    ),
    test_case(
      "independent bindings change places",
      `Quick,
      reordered(~after=independent_move, "let a = 1 in let b = 2 in a + b"),
    ),
    test_case(
      "independent members change places",
      `Quick,
      reordered(
        ~root=Mod,
        ~after=independent_move,
        "let a = 1; let b = 2; a + b",
      ),
    ),
    test_case("deleting a binding drops its answers", `Quick, remove_binding),
    test_case("walks retained after type changes", `Slow, retained),
    test_case(
      "every item program changes at Exp",
      `Slow,
      every_item(~root=Exp),
    ),
    test_case(
      "every item program changes at Mod",
      `Slow,
      every_item(~root=Mod),
    ),
    test_case("4000 lets", `Slow, () => long(false)),
    test_case("4000 members", `Slow, () => long(true)),
    test_case(
      "a kept type declaration",
      `Quick,
      example(
        "type T = Int in let x : T = 1 in x",
        "1",
        "true",
        kept_declaration,
      ),
    ),
    test_case(
      "freshening a recursive type keeps the source id of a",
      `Quick,
      quantified(
        "type T(a) = T(a) in let h : a -> T = ? in let x : T = ? in x",
      ),
    ),
    test_case(
      "freshening in a sum keeps the ids of both uses",
      `Slow,
      quantified(
        "type T(a) = + A(a) + B(T(a)) in let h : a -> T = ? in let x : T = ? in x",
      ),
    ),
    test_case("renaming never erases occurrence ids", `Quick, capture),
    test_case("a named binder keeps its site", `Quick, binder_site),
    test_case("a single pairing of generated ids", `Quick, fresh_links),
    test_case(
      "a supplied context gets its own answer",
      `Quick,
      provided_context,
    ),
    test_case(
      "an expectation or result gets its own answer",
      `Quick,
      other_modes,
    ),
    test_case(
      "signed zero is observable in an elaboration",
      `Quick,
      different_literals(Float(0.0), Float(-0.0)),
    ),
    test_case(
      "strings shaped like ids are literal data",
      `Quick,
      different_literals(
        String(Id.to_string(Id.mk())),
        String(Id.to_string(Id.mk())),
      ),
    ),
  ]
  @ List.map(replacements, ~f=((name, _, _, _, _) as r) =>
      test_case(
        "changed, undone and redone: " ++ name,
        `Quick,
        replacement(r),
      )
    )
  @ List.concat_map(module_paths, ~f=((path, root, program)) =>
      [
        test_case("probe " ++ path, `Quick, member_targets(~root, program)),
        test_case("reuse " ++ path, `Quick, keep_member(~root, program)),
      ]
    )
  @ [
    test_case(
      "reuse inside a parenthesized chain",
      `Quick,
      keep_member(~root=Exp, "(let a = 1 in let b = 1 in b)"),
    ),
    test_case(
      "reuse inside an annotated chain",
      `Quick,
      keep_member(
        ~root=Exp,
        "let m = (let a = 1 in let b = 1 in b) : Int in m",
      ),
    ),
  ]
  @ law
  @ context_law
  @ edit_law,
);

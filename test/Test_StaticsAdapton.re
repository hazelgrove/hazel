/* Hazel report 98's first experiment: Hazel's statics, one top-level definition at a time, memoized with adapton-ml.
 *
 * A program's chain of top-level lets is analyzed from outside the statics: one thunk per definition, named by its
 * let's tile id (report 98, section 5: an edited node keeps its id), whose argument is the context coming in (Ctx.t,
 * an association list for now) and the definition; it runs Statics.uexp_to_info_map on that let alone and returns its
 * info and the context going out. When an edit leaves a definition's type unchanged, the context going out is equal,
 * so the thunks after it are put with equal arguments and keep their results: Adapton's early cutoff.
 *
 * Synthetic programs, n pairs of definitions: let a_i = i in let b_i = a_i + b_(i-1) in ..., ending b_(n-1). Edits
 * change a_k's literal in place, keeping its id, as the editor does: to k + 1000 (its type unchanged), or to 1.5 (its
 * type changed, so every later definition's context changes too, the whole context being the thunks' argument).
 * Each edit is timed against the whole program's statics, and the two final contexts must bind the same names.
 *
 * The second variant keeps the context in an Adapton hash trie (Adapton/adapton-ml#3), keyed by variable name, one
 * version per binding. A definition's thunk takes the trie, not the whole context: it looks up the variables its
 * definition mentions (an over-approximation of its free variables: a locally bound name found outside is shadowed),
 * analyzes the definition in builtins plus what it found, and returns the entries its pattern binds. A lookup depends
 * on its own path through the trie, so a change to one binding's type re-runs only the definitions that look it up. */
open Haz3lcore;
open Language;

/* each b_i small (a_i + b_(i-1)) or large: a sum of six conditional terms over a_i and b_(i-1), about 60 nodes,
   still an Int whatever a_i's type (an error at a non-Int operand stays local), still mentioning only those two */
/* the chain shape: each b has its predecessor's type, b_0 = a_0 and
   b_i = if a_i > 0 then b_(i-1) else b_(i-1), so a Float at a_0 changes
   every b's type, a type change that cascades through the whole program */
let chain = ref(false);

let b_body = (large: bool, i: int): string => {
  let a = Printf.sprintf("a%d", i);
  let prev = i == 0 ? "0" : Printf.sprintf("b%d", i - 1);
  chain^
    ? i == 0
        ? a : Printf.sprintf("(if %s > 0 then %s else %s)", a, prev, prev)
    : large
        ? String.concat(
            ~sep=" + ",
            List.init(6, ~f=j =>
              Printf.sprintf(
                "(if %s > %d then %s * %d - %s else %s + %d)",
                a,
                j,
                a,
                j + 2,
                prev,
                prev,
                j,
              )
            ),
          )
        : Printf.sprintf("%s + %s", a, prev);
};

let program_text = (~large=false, n: int): string => {
  let b = Stdlib.Buffer.create((large ? 400 : 64) * n);
  for (i in 0 to n - 1) {
    Stdlib.Buffer.add_string(
      b,
      Printf.sprintf(
        "let a%d = %d in\nlet b%d = %s in\n",
        i,
        i,
        i,
        b_body(large, i),
      ),
    );
  };
  Stdlib.Buffer.add_string(b, Printf.sprintf("b%d\n", n - 1));
  Stdlib.Buffer.contents(b);
};

let term_of_text = (text: string): Exp.t =>
  MakeTerm.from_zip_for_sem(Test_Editing.parse_text(text), ~root=Exp).term;

/* the program of [program_text], built without parsing it whole: parsing one text costs far more than linear time in
   its length (2,000 definitions took 35 minutes on CI), so each pair of lets is parsed alone, as
   [let ai = i in let bi = ... in bi], and the pairs are linked, the last one's body ending the program */
let program_term = (~large=false, n: int): Exp.t => {
  let piece = i =>
    term_of_text(
      Printf.sprintf(
        "let a%d = %d in\nlet b%d = %s in\nb%d\n",
        i,
        i,
        i,
        b_body(large, i),
        i,
      ),
    );
  let rec link = (i, last: option(Exp.t)) =>
    if (i < 0) {
      Option.value_exn(last);
    } else {
      let e = piece(i);
      switch (e.term) {
      | Let(pa, da, {term: Let(pb, db, body_b), annotation: ann_b}) =>
        let rest =
          switch (last) {
          | Some(r) => r
          | None => body_b
          };
        let inner: Exp.t = {
          term: Let(pb, db, rest),
          annotation: ann_b,
        };
        link(
          i - 1,
          Some({
            term: Let(pa, da, inner),
            annotation: e.annotation,
          }),
        );
      | _ => failwith("program_term: a piece is not two lets")
      };
    };
  link(n - 1, None);
};

/* the chain of top-level lets: (the let, its pattern, its definition), and the body at the end */
let rec lets = (e: Exp.t, acc) =>
  switch (e.term) {
  | Let(p, def, body) => lets(body, [(e, p, def), ...acc])
  | _ => (List.rev(acc), e)
  };

let ctx0 = Builtins.ctx_init(None);
let analyses = ref(0);

/* ---- Aggregation by reduction over the level tree of definitions (report 100's fair comparison) ----
   DefStatics sums every item with the chain below it, in a second pass. Here the same outputs are reductions over the
   level tree of definitions: a thunk per tree node combines its left subtree, its own definition and its right
   subtree, so an edit re-runs only the thunks on its path to the root, and each output is its own tree of thunks, cut
   off on its own. A list is kept as a tree (a rope): concatenating is one node. */
type rope =
  | RE
  | RL(list(Id.t))
  | RC(rope, rope);
let rcat = (a: rope, b: rope): rope =>
  switch (a, b) {
  | (RE, x)
  | (x, RE) => x
  | _ => RC(a, b)
  };
let rleaf = (l: list(Id.t)): rope => List.is_empty(l) ? RE : RL(l);
let rec rflat = (r: rope, acc: list(Id.t)): list(Id.t) =>
  switch (r) {
  | RE => acc
  | RL(l) => l @ acc
  | RC(a, b) => rflat(a, rflat(b, acc))
  };

/* sorted lists of names, as sets: a canonical form, so equal sets compare equal */
let rec s_union = (a: list(string), b: list(string), acc: list(string)) =>
  switch (a, b) {
  | ([], rest)
  | (rest, []) => List.rev_append(acc, rest)
  | ([x, ...a'], [y, ...b']) =>
    let c = String.compare(x, y);
    c == 0
      ? s_union(a', b', [x, ...acc])
      : c < 0 ? s_union(a', b, [x, ...acc]) : s_union(a, b', [y, ...acc]);
  };
let rec s_diff = (a: list(string), b: list(string), acc: list(string)) =>
  switch (a, b) {
  | ([], _) => List.rev(acc)
  | (rest, []) => List.rev_append(acc, rest)
  | ([x, ...a'], [y, ...b']) =>
    let c = String.compare(x, y);
    c == 0
      ? s_diff(a', b', acc)
      : c < 0 ? s_diff(a', b, [x, ...acc]) : s_diff(a, b', acc);
  };

/* a stretch of the program's names: the names it uses from above it (DefStatics' s_free), the value names it binds,
   whether it holds a hole, the binders settled as unused within it, and the binders not yet used or rebound in it */
type names = {
  nm_free: list(string),
  nm_bound: list(string),
  nm_holes: bool,
  nm_sealed: rope,
  nm_pending: list((string, list(Id.t))),
};
let names_empty = {
  nm_free: [],
  nm_bound: [],
  nm_holes: false,
  nm_sealed: RE,
  nm_pending: [],
};
/* as DefStatics' summarize and own_unused: a binder is unused when no item below uses its name before a rebinding,
   its name does not start with _, and nothing below holds a hole */
let names_leaf = (it: DefStatics.item): names => {
  nm_free: List.dedup_and_sort(it.d_free, ~compare=String.compare),
  nm_bound:
    List.dedup_and_sort(
      DefStatics.var_names(it.d_exports),
      ~compare=String.compare,
    ),
  nm_holes: List.mem(it.d_free, "$hole", ~equal=String.equal),
  nm_sealed: RE,
  nm_pending:
    List.concat_map(it.d_exports, ~f=(entry: Ctx.entry) =>
      switch (entry) {
      | VarEntry({name, id, _}) =>
        let name = TyVar.written(name);
        List.mem(it.d_used, name, ~equal=String.equal)
        || String.length(name) > 0
        && Char.equal(name.[0], '_')
          ? []
          : [(name, [id, ...DefStatics.fun_wrapper_ids(it.d_node, id)])];
      | _ => []
      }
    ),
};
let names_cat = (l: names, r: names): names => {
  let (sealed, pending) =
    r.nm_holes
      ? ([], [])
      : List.fold_left(
          l.nm_pending, ~init=([], []), ~f=((sealed, pending), (name, ids)) =>
          List.mem(r.nm_free, name, ~equal=String.equal)
            ? (sealed, pending)
            : List.mem(r.nm_bound, name, ~equal=String.equal)
                ? (ids @ sealed, pending)
                : (sealed, [(name, ids), ...pending])
        );
  {
    nm_free: s_union(l.nm_free, s_diff(r.nm_free, l.nm_bound, []), []),
    nm_bound: s_union(l.nm_bound, r.nm_bound, []),
    nm_holes: l.nm_holes || r.nm_holes,
    nm_sealed:
      rcat(r.nm_holes ? RE : rcat(l.nm_sealed, rleaf(sealed)), r.nm_sealed),
    nm_pending: List.rev_append(pending, r.nm_pending),
  };
};

/* a tree node of a reduction: its left subtree's result, its own definition's (read from a cell), its right
   subtree's, in that order; top-level functions, so the thunks keep their identity */
let rope_node =
    (
      (l, c, r): (
        option(Adapton.thunk(rope)),
        Adapton.cell(rope),
        option(Adapton.thunk(rope)),
      ),
    )
    : rope => {
  let a = Option.value_map(l, ~default=RE, ~f=Adapton.force);
  let m = Adapton.get(c);
  let b = Option.value_map(r, ~default=RE, ~f=Adapton.force);
  rcat(rcat(a, m), b);
};
let names_node =
    (
      (l, c, r): (
        option(Adapton.thunk(names)),
        Adapton.cell(names),
        option(Adapton.thunk(names)),
      ),
    )
    : names => {
  let a = Option.value_map(l, ~default=names_empty, ~f=Adapton.force);
  let m = Adapton.get(c);
  let b = Option.value_map(r, ~default=names_empty, ~f=Adapton.force);
  names_cat(names_cat(a, m), b);
};

/* a reduction's tree, shaped as the loop's (Adapton.Loop.tree): in each range, the definition whose symbol has the
   highest level (the first, on a tie) is the node, the ranges either side its subtrees. Each definition is the node
   of one thunk: node.(c), with its children's definitions left.(c) and right.(c) (-1: none) */
type agg('s) = {
  ag_root: option(Adapton.thunk('s)),
  ag_node: array(option(Adapton.thunk('s))),
  ag_left: array(int),
  ag_right: array(int),
  ag_top: int,
  ag_cells: array(Adapton.cell('s)),
};
let agg_make =
    (
      prefix: string,
      f:
        (
          (
            option(Adapton.thunk('s)),
            Adapton.cell('s),
            option(Adapton.thunk('s)),
          )
        ) =>
        's,
      syms: array(Adapton.Symbol.t),
      ids: array(string),
    )
    : agg('s) => {
  let n = Array.length(syms);
  let cells: array(Adapton.cell('s)) =
    Array.map(ids, ~f=id =>
      Adapton.cell_at(Adapton.Symbol.text(prefix ++ "-" ++ id))
    );
  let node = Array.create(~len=n, None);
  let left = Array.create(~len=n, -1);
  let right = Array.create(~len=n, -1);
  let rec go = (lo: int, hi: int) =>
    if (lo >= hi) {
      (None, (-1));
    } else {
      let split = ref(lo);
      for (c in lo + 1 to hi - 1) {
        if (Adapton.Symbol.level(syms[c])
            > Adapton.Symbol.level(syms[split^])) {
          split := c;
        };
      };
      let c = split^;
      let (l, li) = go(lo, c);
      let (r, ri) = go(c + 1, hi);
      let t =
        Adapton.thunk(
          Adapton.Symbol.call(Adapton.Symbol.text(prefix), syms[c]),
          f,
          (l, cells[c], r),
        );
      node[c] = Some(t);
      left[c] = li;
      right[c] = ri;
      (Some(t), c);
    };
  let (root, top) = go(0, n);
  {
    ag_root: root,
    ag_node: node,
    ag_left: left,
    ag_right: right,
    ag_top: top,
    ag_cells: cells,
  };
};
let agg_force = (a: agg('s), empty: 's): 's =>
  Option.value_map(a.ag_root, ~default=empty, ~f=Adapton.force);
/* definition k and everything below it (DefStatics' sum for item k), on demand: k's own, its right subtree, then, for
   each ancestor with k on its left, that ancestor's own and its right subtree: O(log n) subtrees, each a cached force */
let agg_suffix = (a: agg('s), k: int, cat: ('s, 's) => 's, empty: 's): 's => {
  let sub = (i: int) =>
    i < 0
      ? empty
      : Option.value_map(a.ag_node[i], ~default=empty, ~f=Adapton.force);
  let here = (c: int) =>
    cat(Adapton.get(a.ag_cells[c]), sub(a.ag_right[c]));
  let rec go = (c: int, outer: 's) =>
    c < 0
      ? outer
      : k == c
          ? cat(here(c), outer)
          : k < c
              ? go(a.ag_left[c], cat(here(c), outer))
              : go(a.ag_right[c], outer);
  go(a.ag_top, empty);
};

/* one definition's statics: the let alone, its body a hole; the info, and the context at the hole */
/* on the modular-editors (per-item) branch: whether a definition is analyzed by DefStatics' own item analysis
   (calc_plain_item: the hollow item through Statics.mk_unmemoized, elaboration included), so that Adapton replaces
   only DefStatics' bookkeeping (which items to re-run, the dirty names carried down), not the analysis itself */
let item_mode = ref(false);

let analyze = ((ctx, ann, p, def): (Ctx.t, IdTagged.IdTag.t, Pat.t, Exp.t)) => {
  incr(analyses);
  let hole = Exp.fresh(EmptyHole);
  let e: Exp.t = {
    term: Let(p, def, hole),
    annotation: ann,
  };
  item_mode^
    ? {
      let it =
        DefStatics.calc_plain_item(~settings=CoreSettings.on, ~ctx_in=ctx, e);
      (
        it.d_map,
        it.d_ctx_out,
        Some((
          rleaf(it.d_error_ids),
          rleaf(it.d_warning_ids),
          names_leaf(it),
          it,
        )),
      );
    }
    : {
      let (_, _, m) =
        Statics.uexp_to_info_map(~ctx, ~ancestors=[], e, Id.Map.empty);
      let ctx_out =
        switch (Id.Map.find(m, Exp.rep_id(hole))) {
        | Some(info) => Info.ctx_of(info)
        | None => ctx
        };
      (m, ctx_out, None);
    };
};

let incremental = (e: Exp.t): Ctx.t => {
  let (ls, _) = lets(e, []);
  List.fold_left(
    ls,
    ~init=ctx0,
    ~f=(ctx, (let_e: Exp.t, p, def)) => {
      let name = Adapton.Symbol.text(Id.to_string(Exp.rep_id(let_e)));
      let (_, ctx', _) =
        Adapton.memo(name, analyze, (ctx, let_e.annotation, p, def));
      ctx';
    },
  );
};

let whole = (e: Exp.t): Ctx.t => {
  let (_, body) = lets(e, []);
  let (_, _, m) =
    Statics.uexp_to_info_map(~ctx=ctx0, ~ancestors=[], e, Id.Map.empty);
  switch (Id.Map.find(m, Exp.rep_id(body))) {
  | Some(info) => Info.ctx_of(info)
  | None => ctx0
  };
};

module H = Adapton.Hash_trie;

/* the variables a term mentions, once each */
let vars_of = (e: Exp.t): list(string) => {
  let acc = ref([]);
  let _ =
    TermBase.Exp.map_term(
      ~f_exp=
        (continue, x: Exp.t) => {
          switch (x.term) {
          | Var(n) => acc := [n, ...acc^]
          | _ => ()
          };
          continue(x);
        },
      e,
    );
  List.dedup_and_sort(acc^, ~compare=String.compare);
};

/* one definition's statics, its context looked up in the trie: the info, and the entries its pattern binds */
/* Nonrecursive, linear lets with variable patterns. Each expression reads a
   resolution cell keyed by its stable root and spelling, then the binding
   cell keyed by the selected let. Rebuild the lexical index outside timing. */
let binder = (p: Pat.t) =>
  switch (p.term) {
  | Var(x) => x
  | _ => failwith("single variable pattern required")
  };
let slot = id => Adapton.Symbol.text("binding-" ++ id);
let route = (e: Exp.t, x) =>
  Adapton.Symbol.text(
    "resolve-" ++ Id.to_string(Exp.rep_id(e)) ++ ":" ++ x,
  );
let resolve = (~publish, e) => {
  let env = Stdlib.Hashtbl.create(64);
  let edges = ref([]);
  let visit = (d: Exp.t) =>
    ignore(
      TermBase.Exp.map_term(
        ~f_exp=
          (cont, u: Exp.t) => {
            switch (u.term) {
            | Var(x) =>
              let id = Stdlib.Hashtbl.find(env, x);
              edges := [(Exp.rep_id(u), id), ...edges^];
              if (publish) {
                ignore(Adapton.cell(route(d, x), id));
              };
            | _ => ()
            };
            cont(u);
          },
        d,
      ),
    );
  let (ls, tail) = lets(e, []);
  List.iter(
    ls,
    ~f=((node: Exp.t, p, d)) => {
      visit(d);
      Stdlib.Hashtbl.replace(
        env,
        binder(p),
        Id.to_string(Exp.rep_id(node)),
      );
    },
  );
  visit(tail);
  edges^;
};
let read_slot = (d, x) => {
  let id: string = Adapton.get(Adapton.cell_at(route(d, x)));
  String.is_empty(id)
    ? None : Some(Adapton.get(Adapton.cell_at(slot(id))));
};

let analyze_trie =
    (
      (_trie, ann, p, def): (H.t(Ctx.entry), IdTagged.IdTag.t, Pat.t, Exp.t),
    ) => {
  let ctx =
    List.fold_left(vars_of(def), ~init=ctx0, ~f=(ctx, x) =>
      switch (read_slot(def, x)) {
      | Some(entry) => Ctx.extend(ctx, entry)
      | None => ctx
      }
    );
  let (m, ctx_out, extra) = analyze((ctx, ann, p, def));
  let fresh = List.length(ctx_out.entries) - List.length(ctx.entries);
  (m, List.take(ctx_out.entries, fresh), extra);
};

/* The trie's versions are named by the lets: the context after let [id] is the version ctx-<id>. The definitions are
   the steps of an Adapton Loop (adapton-ml#3): a level tree of thunks over them, chunked at whole level [k], each step
   reading the version before it from a cell and writing its own (by name, so it never changes), analyzing its
   definition in a thunk of its own, and adding what its pattern binds to the trie. After an edit, only the edited
   definition's step is put again, and forcing the loop's root repairs only the paths the change marked. */
let version_name = (id: string) => Adapton.Symbol.text("ctx-" ++ id);
let version = (depth, id): H.t(Ctx.entry) => {
  H.name: version_name(id),
  depth,
  root: Adapton.cell_at(H.node_name(version_name(id), "/")),
};

/* ---- The eager pass: every item's sum, as DefStatics keeps them (report 100) ----
   DefStatics' summing pass gives every item a sum: the item and the chain below it, with its root's info patched to
   read as in a whole-program analysis and the suffix's elaboration grafted into its own. Every one of those above an
   edited item changes with the edit (each holds the suffix's elaboration), so producing them all is linear in the
   items above the edit in any design. Here they are produced by DefStatics' own function, summarize, over the items
   Adapton's thunks analyzed, from the lowest item that changed up to the first: the same outputs, by the same code,
   without DefStatics' walk of the chain. The sums and the patched infos are kept outside the graph, as plain data:
   a thunk's result is compared with its last one, and comparing two suffixes' elaborations walks them. */
let eager_index: Stdlib.Hashtbl.t(string, int) = Stdlib.Hashtbl.create(16);
let eager_items: ref(array(option(DefStatics.item))) = ref([||]);
let eager_sums: ref(array(option(DefStatics.sum))) = ref([||]);
let eager_overlay: ref(Statics.Map.t) = ref(Id.Map.empty);
let eager_dirty: ref(int) = ref(-1);
let eager_init = (ids: array(string)) => {
  let n = Array.length(ids);
  Stdlib.Hashtbl.reset(eager_index);
  Array.iteri(ids, ~f=(i, id) => Stdlib.Hashtbl.replace(eager_index, id, i));
  eager_items := Array.create(~len=n + 1, None);
  eager_sums := Array.create(~len=n + 1, None);
  eager_overlay := Id.Map.empty;
  eager_dirty := (-1);
};

let sparse6 = ref(false);
let label6 = i => "grid-" ++ Int.to_string(i);
let check_step =
    (
      before: Adapton.cell(H.t(Ctx.entry)),
      _: Adapton.Symbol.t,
      (ann, p, def, id): (IdTagged.IdTag.t, Pat.t, Exp.t, string),
    )
    : H.t(Ctx.entry) => {
  let prev = Adapton.get(before);
  /* the analysis in a thunk of its own: re-running a chunk, or a step only to copy a leaf beside an edited binding,
     reuses it */
  let (m, entries, extra) =
    Adapton.memo(
      Adapton.Symbol.text("analyze-" ++ id),
      analyze_trie,
      (prev, ann, p, def),
    );
  /* (item mode) this definition's part of each aggregate, put in a cell the reductions read, and its infos, a cell
     per node id: DefStatics' merged map. A put of an equal value is matched and signals nothing */
  switch (extra) {
  | Some((errs, warns, nms, it)) =>
    /* (for the eager pass below: the item as last analyzed, and the lowest item that changed) */
    switch (Stdlib.Hashtbl.find_opt(eager_index, id)) {
    | Some(i) =>
      let same =
        switch (eager_items^[i]) {
        | Some(q) => phys_equal(q, it)
        | None => false
        };
      if (!same) {
        eager_items^[i] = Some(it);
        eager_dirty := Int.max(eager_dirty^, i);
      };
    | None => ()
    };
    let id = sparse6^ ? label6(Stdlib.Hashtbl.find(eager_index, id)) : id;
    ignore(Adapton.cell(Adapton.Symbol.text("err-" ++ id), errs));
    ignore(Adapton.cell(Adapton.Symbol.text("warn-" ++ id), warns));
    ignore(Adapton.cell(Adapton.Symbol.text("names-" ++ id), nms));
    Id.Map.iteri(m, ~f=(~key, ~data: Info.t) =>
      ignore(
        Adapton.cell(
          Adapton.Symbol.text("info-" ++ Id.to_string(key)),
          data,
        ),
      )
    );
  | None => ()
  };
  let vars =
    List.filter_map(List.rev(entries), ~f=(entry: Ctx.entry) =>
      switch (entry) {
      | VarEntry({name, _}) => Some((TyVar.written(name), entry))
      | _ => None
      }
    );
  switch (vars) {
  | [(name, entry)] =>
    assert(String.equal(name, binder(p)));
    ignore(Adapton.cell(slot(id), entry));
  | _ => failwith("expected a single generated binder")
  };
  /* Constant loop accumulator. No context versions are constructed. */
  prev;
};

type trie_run = {
  empty: H.t(Ctx.entry),
  depth: int,
  ids: array(string),
  lp:
    Adapton.Loop.t(
      (IdTagged.IdTag.t, Pat.t, Exp.t, string),
      H.t(Ctx.entry),
    ),
};

/* the first run: the empty map, built once, and the loop over the definitions run in order */
let position5 = i => Adapton.Symbol.text("pos-" ++ Int.to_string(i));
let setup_trie = (~prefilled=false, ~k: int, e: Exp.t): trie_run => {
  let ls = Array.of_list(fst(lets(e, [])));
  if (!prefilled) {
    ignore(resolve(~publish=true, e));
  };
  let depth = 0;
  let empty = H.empty(~name=Adapton.Symbol.text("ctx"), ~depth);
  let ids =
    Array.map(ls, ~f=((let_e: Exp.t, _, _)) =>
      Id.to_string(Exp.rep_id(let_e))
    );
  if (item_mode^) {
    eager_init(ids);
  };
  let items =
    Array.mapi(ls, ~f=(i, (let_e: Exp.t, p, def)) =>
      (
        prefilled ? position5(2 * i) : Adapton.Symbol.text("def-" ++ ids[i]),
        (let_e.annotation, p, def, ids[i]),
      )
    );
  let lp =
    Adapton.Loop.make(
      ~name=Adapton.Symbol.text("defs"),
      ~k,
      items,
      ~init=empty,
      check_step,
    );
  ignore(Adapton.Loop.run(lp));
  {
    empty,
    depth,
    ids,
    lp,
  };
};

/* the program's tail expression, analyzed as an item in the names it looks up: a thunk, re-run when one of them
   changes */
let analyze_tail =
    ((_trie, tail): (H.t(Ctx.entry), Exp.t)): DefStatics.item => {
  let ctx =
    List.fold_left(vars_of(tail), ~init=ctx0, ~f=(ctx, x) =>
      switch (read_slot(tail, x)) {
      | Some(entry) => Ctx.extend(ctx, entry)
      | None => ctx
      }
    );
  DefStatics.calc_plain_item(~settings=CoreSettings.on, ~ctx_in=ctx, tail);
};

/* every item's sum brought up to date, from the lowest item that changed up to the first (see above) */
let eager_pass = (r: trie_run, tail: Exp.t): unit => {
  let n = Array.length(r.ids);
  let tail_item =
    Adapton.memo(
      Adapton.Symbol.text("analyze-tail"),
      analyze_tail,
      (r.empty, tail),
    );
  let tail_same =
    switch (eager_items^[n]) {
    | Some(q) => phys_equal(q, tail_item)
    | None => false
    };
  if (!tail_same) {
    eager_items^[n] = Some(tail_item);
    eager_dirty := n;
  };
  for (j in eager_dirty^ downto 0) {
    switch (eager_items^[j]) {
    | Some(it) =>
      let below = j == n ? None : eager_sums^[j + 1];
      let parent =
        j == 0
          ? []
          : (
            switch (eager_items^[j - 1]) {
            | Some(q) => [q.DefStatics.d_id]
            | None => []
            }
          );
      let s =
        DefStatics.summarize(
          ~probe_ids=Id.Map.empty,
          ~src=None,
          ~parent,
          it,
          below,
        );
      eager_sums^[j] = Some(s);
      eager_overlay :=
        List.fold_left(
          s.DefStatics.s_overlay, ~init=eager_overlay^, ~f=(m, (key, data)) =>
          Id.Map.set(m, ~key, ~data)
        );
    | None => ()
    };
  };
  eager_dirty := (-1);
};

let clear6 = j =>
  Option.iter(eager_sums^[j], ~f=(s: DefStatics.sum) =>
    List.iter(s.s_overlay, ~f=((key, _)) =>
      eager_overlay := Id.Map.remove(eager_overlay^, key)
    )
  );
let pass6 = (empty, n, tail: Exp.t): unit => {
  let tail_item =
    Adapton.memo(
      Adapton.Symbol.text("analyze-tail"),
      analyze_tail,
      (empty, tail),
    );
  let tail_same =
    switch (eager_items^[n]) {
    | Some(q) => phys_equal(q, tail_item)
    | None => false
    };
  if (!tail_same) {
    eager_items^[n] = Some(tail_item);
    eager_dirty := n;
  };
  let rec neighbor = (j, delta) =>
    j < 0 || j > n || Option.is_some(eager_items^[j])
      ? j : neighbor(j + delta, delta);
  for (j in eager_dirty^ downto 0) {
    switch (eager_items^[j]) {
    | Some(it) =>
      let below = j == n ? None : eager_sums^[neighbor(j + 1, 1)];
      let up = neighbor(j - 1, -1);
      clear6(j);
      let parent =
        up < 0
          ? []
          : (
            switch (eager_items^[up]) {
            | Some(q) => [q.DefStatics.d_id]
            | None => []
            }
          );
      let s =
        DefStatics.summarize(
          ~probe_ids=Id.Map.empty,
          ~src=None,
          ~parent,
          it,
          below,
        );
      eager_sums^[j] = Some(s);
      eager_overlay :=
        List.fold_left(
          s.DefStatics.s_overlay, ~init=eager_overlay^, ~f=(m, (key, data)) =>
          Id.Map.set(m, ~key, ~data)
        );
    | None => ()
    };
  };
  eager_dirty := (-1);
};

/* (item mode) the three reductions over the definitions, and their first run */
type aggs = {
  a_errs: agg(rope),
  a_warns: agg(rope),
  a_names: agg(names),
};
let agg_force_all = (a: aggs) => (
  agg_force(a.a_errs, RE),
  agg_force(a.a_warns, RE),
  agg_force(a.a_names, names_empty),
);
let setup_aggs = (~positions=?, r: trie_run): aggs => {
  let syms =
    switch (positions) {
    | Some(a) => a
    | None => Array.map(r.ids, ~f=id => Adapton.Symbol.text("def-" ++ id))
    };
  let a = {
    a_errs: agg_make("err", rope_node, syms, r.ids),
    a_warns: agg_make("warn", rope_node, syms, r.ids),
    a_names: agg_make("names", names_node, syms, r.ids),
  };
  ignore(agg_force_all(a));
  a;
};
let sort_ids = (l: list(Id.t)) => List.sort(l, ~compare=Id.compare);

/* After an edit is repaired: every definition's analysis on the Adapton side, node by node, against the whole edited
   program's (uexp_to_info_map from scratch): the same nodes, the same types (an expression's synthesized and expected
   types, a pattern's type, by Typ.fast_equal) and the same error status. Each definition's analysis is read back by
   forcing its thunk with the current arguments: a cache hit if the repair left it up to date, so any analysis that runs
   during the check is counted as stale. The let itself and the hole standing for its body are skipped: the whole
   program's let node has the body's type, and the hole is not in it. */
let tys_of = (i: Info.t): list(Typ.t) =>
  switch (i) {
  | InfoExp({syn_ty, ana, _}) => [syn_ty, ana]
  | InfoPat({ty, _}) => [ty]
  | _ => []
  };

let verify = (r: trie_run, e1: Exp.t) => {
  let (_, _, wm) =
    Statics.uexp_to_info_map(~ctx=ctx0, ~ancestors=[], e1, Id.Map.empty);
  let ls = Array.of_list(fst(lets(e1, [])));
  let before = analyses^;
  let compared = ref(0)
  and ty_diff = ref(0)
  and err_diff = ref(0)
  and only_here = ref(0);
  Array.iteri(
    ls,
    ~f=(j, (let_e: Exp.t, p, def)) => {
      let prev = r.empty;
      let (m, _, _) =
        Adapton.memo(
          Adapton.Symbol.text("analyze-" ++ r.ids[j]),
          analyze_trie,
          (prev, let_e.annotation, p, def),
        );
      let skip = Exp.rep_id(let_e);
      Id.Map.fold(m, ~init=(), ~f=(~key, ~data, ()) =>
        if (!Id.equal(key, skip)) {
          switch (Id.Map.find(wm, key)) {
          | None => incr(only_here)
          | Some(w) =>
            incr(compared);
            if (!Bool.equal(Info.is_error(w), Info.is_error(data))) {
              incr(err_diff);
            };
            let (a, b) = (tys_of(w), tys_of(data));
            if (List.length(a) != List.length(b)
                || List.exists2_exn(a, b, ~f=(x, y) => !Typ.fast_equal(x, y))) {
              incr(ty_diff);
            };
          };
        }
      );
    },
  );
  (compared^, ty_diff^, err_diff^, only_here^, analyses^ - before);
};

/* an edit to definition [j]: its step given the new definition, as the editor knows which let it edited; then the
   loop's root forced, which repairs only the paths the change marked */
/* the engine's counts since Adapton.reset_stats, as log fields (Matthew, 2026-12-15: the counts at the crossover,
   each counter per repair); this adapton-ml counts in every run, so reading them costs the timed spans nothing */
let counts_fields = () => {
  let c: Adapton.stats = Adapton.stats();
  Printf.sprintf(
    "puts=%d gets=%d forces=%d misses=%d reevals=%d reuses=%d",
    c.Adapton.puts,
    c.gets,
    c.forces,
    c.misses,
    c.reevaluations,
    c.reuses,
  );
};

let counts_fields_p = (p: string) => {
  let c: Adapton.stats = Adapton.stats();
  Printf.sprintf(
    "%sputs=%d %sgets=%d %sforces=%d %smisses=%d %sreevals=%d %sreuses=%d",
    p,
    c.Adapton.puts,
    p,
    c.gets,
    p,
    c.forces,
    p,
    c.misses,
    p,
    c.reevaluations,
    p,
    c.reuses,
  );
};

let edit_trie = (r: trie_run, j: int, (let_e: Exp.t, p, def)) => {
  Adapton.Loop.replace(r.lp, j, (let_e.annotation, p, def, r.ids[j]));
  ignore(Adapton.Loop.run(r.lp));
};

let trie_names = (trie: H.t(Ctx.entry)): list(string) =>
  List.sort(
    List.map(H.bindings(trie), ~f=((k, _)) => Adapton.Symbol.to_string(k)),
    ~compare=String.compare,
  );

let names = (ctx: Ctx.t): list(string) =>
  List.filter_map(ctx.entries, ~f=(entry: Ctx.entry) =>
    switch (entry) {
    | VarEntry({name, _}) => Some(TyVar.written(name))
    | _ => None
    }
  );

/* a_k's definition, its literal replaced in place (its id kept) */
let edit = (e: Exp.t, k: int, new_term: Exp.term): Exp.t => {
  let (ls, _) = lets(e, []);
  let (_, _, def) = List.nth_exn(ls, 2 * k);
  let target = Exp.rep_id(def);
  TermBase.Exp.map_term(
    ~f_exp=
      (continue, x: Exp.t) =>
        Id.equal(Exp.rep_id(x), target)
          ? {
            ...x,
            term: new_term,
          }
          : continue(x),
    e,
  );
};

/* wall-clock milliseconds, to a fraction (Sys.time under jsoo counts whole milliseconds) */
let now = (): float => Js_of_ocaml.Js.Unsafe.js_expr("performance.now()");

let time = f => {
  let t0 = now();
  let r = f();
  (r, now() -. t0);
};

let edits = (n: int) =>
  List.concat_map([0, n / 2, n - 1], ~f=k =>
    [
      ("same-type", k, Atom(Int(Bigint.of_int(k + 1000))): Exp.term),
      ("new-type", k, Atom(Float(1.5)): Exp.term),
    ]
  );

let program_names = (ctx_w: Ctx.t) =>
  List.sort(
    List.filter(names(ctx_w), ~f=x =>
      !List.mem(names(ctx0), x, ~equal=String.equal)
    ),
    ~compare=String.compare,
  );

let experiment = () => {
  let mismatches = ref(0);
  /* STATICS_VERIFY=0: no node-by-node check (a timing run) */
  let verify_on =
    switch (Stdlib.Sys.getenv_opt("STATICS_VERIFY")) {
    | Some("0") => false
    | _ => true
    };
  /* STATICS_SHAPES: which shapes, small, large and chain (default the first two) */
  let shapes =
    switch (Stdlib.Sys.getenv_opt("STATICS_SHAPES")) {
    | Some(s) when String.length(s) > 0 => String.split(s, ~on=',')
    | _ => ["small", "large"]
    };
  List.iter(
    List.concat_map(shapes, ~f=shape =>
      List.map([50, 200, 500, 1000, 2500], ~f=n => (shape, n))
    ),
    ~f=((shape, n)) => {
      let large = String.equal(shape, "large");
      chain := String.equal(shape, "chain");
      let guard = (what, f) =>
        if (String.equal(what, "parse") || String.equal(what, "dev")) {
          ();
        } else {
          try(f()) {
          | exn =>
            print_endline(
              Printf.sprintf(
                "STATICS-ADAPTON-ERROR shape=%s n=%d defs=%d %s %s",
                shape,
                n,
                2 * n,
                what,
                Exn.to_string(exn),
              ),
            )
          };
        };
      let t_start = Stdlib.Sys.time();
      let progress = what =>
        print_endline(
          Printf.sprintf(
            "STATICS-PROGRESS shape=%s n=%d defs=%d %s at=%.1fs",
            shape,
            n,
            2 * n,
            what,
            Stdlib.Sys.time() -. t_start,
          ),
        );
      progress("parsing");
      let e0 = program_term(~large, n);
      progress("parsed");
      /* parsing, beside type checking, on the same program: the editor's linear text parser (FastParse: the Menhir
         parse, woven back into tiles), the tiles put into a zipper (remold and regrout), MakeTerm's term, and the
         statics from scratch, uexp_to_info_map and dev's Statics.mk */
      guard("parse", () => {
        let text = program_text(~large, n);
        let (seg, fastparse_ms) =
          time(() => FastParse.of_text(~root=Exp, text));
        switch (seg) {
        | None =>
          print_endline(
            Printf.sprintf(
              "STATICS-ADAPTON-ERROR shape=%s n=%d defs=%d parse FastParse bailed: %s",
              shape,
              n,
              2 * n,
              Option.value(FastParse.bail_note^, ~default="?"),
            ),
          )
        | Some(seg) =>
          let (z, zipper_ms) =
            time(() => Zipper.insert_segment(Zipper.init(), seg, ~root=Exp));
          let (e, maketerm_ms) =
            time(() => MakeTerm.from_zip_for_sem(z, ~root=Exp).term);
          let (_, statics_ms) = time(() => whole(e));
          let (_, mk_ms) = time(() => Statics.mk(CoreSettings.on, ctx0, e));
          print_endline(
            Printf.sprintf(
              "STATICS-PARSE shape=%s n=%d defs=%d text_kb=%.1f fastparse_ms=%.2f zipper_ms=%.2f maketerm_ms=%.2f statics_ms=%.2f mk_ms=%.2f",
              shape,
              n,
              2 * n,
              Float.of_int(String.length(text)) /. 1024.,
              fastparse_ms,
              zipper_ms,
              maketerm_ms,
              statics_ms,
              mk_ms,
            ),
          );
        };
      });
      progress("parse timed");
      /* dev, from scratch and its own path (Statics.mk, its memo warm); and the association list up to 400 */
      guard("dev", () => {
        Adapton.reset();
        let with_list = n <= 200;
        if (with_list) {
          ignore(incremental(e0));
        };
        ignore(Statics.mk(CoreSettings.on, ctx0, e0));
        List.iter(
          edits(n),
          ~f=((kind, k, new_term)) => {
            let e1 = edit(e0, k, new_term);
            let (ctx_w, whole_ms) = time(() => whole(e1));
            let (_, dev_ms) =
              time(() => Statics.mk(CoreSettings.on, ctx0, e1));
            let (_, dev_again_ms) =
              time(() => Statics.mk(CoreSettings.on, ctx0, e1));
            print_endline(
              Printf.sprintf(
                "STATICS-DEV shape=%s n=%d defs=%d edit=%s k=%d whole_ms=%.2f dev_ms=%.2f dev_again_ms=%.2f",
                shape,
                n,
                2 * n,
                kind,
                k,
                whole_ms,
                dev_ms,
                dev_again_ms,
              ),
            );
            if (with_list) {
              ignore(incremental(e0));
              analyses := 0;
              let (ctx_i, incr_ms) = time(() => incremental(e1));
              if (!Poly.equal(names(ctx_i), names(ctx_w))) {
                incr(mismatches);
              };
              print_endline(
                Printf.sprintf(
                  "STATICS-ADAPTON shape=%s n=%d defs=%d edit=%s k=%d incr_ms=%.2f reanalyzed=%d",
                  shape,
                  n,
                  2 * n,
                  kind,
                  k,
                  incr_ms,
                  analyses^,
                ),
              );
            };
          },
        );
      });
      progress("dev done");
      /* the modular-editors branch's own incremental statics (hazelgrove/hazel#2469, here as #2939's
         per-item/5-per-item-statics): DefStatics.calc from scratch, then each edit with ~prev, its bookkeeping
         deciding which items to re-analyze; last_analyzed counts them */
      guard("defstatics", () => {
        DefStatics.clock := now;
        DefStatics.sum_ms := 0.;
        DefStatics.graft_ms := 0.;
        let (ds0, first_ms) =
          time(() => DefStatics.calc(~settings=CoreSettings.on, e0));
        let first_analyzed = DefStatics.last_analyzed^;
        print_endline(
          Printf.sprintf(
            "STATICS-DEFSTATICS-SETUP shape=%s n=%d defs=%d first_run_ms=%.2f analyzed=%d sum_ms=%.2f graft_ms=%.2f",
            shape,
            n,
            2 * n,
            first_ms,
            first_analyzed,
            DefStatics.sum_ms^,
            DefStatics.graft_ms^,
          ),
        );
        List.iter(
          edits(n),
          ~f=((kind, k, new_term)) => {
            let e1 = edit(e0, k, new_term);
            DefStatics.sum_ms := 0.;
            DefStatics.graft_ms := 0.;
            let (ds1, ds_ms) =
              time(() =>
                DefStatics.calc(~settings=CoreSettings.on, ~prev=ds0, e1)
              );
            let analyzed = DefStatics.last_analyzed^;
            let summed = DefStatics.summed^;
            let (sum_ms, graft_ms) = (
              DefStatics.sum_ms^,
              DefStatics.graft_ms^,
            );
            /* (the same edit twice more, from the same previous result: calc is a function of its arguments,
               so a difference in time between the three is the machine's, a collection say, not the algorithm's) */
            let (_, ds_ms2) =
              time(() =>
                DefStatics.calc(~settings=CoreSettings.on, ~prev=ds0, e1)
              );
            let (_, ds_ms3) =
              time(() =>
                DefStatics.calc(~settings=CoreSettings.on, ~prev=ds0, e1)
              );
            /* (its errors against a cold run's, outside the clock: the same ids, or a difference counted) */
            let cold = DefStatics.calc(~settings=CoreSettings.on, e1);
            let same =
              Poly.equal(
                List.sort(
                  DefStatics.all_error_ids(ds1),
                  ~compare=Id.compare,
                ),
                List.sort(
                  DefStatics.all_error_ids(cold),
                  ~compare=Id.compare,
                ),
              );
            print_endline(
              Printf.sprintf(
                "STATICS-DEFSTATICS shape=%s n=%d defs=%d edit=%s k=%d ds_ms=%.2f analyzed=%d summed=%d sum_ms=%.2f graft_ms=%.2f errors_agree=%b ds_ms2=%.2f ds_ms3=%.2f",
                shape,
                n,
                2 * n,
                kind,
                k,
                ds_ms,
                analyzed,
                summed,
                sum_ms,
                graft_ms,
                same,
                ds_ms2,
                ds_ms3,
              ),
            );
          },
        );
      });
      progress("defstatics done");
      /* the hash trie, its loop chunked at whole level kc */
      /* (and once more at K = 0 with DefStatics' item analysis inside the thunks: Adapton in place of DefStatics'
         bookkeeping, logged as STATICS-ADAPTON-ITEM) */
      List.iter([(0, true)], ~f=((kc, im)) =>
        guard(
          Printf.sprintf("trie kc=%d%s", kc, im ? " item" : ""),
          () => {
            item_mode := im;
            let tag = im ? "STATICS-ADAPTON-ITEM" : "STATICS-ADAPTON-TRIE";
            Adapton.reset();
            Adapton.reset_stats();
            let ((r, aggs), setup_ms) =
              time(() => {
                let r = setup_trie(~k=kc, e0);
                (r, im ? Some(setup_aggs(r)) : None);
              });
            let setup_counts = counts_fields();
            let tail0 = snd(lets(e0, []));
            let eager_first_ms =
              im ? snd(time(() => eager_pass(r, tail0))) : 0.;
            progress(Printf.sprintf("trie kc=%d set up", kc));
            print_endline(
              Printf.sprintf(
                "%s shape=%s n=%d defs=%d kc=%d first_run_ms=%.2f eager_ms=%.2f %s",
                im ? "STATICS-ADAPTON-ITEM-SETUP" : "STATICS-ADAPTON-SETUP",
                shape,
                n,
                2 * n,
                kc,
                setup_ms,
                eager_first_ms,
                setup_counts,
              ),
            );
            let ls0 = Array.of_list(fst(lets(e0, [])));
            List.iter(
              edits(n),
              ~f=((kind, k, new_term)) => {
                let e1 = edit(e0, k, new_term);
                let edited = Array.of_list(fst(lets(e1, [])))[2 * k];
                analyses := 0;
                Adapton.reset_stats();
                let (_, trie_ms) = time(() => edit_trie(r, 2 * k, edited));
                let edit_counts = counts_fields();
                /* (item mode) the aggregates brought up to date, timed apart; then the edited definition's own
                   sum (it and everything below it), on demand; then, outside the clock, all of it against
                   DefStatics' cold run of the edited program */
                let edit_counts =
                  switch (aggs) {
                  | None => edit_counts
                  | Some(a) =>
                    Adapton.reset_stats();
                    let ((errs, warns, nms), agg_ms) =
                      time(() => agg_force_all(a));
                    let agg_counts = counts_fields_p("agg_");
                    let j = 2 * k;
                    let ((s_errs, s_nms), sfx_ms) =
                      time(() =>
                        (
                          agg_suffix(a.a_errs, j, rcat, RE),
                          agg_suffix(a.a_names, j, names_cat, names_empty),
                        )
                      );
                    /* every item's sum, eagerly, as DefStatics keeps them: summarize from the lowest changed
                       item up (its count and its grafting time read from DefStatics' own counters) */
                    let tail1 = snd(lets(e1, []));
                    DefStatics.summed := 0;
                    DefStatics.graft_ms := 0.;
                    let (_, eager_ms) = time(() => eager_pass(r, tail1));
                    let eager_summed = DefStatics.summed^;
                    let eager_graft_ms = DefStatics.graft_ms^;
                    let cold = DefStatics.calc(~settings=CoreSettings.on, e1);
                    /* the program's tail expression is an item of DefStatics' chain; here it is not a step, so
                       its names are added at the end */
                    let tail = {
                      ...names_empty,
                      nm_free:
                        List.dedup_and_sort(
                          vars_of(snd(lets(e1, []))),
                          ~compare=String.compare,
                        ),
                    };
                    let fin = names_cat(nms, tail);
                    let unused =
                      fin.nm_holes
                        ? []
                        : rflat(fin.nm_sealed, [])
                          @ List.concat_map(fin.nm_pending, ~f=snd);
                    let errs_ok =
                      Poly.equal(
                        sort_ids(rflat(errs, [])),
                        sort_ids(DefStatics.all_error_ids(cold)),
                      );
                    let warns_ok =
                      Poly.equal(
                        sort_ids(rflat(warns, []) @ unused),
                        sort_ids(DefStatics.all_warning_ids(cold)),
                      );
                    let (free_ok, sfx_ok) =
                      switch (cold.sums, List.nth(cold.sums, j)) {
                      | ([top, ..._], Some(sj)) => (
                          Poly.equal(
                            List.filter(fin.nm_free, ~f=x =>
                              !String.equal(x, "$hole")
                            ),
                            List.filter(top.s_free, ~f=x =>
                              !String.equal(x, "$hole")
                            ),
                          ),
                          Poly.equal(
                            sort_ids(rflat(s_errs, [])),
                            sort_ids(sj.s_errors),
                          )
                          && Bool.equal(
                               names_cat(s_nms, tail).nm_holes,
                               sj.s_holes,
                             ),
                        )
                      | _ => (false, false)
                      };
                    /* every item's eager sum against the cold run's: its errors, warnings with unused binders, free
                       names, holes, and the ids its patched infos are written at */
                    let eager_ok = {
                      let bad = ref(0);
                      List.iteri(cold.sums, ~f=(i, c: DefStatics.sum) =>
                        switch (eager_sums^[i]) {
                        | Some(q) =>
                          if (!(
                                Poly.equal(
                                  sort_ids(q.DefStatics.s_errors),
                                  sort_ids(c.s_errors),
                                )
                                && Poly.equal(
                                     sort_ids(q.s_warnings @ q.s_unused),
                                     sort_ids(c.s_warnings @ c.s_unused),
                                   )
                                && Poly.equal(q.s_free, c.s_free)
                                && Bool.equal(q.s_holes, c.s_holes)
                                && Poly.equal(
                                     sort_ids(List.map(q.s_overlay, ~f=fst)),
                                     sort_ids(List.map(c.s_overlay, ~f=fst)),
                                   )
                              )) {
                            incr(bad);
                          }
                        | None => incr(bad)
                        }
                      );
                      bad^ == 0
                      && List.length(cold.sums) == Array.length(eager_sums^);
                    };
                    if (!(errs_ok && warns_ok && free_ok && sfx_ok && eager_ok)) {
                      incr(mismatches);
                    };
                    Printf.sprintf(
                      "%s agg_ms=%.3f sfx_ms=%.3f %s errs=%d errs_agree=%b warns_agree=%b free_agree=%b suffix_agree=%b eager_ms=%.3f eager_graft_ms=%.3f eager_summed=%d eager_agree=%b",
                      edit_counts,
                      agg_ms,
                      sfx_ms,
                      agg_counts,
                      List.length(rflat(errs, [])),
                      errs_ok,
                      warns_ok,
                      free_ok,
                      sfx_ok,
                      eager_ms,
                      eager_graft_ms,
                      eager_summed,
                      eager_ok,
                    );
                  };
                let count = analyses^;
                if (Stdlib.Hashtbl.length(eager_index) != 2 * n) {
                  incr(mismatches);
                };
                /* node by node, at K = 0, up to 2,000 definitions; off when STATICS_VERIFY=0, for timing runs:
                   the whole-program analyses it keeps make every later size's dev slower (2x at 5,000) */
                if (kc == 0 && 2 * n <= 2000 && verify_on) {
                  let (compared, ty_diff, err_diff, extra, stale) =
                    verify(r, e1);
                  if (ty_diff + err_diff + extra + stale > 0) {
                    incr(mismatches);
                  };
                  print_endline(
                    Printf.sprintf(
                      "STATICS-VERIFY shape=%s n=%d defs=%d edit=%s k=%d nodes=%d type_differs=%d error_differs=%d extra_nodes=%d stale=%d",
                      shape,
                      n,
                      2 * n,
                      kind,
                      k,
                      compared,
                      ty_diff,
                      err_diff,
                      extra,
                      stale,
                    ),
                  );
                };
                edit_trie(r, 2 * k, ls0[2 * k]);
                Option.iter(aggs, ~f=a => ignore(agg_force_all(a)));
                if (im) {
                  eager_pass(r, tail0);
                };
                print_endline(
                  Printf.sprintf(
                    "%s shape=%s n=%d defs=%d edit=%s k=%d kc=%d chunks=%d trie_ms=%.2f reanalyzed=%d %s",
                    tag,
                    shape,
                    n,
                    2 * n,
                    kind,
                    k,
                    kc,
                    Adapton.Loop.chunk_count(r.lp),
                    trie_ms,
                    count,
                    edit_counts,
                  ),
                );
              },
            );
          },
        )
      );
      item_mode := false;
    },
  );
  () =>
    Alcotest.(check(int))(
      "both incremental statics bind the same names as the whole program's",
      0,
      mismatches^,
    );
};

/* (run when the test program starts, outside Alcotest's capture of a test's output, so the tally reaches CI's log) */
/* a CPU profile's worth of dev's statics alone (node --cpu-prof): the small program of 2,000 definitions, analyzed
   from scratch ten times, uexp_to_info_map and Statics.mk, so the profile shows where an analysis's time goes */
let profile = () => {
  let e = program_term(~large=false, 1000);
  let (_, ms) =
    time(() =>
      for (_ in 1 to 10) {
        ignore(whole(e));
      }
    );
  let edited =
    List.init(10, ~f=i =>
      edit(e, i + 1, Atom(Int(Bigint.of_int(i + 1001))))
    );
  let (_, mk_ms) =
    time(() =>
      List.iter(edited, ~f=e1 =>
        ignore(Statics.mk(CoreSettings.on, ctx0, e1))
      )
    );
  print_endline(
    Printf.sprintf(
      "STATICS-PROFILE defs=2000 whole_ms_each=%.2f mk_ms_each=%.2f",
      ms /. 10.,
      mk_ms /. 10.,
    ),
  );
  /* MakeTerm the same way: ten copies of the program, each with one literal
     changed, parsed by FastParse into zippers beforehand (MakeTerm memoizes
     on the zipper, so each copy is new to it), then MakeTerm on each */
  let zippers =
    List.init(10, ~f=i =>
      switch (
        FastParse.of_text(
          ~root=Exp,
          Str.global_replace(
            Str.regexp_string("let a1 = 1 in"),
            Printf.sprintf("let a1 = %d in", 1001 + i),
            program_text(~large=false, 1000),
          ),
        )
      ) {
      | Some(seg) => Zipper.insert_segment(Zipper.init(), seg, ~root=Exp)
      | None => failwith("profile: FastParse bailed")
      }
    );
  let (_, mt_ms) =
    time(() =>
      List.iter(zippers, ~f=z =>
        ignore(MakeTerm.from_zip_for_sem(z, ~root=Exp))
      )
    );
  print_endline(
    Printf.sprintf(
      "STATICS-PROFILE defs=2000 maketerm_ms_each=%.2f",
      mt_ms /. 10.,
    ),
  );
};

/* A rename must preserve the selected let of every occurrence, including
   unedited occurrences. A failed candidate never touches the live graph. */
let rename = (e: Exp.t, j, fresh) => {
  let before = resolve(~publish=false, e);
  let (target, _, _) = List.nth_exn(fst(lets(e, [])), j);
  let id = Id.to_string(Exp.rep_id(target));
  let uses =
    List.filter_map(before, ~f=((u, key)) =>
      String.equal(key, id) ? Some(u) : None
    );
  let next =
    TermBase.Exp.map_term(
      ~f_exp=
        (cont, u: Exp.t) => {
          let v: Exp.t = cont(u);
          switch (v.term) {
          | Let(p, d, body)
              when Id.equal(Exp.rep_id(u), Exp.rep_id(target)) => {
              ...v,
              term:
                Let(
                  {
                    ...p,
                    term: Var(fresh),
                  },
                  d,
                  body,
                ),
            }
          | Var(_) when List.mem(uses, Exp.rep_id(u), ~equal=Id.equal) => {
              ...v,
              term: Var(fresh),
            }
          | _ => v
          };
        },
      e,
    );
  if (Poly.equal(before, resolve(~publish=false, next))) {
    Some((next, List.length(uses)));
  } else {
    None;
  };
};

let validation = () => {
  let steps = ref(0);
  let total = ref(0);
  let rejects = ref(0);
  let check = (label, ok) =>
    if (!ok) {
      failwith(label);
    };
  let exercise = (e0, n, large) => {
    item_mode := true;
    Adapton.reset();
    let r = setup_trie(~k=0, e0);
    let ag = setup_aggs(r);
    eager_pass(r, snd(lets(e0, [])));
    let current = ref(e0);
    let baseline = ref(DefStatics.calc(~settings=CoreSettings.on, e0));
    let apply = (label, e, uses) => {
      let old = Array.of_list(fst(lets(current^, [])));
      let (ls, tail) = lets(e, []);
      ignore(resolve(~publish=true, e));
      analyses := 0;
      List.iteri(
        ls,
        ~f=(i, (node: Exp.t, p, d)) => {
          let (_, op, od) = old[i];
          if (!(Poly.equal(op, p) && Poly.equal(od, d))) {
            Adapton.Loop.replace(r.lp, i, (node.annotation, p, d, r.ids[i]));
          };
        },
      );
      ignore(Adapton.Loop.run(r.lp));
      let (errs, warns, nms) = agg_force_all(ag);
      eager_pass(r, tail);
      let warm =
        DefStatics.calc(~settings=CoreSettings.on, ~prev=baseline^, e);
      let cold = DefStatics.calc(~settings=CoreSettings.on, e);
      let ids = (a, b) => Poly.equal(sort_ids(a), sort_ids(b));
      let fin =
        names_cat(
          nms,
          {
            ...names_empty,
            nm_free: vars_of(tail),
          },
        );
      let unused =
        rflat(fin.nm_sealed, []) @ List.concat_map(fin.nm_pending, ~f=snd);
      check(
        "errors",
        ids(rflat(errs, []), DefStatics.all_error_ids(cold)),
      );
      check(
        "warnings",
        ids(rflat(warns, []) @ unused, DefStatics.all_warning_ids(cold)),
      );
      let compare_sum = (a: DefStatics.sum, b: DefStatics.sum) => {
        check("sum errors", ids(a.s_errors, b.s_errors));
        check(
          "sum warnings",
          ids(a.s_warnings @ a.s_unused, b.s_warnings @ b.s_unused),
        );
        check("free", Poly.equal(a.s_free, b.s_free));
        check("holes", Bool.equal(a.s_holes, b.s_holes));
        check(
          "overlay",
          ids(List.map(a.s_overlay, ~f=fst), List.map(b.s_overlay, ~f=fst)),
        );
        switch (a.s_elab, b.s_elab) {
        | (Some(x), Some(y)) => check("elaboration", Exp.fast_equal(x, y))
        | _ => failwith("missing elaboration")
        };
      };
      check("length", List.length(cold.sums) == Array.length(eager_sums^));
      List.iteri(cold.sums, ~f=(i, b) =>
        compare_sum(Option.value_exn(eager_sums^[i]), b)
      );
      List.iter2_exn(warm.sums, cold.sums, ~f=compare_sum);
      let (count, ty, err, extra, stale) = verify(r, e);
      print_endline(
        Printf.sprintf(
          "VALIDATE n=%d large=%b op=%s uses=%d nodes=%d ty=%d err=%d extra=%d stale=%d",
          n,
          large,
          label,
          uses,
          count,
          ty,
          err,
          extra,
          stale,
        ),
      );
      check(
        "node parity",
        count > 0 && ty == 0 && err == 0 && extra == 0 && stale == 0,
      );
      total := total^ + count;
      incr(steps);
      baseline := warm;
      current := e;
    };
    let change = (label, j, name) => {
      let (next, uses) = Option.value_exn(rename(current^, j, name));
      check("no uses", uses > 0);
      apply(label, next, uses);
    };
    let reject = (j, name) => {
      check("capture", Option.is_none(rename(current^, j, name)));
      incr(rejects);
    };
    if (n > 0) {
      reject(2, "b0");
      change("shadow", 2, "a0");
      change("outer", 0, "outername");
      change("inner", 2, "innername");
      change("tail", 2 * n - 1, "lastresult");
      change("middle", 2 * (n / 2), "middlename");
      apply("restore", e0, 0);
      let rng = Stdlib.Random.State.make([|173, n|]);
      for (i in 0 to 7) {
        change(
          "random",
          Stdlib.Random.State.int(rng, 2 * n),
          "fresh" ++ Int.to_string(i),
        );
      };
      apply("undo", e0, 0);
    } else {
      reject(2, "y");
      change("outer", 0, "outername");
      change("inner", 2, "innername");
      apply("undo", e0, 0);
      let rebind =
        TermBase.Exp.map_term(
          ~f_exp=
            (cont, u: Exp.t) => {
              let v: Exp.t = cont(u);
              switch (v.term) {
              | Let(p, d, b)
                  when
                    String.equal(binder(p), "x")
                    && !Id.equal(Exp.rep_id(u), Exp.rep_id(e0)) => {
                  ...v,
                  term:
                    Let(
                      {
                        ...p,
                        term: Var("z"),
                      },
                      d,
                      b,
                    ),
                }
              | _ => v
              };
            },
          e0,
        );
      apply("rebind", rebind, 0);
      apply("restore-shadow", e0, 0);
    };
  };
  exercise(
    term_of_text(
      "let x = 1 in let y = x + x in let x = 1.5 in let w = x + y in w",
    ),
    0,
    false,
  );
  List.iter([false, true], ~f=large =>
    List.iter([5, 50, 200, 500], ~f=n =>
      exercise(program_term(~large, n), n, large)
    )
  );
  print_endline(
    Printf.sprintf(
      "VALIDATION-PASS steps=%d rejected=%d nodes=%d",
      steps^,
      rejects^,
      total^,
    ),
  );
  () => ();
};

/* A fixed sequence of nonrecursive lets. In a capture-free rename the
   inverse use lists never change. Each bucket holds the ordered writes to
   one spelling. Uses in a RHS precede the write at the same position. */
let index_trial = (e0, n, large, mode) => {
  item_mode := true;
  Adapton.reset();
  let (ls, tail) = lets(e0, []);
  let a = Array.of_list(ls);
  let len = Array.length(a);
  let (base, ds_setup) =
    time(() => DefStatics.calc(~settings=CoreSettings.on, e0));
  let ((r, ag), graph_setup) =
    time(() => {
      let r = setup_trie(~k=0, e0);
      let ag = setup_aggs(r);
      eager_pass(r, tail);
      (r, ag);
    });
  let trie = String.equal(mode, "trie");
  let full = String.equal(mode, "full");
  let start = now();
  let revuses = Array.create(~len, []);
  let table = Stdlib.Hashtbl.create(len);
  let serial = ref(0);
  let tree =
    ref(
      H.empty(
        ~name=Adapton.Symbol.text("idx"),
        ~depth=trie ? H.depth_for(len) : 0,
      ),
    );
  let get = x =>
    Option.value(
      ~default=[],
      trie
        ? H.find(tree^, Adapton.Symbol.text(x))
        : Stdlib.Hashtbl.find_opt(table, x),
    );
  let put = (x, v) =>
    if (trie) {
      incr(serial);
      let name = Adapton.Symbol.text("idx" ++ Int.to_string(serial^));
      let key = Adapton.Symbol.text(x);
      tree :=
        List.is_empty(v)
          ? H.remove(tree^, ~name, key) : H.add(tree^, ~name, key, v);
    } else if (List.is_empty(v)) {
      Stdlib.Hashtbl.remove(table, x);
    } else {
      Stdlib.Hashtbl.replace(table, x, v);
    };
  let read = (i, d) =>
    List.iter(
      vars_of(d),
      ~f=x => {
        let j = List.hd_exn(get(x));
        revuses[j] = [i, ...revuses[j]];
      },
    );
  if (!full) {
    Array.iteri(
      a,
      ~f=(i, (_, p, d)) => {
        read(i, d);
        let x = binder(p);
        put(x, [i, ...get(x)]);
      },
    );
    read(len, tail);
  };
  let setup = now() -. start;
  let last = i => Option.value(List.hd(revuses[i]), ~default=i);
  let safe = (j, dst) =>
    List.for_all(dst, ~f=k => k < j ? last(k) <= j : k > j && k >= last(j));
  if (!full && safe(2, get("b0"))) {
    failwith("capture accepted");
  };
  let current = ref(e0);
  let prev = ref(base);
  let body = ref(tail);
  let run = (j, fresh, iteration) => {
    let (_, pat, _) = a[j];
    let old = binder(pat);
    let t0 = now();
    let dst = full ? [] : get(fresh);
    if (!full && !safe(j, dst)) {
      failwith("unexpected capture");
    };
    let uses = full ? [] : revuses[j];
    if (!full) {
      put(old, List.filter(get(old), ~f=k => k != j));
      put(
        fresh,
        List.sort([j, ...dst], ~compare=(a, b) => Int.compare(b, a)),
      );
    };
    let t1 = now();
    let changed = ref([]);
    let rewrite = d =>
      TermBase.Exp.map_term(
        ~f_exp=
          (cont, u: Exp.t) =>
            switch (u.term) {
            | Var(x) when String.equal(x, old) => {
                ...u,
                term: Var(fresh),
              }
            | _ => cont(u)
            },
        d,
      );
    let next =
      if (full) {
        let (next, _) = Option.value_exn(rename(current^, j, fresh));
        let (items, t) = lets(next, []);
        body := t;
        List.iteri(
          items,
          ~f=(i, (node, p, d)) => {
            let (_, op, od) = a[i];
            if (!(Poly.equal(op, p) && Poly.equal(od, d))) {
              changed := [i, ...changed^];
            };
            a[i] = (node, p, d);
          },
        );
        next;
      } else {
        let (node, p, d) = a[j];
        a[j] = (
          node,
          {
            ...p,
            term: Var(fresh),
          },
          d,
        );
        changed := [j];
        List.iter(uses, ~f=i =>
          if (i == len) {
            body := rewrite(body^);
          } else {
            let (node, p, d) = a[i];
            a[i] = (node, p, rewrite(d));
            changed := [i, ...changed^];
          }
        );
        let stop = Int.min(last(j), len - 1);
        let rest =
          ref(
            stop + 1 == len
              ? body^
              : {
                let (next, _, _) = a[stop + 1];
                next;
              },
          );
        for (i in stop downto 0) {
          let (node: Exp.t, p, d) = a[i];
          let upd: Exp.t = {
            ...node,
            term: Let(p, d, rest^),
          };
          a[i] = (upd, p, d);
          rest := upd;
        };
        rest^;
      };
    let t2 = now();
    if (full) {
      ignore(resolve(~publish=true, next));
    } else {
      List.iter(
        uses,
        ~f=i => {
          let d =
            i == len
              ? body^
              : {
                let (_, _, d) = a[i];
                d;
              };
          ignore(Adapton.cell(route(d, fresh), r.ids[j]));
        },
      );
    };
    let t3 = now();
    let direct = () => {
      List.iter(
        changed^,
        ~f=i => {
          let (node: Exp.t, p, d) = a[i];
          Adapton.Loop.replace(r.lp, i, (node.annotation, p, d, r.ids[i]));
        },
      );
      ignore(Adapton.Loop.run(r.lp));
      ignore(agg_force_all(ag));
      eager_pass(r, body^);
    };
    let ds = () =>
      DefStatics.calc(~settings=CoreSettings.on, ~prev=prev^, next);
    let (warm, dt, ct) =
      if (iteration mod 2 == 0) {
        let (w, dt) = time(ds);
        let (_, ct) = time(direct);
        (w, dt, ct);
      } else {
        let (_, ct) = time(direct);
        let (w, dt) = time(ds);
        (w, dt, ct);
      };
    if (!full) {
      let (oracle, _) = Option.value_exn(rename(current^, j, fresh));
      if (!Exp.fast_equal(oracle, next)) {
        failwith("wrong rewrite");
      };
    };
    let same = (x: DefStatics.sum, y: DefStatics.sum) =>
      Poly.equal(sort_ids(x.s_errors), sort_ids(y.s_errors))
      && Poly.equal(
           sort_ids(x.s_warnings @ x.s_unused),
           sort_ids(y.s_warnings @ y.s_unused),
         )
      && Poly.equal(x.s_free, y.s_free)
      && Bool.equal(x.s_holes, y.s_holes)
      && Poly.equal(
           sort_ids(List.map(x.s_overlay, ~f=fst)),
           sort_ids(List.map(y.s_overlay, ~f=fst)),
         );
    List.iteri(
      warm.sums,
      ~f=(i, w) => {
        let c = Option.value_exn(eager_sums^[i]);
        if (!same(w, c)) {
          failwith("summaries");
        };
        if (i == 0
            && !
                 Exp.fast_equal(
                   Option.value_exn(w.s_elab),
                   Option.value_exn(c.s_elab),
                 )) {
          failwith("elab");
        };
      },
    );
    if (iteration == 3 || iteration == 11) {
      let cold = DefStatics.calc(~settings=CoreSettings.on, next);
      List.iter2_exn(warm.sums, cold.sums, ~f=(w, c) =>
        if (!same(w, c)) {
          failwith("cold");
        }
      );
    };
    current := next;
    prev := warm;
    print_endline(
      Printf.sprintf(
        "IDX n=%d large=%b mode=%s step=%d pos=%d index=%.4f edit=%.4f route=%.4f direct=%.4f ds=%.4f setup=%.3f graph=%.3f base=%.3f",
        len,
        large,
        mode,
        iteration,
        j,
        t1 -. t0,
        t2 -. t1,
        t3 -. t2,
        ct,
        dt,
        setup,
        graph_setup,
        ds_setup,
      ),
    );
  };
  run(2, "a0", 0);
  run(0, "outername", 1);
  run(2, "innername", 2);
  run(len - 1, "finalname", 3);
  let rng = Stdlib.Random.State.make([|173, n|]);
  for (i in 4 to 15) {
    run(Stdlib.Random.State.int(rng, len), "fresh" ++ Int.to_string(i), i);
  };
};
let index_bench = () => {
  let large = String.equal(Stdlib.Sys.getenv("BODY"), "large");
  let n = Stdlib.int_of_string(Stdlib.Sys.getenv("PAIRS"));
  let e = program_term(~large, n);
  List.iter(
    large ? ["table", "full", "trie"] : ["trie", "full", "table"], ~f=mode =>
    index_trial(e, n, large, mode)
  );
  print_endline("INDEX-PASS");
  () => ();
};

/* Ordered per-spelling operation histories for nonrecursive let chains.
   RHS reads at position i precede the binding at i. */
module Pos5 = Stdlib.Map.Make(Stdlib.Int);
type row5 = (Exp.t, Pat.t, Exp.t);
let key5 = ((node: Exp.t, _, _): row5) => Id.to_string(Exp.rep_id(node));
let scope_trial = () => {
  let large = String.equal(Stdlib.Sys.getenv("BODY"), "large");
  let n = Stdlib.int_of_string(Stdlib.Sys.getenv("PAIRS"));
  let trial = Stdlib.int_of_string(Stdlib.Sys.getenv("TRIAL"));
  let size = 2 * n;
  let endpos = 2 * size;
  let (ls, tail) = lets(program_term(~large, n), []);
  let grid: array(option(row5)) = Array.create(~len=endpos + 1, None);
  let read = i => Option.value_exn(grid[i]);
  let remap = (d, old, x) =>
    TermBase.Exp.map_term(
      ~f_exp=
        (cont, u: Exp.t) =>
          switch (u.term) {
          | Var(v) when String.equal(v, old) => {
              ...u,
              term: Var(x),
            }
          | _ => cont(u)
          },
      d,
    );
  List.iteri(
    ls,
    ~f=(i, (node, p, d)) => {
      let j = i / 2;
      let d =
        i mod 2 == 1 && j mod 8 == 7
          ? remap(d, "a" ++ Int.to_string(j), "a0") : d;
      grid[2 * i] = Some((node, p, d));
    },
  );
  let materialize = () => {
    let rest = ref(tail);
    for (i in endpos - 1 downto 0) {
      switch (grid[i]) {
      | None => ()
      | Some((node, p, d)) =>
        rest :=
          {
            ...node,
            term: Let(p, d, rest^),
          }
      };
    };
    rest^;
  };
  let init = materialize();
  let shadow =
    List.hd_exn(fst(lets(term_of_text("let a0 = 1.5 in a0"), [])));
  let other =
    List.hd_exn(fst(lets(term_of_text("let a0 = 42 in a0"), [])));
  item_mode := true;
  Adapton.reset();
  let (ds0, base) =
    time(() => DefStatics.calc(~settings=CoreSettings.on, init));
  let prev = ref(ds0);
  let writes = Stdlib.Hashtbl.create(size);
  let reads = Stdlib.Hashtbl.create(size);
  let history = (t, x) =>
    Option.value(Stdlib.Hashtbl.find_opt(t, x), ~default=Pos5.empty);
  let store = (t, x, h) =>
    if (Pos5.is_empty(h)) {
      Stdlib.Hashtbl.remove(t, x);
    } else {
      Stdlib.Hashtbl.replace(t, x, h);
    };
  let answer = (i, x) =>
    switch (Pos5.find_last_opt(j => j < i, history(writes, x))) {
    | None => ""
    | Some((_, id)) => id
    };
  let touched = ref(0);
  let changed = ref(0);
  let publish = (i, d, x) => {
    incr(touched);
    let id = answer(i, x);
    incr(changed);
    ignore(Adapton.cell(route(d, x), id));
  };
  let add_reads = (i, d) =>
    List.iter(
      vars_of(d),
      ~f=x => {
        store(reads, x, Pos5.add(i, d, history(reads, x)));
        publish(i, d, x);
      },
    );
  let (_, setup) =
    time(() => {
      Array.iteri(grid, ~f=(i, v) =>
        Option.iter(
          v,
          ~f=row => {
            let (_, p, d) = row;
            add_reads(i, d);
            let x = binder(p);
            store(writes, x, Pos5.add(i, key5(row), history(writes, x)));
          },
        )
      );
      add_reads(endpos, tail);
    });
  /* A vacant leaf carries the identity of each reduction. */
  sparse6 := true;
  let step6 = (before, sym, (i, row)) =>
    switch (row) {
    | None =>
      let id = label6(i);
      ignore(Adapton.cell(Adapton.Symbol.text("err-" ++ id), RE));
      ignore(Adapton.cell(Adapton.Symbol.text("warn-" ++ id), RE));
      ignore(
        Adapton.cell(Adapton.Symbol.text("names-" ++ id), names_empty),
      );
      Adapton.get(before);
    | Some((node: Exp.t, p, d)) =>
      check_step(
        before,
        sym,
        (node.annotation, p, d, Id.to_string(Exp.rep_id(node))),
      )
    };
  let register = (i, row) =>
    Option.iter(row, ~f=v =>
      Stdlib.Hashtbl.replace(eager_index, key5(v), i)
    );
  let ((lp, ag, empty), graph) =
    time(() => {
      eager_init([||]);
      eager_items := Array.create(~len=endpos + 1, None);
      eager_sums := Array.create(~len=endpos + 1, None);
      let empty = H.empty(~name=Adapton.Symbol.text("ctx"), ~depth=0);
      let positions = Array.init(endpos, ~f=position5);
      let ids = Array.init(endpos, ~f=label6);
      let input =
        Array.init(
          endpos,
          ~f=i => {
            register(i, grid[i]);
            (positions[i], (i, grid[i]));
          },
        );
      let lp =
        Adapton.Loop.make(
          ~name=Adapton.Symbol.text("defs"),
          ~k=0,
          input,
          ~init=empty,
          step6,
        );
      ignore(Adapton.Loop.run(lp));
      let g = {
        a_errs: agg_make("err", rope_node, positions, ids),
        a_warns: agg_make("warn", rope_node, positions, ids),
        a_names: agg_make("names", names_node, positions, ids),
      };
      ignore(agg_force_all(g));
      pass6(empty, endpos, tail);
      (lp, g, empty);
    });
  let oracle = () => {
    let env = Stdlib.Hashtbl.create(size);
    let check = d =>
      List.iter(
        vars_of(d),
        ~f=x => {
          let expected =
            Option.value(Stdlib.Hashtbl.find_opt(env, x), ~default="");
          let got: string = Adapton.get(Adapton.cell_at(route(d, x)));
          if (!String.equal(expected, got)) {
            failwith("resolution");
          };
        },
      );
    Array.iter(grid, ~f=v =>
      Option.iter(
        v,
        ~f=row => {
          let (_, p, d) = row;
          check(d);
          Stdlib.Hashtbl.replace(env, binder(p), key5(row));
        },
      )
    );
    check(tail);
  };
  let step = ref(0);
  let apply = (kind, patch) => {
    let edits = List.map(patch, ~f=((i, v)) => (i, grid[i], v));
    let structural =
      List.exists(edits, ~f=((_, a, b)) =>
        switch (a, b) {
        | (Some(u), Some(v)) => !String.equal(key5(u), key5(v))
        | _ => true
        }
      );
    let (next, syntax) =
      time(() => {
        List.iter(patch, ~f=((i, v)) => grid[i] = v);
        materialize();
      });
    if (n == 12) {
      let live = Stdlib.Hashtbl.create(size);
      Array.iter(grid, ~f=v =>
        Option.iter(
          v,
          ~f=row => {
            let id = key5(row);
            if (Stdlib.Hashtbl.mem(live, id)) {
              failwith("duplicate binder identity");
            };
            Stdlib.Hashtbl.add(live, id, ());
          },
        )
      );
    };
    touched := 0;
    changed := 0;
    let (_, index) =
      time(() => {
        let pending = ref([]);
        let alter = (i, x, f) => {
          let before = history(writes, x);
          let after = f(before);
          store(writes, x, after);
          let (_, _, suffix) = Pos5.split(i, history(reads, x));
          let affected =
            switch (Pos5.find_first_opt(k => k > i, after)) {
            | None => suffix
            | Some((k, _)) =>
              let (prefix, _, _) = Pos5.split(k + 1, suffix);
              prefix;
            };
          Pos5.iter(
            (k, d) => pending := [(k, d, x), ...pending^],
            affected,
          );
        };
        List.iter(edits, ~f=((i, a, b)) => {
          Option.iter(
            a,
            ~f=row => {
              let (_, p, d) = row;
              List.iter(vars_of(d), ~f=x =>
                store(reads, x, Pos5.remove(i, history(reads, x)))
              );
              if (!
                    Option.exists(
                      b,
                      ~f=q => {
                        let (_, p2, _) = q;
                        String.equal(binder(p), binder(p2))
                        && String.equal(key5(row), key5(q));
                      },
                    )) {
                alter(i, binder(p), h => Pos5.remove(i, h));
              };
            },
          )
        });
        List.iter(edits, ~f=((i, _, b)) =>
          Option.iter(
            b,
            ~f=row => {
              let (_, p, _) = row;
              let x = binder(p);
              if (!Pos5.mem(i, history(writes, x))) {
                alter(i, x, h => Pos5.add(i, key5(row), h));
              };
            },
          )
        );
        List.iter(pending^, ~f=((i, d, x)) =>
          if (Pos5.mem(i, history(reads, x))) {
            let prev: string = Adapton.get(Adapton.cell_at(route(d, x)));
            if (!String.equal(prev, answer(i, x))) {
              publish(i, d, x);
            } else {
              incr(touched);
            };
          }
        );
        List.iter(edits, ~f=((i, _, b)) =>
          Option.iter(b, ~f=((_, _, d)) => add_reads(i, d))
        );
      });
    let layout = ref(0.);
    let count = ref(0);
    let direct = () => {
      analyses := 0;
      let t0 = now();
      if (structural) {
        List.iter(
          edits,
          ~f=((i, old, _)) => {
            Option.iter(old, ~f=v =>
              Stdlib.Hashtbl.remove(eager_index, key5(v))
            );
            clear6(i);
            eager_items^[i] = None;
            eager_sums^[i] = None;
            /* The first surviving successor has a different parent. */
            let rec successor = k =>
              k == endpos || Option.is_some(grid[k]) ? k : successor(k + 1);
            eager_dirty := Int.max(eager_dirty^, successor(i + 1));
          },
        );
      };
      List.iter(
        edits,
        ~f=((i, _, v)) => {
          register(i, v);
          Adapton.Loop.replace(lp, i, (i, v));
        },
      );
      layout := now() -. t0;
      ignore(Adapton.Loop.run(lp));
      ignore(agg_force_all(ag));
      count := analyses^;
      pass6(empty, endpos, tail);
    };
    let ds = () =>
      DefStatics.calc(~settings=CoreSettings.on, ~prev=prev^, next);
    let (warm, dt, ct) =
      if ((step^ + trial) mod 2 == 0) {
        let (w, dt) = time(ds);
        let (_, ct) = time(direct);
        (w, dt, ct);
      } else {
        let (_, ct) = time(direct);
        let (w, dt) = time(ds);
        (w, dt, ct);
      };
    let ids = (a, b) => Poly.equal(sort_ids(a), sort_ids(b));
    let same = (a: DefStatics.sum, b: DefStatics.sum) =>
      ids(a.s_errors, b.s_errors)
      && ids(a.s_warnings @ a.s_unused, b.s_warnings @ b.s_unused)
      && Poly.equal(a.s_free, b.s_free)
      && Bool.equal(a.s_holes, b.s_holes)
      && ids(List.map(a.s_overlay, ~f=fst), List.map(b.s_overlay, ~f=fst));
    let (_, scan) = time(oracle);
    let cold = size <= 400 || step^ == 7 || step^ == 19;
    let refds =
      cold ? DefStatics.calc(~settings=CoreSettings.on, next) : warm;
    if (n == 12) {
      let keys =
        List.fold_left(
          refds.sums,
          ~init=Id.Map.empty,
          ~f=(m, s: DefStatics.sum) =>
            List.fold_left(
              s.s_overlay,
              ~init=m,
              ~f=(m, (key, _)) => Id.Map.set(m, ~key, ~data=()),
            ),
        );
      let actual = List.map(Id.Map.to_alist(eager_overlay^), ~f=fst);
      if (!ids(actual, List.map(Id.Map.to_alist(keys), ~f=fst))) {
        failwith("overlay keys");
      };
    };
    let dense = Array.of_list(List.filter_opt(Array.to_list(eager_sums^)));
    if (Array.length(dense) != List.length(refds.sums)) {
      failwith("summary count");
    };
    let good = ref(true);
    let dsok = ref(true);
    List.iteri(
      refds.sums,
      ~f=(i, b) => {
        let a = dense[i];
        if (!same(a, b)) {
          good := false;
        };
        if (i == 0
            && !
                 Exp.fast_equal(
                   Option.value_exn(a.s_elab),
                   Option.value_exn(b.s_elab),
                 )) {
          good := false;
        };
      },
    );
    List.iter2_exn(warm.sums, refds.sums, ~f=(w, b) =>
      if (!same(w, b)) {
        dsok := false;
      }
    );
    if (! good^ && !cold) {
      let fresh = DefStatics.calc(~settings=CoreSettings.on, next);
      good := true;
      List.iteri(
        fresh.sums,
        ~f=(i, b) => {
          let a = dense[i];
          if (!same(a, b)
              || i == 0
              && !
                   Exp.fast_equal(
                     Option.value_exn(a.s_elab),
                     Option.value_exn(b.s_elab),
                   )) {
            good := false;
          };
        },
      );
      List.iter2_exn(warm.sums, fresh.sums, ~f=(w, b) =>
        if (!same(w, b)) {
          dsok := false;
        }
      );
    };
    print_endline(
      Printf.sprintf(
        "SCOPE size=%d large=%b trial=%d step=%d kind=%s structural=%b touched=%d puts=%d checked=%d syntax=%.4f index=%.4f layout=%.4f direct=%.4f ds=%.4f scan=%.4f setup=%.3f graph=%.3f base=%.3f cold=%b ok=%b dsok=%b",
        size,
        large,
        trial,
        step^,
        kind,
        structural,
        touched^,
        changed^,
        count^,
        syntax,
        index,
        layout^,
        ct,
        dt,
        scan,
        setup,
        graph,
        base,
        cold,
        good^,
        dsok^,
      ),
    );
    incr(step);
    prev := warm;
  };
  let rename = (i, name): option(row5) => {
    let (e, p, d) = read(i);
    Some((
      e,
      {
        ...p,
        term: Var(name),
      },
      d,
    ));
  };
  let change = (i, old, x) => {
    let (e, p, d) = read(i);
    Some((e, p, remap(d, old, x)));
  };
  let mid = 4 * (n / 2);
  let hole = mid - 1;
  let late = 4 * (n * 3 / 4) - 1;
  apply("shadow", [(hole, Some(shadow))]);
  apply("move", [(hole, None), (late, Some(shadow))]);
  apply("sameType", [(hole, Some(other))]);
  apply("remove", [(late, None)]);
  apply("remove", [(hole, None)]);
  apply("unbind", [(0, rename(0, "orphan"))]);
  apply("recover", [(0, rename(0, "a0"))]);
  apply("capture", [(mid, rename(mid, "a0"))]);
  apply("release", [(mid, rename(mid, "a" ++ Int.to_string(n / 2)))]);
  apply("retarget", [(2, change(2, "a0", "missing"))]);
  apply("retarget", [(2, change(2, "missing", "a0"))]);
  apply("drop", [(mid, None)]);
  let (node, p, d) = List.nth_exn(ls, n);
  apply("restore", [(mid, Some((node, p, d)))]);
  apply("tail", [(endpos - 2, rename(endpos - 2, "last"))]);
  apply(
    "tail",
    [(endpos - 2, rename(endpos - 2, "b" ++ Int.to_string(n - 1)))],
  );
  let rng = Stdlib.Random.State.make([|97, trial, n|]);
  for (_q in 0 to 5) {
    let i = 1 + Stdlib.Random.State.int(rng, n - 2);
    let j = 4 * i;
    let name = "a" ++ Int.to_string(i);
    apply("randomShadow", [(j, rename(j, "a0"))]);
    apply("randomUndo", [(j, rename(j, name))]);
  };
  if (n == 12) {
    /* Additional correctness-only stream. Keep the edits in the document
       so later operations see overlapping shadows and missing names. */
    let choose = count => Stdlib.Random.State.int(rng, count);
    let pool = Array.of_list(ls);
    for (_t in 0 to 119) {
      let i = 4 * choose(n);
      let j = 4 * choose(n);
      let name = "a" ++ Int.to_string(choose(n));
      switch (grid[i]) {
      | None => apply("insertRandom", [(i, Some(pool[i / 2]))])
      | Some(row) =>
        switch (choose(4)) {
        | 0 =>
          pool[i / 2] = row;
          apply("deleteRandom", [(i, None)]);
        | 1 when i != j && Option.is_some(grid[j]) =>
          apply("exchange", [(i, grid[j]), (j, Some(row))])
        | 2 =>
          let k = i + 2;
          let (_, _, d) = read(k);
          let old = List.hd_exn(vars_of(d));
          apply("useRandom", [(k, change(k, old, name))]);
        | _ => apply("bindRandom", [(i, rename(i, name))])
        }
      };
    };
  };
  print_endline("SCOPE-PASS");
  () => ();
};

let result =
  switch (Stdlib.Sys.getenv_opt("STATICS_EXPERIMENT")) {
  | Some("scope") => scope_trial()
  | Some("index") => index_bench()
  | Some("validate") => validation()
  | Some("1") => experiment()
  | Some("profile") => profile
  | _ => (() => ())
  };

let tests = (
  "StaticsAdapton",
  [
    Alcotest.test_case(
      "per-definition statics memoized with adapton-ml", `Quick, () =>
      result()
    ),
  ],
);

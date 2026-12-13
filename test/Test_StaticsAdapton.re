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
let b_body = (large: bool, i: int): string => {
  let a = Printf.sprintf("a%d", i);
  let prev = i == 0 ? "0" : Printf.sprintf("b%d", i - 1);
  large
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

/* the chain of top-level lets: (the let, its pattern, its definition), and the body at the end */
let rec lets = (e: Exp.t, acc) =>
  switch (e.term) {
  | Let(p, def, body) => lets(body, [(e, p, def), ...acc])
  | _ => (List.rev(acc), e)
  };

let ctx0 = Builtins.ctx_init(None);
let analyses = ref(0);

/* one definition's statics: the let alone, its body a hole; the info, and the context at the hole */
let analyze = ((ctx, ann, p, def): (Ctx.t, IdTagged.IdTag.t, Pat.t, Exp.t)) => {
  incr(analyses);
  let hole = Exp.fresh(EmptyHole);
  let e: Exp.t = {
    term: Let(p, def, hole),
    annotation: ann,
  };
  let (_, _, m) =
    Statics.uexp_to_info_map(~ctx, ~ancestors=[], e, Id.Map.empty);
  let ctx_out =
    switch (Id.Map.find(m, Exp.rep_id(hole))) {
    | Some(info) => Info.ctx_of(info)
    | None => ctx
    };
  (m, ctx_out);
};

let incremental = (e: Exp.t): Ctx.t => {
  let (ls, _) = lets(e, []);
  List.fold_left(
    ls,
    ~init=ctx0,
    ~f=(ctx, (let_e: Exp.t, p, def)) => {
      let name = Adapton.Symbol.text(Id.to_string(Exp.rep_id(let_e)));
      let (_, ctx') =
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
let analyze_trie =
    ((trie, ann, p, def): (H.t(Ctx.entry), IdTagged.IdTag.t, Pat.t, Exp.t)) => {
  let ctx =
    List.fold_left(vars_of(def), ~init=ctx0, ~f=(ctx, x) =>
      switch (H.find(trie, Adapton.Symbol.text(x))) {
      | Some(entry) => Ctx.extend(ctx, entry)
      | None => ctx
      }
    );
  let (m, ctx_out) = analyze((ctx, ann, p, def));
  let fresh = List.length(ctx_out.entries) - List.length(ctx.entries);
  (m, List.take(ctx_out.entries, fresh));
};

/* The trie's versions are named by the lets: the context after let [id] is the version ctx-<id>, so the next
   definition's thunk takes it by name, without forcing the one before. Each definition's thunk analyzes its definition
   and adds what its pattern binds to the trie, as cells it allocates; only an edited definition's thunk is put again,
   and every other is forced, finding its edges unchanged unless a lookup's own value changed. */
let version_name = (id: string) => Adapton.Symbol.text("ctx-" ++ id);
let version = (depth, id): H.t(Ctx.entry) => {
  H.name: version_name(id),
  depth,
  root: Adapton.cell_at(H.node_name(version_name(id), "/")),
};

let check_def =
    (
      (prev, ann, p, def, id): (
        H.t(Ctx.entry),
        IdTagged.IdTag.t,
        Pat.t,
        Exp.t,
        string,
      ),
    ) => {
  /* the analysis in a thunk of its own: re-running this one only to copy a leaf beside an edited binding reuses it */
  let (m, entries) =
    Adapton.memo(
      Adapton.Symbol.text("analyze-" ++ id),
      analyze_trie,
      (prev, ann, p, def),
    );
  let vars =
    List.filter_map(List.rev(entries), ~f=(entry: Ctx.entry) =>
      switch (entry) {
      | VarEntry({name, _}) => Some((name, entry))
      | _ => None
      }
    );
  let final = version_name(id);
  let n = List.length(vars);
  let _ =
    List.foldi(vars, ~init=prev, ~f=(i, t, (name, entry)) =>
      H.add(
        t,
        ~name=
          i == n - 1
            ? final : Adapton.Symbol.call(final, Adapton.Symbol.text(name)),
        Adapton.Symbol.text(name),
        entry,
      )
    );
  if (n == 0) {
    ignore(Adapton.cell(H.node_name(final, "/"), Adapton.get(prev.root)));
  };
  m;
};

type trie_run('m) = {
  depth: int,
  ids: array(string),
  prevs: array(H.t(Ctx.entry)),
  handles: array(Adapton.thunk('m)),
  root: Adapton.thunk(unit),
};

/* A level tree over the definitions: in each range, the definition whose let's symbol has the highest level (the
   first, on a tie) splits it, so the shape is the symbols', and an insertion or deletion changes only its own path.
   Each node is a thunk named by its splitting definition that forces its left subtree, its definition, then its right
   subtree. A change marks the force edges on the path from the changed definition up to the root, O(log n) of them,
   and forcing the root repairs that path alone. */
let group =
    (
      (l, d, r): (
        option(Adapton.thunk(unit)),
        Adapton.thunk('m),
        option(Adapton.thunk(unit)),
      ),
    ) => {
  Option.iter(l, ~f=t => Adapton.force(t));
  ignore(Adapton.force(d));
  Option.iter(r, ~f=t => Adapton.force(t));
};

let rec level_tree =
        (ids: array(string), handles: array(Adapton.thunk('m)), lo, hi)
        : option(Adapton.thunk(unit)) =>
  if (lo >= hi) {
    None;
  } else {
    let level = i => Adapton.Symbol.level(check_name(ids[i]));
    let split = ref(lo);
    for (i in lo + 1 to hi - 1) {
      if (level(i) > level(split^)) {
        split := i;
      };
    };
    let s = split^;
    let l = level_tree(ids, handles, lo, s);
    let r = level_tree(ids, handles, s + 1, hi);
    Some(
      Adapton.thunk(
        Adapton.Symbol.text("group-" ++ ids[s]),
        group,
        (l, handles[s], r),
      ),
    );
  };

let check_name = (id: string) => Adapton.Symbol.text("check-" ++ id);

/* the first run: the empty map, built once, and every definition's thunk put and forced in order */
let setup_trie = (e: Exp.t) => {
  let ls = Array.of_list(fst(lets(e, [])));
  let depth = H.depth_for(Array.length(ls));
  let empty = H.empty(~name=Adapton.Symbol.text("ctx"), ~depth);
  let ids =
    Array.map(ls, ~f=((let_e: Exp.t, _, _)) =>
      Id.to_string(Exp.rep_id(let_e))
    );
  let prevs =
    Array.mapi(ls, ~f=(i, _) => i == 0 ? empty : version(depth, ids[i - 1]));
  let handles =
    Array.mapi(
      ls,
      ~f=(i, (let_e: Exp.t, p, def)) => {
        let t =
          Adapton.thunk(
            check_name(ids[i]),
            check_def,
            (prevs[i], let_e.annotation, p, def, ids[i]),
          );
        ignore(Adapton.force(t));
        t;
      },
    );
  let root =
    switch (level_tree(ids, handles, 0, Array.length(ids))) {
    | Some(t) => t
    | None => failwith("no definitions")
    };
  Adapton.force(root);
  {
    depth,
    ids,
    prevs,
    handles,
    root,
  };
};

/* an edit to definition [j]: its thunk put again with the new definition, as the editor knows which let it edited;
   then the level tree's root forced, which repairs only the paths a change marked */
let edit_trie = (r: trie_run(_), j: int, (let_e: Exp.t, p, def)) => {
  ignore(
    Adapton.thunk(
      check_name(r.ids[j]),
      check_def,
      (r.prevs[j], let_e.annotation, p, def, r.ids[j]),
    ),
  );
  Adapton.force(r.root);
};

let trie_names = (trie: H.t(Ctx.entry)): list(string) =>
  List.sort(
    List.map(H.bindings(trie), ~f=((k, _)) => Adapton.Symbol.to_string(k)),
    ~compare=String.compare,
  );

let names = (ctx: Ctx.t): list(string) =>
  List.filter_map(ctx.entries, ~f=(entry: Ctx.entry) =>
    switch (entry) {
    | VarEntry({name, _}) => Some(name)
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

let time = f => {
  let t0 = Stdlib.Sys.time();
  let r = f();
  (r, (Stdlib.Sys.time() -. t0) *. 1000.);
};

let experiment = () => {
  let mismatches = ref(0);
  List.iter(
    List.concat_map([false, true], ~f=large =>
      List.map([50, 200, 500, 1000, 2500], ~f=n => (large, n))
    ),
    ~f=((large, n)) =>
    try(
      {
        Adapton.reset();
        let e0 = term_of_text(program_text(~large, n));
        let shape = large ? "large" : "small";
        /* the association list only at the smaller sizes */
        let with_list = n <= 200;
        if (with_list) {
          ignore(incremental(e0));
        };
        let r = setup_trie(e0);
        let ls0 = Array.of_list(fst(lets(e0, [])));
        /* dev's own path, its memo warm from the unedited program */
        ignore(Statics.mk(CoreSettings.on, ctx0, e0));
        List.iter([0, n / 2, n - 1], ~f=k => {
          List.iter(
            [
              ("same-type", Atom(Int(Bigint.of_int(k + 1000))): Exp.term),
              ("new-type", Atom(Float(1.5)): Exp.term),
            ],
            ~f=((kind, new_term)) => {
              let e1 = edit(e0, k, new_term);
              let (ctx_w, whole_ms) = time(() => whole(e1));
              let (_, dev_ms) =
                time(() => Statics.mk(CoreSettings.on, ctx0, e1));
              let (_, dev_again_ms) =
                time(() => Statics.mk(CoreSettings.on, ctx0, e1));
              if (with_list) {
                /* from the program as it was, already analyzed: one edit */
                ignore(incremental(e0));
                analyses := 0;
                let (ctx_i, incr_ms) = time(() => incremental(e1));
                let count = analyses^;
                if (!Poly.equal(names(ctx_i), names(ctx_w))) {
                  incr(mismatches);
                };
                print_endline(
                  Printf.sprintf(
                    "STATICS-ADAPTON shape=%s n=%d defs=%d edit=%s k=%d incr_ms=%.2f whole_ms=%.2f reanalyzed=%d",
                    shape,
                    n,
                    2 * n,
                    kind,
                    k,
                    incr_ms,
                    whole_ms,
                    count,
                  ),
                );
              };
              /* the same edit, the context a hash trie */
              let edited = Array.of_list(fst(lets(e1, [])))[2 * k];
              analyses := 0;
              let (_, trie_ms) = time(() => edit_trie(r, 2 * k, edited));
              let trie_count = analyses^;
              let program_names =
                List.sort(
                  List.filter(names(ctx_w), ~f=x =>
                    !List.mem(names(ctx0), x, ~equal=String.equal)
                  ),
                  ~compare=String.compare,
                );
              if (!
                    Poly.equal(
                      trie_names(version(r.depth, r.ids[2 * n - 1])),
                      program_names,
                    )) {
                incr(mismatches);
              };
              /* back to the program as it was */
              edit_trie(r, 2 * k, ls0[2 * k]);
              print_endline(
                Printf.sprintf(
                  "STATICS-ADAPTON-TRIE shape=%s n=%d defs=%d edit=%s k=%d trie_ms=%.2f whole_ms=%.2f dev_ms=%.2f dev_again_ms=%.2f reanalyzed=%d",
                  shape,
                  n,
                  2 * n,
                  kind,
                  k,
                  trie_ms,
                  whole_ms,
                  dev_ms,
                  dev_again_ms,
                  trie_count,
                ),
              );
            },
          )
        });
      }
    ) {
    | exn =>
      print_endline(
        Printf.sprintf(
          "STATICS-ADAPTON-ERROR shape=%s n=%d defs=%d %s",
          large ? "large" : "small",
          n,
          2 * n,
          Exn.to_string(exn),
        ),
      )
    }
  );
  () =>
    Alcotest.(check(int))(
      "both incremental statics bind the same names as the whole program's",
      0,
      mismatches^,
    );
};

/* (run when the test program starts, outside Alcotest's capture of a test's output, so the tally reaches CI's log) */
let result = experiment();

let tests = (
  "StaticsAdapton",
  [
    Alcotest.test_case(
      "per-definition statics memoized with adapton-ml", `Quick, () =>
      result()
    ),
  ],
);

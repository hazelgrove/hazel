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
        DefStatics.calc_plain_item(
          ~settings=CoreSettings.on,
          ~ctx_in=ctx,
          e,
        );
      (it.d_map, it.d_ctx_out);
    }
    : {
  let (_, _, m) =
    Statics.uexp_to_info_map(~ctx, ~ancestors=[], e, Id.Map.empty);
  let ctx_out =
    switch (Id.Map.find(m, Exp.rep_id(hole))) {
    | Some(info) => Info.ctx_of(info)
    | None => ctx
    };
  (m, ctx_out);
    };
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
  let (_, entries) =
    Adapton.memo(
      Adapton.Symbol.text("analyze-" ++ id),
      analyze_trie,
      (prev, ann, p, def),
    );
  let vars =
    List.filter_map(List.rev(entries), ~f=(entry: Ctx.entry) =>
      switch (entry) {
      | VarEntry({name, _}) => Some((TyVar.written(name), entry))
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
  version(prev.depth, id);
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
let setup_trie = (~k: int, e: Exp.t): trie_run => {
  let ls = Array.of_list(fst(lets(e, [])));
  let depth = H.depth_for(Array.length(ls));
  let empty = H.empty(~name=Adapton.Symbol.text("ctx"), ~depth);
  let ids =
    Array.map(ls, ~f=((let_e: Exp.t, _, _)) =>
      Id.to_string(Exp.rep_id(let_e))
    );
  let items =
    Array.mapi(ls, ~f=(i, (let_e: Exp.t, p, def)) =>
      (
        Adapton.Symbol.text("def-" ++ ids[i]),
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
      let prev = j == 0 ? r.empty : version(r.depth, r.ids[j - 1]);
      let (m, _) =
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
  (
    compared^,
    ty_diff^,
    err_diff^,
    only_here^ - Array.length(ls),
    analyses^ - before,
  );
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
        let (ds0, first_ms) =
          time(() => DefStatics.calc(~settings=CoreSettings.on, e0));
        let first_analyzed = DefStatics.last_analyzed^;
        print_endline(
          Printf.sprintf(
            "STATICS-DEFSTATICS-SETUP shape=%s n=%d defs=%d first_run_ms=%.2f analyzed=%d",
            shape,
            n,
            2 * n,
            first_ms,
            first_analyzed,
          ),
        );
        List.iter(
          edits(n),
          ~f=((kind, k, new_term)) => {
            let e1 = edit(e0, k, new_term);
            let (ds1, ds_ms) =
              time(() =>
                DefStatics.calc(~settings=CoreSettings.on, ~prev=ds0, e1)
              );
            let analyzed = DefStatics.last_analyzed^;
            let summed = DefStatics.summed^;
            /* (its errors against a cold run's, outside the clock: the same ids, or a difference counted) */
            let cold = DefStatics.calc(~settings=CoreSettings.on, e1);
            let same =
              Poly.equal(
                List.sort(DefStatics.all_error_ids(ds1), ~compare=Id.compare),
                List.sort(DefStatics.all_error_ids(cold), ~compare=Id.compare),
              );
            print_endline(
              Printf.sprintf(
                "STATICS-DEFSTATICS shape=%s n=%d defs=%d edit=%s k=%d ds_ms=%.2f analyzed=%d summed=%d errors_agree=%b",
                shape,
                n,
                2 * n,
                kind,
                k,
                ds_ms,
                analyzed,
                summed,
                same,
              ),
            );
          },
        );
      });
      progress("defstatics done");
      /* the hash trie, its loop chunked at whole level kc */
      /* (and once more at K = 0 with DefStatics' item analysis inside the thunks: Adapton in place of DefStatics'
         bookkeeping, logged as STATICS-ADAPTON-ITEM) */
      List.iter([(0, false), (2, false), (4, false), (0, true)], ~f=((kc, im)) =>
        guard(
          Printf.sprintf("trie kc=%d%s", kc, im ? " item" : ""),
          () => {
            item_mode := im;
            let tag = im ? "STATICS-ADAPTON-ITEM" : "STATICS-ADAPTON-TRIE";
            Adapton.reset();
            Adapton.reset_stats();
            let (r, setup_ms) = time(() => setup_trie(~k=kc, e0));
            let setup_counts = counts_fields();
            progress(Printf.sprintf("trie kc=%d set up", kc));
            print_endline(
              Printf.sprintf(
                "%s shape=%s n=%d defs=%d kc=%d first_run_ms=%.2f %s",
                im ? "STATICS-ADAPTON-ITEM-SETUP" : "STATICS-ADAPTON-SETUP",
                shape,
                n,
                2 * n,
                kc,
                setup_ms,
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
                let count = analyses^;
                if (kc == 0
                    && !
                         Poly.equal(
                           trie_names(version(r.depth, r.ids[2 * n - 1])),
                           program_names(whole(e1)),
                         )) {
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

let result =
  switch (Stdlib.Sys.getenv_opt("STATICS_EXPERIMENT")) {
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

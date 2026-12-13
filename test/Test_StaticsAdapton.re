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
 * Each edit is timed against the whole program's statics, and the two final contexts must bind the same names. */
open Haz3lcore;
open Language;

let program_text = (n: int): string => {
  let b = Stdlib.Buffer.create(64 * n);
  for (i in 0 to n - 1) {
    Stdlib.Buffer.add_string(
      b,
      Printf.sprintf(
        "let a%d = %d in\nlet b%d = a%d + %s in\n",
        i,
        i,
        i,
        i,
        i == 0 ? "0" : Printf.sprintf("b%d", i - 1),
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
    [50, 200],
    ~f=n => {
      Adapton.reset();
      let e0 = term_of_text(program_text(n));
      let _ = incremental(e0);
      List.iter([0, n / 2, n - 1], ~f=k => {
        List.iter(
          [
            ("same-type", Atom(Int(Bigint.of_int(k + 1000))): Exp.term),
            ("new-type", Atom(Float(1.5)): Exp.term),
          ],
          ~f=((kind, new_term)) => {
            /* from the program as it was, already analyzed: one edit, timed both ways */
            let _ = incremental(e0);
            let e1 = edit(e0, k, new_term);
            analyses := 0;
            let (ctx_i, incr_ms) = time(() => incremental(e1));
            let count = analyses^;
            let (ctx_w, whole_ms) = time(() => whole(e1));
            if (!Poly.equal(names(ctx_i), names(ctx_w))) {
              incr(mismatches);
            };
            print_endline(
              Printf.sprintf(
                "STATICS-ADAPTON n=%d defs=%d edit=%s k=%d incr_ms=%.2f whole_ms=%.2f reanalyzed=%d",
                n,
                2 * n,
                kind,
                k,
                incr_ms,
                whole_ms,
                count,
              ),
            );
          },
        )
      });
    },
  );
  () =>
    Alcotest.(check(int))(
      "the incremental statics bind the same names as the whole program's",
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

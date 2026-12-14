open Util;

/* Semantic information gathered during evaluation. This aspirationally
 * unifies all evaluator output, in the same sense as Statics does for
 * static information gathering, but right now it specifically handles
 * sample gathering for probe projectors */

module TypeInstantiation = {
  /* The type one type application instantiated a type variable to, and the
   * call stack it ran under (which pinning filters on). */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    typ: Typ.t,
    call_stack: list(Id.t),
  };
};

module TypeInstMap = {
  /* Type applications recorded during evaluation, indexed by the TPat ids
   * of the type parameters, newest first. */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Id.Map.t(list(TypeInstantiation.t));

  let empty = Id.Map.empty;

  let extend = (id, inst: TypeInstantiation.t, map: t): t =>
    Id.Map.add_multi(map, ~key=id, ~data=inst);

  /* All of [base]'s instantiations and then [ext]'s, keeping newest first. */
  let append = (base: t, ext: t): t =>
    Id.Map.merge_skewed(base, ext, ~combine=(~key as _, base, ext) =>
      ext @ base
    );

  let filter_by_focus = (sample_focus: Sample.Focus.t, map: t): t =>
    switch (sample_focus.pinned_stack) {
    | Some(pinned_stack) =>
      let pinned = CallStack.ids_of_stack(pinned_stack);
      Id.Map.map(
        map,
        ~f=
          List.filter(~f=(inst: TypeInstantiation.t) =>
            ListUtil.is_suffix_of(pinned, inst.call_stack)
          ),
      );
    | None => map
    };
};

module Info = {
  /* Collected samples for a given id */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    samples: list(Sample.t),
    sample_focus: Sample.Focus.t,
    /* The pinned span's step interval, resolved once at info-assembly
     * time (the pinned sample usually belongs to a DIFFERENT probe than
     * the one viewing). Lets filter_by_pin use temporal containment
     * — "during the pinned evaluation" — instead of stack-id suffixes,
     * which is also the correct semantics for pinning non-call spans. */
    pinned_interval: option((int, int)),
  };

  let is_in = (di: t): option(Sample.t) => {
    let cursor_stack = Sample.Focus.effective_stack(di.sample_focus);
    List.find(
      ~f=
        (sample: Sample.t) =>
          CallStack.equal(sample.call_stack, cursor_stack),
      di.samples,
    );
  };

  /* Find the sample most aligned with the cursor's call path.
   * Uses the same suffix-first principle as Selection.most_aligned_index
   * but returns the sample directly. */
  let most_aligned_sample = (ap_id: option(Id.t), di: t): option(Sample.t) =>
    Sample.Selection.most_aligned_sample(
      ~ap_id,
      ~cursor=di.sample_focus,
      di.samples,
    );
};

module Map = {
  /* holds FINALIZED maps (eval order) so lookup is a plain find — see Sample.Map.finalize */
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Sample.Map.t;
  let empty: t = Sample.Map.empty;
  let mk: t => t = Fn.id;
  let lookup = (id, map: t) => Id.Map.find(map, id);

  /* Apply pin filtering to all probes in the map, using the centralized
   * Sample.Selection.filter_by_pin helper so filtering matches the
   * semantics used by probe sample selection. */
  let filter_by_focus = (focus: Sample.Focus.t, map: t): t =>
    Id.Map.mapi(map, ~f=(~key as ap_id, ~data as samples) =>
      Sample.Selection.filter_by_pin(
        ~ap_id=Some(ap_id),
        ~pinned=focus.pinned_stack,
        samples,
      )
    );
};

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  probe_map: Sample.Map.t,
  type_inst_map: TypeInstMap.t,
  test_results: TestResults.t,
  theorems: list((Id.t, string, Environment.t(Exp.t), Exp.t)),
};

let empty: t = {
  probe_map: Sample.Map.empty,
  type_inst_map: TypeInstMap.empty,
  theorems: [],
  test_results: {
    test_map: [],
    statuses: [],
    hints: [],
    descriptions: [],
    total: 0,
    passing: 0,
    failing: 0,
    unfinished: 0,
  },
};

let filter_by_focus = (sample_focus: Sample.Focus.t, dyn: t): t => {
  {
    probe_map: Map.filter_by_focus(sample_focus, dyn.probe_map),
    type_inst_map:
      TypeInstMap.filter_by_focus(sample_focus, dyn.type_inst_map),
    test_results: dyn.test_results,
    theorems: dyn.theorems,
  };
};

/* Package evaluation results for the live typing pass, which re-runs statics
 * with each probed id's observed values in hand (see LiveTyping.re).
 *
 * Sample values are CLOSED here. A runtime function value is a
 * `Closure(env, body)` whose free variables are bound by `env`, but statics
 * discards a closure's env and resolves the body's variables against whatever
 * is in scope at the site being typed. That silently captures a same-named
 * binder: a sample `fun () -> h` taken inside a `fun h -> ...` gets typed as
 * if its `h` were the parameter rather than the `h` it actually closed over,
 * producing wrong live types and spurious live typing errors.
 * `Substitution.in_exp` resolves each closure against its own env (its
 * postcondition is that no closures remain), so the expression statics sees
 * has no free variables left to capture.
 *
 * Unguarded on purpose: substitution walks the value, but so does the statics
 * run that `LiveTyping.refine_typ_with_dynamics` performs on every sample, and
 * any cheap "does this contain a closure?" test would have to walk it too
 * (`Exp.map_term` rebuilds every node, so it is no cheaper than substituting).
 *
 * A value still wrapped in an ascription is a cast that got stuck, and a
 * nested ascription's sample can be one: `(x : ?) : String` collapses to a
 * single cast under the inner ascription's id (Ascriptions.transition), so
 * with x = 1 the inner node observes `1 : String`. Statics would read that as
 * String -- the cast's type, not the operand's -- so the stuck casts come off
 * and the `1` that flowed there is the evidence. */
let to_live_typing_map = (dyn: t): LiveTyping.Map.t => {
  exp_probes:
    Id.Map.map(
      dyn.probe_map,
      ~f=
        List.map(~f=(s: Sample.t) =>
          Substitution.in_exp(Environment.empty, s.value)
          |> DHExp.strip_root_ascriptions
        ),
    ),
  type_inst_probes:
    Id.Map.map(
      dyn.type_inst_map,
      ~f=List.map(~f=(inst: TypeInstantiation.t) => inst.typ),
    ),
};

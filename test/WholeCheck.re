open Language;
open Haz3lcore;

let ctx = Builtins.ctx_init(Some(Int));

/* Name only minted ids. Source ids (including old holes), implicit ids,
   derived sites and the temporary id have to survive verbatim. */
let fixed = term => {
  let source = ref(Id.Set.singleton(Id.invalid));
  Exp.each_tag(
    tag => source := List.fold(tag.ids, ~init=source^, ~f=Id.Set.add),
    term,
  );
  let session = String.suffix(Id.to_string(Id.mk()), 17);
  id =>
    Id.Set.mem(source^, id)
    || Id.is_implicit(id)
    || !String.is_suffix(Id.to_string(id), ~suffix=session);
};

/* A single bijection over elaboration, diagnostics, targets, keys and
   contents. Looking at equal subterms must establish their pairs too. */
let pairs = () =>
  Js_of_ocaml.Js.Unsafe.(new_obj(get(global, "WeakMap"), [||]));
type relation = {
  seen: Js_of_ocaml.Js.Unsafe.any,
  fixed: Id.t => bool,
  mutable left: Id.Map.t(Id.t),
  mutable right: Id.Map.t(Id.t),
};

let pair = (r, a, b) =>
  if (r.fixed(a) || r.fixed(b)) {
    Id.equal(a, b);
  } else {
    switch (Id.Map.find(r.left, a), Id.Map.find(r.right, b)) {
    | (None, None) =>
      r.left = Id.Map.set(r.left, ~key=a, ~data=b);
      r.right = Id.Map.set(r.right, ~key=b, ~data=a);
      true;
    | (Some(x), Some(y)) => Id.equal(x, b) && Id.equal(y, a)
    | _ => false
    };
  };

/* A type retained by several fields may itself mention the same type
   twice at each level. Compare the data graph, remembering pairs like
   Equality.syntactic_with_annotations_remembering. Serializing even one
   such elaboration as a tree can exhaust the JS heap. In the test bundle
   OCaml blocks are arrays (including their tag), Id.t a 16-byte string.
   Object.is, unlike polymorphic comparison, distinguishes signed zero.
   The identical builtin tail is common to both runs. */
let compare_data =
  Js_of_ocaml.Js.Unsafe.pure_js_expr(
    {|
  (function(left, right, builtins, sample, pair, seen) {
    const tail = sample.slice(8);
    const minted = x => typeof x === "string" && x.length === 16 && x.slice(8) === tail;
    function visit(x,y) {
      if (minted(x) || minted(y)) return minted(x) && minted(y) && pair(x,y);
      if (!Array.isArray(x)) return Object.is(x,y);
      if (x === builtins && x === y) return true;
      if (!Array.isArray(y) || x.length !== y.length) return false;
      let matches = seen.get(x);
      if (!matches) seen.set(x, matches = new WeakSet());
      if (matches.has(y)) return true;
      matches.add(y);
      for (let i = 0; i < x.length; ++i)
        if (!visit(x[i],y[i])) return false;
      return true;
    }
    return visit(left,right) ? 1 : 0;
  })|},
  );

let sample = Id.mk();
let agrees = (r, x: 'a, y: 'a): bool => {
  open Js_of_ocaml;
  let link = Js.wrap_callback((a, b) => pair(r, a, b));
  Js.Unsafe.(
    fun_call(
      compare_data,
      [|
        inject(x),
        inject(y),
        inject(ctx.entries),
        inject(sample),
        inject(link),
        inject(r.seen),
      |],
    )
  );
};

let require = (name, ok) =>
  if (!ok) {
    Alcotest.fail(name);
  };

/* Force type messages and both label offers before comparing. */
let info = (i: Info.t) => {
  switch (i) {
  | InfoTyp({
      message: Some(TypOk(WHNormalizedTo({ whnormalized, _ }))),
      _,
    }) =>
    ignore(Lazy.force(whnormalized))
  | InfoLabel(l) =>
    ignore(Lazy.force(l.dot_labels));
    ignore(Lazy.force(l.labels_to_apply));
  | InfoExp(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoDrv(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | Secondary(_) => ()
  };
  i;
};

/* A generated key can be mentioned only by its own Info. Try the
   remaining keys with the same bijection, undoing a failed pairing. */
let rec synthetic = (r, left, right) =>
  switch (left) {
  | [] => Id.Map.is_empty(right)
  | [(key, data), ...rest] =>
    let try_key = other =>
      switch (Id.Map.find(right, other)) {
      | None => false
      | Some(y) =>
        let next = {
          ...r,
          seen: pairs(),
        };
        pair(next, key, other)
        && agrees(next, data, info(y))
        && synthetic(next, rest, Id.Map.remove(right, other));
      };
    switch (Id.Map.find(r.left, key)) {
    | Some(other) => try_key(other)
    | None => List.exists(Id.Map.keys(right), ~f=try_key)
    };
  };

/* Both maps have the same sites, with every field of every Info. */
let sites_agree = (r, expected, actual) => {
  let extra = ref(actual);
  let generated =
    Id.Map.fold(expected, ~init=[], ~f=(~key, ~data, rest) =>
      if (!r.fixed(key)) {
        [(key, info(data)), ...rest];
      } else {
        require(
          "sites_agree: missing " ++ Id.show(key),
          Id.Map.mem(actual, key),
        );
        let a = info(data);
        let b = info(Id.Map.find_exn(actual, key));
        require(
          "sites_agree: " ++ Info.class_of(data) ++ " " ++ Id.show(key),
          agrees(r, a, b),
        );
        extra := Id.Map.remove(extra^, key);
        rest;
      }
    );
  require(
    "sites_agree: generated or extra sites",
    synthetic(r, generated, extra^),
  );
};

/* Error and warning order is observable even when all marks agree. */
let diagnostics_agree = (r, expected, actual: CachedStatics.t) => {
  let ids = List.equal(pair(r));
  require(
    "diagnostics_agree: errors",
    ids(Statics.Map.error_ids(expected), actual.error_ids),
  );
  require(
    "diagnostics_agree: warnings",
    ids(Statics.Map.warning_ids(expected), actual.warning_ids),
  );
};

/* The program and the environment each probe asks to sample agree. */
let programs_agree = (r, (info_map, program), actual: CachedStatics.t) => {
  require(
    "programs_agree: elaboration",
    agrees(r, program, actual.elaborated),
  );
  let targets =
    CachedStatics.compute_targets(
      ~settings={
        ...CoreSettings.on,
        probe_all: actual.probe_all,
      },
      ~term=actual.term,
      ~info_map,
      ~probe_ids=actual.probe_ids,
    );
  require("programs_agree: probes", agrees(r, targets, actual.targets));
};

let relation = term => {
  seen: pairs(),
  fixed: fixed(term),
  left: Id.Map.empty,
  right: Id.Map.empty,
};
/* Use one correspondence for the entire answer, including ids shared
   by an Info, a probe target and the elaborated program. */
let answer_agrees = (actual: CachedStatics.t, (expected, _) as whole) => {
  let r = relation(actual.term);
  programs_agree(r, whole, actual);
  diagnostics_agree(r, expected, actual);
  sites_agree(r, expected, actual.info_map);
};

let check = (~ana=?, actual: CachedStatics.t) => {
  let whole =
    Statics.whole(~ana?, ~probe_ids=actual.probe_ids, ctx, actual.term);
  answer_agrees(actual, whole);
  whole;
};

/* An independent reader removes all the old sites before installing
   any replacements. A moved id can occur on both sides. */
let apply = (previous, changes) =>
  switch (changes) {
  | Statics.Replace(m) => m
  | Patch(edits) =>
    let kept =
      List.fold(edits, ~init=previous, ~f=(m, edit) =>
        Id.Map.fold(edit.before, ~init=m, ~f=(~key, ~data as _, m) =>
          Id.Map.remove(m, key)
        )
      );
    List.fold(edits, ~init=kept, ~f=(m, edit) =>
      Id.Map.merge_skewed(m, edit.after, ~combine=(~key as _, _, info) =>
        info
      )
    );
  };

/* Let the caller regain control at every boundary. */
let through = cursor => {
  let rec loop = n =>
    switch (Statics.advance(cursor)) {
    | None => loop(n + 1)
    | Some(result) => (n, result)
    };
  loop(0);
};

/* Applying the reported changes to the previous answer gives exactly
   the sites of the stepped check. Both must agree with the editor. */
let changes_agree =
    (~memoize=false, previous, before, actual: CachedStatics.t) => {
  let (_, (m, e, cache, changes)) =
    through(
      Statics.start(
        ~memoize,
        ~previous,
        ~probe_ids=actual.probe_ids,
        ctx,
        actual.term,
      ),
    );
  let rebuilt = apply(before, changes);
  require(
    "changes_agree: all and only current sites",
    Id.Map.equal(phys_equal, m, rebuilt),
  );
  answer_agrees(actual, (rebuilt, e));
  (Some(cache), rebuilt);
};

/* After each edit the editor agrees with both the fresh and patched answers. */
let after_edit = (previous, before, actual) => {
  ignore(check(actual));
  changes_agree(previous, before, actual);
};

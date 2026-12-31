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
type relation = {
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

let rec agrees = (r, x: Sexp.t, y: Sexp.t) =>
  switch (x, y) {
  | (Atom(a), Atom(b)) when String.length(a) == 36 && String.length(b) == 36 =>
    switch (Id.of_string(a), Id.of_string(b)) {
    | (Some(a), Some(b)) => pair(r, a, b)
    | _ => String.equal(a, b)
    }
  | (Atom(a), Atom(b)) => String.equal(a, b)
  | (List(xs), List(ys)) => List.equal(agrees(r), xs, ys)
  | _ => false
  };

let require = (name, ok) =>
  if (!ok) {
    Alcotest.fail(name);
  };

/* Serializing Info forces label offers and keeps the sign of zero. Omit
   just the identical builtin tail, including inside inferred labels. */
let info = i => {
  let trim = Ctx.retail(~from=ctx, ~onto=Ctx.empty);
  Info.sexp_of_t(Option.value(Info.map_ctx(trim, i), ~default=i));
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
          left: r.left,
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
    agrees(r, Exp.sexp_of_t(program), Exp.sexp_of_t(actual.elaborated)),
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
  require(
    "programs_agree: probes",
    agrees(
      r,
      Sample.sexp_of_targets(targets),
      Sample.sexp_of_targets(actual.targets),
    ),
  );
};

let check = (actual: CachedStatics.t) => {
  let r = {
    fixed: fixed(actual.term),
    left: Id.Map.empty,
    right: Id.Map.empty,
  };
  let (expected, _) as whole =
    Statics.whole(~probe_ids=actual.probe_ids, ctx, actual.term);
  programs_agree(r, whole, actual);
  diagnostics_agree(r, expected, actual);
  sites_agree(r, expected, actual.info_map);
  whole;
};

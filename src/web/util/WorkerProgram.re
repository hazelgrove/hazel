open Util;
open Language;
open Haz3lcore;

/* Page and worker have a Segment.t. Only the wire can have a delta. */
[@deriving sexp]
type program('a) =
  | Pieces('a, Sort.t)
  | Stitched(Exp.t);

/* A pin requests one call. Stepping additionally needs the environment
   of one probe, including function values, even when a call is pinned. */
[@deriving sexp]
type focus =
  | Unfocused
  | Pinned(list(Id.t))
  | Stepping(Id.t, option(list(Id.t)));
[@deriving sexp]
type input('a) = {
  question: option(PageReply.question),
  program: program('a),
  settings: CoreSettings.t,
  ana: option(Typ.t),
  probe_ids: Id.Map.t(unit),
  focus,
};

type value = {
  previous: option(Segment.t),
  /* local parse hint */ input: input(Segment.t),
  prev: EvaluatorState.incr_eval,
};
type batch = list((string, value));
type t = {
  request_id: int,
  batch,
};

[@deriving sexp]
type update =
  | Load(Segment.t)
  | Change(int, EditIdentity.edit);

/* An older history entry may have no live evaluation cache. Both
   endpoints can still know a more recent result for sample differences. */
[@deriving sexp]
type base =
  | Resume(int)
  | Samples(int);

[@deriving sexp]
type posted = {
  request_id: int,
  batch: list((string, (input(update), option(base)))),
};

type prepared = {
  expr: Exp.t,
  eval_info_map: EvalInfo.t,
  prev: EvaluatorState.incr_eval,
};

let targets = (stepping: option(Id.t), targets: Sample.targets) =>
  switch (stepping) {
  | None => targets
  | Some(id) =>
    Id.Map.change(
      targets,
      id,
      ~f=
        Option.map(~f=(spec: Sample.capture_spec) =>
          {
            ...spec,
            full: true,
          }
        ),
    )
  };

let focus = (~step_id=?, pinned) =>
  switch (step_id, pinned) {
  | (Some(id), _) => Stepping(id, pinned)
  | (None, Some(call)) => Pinned(call)
  | (None, None) => Unfocused
  };
let input = (~settings, ~ana, ~step_id=?, ~pinned, s: CachedStatics.t) => {
  let program =
    switch (s.completion) {
    | Some({ source, root, _ }) when !s.stitched => Pieces(source, root)
    | Some(_)
    | None => Stitched(s.term)
    };
  {
    question: None,
    program,
    settings,
    ana,
    probe_ids: s.probe_ids,
    focus: focus(~step_id?, pinned),
  };
};

/* A different question about the same program cannot change its check
   or its value. Compare the actual source including ids, settings,
   requested samples and pin, even when the wire edit was empty. */
let same_input = (a: input(Segment.t), b: input(Segment.t)) =>
  Poly.compare(
    {
      ...a,
      question: None,
    },
    {
      ...b,
      question: None,
    },
  )
  == 0;
let checks_only = (input: input(_)) =>
  Option.exists(input.question, ~f=q =>
    q.check_only || !input.settings.dynamics
  );

let of_statics = (~prev, ~targets, ~pinned, s: CachedStatics.t): prepared => {
  expr: s.elaborated,
  eval_info_map:
    EvalInfo.of_info_map(
      ~targets,
      ~probe_all=s.probe_all,
      ~pinned,
      s.info_map,
    ),
  prev,
};

let check_program =
    (
      ~last=?,
      { previous, input: { program, settings, ana, probe_ids, _ }, _ }: value,
    ) => {
  let (term, completion) =
    switch (program) {
    | Stitched(term) => (term, None)
    | Pieces(source, root) =>
      let (parsed, snapshot) =
        MakeTerm.from_source(~root, ~previous?, source);
      (parsed.term, Some(snapshot));
    };
  let s =
    settings.statics
      ? CachedStatics.init_from_term(
          ~previous=?last,
          ~settings,
          ~ana?,
          ~probe_ids,
          ~is_dynamic_term=false,
          term,
        )
      : CachedStatics.empty;
  {
    ...s,
    completion,
  };
};
let from_check = ({ input, prev, _ }: value, statics: CachedStatics.t) => {
  let (step_id, pinned) =
    switch (input.focus) {
    | Unfocused => (None, None)
    | Pinned(call) => (None, Some(call))
    | Stepping(id, pinned) => (Some(id), pinned)
    };
  of_statics(
    ~prev,
    ~targets=targets(step_id, statics.targets),
    ~pinned,
    statics,
  );
};
let prepare = value => from_check(value, check_program(value));

/* A posted edit and a finished evaluation advance independently. Identify
   the latter by its Result number on both sides. A cancelled evaluation
   may have finished in the worker without the page ever hearing of it. */
type saved = {
  incr: EvaluatorState.incr_eval,
  captures: Id.Map.t(list((Sample.Env.t, option(CallStack.elided_value)))),
};
type copies = {
  sources: String.Map.t((int, Segment.t)),
  caches: String.Map.t(list((int, saved))),
};
let empty = {
  sources: String.Map.empty,
  caches: String.Map.empty,
};

/* A result can be in transit when the next edit leaves the page. Keep
   the cache the page used, plus at most one newer, unconfirmed result.
   Each request selects one on both sides before another can finish. */
let choose = (known, prev) =>
  switch (List.find(known, ~f=((_, old)) => phys_equal(old.incr, prev))) {
  | Some((n, _)) => Some(Resume(n))
  | None =>
    switch (
      List.find(known, ~f=((_, old)) => !Id.Map.is_empty(old.captures))
    ) {
    | Some((n, _)) => Some(Samples(n))
    | None => None
    }
  };

let select = (caches, key, base) => {
  let found =
    switch (base) {
    | None => None
    | Some(Resume(n) | Samples(n)) =>
      Option.bind(
        Map.find(caches^, key),
        ~f=List.find(~f=((r, _)) => r == n),
      )
    };
  caches := Map.set(caches^, ~key, ~data=Option.to_list(found));
  switch (base, found) {
  | (Some(Resume(_)), Some((_, old))) => old.incr
  | (None | Some(Samples(_)), _)
  | (Some(Resume(_)), None) => IncrEval.empty
  };
};

let finished = (copies, revision, response) => {
  let caches =
    List.fold(response, ~init=copies.caches, ~f=(map, (key, result)) =>
      switch (result) {
      | Ok((_, state: EvaluatorState.t)) =>
        Map.add_multi(
          map,
          ~key,
          ~data=(
            revision,
            {
              incr: state.incr_eval,
              captures:
                Id.Map.map(state.probes, ~f=rows =>
                  List.map(rows, ~f=(row: Sample.t) => (row.env, row.args))
                ),
            },
          ),
        )
      | Error(_) => map
      }
    );
  {
    ...copies,
    caches,
  };
};

/* Only the captured values can be omitted. Bindings and sample boundaries
   always travel. Within each sample visit the environment, then the
   argument of the call, which can itself be a large captured value. */
[@deriving (show, sexp, yojson)]
type splice('a) = (int, int, list('a));
[@deriving (show, sexp, yojson)]
type header = (splice(Id.t), option((IdTagged.IdTag.t, Typ.t)));
[@deriving (show, sexp, yojson)]
type capture =
  | Sent
  | Entire
  | Elements(splice(Exp.t), option(header));
[@deriving (show, sexp, yojson)]
type reuse = list((string, int, Id.Map.t(list(capture))));

/* The separators of a list and its elements change independently. */
let splice = (~equal, before, after) => {
  let (left, old, fresh, _) =
    EditIdentity.split_change(~equal, before, after);
  (List.length(left), List.length(old), fresh);
};
let apply_splice = (before, (skip, count, items)) => {
  let (left, rest) = ListUtil.split_n(skip, before);
  let (_, right) = ListUtil.split_n(count, rest);
  left @ items @ right;
};

let list_header = ((a: IdTagged.IdTag.t, t), (b: IdTagged.IdTag.t, u)) =>
  if (Poly.equal((a, t), (b, u))) {
    None;
  } else {
    let ids = splice(~equal=Id.equal, a.ids, b.ids);
    let metadata = (tag: IdTagged.IdTag.t, typ) => (
      {
        ...tag,
        ids: [],
      },
      typ,
    );
    let meta = metadata(b, u);
    Some((ids, Poly.equal(metadata(a, t), meta) ? None : Some(meta)));
  };

/* Preserve exact list elements. A list at a use can have different
   notation from the same list at its binding. For other values, a
   re-evaluated module or signature seal can mint fresh internal ids. */
let capture_change =
    (was: CallStack.elided_value, value: CallStack.elided_value) =>
  switch (was, value) {
  | (_, Opaque)
  | (Opaque, Val(_)) => Sent
  | (Val(x), Val(y)) when phys_equal(x, y) || Poly.equal(x, y) => Entire
  | (
      Val({ term: ListLit((before, t)), annotation: a }),
      Val({ term: ListLit((after, u)), annotation: b }),
    ) =>
    let (skip, count, _) as elements =
      splice(~equal=Poly.equal, before, after);
    if (skip == 0 && count == List.length(before)) {
      Sent;
    } else {
      Elements(elements, list_header((a, t), (b, u)));
    };
  | (Val(x), Val(y)) =>
    Equality.syntactic_with_annotations.exp(x, y) ? Entire : Sent
  };

let restore_capture = (was: CallStack.elided_value, value, change) =>
  switch (change, was) {
  | (Sent, _) => value
  | (Entire, _) => was
  | (
      Elements(elements, header),
      Val({ term: ListLit((before, t)), annotation }),
    ) =>
    let (annotation, t) =
      switch (header) {
      | None => (annotation, t)
      | Some((ids, meta)) =>
        let ids = apply_splice(annotation.ids, ids);
        let (tag, u) = Option.value(meta, ~default=(annotation, t));
        (
          {
            ...tag,
            ids,
          },
          u,
        );
      };
    CallStack.Val({
      annotation,
      term: ListLit((apply_splice(before, elements), t)),
    });
  | (Elements(_), Val(_) | Opaque) =>
    invalid_arg("capture base is not a list")
  };

/* Only compare like slots in the same sample. One traversal pairs
   values for both encoding and decoding, including the argument. */
let with_previous = (prior, rows, f) => {
  let previous = ref(prior);
  List.map(rows, ~f=(row: Sample.t) =>
    switch (previous^) {
    | [] => row
    | [(before, arg), ...rest] =>
      previous := rest;
      let bindings = ref(before: Sample.Env.t);
      let env =
        List.map(row.env, ~f=entry =>
          switch (bindings^) {
          | [] => entry
          | [was, ...more] =>
            bindings := more;
            Binding.equal(was.binding, entry.binding)
              ? {
                ...entry,
                value: f(was.value, entry.value),
              }
              : entry;
          }
        );
      let args =
        switch (arg, row.args) {
        | (Some(was), Some(value)) => Some(f(was, value))
        | _ => row.args
        };
      {
        ...row,
        env,
        args,
      };
    }
  );
};

let shorten = (copies, key, probes) =>
  switch (Map.find(copies.caches, key)) {
  | Some([(revision, old)]) =>
    let reused = ref(Id.Map.empty);
    let short =
      Id.Map.mapi(probes, ~f=(~key as id, ~data as rows) =>
        switch (Id.Map.find(old.captures, id)) {
        | None
        | Some([]) => rows
        | Some(prior) =>
          let changes = ref([]);
          let rows =
            with_previous(
              prior,
              rows,
              (was, value) => {
                let change = capture_change(was, value);
                changes := [change, ...changes^];
                switch (change) {
                | Sent => value
                | Entire
                | Elements(_) => CallStack.Opaque
                };
              },
            );
          if (List.exists(changes^, ~f=c => !Poly.equal(c, Sent))) {
            reused := Id.Map.set(reused^, ~key=id, ~data=List.rev(changes^));
          };
          rows;
        }
      );
    (
      short,
      Id.Map.is_empty(reused^) ? None : Some((key, revision, reused^)),
    );
  | _ => (probes, None)
  };

let restore = (copies, reuse: reuse, key, probes) =>
  switch (List.find(reuse, ~f=((k, _, _)) => String.equal(k, key))) {
  | None => probes
  | Some((_, revision, refs)) =>
    let old =
      List.Assoc.find_exn(
        Map.find_exn(copies.caches, key),
        revision,
        ~equal=Int.equal,
      );
    Id.Map.fold(
      refs,
      ~init=probes,
      ~f=(~key as id, ~data as edits, acc) => {
        let prior = Id.Map.find_exn(old.captures, id);
        let pending = ref(edits);
        let rows =
          with_previous(
            prior,
            Id.Map.find_exn(acc, id),
            (was, value) => {
              let change = List.hd_exn(pending^);
              pending := List.tl_exn(pending^);
              restore_capture(was, value, change);
            },
          );
        Id.Map.set(acc, ~key=id, ~data=rows);
      },
    );
  };

let post = (~has_answer=_ => true, copies, { request_id, batch }: t) => {
  if (List.length(batch) > 1
      && List.exists(batch, ~f=((_, v: value)) =>
           Option.is_some(v.input.question)
         )) {
    invalid_arg("A type question requires a single slide cell");
  };
  let sources = ref(copies.sources);
  let caches = ref(copies.caches);
  let batch =
    List.map(
      batch,
      ~f=((key, { input, prev, _ }: value)) => {
        let question =
          switch (input.question) {
          | Some({ previous: Some(id), _ } as q) when !has_answer(id) =>
            Some({
              ...q,
              previous: None,
            })
          | other => other
          };
        let cache = choose(Map.find_multi(caches^, key), prev);
        ignore(select(caches, key, cache));
        let program =
          switch (input.program) {
          | Stitched(term) =>
            sources := Map.remove(sources^, key);
            Stitched(term);
          | Pieces(after, root) =>
            let update =
              switch (Map.find(copies.sources, key)) {
              | None => Load(after)
              | Some((revision, before)) =>
                Change(revision, EditIdentity.between(~before, ~after))
              };
            sources := Map.set(sources^, ~key, ~data=(request_id, after));
            Pieces(update, root);
          };
        (
          key,
          (
            {
              ...input,
              question,
              program,
            },
            cache,
          ),
        );
      },
    );
  (
    {
      caches: caches^,
      sources: sources^,
    },
    {
      request_id,
      batch,
    }: posted,
  );
};

/* Check all bases before committing any of them. A rejected batch can be
   retried in full under its original number. */
let receive = (copies, { request_id, batch }: posted) => {
  open Option.Let_syntax;
  let sources = ref(copies.sources);
  let caches = ref(copies.caches);
  let%map batch =
    List.map(
      batch,
      ~f=((key, (input, cache))) => {
        let prev = select(caches, key, cache);
        let%map program =
          switch (input.program) {
          | Stitched(term) =>
            sources := Map.remove(sources^, key);
            Some(Stitched(term));
          | Pieces(update, root) =>
            let%map source =
              switch (update, Map.find(copies.sources, key)) {
              | (Load(source), _) => Some(source)
              | (Change(base, edit), Some((revision, before)))
                  when base == revision =>
                Some(EditIdentity.apply(edit, before))
              | (Change(_, _), _) => None
              };
            sources := Map.set(sources^, ~key, ~data=(request_id, source));
            Pieces(source, root);
          };
        (
          key,
          {
            previous: Option.map(Map.find(copies.sources, key), ~f=snd),
            input: {
              ...input,
              program,
            },
            prev,
          },
        );
      },
    )
    |> Option.all;
  (
    {
      caches: caches^,
      sources: sources^,
    },
    {
      request_id,
      batch,
    }: t,
  );
};

type response =
  list(
    (string, Util.Result.t((Exp.t, EvaluatorState.t), ProgramResult.error)),
  );
let no_reuse = [];
let map_probes = (response: response, f) =>
  List.map(response, ~f=((key, r)) =>
    (
      key,
      Result.map(r, ~f=((exp, state)) =>
        (
          exp,
          {
            ...state,
            probes: f(key, state.probes),
          },
        )
      ),
    )
  );
let difference = (copies, response) => {
  let reuse = ref([]);
  let short =
    map_probes(
      response,
      (key, probes) => {
        let (short, refs) = shorten(copies, key, probes);
        Option.iter(refs, ~f=data => reuse := [data, ...reuse^]);
        short;
      },
    );
  (short, reuse^);
};
let expand = (copies, reuse, response) =>
  List.is_empty(reuse)
    ? response : map_probes(response, restore(copies, reuse));

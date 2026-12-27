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

[@deriving sexp]
type posted = {
  request_id: int,
  batch: list((string, (input(update), option(int)))),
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
type copies = {
  sources: String.Map.t((int, Segment.t)),
  caches: String.Map.t(list((int, EvaluatorState.incr_eval))),
};
let empty = {
  sources: String.Map.empty,
  caches: String.Map.empty,
};

/* A result can be in transit when the next edit leaves the page. Keep
   the cache the page used, plus at most one newer, unconfirmed result.
   Each request selects one on both sides before another can finish. */
let select = (caches, key, matches) => {
  let found = Option.bind(Map.find(caches^, key), ~f=List.find(~f=matches));
  caches := Map.set(caches^, ~key, ~data=Option.to_list(found));
  found;
};

let finished = (copies, revision, response) => {
  let caches =
    List.fold(response, ~init=copies.caches, ~f=(map, (key, result)) =>
      switch (result) {
      | Ok((_, state: EvaluatorState.t)) =>
        Map.add_multi(map, ~key, ~data=(revision, state.incr_eval))
      | Error(_) => map
      }
    );
  {
    ...copies,
    caches,
  };
};

let post = (copies, { request_id, batch }: t) => {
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
        let cache =
          select(caches, key, ((_, old)) => phys_equal(old, prev))
          |> Option.map(~f=fst);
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
        let prev =
          select(caches, key, ((revision, _)) =>
            Option.equal(Int.equal, Some(revision), cache)
          )
          |> Option.value_map(~default=IncrEval.empty, ~f=snd);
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

open Language;
open Haz3lcore;

/* Page and worker have a Segment.t. Only the wire can have a delta. */
[@deriving sexp]
type program('a) =
  | Pieces('a)
  | Stitched(Exp.t);

[@deriving sexp]
type input('a) = {
  program: program('a),
  settings: CoreSettings.t,
  ana: option(Typ.t),
  probe_ids: Id.Map.t(unit),
};

type value = {
  input: input(Segment.t),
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

let input = (~settings, ~ana, ~stitched=false, s: CachedStatics.t) => {
  let program =
    switch (s.completion) {
    | Some({ source, _ }) when !stitched => Pieces(source)
    | Some(_)
    | None => Stitched(s.term)
    };
  {
    program,
    settings,
    ana,
    probe_ids: s.probe_ids,
  };
};

let of_statics = (~prev, ~targets, s: CachedStatics.t): prepared => {
  expr: s.elaborated,
  eval_info_map:
    EvalInfo.of_info_map(~targets, ~probe_all=s.probe_all, s.info_map),
  prev,
};

let prepare =
    ({ input: { program, settings, ana, probe_ids }, prev }: value) => {
  let term =
    switch (program) {
    | Stitched(term) => term
    | Pieces(source) => fst(MakeTerm.from_source(source)).term
    };
  let statics =
    settings.statics
      ? CachedStatics.init_from_term(
          ~settings,
          ~ana?,
          ~probe_ids,
          ~is_dynamic_term=false,
          term,
        )
      : CachedStatics.empty;
  of_statics(~prev, ~targets=statics.targets, statics);
};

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
  let sources = ref(copies.sources);
  let caches = ref(copies.caches);
  let batch =
    List.map(
      batch,
      ~f=((key, { input, prev }: value)) => {
        let cache =
          select(caches, key, ((_, old)) => phys_equal(old, prev))
          |> Option.map(~f=fst);
        let program =
          switch (input.program) {
          | Stitched(term) =>
            sources := Map.remove(sources^, key);
            Stitched(term);
          | Pieces(after) =>
            let update =
              switch (Map.find(copies.sources, key)) {
              | None => Load(after)
              | Some((revision, before)) =>
                Change(revision, EditIdentity.between(~before, ~after))
              };
            sources := Map.set(sources^, ~key, ~data=(request_id, after));
            Pieces(update);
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
          | Pieces(update) =>
            let%map source =
              switch (update, Map.find(copies.sources, key)) {
              | (Load(source), _) => Some(source)
              | (Change(base, edit), Some((revision, before)))
                  when base == revision =>
                Some(EditIdentity.apply(edit, before))
              | (Change(_, _), _) => None
              };
            sources := Map.set(sources^, ~key, ~data=(request_id, source));
            Pieces(source);
          };
        (
          key,
          {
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

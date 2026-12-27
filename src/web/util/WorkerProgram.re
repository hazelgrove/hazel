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
type saved = {
  incr: EvaluatorState.incr_eval,
  envs: Id.Map.t(list(Sample.Env.entry)),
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
        Map.add_multi(
          map,
          ~key,
          ~data=(
            revision,
            {
              incr: state.incr_eval,
              envs:
                Id.Map.map(state.probes, ~f=rows =>
                  List.concat_map(rows, ~f=(row: Sample.t) => row.env)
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

/* Within each probe, number captured bindings in sample and environment
   order. Only their values are omitted. The binding itself and the sample
   boundaries travel as usual, including genuinely opaque entries. */
[@deriving (show, sexp, yojson)]
type reuse = list((string, int, Id.Map.t(list(int))));

let map_entries = (rows, f) => {
  let index = ref(0);
  List.map(
    rows,
    ~f=(row: Sample.t) => {
      let env =
        List.map(
          row.env,
          ~f=entry => {
            let i = index^;
            incr(index);
            f(i, entry);
          },
        );
      {
        ...row,
        env,
      };
    },
  );
};

/* Re-evaluating a module or signature seal mints fresh ids on its ModVal and
   ModType items, so structural equality alone misses unchanged captures. Keep
   every semantic and display-significant detail (closure env ids, floats,
   written type names, lexemes), ignoring only fresh node ids. */
let same_entry = (a: Sample.Env.entry, b: Sample.Env.entry) =>
  phys_equal(a, b)
  || Poly.equal(a, b)
  || Binding.equal(a.binding, b.binding)
  && (
    switch (a.value, b.value) {
    | (Val(x), Val(y)) =>
      phys_equal(x, y) || Equality.syntactic_with_annotations.exp(x, y)
    | (Opaque, Opaque) => true
    | (Val(_), Opaque)
    | (Opaque, Val(_)) => false
    }
  );

let shorten = (copies, key, probes) =>
  switch (Map.find(copies.caches, key)) {
  | Some([(revision, old)]) =>
    let reused = ref(Id.Map.empty);
    let short =
      Id.Map.mapi(probes, ~f=(~key as id, ~data as rows) =>
        switch (Id.Map.find(old.envs, id)) {
        | None
        | Some([]) => rows
        | Some(entries) =>
          let previous = ref(entries);
          let refs = ref([]);
          let rows =
            map_entries(rows, (i, entry) =>
              switch (previous^) {
              | [] => entry
              | [was, ...rest] =>
                previous := rest;
                if (same_entry(was, entry)) {
                  refs := [i, ...refs^];
                  {
                    ...entry,
                    value: Opaque,
                  };
                } else {
                  entry;
                };
              }
            );
          if (!List.is_empty(refs^)) {
            reused := Id.Map.set(reused^, ~key=id, ~data=List.rev(refs^));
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
      ~f=(~key as id, ~data as indices, acc) => {
        let entries = Array.of_list(Id.Map.find_exn(old.envs, id));
        let pending = ref(indices);
        let rows =
          map_entries(Id.Map.find_exn(acc, id), (i, entry) =>
            switch (pending^) {
            | [j, ...rest] when i == j =>
              pending := rest;
              entries[i];
            | _ => entry
            }
          );
        Id.Map.set(acc, ~key=id, ~data=rows);
      },
    );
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
          select(caches, key, ((_, old)) => phys_equal(old.incr, prev))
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
          |> Option.value_map(~default=IncrEval.empty, ~f=((_, old)) =>
               old.incr
             );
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

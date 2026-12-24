/* (Matthew and Cyrus, 2026-12-16/17; foreign-ref design) Foreign data
   lives HERE, beside the program, not in its text. A ForeignRef(id, init)
   in the text names an entry by its id; init is the value it starts from,
   read only while the store has no entry for the id (a first load, or a
   page reloaded: the store is not persisted).

   foreign_new and foreign_set (UpdateCmdRunner) write entries;
   foreign_get (UpdateCmdRunner, ViewCmdRunner, a compiled view) and
   foreign_query (the %foreign_value builtin; hazel-jit's $R.query by
   globalThis.hazelForeignRead) read them. `version` counts the writes, so
   the editor can tell an update that changed foreign data from one that
   changed nothing. */

let store: Stdlib.Hashtbl.t(string, Exp.t) = Stdlib.Hashtbl.create(8);
let version: ref(int) = ref(0);

let find = (id: string): option(Exp.t) =>
  Stdlib.Hashtbl.find_opt(store, id);

/* the value the ref named id holds now: the stored one, else init */
let get = (id: string, ~init: Exp.t): Exp.t =>
  switch (find(id)) {
  | Some(v) => v
  | None => init
  };

let set = (id: string, v: Exp.t): unit => {
  Stdlib.Hashtbl.replace(store, id, v);
  incr(version);
};

let clear = (): unit => {
  Stdlib.Hashtbl.reset(store);
  incr(version);
};

/* Every entry, for the eval worker: the program's queries run there, in a
   JavaScript context of its own, so it gets a copy of the editor's store
   with each run (^ticket(1071)). Sorted by id, so equal stores give equal
   lists. */
let snapshot = (): list((string, Exp.t)) =>
  Stdlib.Hashtbl.fold((id, v, acc) => [(id, v), ...acc], store, [])
  |> Stdlib.List.sort(((a, _), (b, _)) => String.compare(a, b));

/* The worker's side: its store becomes the editor's copy. */
let replace_all = (entries: list((string, Exp.t))): unit => {
  Stdlib.Hashtbl.reset(store);
  Stdlib.List.iter(
    ((id, v)) => Stdlib.Hashtbl.replace(store, id, v),
    entries,
  );
  incr(version);
};

/* ForeignRef(id, v) ~> (id, v), through parentheses and ascriptions */
let rec strip = (d: Exp.t): Exp.t =>
  switch (d.term) {
  | Asc(inner, _)
  | Parens(inner) => strip(inner)
  | _ => d
  };
let of_ref = (d: Exp.t): option((string, Exp.t)) =>
  switch (strip(d).term) {
  | Ap(Forward, fn, body) =>
    switch (strip(fn).term, strip(body).term) {
    | (Constructor("ForeignRef", _), Tuple([id, v])) =>
      switch (strip(id).term) {
      | Atom(String(s)) => Some((s, v))
      | _ => None
      }
    | _ => None
    }
  | _ => None
  };

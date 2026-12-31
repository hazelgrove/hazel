/* (Matthew and Cyrus, 2026-12-16/17; foreign-ref design) Foreign data
   lives HERE, beside the program, not in its text. A ForeignRef(id, init)
   in the text names an entry by its id; init is the value it starts from,
   read only while the store has no entry for the id (a first load, or a
   page reloaded: the store is not persisted).

   foreign_new and foreign_set (UserLivelitEval's update_step) write
   entries when an update succeeds; foreign_get (update_step and
   view_step) and foreign_query (the %foreign_value builtin) read them.
   `version` counts the writes, so the editor can tell an update that
   changed foreign data from one that changed nothing. */

let store: Stdlib.Hashtbl.t(string, Exp.t) = Stdlib.Hashtbl.create(8);
let version: ref(int) = ref(0);

/* A missing entry is a dependency too. A later write may replace init. */
let reads = ref(0);
let read_count = () => reads^;
let find = (id: string): option(Exp.t) => {
  incr(reads);
  Stdlib.Hashtbl.find_opt(store, id);
};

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

/* Every entry, for the eval worker: the program's queries run there, in a
   JavaScript context of its own, so it gets a copy of the editor's store
   with each run (^ticket(1071)). Sorted by id, so equal stores give equal
   lists. */
let snapshot = (): list((string, Exp.t)) =>
  Stdlib.Hashtbl.fold((id, v, acc) => [(id, v), ...acc], store, [])
  |> Stdlib.List.sort(((a, _), (b, _)) => String.compare(a, b));

/* The worker's side: its store becomes the editor's copy. The version is
   not counted: on the main thread the copy is the store itself, and a
   count here would make every run look like a write and run again. */
let replace_all = (entries: list((string, Exp.t))): unit => {
  Stdlib.Hashtbl.reset(store);
  Stdlib.List.iter(
    ((id, v)) => Stdlib.Hashtbl.replace(store, id, v),
    entries,
  );
};

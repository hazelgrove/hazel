/* Logging system for actions. Persists log via HazelDB shared database. */

open Util;

module DB = {
  let get_all = HazelDB.log_get_all;
  let clear_and = callback =>
    HazelDB.log_replace(
      ~failed=() => Store.report("Could not clear the action log."),
      ~committed=
        () => {
          LogCount.clear();
          callback();
        },
      [],
    );
};

/* Use the keys of the saved work. A position alone can refer to a
   different assignment after a slide moves or a deck is imported. */
[@deriving sexp]
type section =
  | Section({
      build: string,
      mode: string,
      assignment: option(string),
    });

let header = (editors: Editors.Model.t) => {
  let assignment =
    switch (editors) {
    | Scratch(m)
    | Documentation(m) =>
      Option.map(List.nth(m.scratchpads, m.current), ~f=slide => slide.name)
    | Exercises(m) =>
      Option.map(List.nth(m.exercises, m.current), ~f=exercise =>
        ExercisesMode.Model.get_exercise_id(exercise) |> Id.to_string
      )
    | Tutorial(m) =>
      Option.map(List.nth(m.exercises, m.current), ~f=lesson =>
        Tutorial.id_of(Lazy.force(lesson.model).editors) |> Id.to_string
      )
    | Config(m) =>
      Option.map(List.nth(m.configs, m.current), ~f=((kind, _)) =>
        ConfigurationMode.Model.persistence_key(kind)
      )
    };
  Section({
    build: BuildMeta.label,
    mode: Editors.Model.mode_string(editors),
    assignment,
  })
  |> sexp_of_section
  |> Sexplib.Sexp.to_string;
};

module Entry = {
  [@deriving (show({ with_path: false }), yojson, sexp)]
  type timestamp = float;

  [@deriving (show({ with_path: false }), yojson, sexp)]
  type t = (timestamp, Page.Update.t);

  [@deriving (show({ with_path: false }), yojson, sexp)]
  type s = list(t);

  let mk = (update): t => {
    (JsUtil.timestamp(), update);
  };

  let serialize = entry => entry |> sexp_of_t |> Sexplib.Sexp.to_string;
  let save = (~redraw=() => (), ~editors, entry) =>
    HazelDB.log_append(
      ~header=header(editors),
      ~failed=() => Store.report("Could not save the latest action."),
      ~committed=
        () => {
          LogCount.increment();
          redraw();
        },
      serialize(entry),
    );
};

let get_and = (f: string => unit): unit =>
  DB.get_all(entries => f("(" ++ String.concat(~sep=" ", entries) ++ ")"));

// Sync the cached count with the database
let sync_count = (): unit =>
  DB.get_all(entries => LogCount.set(List.length(entries)));

let report_omissions = count =>
  if (count > 0) {
    Store.report(
      "Left out "
      ++ Int.to_string(count)
      ++ (count == 1 ? " entry" : " entries")
      ++ " of the action log that could not be read.",
    );
  };

/* Only an explicitly empty list means an empty history. A damaged
   action can be skipped within a section, but a damaged section would
   leave every following action assigned to the wrong work. */
let entries = text => {
  let current = ref(None);
  let omitted = ref(0);
  let row = (item: Sexplib.Sexp.t) =>
    switch (item) {
    | List([Atom("Section"), ..._]) =>
      current :=
        Some(
          section_of_sexp(item) |> sexp_of_section |> Sexplib.Sexp.to_string,
        );
      None;
    | _ =>
      let header = Option.value_exn(current^);
      switch (Result.try_with(() => Entry.t_of_sexp(item))) {
      | Ok((_, Globals(FinishImportAll(_))))
      | Error(_) =>
        incr(omitted);
        None;
      | Ok(action) => Some((header, action))
      };
    };
  switch (Sexplib.Sexp.of_string(text)) {
  | List([]) => []
  | List(items) =>
    let actions = List.filter_map(items, ~f=row);
    if (List.is_empty(actions)) {
      failwith("No readable actions");
    };
    report_omissions(omitted^);
    actions;
  | Atom(_) => failwith("Expected a list of actions")
  };
};

let read = (~from_export=Fn.id, data) =>
  Store.decode("the action log", file => entries(from_export(file)), data)
  |> Result.map(~f=List.map(~f=snd));

let import = (data: string): unit =>
  switch (Store.decode("the action log", entries, data)) {
  | Error(reason) => Store.report(reason ++ " Kept the existing log.")
  | Ok(entries) =>
    HazelDB.log_replace(
      ~failed=
        () =>
          Store.report(
            "Could not replace the action log. Kept the existing log.",
          ),
      ~committed=() => LogCount.set(List.length(entries)),
      List.map(entries, ~f=((header, entry)) =>
        (header, Entry.serialize(entry))
      ),
    )
  };

let update =
    (~redraw=?, action: Page.Update.t, result: Updated.t(History.Model.t))
    : unit =>
  if (result.logged) {
    Entry.save(
      ~redraw?,
      ~editors=result.model.current.editors,
      Entry.mk(action),
    );
  };

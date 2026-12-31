open Alcotest;
open Web;

/* Removing any field written by Hazel must make the record unreadable. */
let requires_every_field = (label, encode, decode, value) => {
  open Sexplib.Sexp;
  let record = encode(value);
  ignore(decode(record));
  switch (record) {
  | List([_, ..._] as fields) =>
    List.iteri(
      fields,
      ~f=(index, field) => {
        let rest = List.filteri(fields, ~f=(i, _) => i != index);
        switch (decode(List(rest))) {
        | exception (Sexplib.Conv.Of_sexp_error(_)) => ()
        | _ =>
          fail(label ++ " accepted a missing field " ++ to_string(field))
        };
      },
    )
  | _ => fail(label ++ " must be a nonempty record")
  };
};

let settings_fields = () => {
  let s = Settings.Model.init;
  Settings.Model.(requires_every_field("settings", sexp_of_t, t_of_sexp, s));
  SidebarModel.Settings.(
    requires_every_field("sidebar", sexp_of_t, t_of_sexp, s.sidebar)
  );
  AgentGlobals.Model.(
    requires_every_field("agent", sexp_of_t, t_of_sexp, s.agent_globals)
  );
};

let tests = (
  "SettingsPanel",
  [
    test_case("settings require every stored field", `Quick, settings_fields),
  ],
);

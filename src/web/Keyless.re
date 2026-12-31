open Util;
open Sexplib;

/* Scanning is much cheaper than parsing, and almost no saved text has any of
   these. Quoting and nesting leave the names intact. */
let mentions_key: string => bool =
  StringUtil.match(
    StringUtil.regexp("SetApiKey|SetAPIKey|KeyOutput|api_key"),
  );

/* /key stored its result twice, in the role and as plain text for copying.
   Earlier versions accepted even text that is not a valid key today. */
let key_output: Sexp.t => bool =
  fun
  | List([
      Atom("role"),
      List([
        Atom("System"),
        List([Atom("SlashCommandOutput"), List([Atom("KeyOutput"), _])]),
      ]),
    ]) =>
    true
  | Atom(_)
  | List(_) => false;
let key_message = "OpenRouter API key: ";

/* The fields of an exported file (Export.all) */
let exported_file = (text: string): option(list((string, Yojson.Safe.t))) =>
  switch (Yojson.Safe.from_string(text)) {
  | `Assoc(fields)
      when
        List.for_all(["settings", "log"], ~f=name =>
          List.Assoc.mem(fields, name, ~equal=String.equal)
        ) =>
    Some(fields)
  /* Not our type: any other JSON is not an exported file */
  | _ => None
  | exception _ => None
  };

let rec clean = (text: string): option(string) =>
  if (!mentions_key(text)) {
    Some(text);
  } else {
    switch (Sexp.of_string(text)) {
    | sexp => Some(sexp |> clean_sexp |> Sexp.to_string)
    | exception _ => None
    };
  }

/* For where an exported file can be: an import. Any other text that looks
   like one is the user's own, and is left alone. */
and clean_import = (text: string): option(string) =>
  switch (mentions_key(text) ? exported_file(text) : None) {
  | Some(fields) => Some(clean_file(fields))
  | None => None
  }

and clean_file = (fields: list((string, Yojson.Safe.t))): string =>
  `Assoc(
    List.map(fields, ~f=((name, value)) =>
      switch (name, value) {
      | ("settings" | "scratch" | "documentation" | "log", `String(text)) => (
          name,
          `String(Option.value(clean(text), ~default="")),
        )
      /* The other fields hold no assistant settings, chats or actions. */
      | _ => (name, value)
      }
    ),
  )
  |> Yojson.Safe.to_string

and clean_sexp = (sexp: Sexp.t): Sexp.t =>
  switch (sexp) {
  | Atom(_) => sexp
  /* The log entry of an import holds the whole imported file. A scratchpad
     import does too if it was given an exported file by mistake. */
  | List([
      Atom(
        "FinishImportAll" | "FinishImport" | "FinishImportScratchpad" |
        "FinishScratchpadImport",
      ) as import,
      List([Atom(file)]),
    ]) =>
    let file = Option.value(clean_import(file), ~default=file);
    List([import, List([Atom(file)])]);
  | List([Atom("SetApiKey" | "SetAPIKey") as set, _]) =>
    List([set, List([])])
  | List([Atom("KeyOutput") as output, Atom(key)]) =>
    List([output, ApiKey.sexp_of_hint(ApiKey.hint_of_text(key))])
  | List([Atom("agent_globals" | "assistant") as name, List(fields)]) =>
    List([name, List(List.map(fields, ~f=clean_agent_field))])
  | List(sexps) => List(List.map(sexps, ~f=clean_field(sexps)))
  }

and clean_field = (siblings, field: Sexp.t): Sexp.t =>
  switch (field) {
  | List([Atom("content") as content, Atom(text)])
      when
        String.is_prefix(text, ~prefix=key_message)
        && List.exists(siblings, ~f=key_output) =>
    let key = String.drop_prefix(text, String.length(key_message));
    let hint = ApiKey.hint_of_text(key) |> ApiKey.hint_to_string;
    List([content, Atom(key_message ++ hint)]);
  /* The user's own messages, which can be any words */
  | List([Atom("pending_send_queue"), _]) => field
  | Atom(_)
  | List(_) => clean_sexp(field)
  }

and clean_agent_field = (field: Sexp.t): Sexp.t =>
  switch (field) {
  | List([Atom("api_key") as name, _]) => List([name, List([])])
  | Atom(_)
  | List(_) => clean_sexp(field)
  };

module File = {
  type t = string;

  let of_string = (text: string): t =>
    switch (clean_import(text)) {
    | Some(file) => file
    /* Not an exported file, or one that mentions no key */
    | None => Option.value(clean(text), ~default="")
    };
  let to_string = (file: t): string => file;

  let sexp_of_t = (file: t): Sexp.t => Atom(file);
  let t_of_sexp = (sexp: Sexp.t): t =>
    of_string(Sexplib.Std.string_of_sexp(sexp));
  let yojson_of_t = (file: t): Yojson.Safe.t => `String(file);
  let t_of_yojson = (json: Yojson.Safe.t): t =>
    of_string(string_of_yojson(json));
  let show = to_string;
  let pp = (fmt, file: t): unit => Format.pp_print_string(fmt, file);
};

/* A small, process-scoped protocol for agents.  One invocation consumes an
 * NDJSON command stream while retaining the structural zipper between edits.
 * It deliberately reuses the public agent tool names and action parser. */
open Core;
open Util;

let field = (name, json) => API.Json.dot(name, json);

let string_field = (name, json) =>
  switch (field(name, json)) {
  | Some(`String(value)) => Some(value)
  | _ => None
  };

let int_field = (name, json) =>
  switch (field(name, json)) {
  | Some(`Int(value)) => Some(value)
  | _ => None
  };

let emit = json => print_endline(Yojson.Safe.to_string(json));

let program_of = zipper =>
  Haz3lcore.Printer.of_zipper(
    ~holes=Haz3lcore.MarkerParse.default_implicit_hole,
    ~concave_holes=Haz3lcore.Token.concave_hole_marker,
    zipper,
  );

/* Programs written for a driver often name holes as `let hole_id = ¿ in ...`.  Keep the
 * protocol's list grounded in the printed program rather than maintaining a
 * second editor-state model.  Unnamed/nested holes still make open_holes true,
 * but only named let holes can be addressed by update_definition. */
let named_open_holes = program =>
  String.split_lines(program)
  |> List.filter_map(~f=line => {
       let line = String.strip(line);
       if (!String.is_prefix(line, ~prefix="let ")) {
         None;
       } else {
         let binding = String.drop_prefix(line, 4);
         switch (String.lsplit2(binding, ~on='=')) {
         | Some((name, rhs))
             when
               String.is_prefix(
                 String.strip(rhs),
                 ~prefix=Haz3lcore.MarkerParse.default_implicit_hole,
               ) =>
           Some(String.strip(name))
         | _ => None
         };
       };
     });

let observation = (~revision, ~status, zipper) => {
  let program = program_of(zipper);
  let open_names = named_open_holes(program);
  let term = Haz3lcore.MakeTerm.from_zip_for_sem(zipper, ~root=Exp).term;
  let value = Run.evaluate(term) |> Print.print;
  `Assoc([
    ("status", `String(status)),
    ("revision", `Int(revision)),
    ("program", `String(program)),
    ("value", `String(value)),
    ("open", `List(List.map(open_names, ~f=name => `String(name)))),
    (
      "open_holes",
      `Bool(
        String.is_substring(
          program,
          ~substring=Haz3lcore.MarkerParse.default_implicit_hole,
        ),
      ),
    ),
  ]);
};

let refusal = (~revision, ~code, ~message) =>
  `Assoc([
    ("status", `String("refused")),
    ("revision", `Int(revision)),
    ("code", `String(code)),
    ("message", `String(message)),
  ]);

let tool = (~name, ~args, ~effect, ~example) =>
  `Assoc([
    ("name", `String(name)),
    ("args", `List(List.map(args, ~f=arg => `String(arg)))),
    ("effect", `String(effect)),
    ("example", `String(example)),
  ]);

/* Keep this catalog deliberately smaller than CompositionUtils.Public.tools:
 * apply_tool accepts structural editor actions only.  The descriptions record
 * the named-let behavior that otherwise has to be learned by destructive
 * experiments. */
let tool_catalog = revision =>
  `Assoc([
    ("status", `String("tools")),
    ("revision", `Int(revision)),
    (
      "path_semantics",
      `String(
        "A path may be a named let binding. update_definition replaces that binding's right-hand-side expression; update_body replaces its continuation after `in`. Use update_definition to fill `let hole_id = ¿ in ...`.",
      ),
    ),
    (
      "tools",
      `List([
        tool(
          ~name="update_definition",
          ~args=["path", "code"],
          ~effect=
            "Replace a named binding's definition/RHS; this is the supported way to fill a named let-hole.",
          ~example=
            "{\"op\":\"step\",\"expected_revision\":\"next\",\"tool\":\"update_definition\",\"args\":{\"path\":\"r2_certificate\",\"code\":\"\\\"cert-id\\\"\"}}",
        ),
        tool(
          ~name="update_body",
          ~args=["path", "code"],
          ~effect=
            "Replace the continuation/body after the named binding; it does not fill that binding's RHS hole.",
          ~example=
            "{\"op\":\"step\",\"expected_revision\":0,\"tool\":\"update_body\",\"args\":{\"path\":\"binding_name\",\"code\":\"result\"}}",
        ),
        tool(
          ~name="update_pattern",
          ~args=["path", "code"],
          ~effect="Replace a structural pattern.",
          ~example="step with path and code",
        ),
        tool(
          ~name="update_binding_clause",
          ~args=["path", "code"],
          ~effect="Replace a complete binding clause.",
          ~example="step with path and code",
        ),
        tool(
          ~name="insert_before",
          ~args=["code", "path?"],
          ~effect=
            "Insert code before a path, or at the program boundary when path is omitted.",
          ~example="step with code and optional path",
        ),
        tool(
          ~name="insert_after",
          ~args=["code", "path?"],
          ~effect=
            "Insert code after a path, or at the program boundary when path is omitted.",
          ~example="step with code and optional path",
        ),
        tool(
          ~name="delete_body",
          ~args=["path"],
          ~effect="Delete a structural body.",
          ~example="step with path",
        ),
        tool(
          ~name="delete_binding_clause",
          ~args=["path"],
          ~effect="Delete a complete binding clause.",
          ~example="step with path",
        ),
      ]),
    ),
  ]);

let apply_tool = (~revision, ~tool, ~args, zipper) => {
  Haz3lcore.CompositionUtils.(
    Haz3lcore.CompositionActions.(
      switch (Public.action_of(~tool_name=tool, ~args)) {
      | Action(EditorAction(structural)) =>
        let info_map = Haz3lcore.CompositionGo.Public.mk_statics(zipper);
        let syntax =
          Haz3lcore.CachedSyntax.mk(
            zipper,
            ~info_map,
            ~dyn_map=Language.Id.Map.empty,
          );
        switch (
          Haz3lcore.CompositionGo.Public.go(~syntax, ~z=zipper, ~a=structural)
        ) {
        | Ok(next) => `Accepted(next)
        | Error(_) =>
          `Refused(
            refusal(
              ~revision,
              ~code="edit_rejected",
              ~message="Hazel rejected the structural edit",
            ),
          )
        };
      | Failure(message) =>
        `Refused(refusal(~revision, ~code="invalid_tool_call", ~message))
      | _ =>
        `Refused(
          refusal(
            ~revision,
            ~code="unsupported_action",
            ~message=
              "The headless session currently accepts structural editor tools only",
          ),
        )
      }
    )
  );
};

let run = (source_path, commands_path) => {
  let source =
    String.equal(source_path, "-")
      ? In_channel.input_all(In_channel.stdin)
      : In_channel.read_all(source_path);
  let commands =
    String.equal(commands_path, "-")
      ? In_channel.input_all(In_channel.stdin)
      : In_channel.read_all(commands_path);
  switch (
    Haz3lcore.PersistentZipper.parse_text(
      ~source=source_path,
      ~root=Exp,
      source,
    )
  ) {
  | None =>
    emit(
      refusal(
        ~revision=0,
        ~code="parse_error",
        ~message="Could not parse the initial Hazel program",
      ),
    )
  | Some(initial) =>
    let lines =
      String.split_lines(commands)
      |> List.filter(~f=line => !String.is_empty(String.strip(line)));
    ignore(
      List.fold_left(
        lines, ~init=(0, initial), ~f=((revision, zipper), line) =>
        try({
          let command = Yojson.Safe.from_string(line);
          switch (string_field("op", command)) {
          | Some("observe") =>
            emit(observation(~revision, ~status="observed", zipper));
            (revision, zipper);
          | Some("look") =>
            emit(observation(~revision, ~status="looked", zipper));
            (revision, zipper);
          | Some("snapshot") =>
            emit(observation(~revision, ~status="snapshot", zipper));
            (revision, zipper);
          | Some("tools")
          | Some("help") =>
            emit(tool_catalog(revision));
            (revision, zipper);
          | Some("step") =>
            let expected = field("expected_revision", command);
            switch (expected) {
            | Some(`Int(value)) when value != revision =>
              emit(
                refusal(
                  ~revision,
                  ~code="revision_conflict",
                  ~message="expected_revision does not match the live session",
                ),
              );
              (revision, zipper);
            | Some(`String("next"))
            | Some(`Int(_)) =>
              switch (string_field("tool", command), field("args", command)) {
              | (Some(tool), Some(args)) =>
                switch (apply_tool(~revision, ~tool, ~args, zipper)) {
                | `Accepted(next) =>
                  let next_revision = revision + 1;
                  emit(
                    observation(
                      ~revision=next_revision,
                      ~status="accepted",
                      next,
                    ),
                  );
                  (next_revision, next);
                | `Refused(json) =>
                  emit(json);
                  (revision, zipper);
                }
              | _ =>
                emit(
                  refusal(
                    ~revision,
                    ~code="invalid_command",
                    ~message="step requires tool and args",
                  ),
                );
                (revision, zipper);
              }
            | None =>
              emit(
                refusal(
                  ~revision,
                  ~code="invalid_command",
                  ~message=
                    "step requires expected_revision (an integer or \"next\")",
                ),
              );
              (revision, zipper);
            | Some(_) =>
              emit(
                refusal(
                  ~revision,
                  ~code="invalid_command",
                  ~message="expected_revision must be an integer or \"next\"",
                ),
              );
              (revision, zipper);
            };
          | _ =>
            emit(
              refusal(
                ~revision,
                ~code="invalid_command",
                ~message=
                  "op must be look, observe, snapshot, tools, help, or step",
              ),
            );
            (revision, zipper);
          };
        }) {
        | _ =>
          emit(
            refusal(
              ~revision,
              ~code="invalid_json",
              ~message="Could not decode command",
            ),
          );
          (revision, zipper);
        }
      ),
    );
  };
};

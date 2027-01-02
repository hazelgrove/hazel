open Util;
open Haz3lcore;
open AgentResult;
open AgentModel;

[@deriving (show({ with_path: false }), sexp, yojson)]
type action = CompositionActions.action;

[@deriving (show({ with_path: false }), sexp, yojson)]
type result =
  | Success(Model.t, Updated.t(CellEditor.Model.t))
  | Failure(string);

/** The elaborated form cached alongside [syntax], for projectors that key their
    init off elaboration ([[ProjectorInit]]'s [elaborate_syntax] kinds, e.g.
    table). Falls back to the empty elaboration, in which case such projectors
    simply decline to attach. */
let elaborated_of_syntax = (syntax: CachedSyntax.t): Language.Exp.t =>
  Option.value(
    syntax.shape_elaborated,
    ~default=CachedStatics.empty.elaborated,
  );

/** Shared dispatch for path-indexed overlay tools (probes, statics, syntax
    projectors). Each such tool takes a list of HighLevelNodeMap paths and
    runs a per-path operation; afterwards any paths that were actually
    placed are auto-expanded via an AgentContext.Expand on the chat system.

    [resolve_path] maps a path string to an Id using the node map. Probes and
    statics use [HighLevelNodeMap.Public.path_to_id_opt]; syntax projectors
    use [path_to_syntax_projector_target_id_opt].

    [perform] applies the action to one resolved id. [Some((z', should_expand))]
    means the operation changed state; [None] means resolved-but-noop (e.g.
    the term does not support this projector kind).

    If every input path either failed to resolve or was a resolved-noop, we
    return an Error so the agent gets a concrete failure signal instead of a
    silent-success tool message. */
let apply_overlay_action =
    (
      ~tool_label: string,
      ~changes_syntax: bool,
      ~resolve_path: (HighLevelNodeMap.t, string) => option(Id.t),
      ~perform:
         (~info_map: _, ~syntax: CachedSyntax.t, Zipper.t, Id.t) =>
         option((Zipper.t, bool)),
      ~paths: list(string),
      ~agent: Model.t,
      ~editor: CodeWithStatics.Model.t,
      ~chat_id: Id.t,
    )
    : Result.t((Model.t, CodeWithStatics.Model.t)) => {
  let z = editor.editor.state.zipper;
  let info_map = CompositionGo.Public.mk_statics(z);
  switch (HighLevelNodeMap.build(z, info_map)) {
  | None =>
    Error(
      Failure.Info(
        "No bindings in the program. Add let/type bindings first.",
      ),
    )
  | Some(node_map) =>
    /* A preceding structural edit in the same reply leaves editor.syntax stale
       until Editor.Update.calculate runs; otherwise reuse the current cache. */
    let syntax =
      Poly.equal(editor.editor.pending_edit, `Edited)
      || editor.editor.syntax.old
        ? CachedSyntax.init(z) : editor.editor.syntax;
    let (new_z, paths_to_expand, n_changed, unresolved) =
      List.fold_left(
        ~f=
          ((z, expanded, n_changed, unresolved), path) =>
            switch (resolve_path(node_map, path)) {
            | Some(id) =>
              switch (perform(~info_map, ~syntax, z, id)) {
              | Some((z', should_expand)) =>
                let expanded = should_expand ? [path, ...expanded] : expanded;
                (z', expanded, n_changed + 1, unresolved);
              | None => (z, expanded, n_changed, unresolved)
              }
            | None => (z, expanded, n_changed, [path, ...unresolved])
            },
        ~init=(z, [], 0, []),
        paths,
      );
    if (n_changed == 0) {
      let unresolved_sfx =
        switch (unresolved) {
        | [] => ""
        | ps =>
          " Unresolved path(s): "
          ++ String.concat(~sep=", ", List.rev(ps))
          ++ "."
        };
      Error(
        Failure.Info(
          tool_label
          ++ " tool did not update the program: no path produced a change."
          ++ unresolved_sfx
          ++ " Paths must be **HighLevelNodeMap binding paths** (e.g. \"map\", \"outer/inner\" for nested lets, \"M/helper\" for module members, \"name#k\" for duplicates).",
        ),
      );
    } else {
      /* Syntax projectors already settle locally; probes and statics pins
         only change refractors. Never materialize the whole program here,
         which would commit unrelated virtual syntax. */
      let new_cws =
        if (changes_syntax) {
          let new_editor_model = Editor.Model.mk(new_z, ~root=Exp);
          CodeWithStatics.Model.mk(
            ~dynamics=editor.dynamics,
            new_editor_model,
          );
        } else {
          let syntax =
            CachedSyntax.calculate(
              ~show_implicit_quantifiers=
                syntax.shape_show_implicit_quantifiers,
              new_z,
              syntax.shape_info_map,
              syntax.shape_dyn_map,
              ~elaborated=syntax.shape_elaborated,
              syntax,
            );
          {
            ...editor,
            editor: {
              ...editor.editor,
              state: {
                ...editor.editor.state,
                zipper: new_z,
              },
              syntax,
            },
          };
        };

      if (!List.is_empty(paths_to_expand)) {
        let expand_action = AgentContext.Update.Expand(paths_to_expand);
        let chat_system =
          ChatSystem.Update.update(
            ChatSystem.Update.Action.ChatAction(
              Chat.Update.Action.AgentContextAction(expand_action),
              chat_id,
            ),
            agent.chat_system,
          );
        switch (chat_system) {
        | Ok(updated_chat_system) =>
          Ok((
            {
              ...agent,
              chat_system: updated_chat_system,
            },
            new_cws,
          ))
        | Error(_) => Ok((agent, new_cws))
        };
      } else {
        Ok((agent, new_cws));
      };
    };
  };
};

let update =
    (
      ~settings: Settings.t,
      action: action,
      agent: Model.t,
      editor: CodeWithStatics.Model.t,
      chat_id: Id.t,
    )
    : Result.t((Model.t, CodeWithStatics.Model.t)) => {
  let full_statics = (z: Zipper.t): CachedStatics.t =>
    CachedStatics.init(
      ~settings=settings.core,
      ~is_dynamic_term=false,
      ~stitch=Fn.id,
      ~root=Exp,
      z,
    );
  /* A later tool in this same turn can reuse a deleted name before the
     next send. Check expansions against the final, formatted program. */
  let after_edit = (updated: CodeWithStatics.Model.t) => {
    CodeWithStatics.StaticsDebounce.force_on_next := true;
    let chat = ChatSystem.Utils.find_chat(chat_id, agent.chat_system);
    let agent =
      if (List.is_empty(chat.agent_view.expanded_paths)) {
        agent;
      } else {
        let z = updated.editor.state.zipper;
        let info_map =
          switch (CachedStatics.offered_for(~settings=settings.core, z)) {
          | _ when !settings.core.statics =>
            CompositionGo.Public.mk_statics(z)
          | Some(statics) => statics.info_map
          | None =>
            let statics = full_statics(z);
            CachedStatics.offer(~settings=settings.core, z, statics);
            statics.info_map;
          };
        let nodes = AgentContext.Utils.nodes(z, info_map);
        let (agent_view, _) =
          AgentContext.Utils.freshen_paths(chat.agent_view, nodes);
        {
          ...agent,
          chat_system:
            ChatSystem.Utils.update_chat(
              {
                ...chat,
                agent_view,
              },
              agent.chat_system,
            ),
        };
      };
    Ok((agent, updated));
  };
  switch (action) {
  | EditorAction(agent_editor_action) =>
    let action = Action.Structural(agent_editor_action);
    let updated_editor =
      Editor.Update.update(
        ~settings=settings.core,
        action,
        editor.statics,
        editor.dynamics,
        editor.editor,
      );
    switch (updated_editor) {
    | Ok(updated_editor) =>
      after_edit({
        ...editor,
        editor: updated_editor,
      })
    | Error(err) =>
      switch (err) {
      | Action.Failure.Composition_action_failure(msg) =>
        Error(Failure.Info(msg))
      | _ =>
        Error(
          Failure.Info(
            Action.Failure.message(err)
            ++ " (structural editor tool could not be applied)",
          ),
        )
      }
    };
  | LanguageServerAction(_) =>
    Error(Failure.Info("LanguageServerAction is not implemented yet"))
  | InsertAtProgramBoundary(direction, code) =>
    /* No-path variant of insert_before/insert_after.
       - Before: move caret to program start, then paste code (prepend).
       - After: move caret to program end, then paste code (append).
       For an empty program (just `?`), either boundary effectively
       seeds the program with the provided code. */
    let z = editor.editor.state.zipper;
    /* the editor's statics for this program when it has them; the new
       program's statics computed once, the editor's way, and offered to it */
    let initial_info_map =
      switch (
        CachedStatics.for_zipper(~settings=settings.core, z, editor.statics)
      ) {
      | Some(st) when !Id.Map.is_empty(st.info_map) => st.info_map
      | _ => full_statics(z).info_map
      };
    let z_at_boundary =
      switch ((direction: Action.Structural.insert_target)) {
      | Before => Move.to_start(z)
      | After => Move.to_end(z)
      };
    /* inserted code arrives indentation-stripped; re-indent its new
       lines like user Paste */
    let before_pieces =
      LocalReformat.snapshot_pieces(
        ~enabled=settings.core.auto_reindent,
        z_at_boundary,
      );
    switch (
      CompositionGo.Local.PerformUtils.introduce(
        ~fast=true,
        ~keep_edge_ws=true,
        z_at_boundary,
        "\n" ++ code ++ "\n",
      )
    ) {
    | Error(Action.Failure.Composition_action_failure(msg)) =>
      Error(Failure.Info(msg))
    | Error(_) =>
      Error(Failure.Info("Failed to insert code at program boundary"))
    | Ok(new_z) =>
      let new_full = full_statics(new_z);
      CachedStatics.offer(~settings=settings.core, new_z, new_full);
      let new_statics = new_full.info_map;
      let old_errors = ErrorPrint.all(initial_info_map);
      let new_errors = ErrorPrint.all(new_statics);
      if (List.length(new_errors) > List.length(old_errors)) {
        Error(
          Failure.Info(
            "Not applying the action you requested as it would introduce new static error(s): "
            ++ String.concat(~sep=", ", new_errors)
            ++ CompositionGo.Local.PerformUtils.reserved_word_note(code),
          ),
        );
      } else {
        let final_z =
          CompositionGo.Local.PerformUtils.normalize_top_level(
            ~before=z,
            Materialize.all(new_z, ~root=Exp),
          )
          |> LocalReformat.go(~before=None, ~before_pieces);
        let new_editor_model = Editor.Model.mk(final_z, ~root=Exp);
        let new_code_with_statics =
          CodeWithStatics.Model.mk(new_editor_model);
        after_edit(new_code_with_statics);
      };
    };
  | WorkbenchAction(workbench_action) =>
    let action = AgentWorkbench.Update.Action.BackendAction(workbench_action);
    let chat_system =
      ChatSystem.Update.update(
        ChatSystem.Update.Action.ChatAction(
          Chat.Update.Action.WorkbenchAction(action),
          chat_id,
        ),
        agent.chat_system,
      );
    switch (chat_system) {
    | Ok(updated_chat_system) =>
      Ok((
        {
          ...agent,
          chat_system: updated_chat_system,
        },
        editor,
      ))
    | Error(error) => Error(error)
    };
  | AgentContextAction(agent_context_action) =>
    let action = agent_context_action;
    let chat_system =
      ChatSystem.Update.update(
        ChatSystem.Update.Action.ChatAction(
          Chat.Update.Action.AgentContextAction(action),
          chat_id,
        ),
        agent.chat_system,
      );
    switch (chat_system) {
    | Ok(updated_chat_system) =>
      Ok((
        {
          ...agent,
          chat_system: updated_chat_system,
        },
        editor,
      ))
    | Error(error) => Error(error)
    };
  | ProbeAction(probe_action) =>
    let paths =
      switch (probe_action) {
      | PlaceProbe(p)
      | RemoveProbe(p)
      | ToggleProbe(p) => p
      };
    apply_overlay_action(
      ~tool_label="Probe",
      ~changes_syntax=false,
      ~resolve_path=HighLevelNodeMap.Public.path_to_id_opt,
      ~perform=
        (~info_map, ~syntax, z, id) =>
          switch (probe_action) {
          | PlaceProbe(_) =>
            let z = ProbePerform.add_manual(~syntax, id, info_map, z);
            Some((z, true));
          | RemoveProbe(_) =>
            let z = ProbePerform.remove_probe_at(id, info_map, z);
            Some((z, false));
          | ToggleProbe(_) =>
            let z = ProbePerform.toggle_manual(~syntax, id, ~info_map, z);
            let has_probe = ProbePerform.has_probe(id, z);
            Some((z, has_probe));
          },
      ~paths,
      ~agent,
      ~editor,
      ~chat_id,
    );
  | StaticsAction(statics_action) =>
    let paths =
      switch (statics_action) {
      | PlaceStatics(p)
      | RemoveStatics(p)
      | ToggleStatics(p) => p
      };
    apply_overlay_action(
      ~tool_label="Statics",
      ~changes_syntax=false,
      ~resolve_path=HighLevelNodeMap.Public.path_to_id_opt,
      ~perform=
        (~info_map, ~syntax, z, id) => {
          let (z, should_expand) =
            switch (statics_action) {
            | PlaceStatics(_) =>
              let z = ProbePerform.place_statics_at(~syntax, id, info_map, z);
              let expand =
                switch (ProbeTargets.probe_status(id, info_map, z.refractors)) {
                | Statics(_) => true
                | _ => false
                };
              (z, expand);
            | RemoveStatics(_) =>
              let z = ProbePerform.remove_statics_at(id, info_map, z);
              (z, false);
            | ToggleStatics(_) =>
              let z = ProbePerform.toggle_statics(~syntax, id, info_map, z);
              let expand =
                switch (ProbeTargets.probe_status(id, info_map, z.refractors)) {
                | Statics(_) => true
                | _ => false
                };
              (z, expand);
            };
          Some((z, should_expand));
        },
      ~paths,
      ~agent,
      ~editor,
      ~chat_id,
    );
  | SyntaxProjectorAction(syntax_projector_action) =>
    let paths =
      switch (syntax_projector_action) {
      | PlaceSyntaxProjector(_, p)
      | ToggleSyntaxProjector(_, p)
      | RemoveSyntaxProjector(p) => p
      };
    apply_overlay_action(
      ~tool_label="Syntax projector",
      ~changes_syntax=true,
      ~resolve_path=HighLevelNodeMap.Public.path_to_syntax_projector_target_id_opt,
      ~perform=
        (~info_map as _, ~syntax, z, id) => {
          let z_opt =
            switch (syntax_projector_action) {
            | PlaceSyntaxProjector(kind, _) =>
              ProjectorPerform.try_place_syntax_projector(
                ~term_data=syntax.term_data,
                ~elaborated=elaborated_of_syntax(syntax),
                id,
                kind,
                z,
              )
            | ToggleSyntaxProjector(kind, _) =>
              ProjectorPerform.try_toggle_syntax_projector(
                ~term_data=syntax.term_data,
                ~elaborated=elaborated_of_syntax(syntax),
                id,
                kind,
                z,
              )
            | RemoveSyntaxProjector(_) =>
              ProjectorPerform.try_remove_syntax_projector(
                ~term_data=syntax.term_data,
                id,
                z,
              )
            };
          z_opt
          |> Option.map(~f=z' => (Settle.go(~was=z, z', ~root=Exp), true));
        },
      ~paths,
      ~agent,
      ~editor,
      ~chat_id,
    );
  };
};

open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Util;
open Icons;
open Poly;

/* Keep the button in place so it retains keyboard focus while asking. */
let delete_button =
    (~agent_inject, id, screen: ChatSystem.Model.active_screen) => {
  let asking = screen == ConfirmDelete(id);
  let act = (action: ChatSystem.Update.Action.t) =>
    Effect.Many([
      Effect.Stop_propagation,
      agent_inject(Agent.Update.Action.ChatSystemAction(action)),
    ]);
  let keep = () => act(SwitchScreen(History));
  let choose = () =>
    act(asking ? DeleteChat(id) : SwitchScreen(ConfirmDelete(id)));
  let on_key = activate =>
    Attr.on_keydown_js_of_ocaml(event => {
      module J = Js_of_ocaml.Js;
      switch (J.to_string(J.Unsafe.get(event, "key"))) {
      | "Escape" when asking => keep()
      | "Enter" =>
        Js_of_ocaml.Dom.preventDefault(event);
        J.to_bool(event##.repeat) ? Effect.Stop_propagation : activate();
      | _ => Effect.Ignore
      };
    });
  span([
    Node.button(
      ~attrs=[
        clss(["history-chat-item-delete"]),
        Attr.title("Delete chat"),
        Attr.create(
          "aria-label",
          asking ? "Confirm deletion" : "Delete chat",
        ),
        Attr.on_click(_ => choose()),
        on_key(choose),
      ],
      [text(asking ? "Delete chat?" : "×")],
    ),
    asking
      ? Node.button(
          ~attrs=[Attr.on_click(_ => keep()), on_key(keep)],
          [text("Keep")],
        )
      : Node.none,
  ]);
};

let view =
    (
      ~globals: Globals.t,
      ~agent_model: Agent.Model.t,
      ~agent_inject: Agent.Update.Action.t => Effect.t(unit),
      ~signal: Editors.View.signal => Effect.t(unit),
      ~code_with_statics: CodeWithStatics.Model.t,
      ~eval_result: EvalResult.Model.t,
    )
    : Node.t => {
  let chat_system = agent_model.chat_system;

  // Settings button - switch back to main menu
  let switch_to_settings = _ => {
    let switch_interface_action =
      Globals.Action.SetAgentGlobals(
        AgentGlobals.Update.SwitchInterface(AgentGlobals.Model.MainMenu),
      );
    Effect.Many([
      globals.inject_global(switch_interface_action),
      Effect.Stop_propagation,
    ]);
  };

  // New chat button
  let new_chat = _ => {
    let system_prompt = agent_model.prompting.system_prompt;
    let dev_notes = agent_model.prompting.dev_notes;
    Effect.Many([
      agent_inject(
        Agent.Update.Action.ChatSystemAction(
          ChatSystem.Update.Action.NewChat(system_prompt, dev_notes),
        ),
      ),
      Effect.Stop_propagation,
    ]);
  };

  // History button - switch to history screen
  let toggle_history = (screen: ChatSystem.Model.active_screen) => {
    Effect.Many([
      agent_inject(
        Agent.Update.Action.ChatSystemAction(
          ChatSystem.Update.Action.SwitchScreen(screen),
        ),
      ),
      Effect.Stop_propagation,
    ]);
  };

  // Exit button - switch back to chat screen
  let switch_to_chat = _ => {
    Effect.Many([
      agent_inject(
        Agent.Update.Action.ChatSystemAction(
          ChatSystem.Update.Action.SwitchScreen(ChatSystem.Model.Chat),
        ),
      ),
      Effect.Stop_propagation,
    ]);
  };

  // Get ordered list of chats (earliest at bottom, so reverse the list)
  let chats_list = List.rev(ChatSystem.Utils.chats_to_list(chat_system));

  // View selection handlers (Chat vs Workbench)
  let current_chat_id = chat_system.current;
  let switch_to_chat_messages = _ => {
    Effect.Many([
      agent_inject(
        Agent.Update.Action.ChatSystemAction(
          ChatSystem.Update.Action.ChatAction(
            Chat.Update.Action.SwitchView(Chat.Model.Messages),
            current_chat_id,
          ),
        ),
      ),
      Effect.Stop_propagation,
    ]);
  };

  let switch_to_workbench = _ => {
    Effect.Many([
      agent_inject(
        Agent.Update.Action.ChatSystemAction(
          ChatSystem.Update.Action.ChatAction(
            Chat.Update.Action.SwitchView(Chat.Model.Workbench),
            current_chat_id,
          ),
        ),
      ),
      Effect.Stop_propagation,
    ]);
  };

  div_c(
    "chat-view-container",
    [
      // Header
      div_c(
        "chat-view-header",
        [
          div_c(
            "chat-view-header-left",
            [
              // View selection buttons (only show when in Chat screen)
              if (chat_system.ui.active_screen == ChatSystem.Model.Chat) {
                let current_chat =
                  ChatSystem.Utils.find_chat(current_chat_id, chat_system);
                let is_chat_view_active =
                  switch (current_chat.current_view) {
                  | Chat.Model.Messages
                  | Chat.Model.Prompt
                  | Chat.Model.DeveloperNotes
                  | Chat.Model.Tools
                  | Chat.Model.AgentEditorView
                  | Chat.Model.StaticErrors => true
                  | Chat.Model.Workbench => false
                  };
                let is_workbench_active =
                  current_chat.current_view == Chat.Model.Workbench;
                div_c(
                  "chat-view-buttons-container",
                  [
                    div_c(
                      "chat-view-buttons",
                      [
                        div(
                          ~attrs=[
                            clss(
                              ["chat-view-button"]
                              @ (is_chat_view_active ? ["active"] : []),
                            ),
                            Attr.on_click_js_of_ocaml(
                              switch_to_chat_messages,
                            ),
                          ],
                          [text("Chat")],
                        ),
                        div(
                          ~attrs=[
                            clss(
                              ["chat-view-button"]
                              @ (is_workbench_active ? ["active"] : []),
                            ),
                            Attr.on_click_js_of_ocaml(switch_to_workbench),
                          ],
                          [text("Workbench")],
                        ),
                      ],
                    ),
                  ],
                );
              } else {
                div([]);
              },
            ],
          ),
          div_c(
            "chat-view-header-right",
            [
              div(
                ~attrs=[
                  clss(["chat-view-header-icon-button"]),
                  Attr.on_click_js_of_ocaml(new_chat),
                  Attr.title("New Chat"),
                ],
                [add],
              ),
              div(
                ~attrs=[
                  clss(
                    ["chat-view-header-icon-button"]
                    @ (
                      chat_system.ui.active_screen != ChatSystem.Model.Chat
                        ? ["active"] : []
                    ),
                  ),
                  Attr.on_click_js_of_ocaml(_ =>
                    toggle_history(
                      switch (chat_system.ui.active_screen) {
                      | ChatSystem.Model.ConfirmDelete(_)
                      | ChatSystem.Model.History => ChatSystem.Model.Chat
                      | ChatSystem.Model.Chat => ChatSystem.Model.History
                      },
                    )
                  ),
                  Attr.title("History"),
                ],
                [history],
              ),
              div(
                ~attrs=[
                  clss(["chat-view-header-button"]),
                  Attr.on_click_js_of_ocaml(switch_to_settings),
                ],
                [text("Settings")],
              ),
            ],
          ),
        ],
      ),
      // Content area - switch between Chat and History
      switch (chat_system.ui.active_screen) {
      | ChatSystem.Model.Chat =>
        // Within Chat screen, switch between ChatMessages and Workbench
        let current_chat =
          ChatSystem.Utils.find_chat(current_chat_id, chat_system);
        let chunked_chat = ChunkedUIChat.Utils.mk(current_chat);
        // Content view (messages or workbench)
        let content_view =
          switch (current_chat.current_view) {
          | Chat.Model.Messages =>
            ChatMessagesView.view(
              ~globals,
              ~agent_model,
              ~agent_inject,
              ~signal,
              ~code_with_statics,
              ~eval_result,
            )
          | Chat.Model.Workbench =>
            WorkbenchView.view(
              ~globals,
              ~agent_model,
              ~agent_inject,
              ~signal,
              ~code_with_statics,
            )
          | Chat.Model.Prompt
          | Chat.Model.DeveloperNotes
          | Chat.Model.Tools
          | Chat.Model.AgentEditorView
          | Chat.Model.StaticErrors =>
            // These views are handled within ChatMessagesView
            ChatMessagesView.view(
              ~globals,
              ~agent_model,
              ~agent_inject,
              ~signal,
              ~code_with_statics,
              ~eval_result,
            )
          };
        // Shared bottom bar (only show for Messages and Workbench views)
        let show_bottom_bar =
          switch (current_chat.current_view) {
          | Chat.Model.Messages
          | Chat.Model.Workbench => true
          | Chat.Model.Prompt
          | Chat.Model.DeveloperNotes
          | Chat.Model.Tools
          | Chat.Model.AgentEditorView
          | Chat.Model.StaticErrors => false
          };
        div_c(
          "chat-view-content-with-bottom-bar",
          [
            content_view,
            if (show_bottom_bar) {
              ChatBottomBar.view(
                ~globals,
                ~agent_model,
                ~agent_inject,
                ~signal,
                ~chunked_chat,
                ~current_chat_id,
              );
            } else {
              div(~attrs=[], []);
            },
          ],
        );
      | ChatSystem.Model.ConfirmDelete(_)
      | ChatSystem.Model.History =>
        div(
          ~attrs=[clss(["chat-view-content", "history-view"])],
          [
            // Exit button
            div_c(
              "history-exit-button-container",
              [
                div(
                  ~attrs=[
                    clss(["history-exit-button"]),
                    Attr.on_click_js_of_ocaml(switch_to_chat),
                  ],
                  [text("Return to Chat")],
                ),
              ],
            ),
            // Chat list
            div_c(
              "history-chat-list",
              List.map(
                ~f=
                  (chat: Chat.Model.t) => {
                    let is_active = chat.id == chat_system.current;
                    let classes =
                      ["history-chat-item"] @ (is_active ? ["active"] : []);
                    let switch_to_this_chat = _ => {
                      Effect.Many([
                        agent_inject(
                          Agent.Update.Action.ChatSystemAction(
                            ChatSystem.Update.Action.SwitchChat(chat.id),
                          ),
                        ),
                        // Also switch back to Chat screen to view the selected chat
                        agent_inject(
                          Agent.Update.Action.ChatSystemAction(
                            ChatSystem.Update.Action.SwitchScreen(
                              ChatSystem.Model.Chat,
                            ),
                          ),
                        ),
                        Effect.Stop_propagation,
                      ]);
                    };
                    let time_ago = TimeUtil.format_time_diff(chat.created_at);
                    div(
                      ~attrs=[
                        clss(classes),
                        Attr.on_click_js_of_ocaml(switch_to_this_chat),
                      ],
                      [
                        div_c("history-chat-item-title", [text(chat.title)]),
                        div_c("history-chat-item-time", [text(time_ago)]),
                        delete_button(
                          ~agent_inject,
                          chat.id,
                          chat_system.ui.active_screen,
                        ),
                      ],
                    );
                  },
                chats_list,
              ),
            ),
          ],
        )
      },
    ],
  );
};

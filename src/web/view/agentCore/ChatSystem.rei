module Model: {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type active_screen =
    | Chat
    | History;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type slash_menu_state = {
    filter: string,
    selected_index: int,
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type ui = {
    active_screen,
    current_text_box_content: string,
    slash_menu: option(slash_menu_state),
  };
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    chat_map: Haz3lcore.Id.Map.t(Chat.Model.t),
    current: Haz3lcore.Id.t,
    ui,
  };
};
module Utils: {
  let find_chat: (Haz3lcore.Id.t, Model.t) => Chat.Model.t;
  let switch_chat: (Haz3lcore.Id.t, Model.t) => Model.t;
  let update_chat: (Chat.Model.t, Model.t) => Model.t;
  let new_chat:
    (~system_prompt: string, ~dev_notes: string, Model.t) => Model.t;
  let delete_chat: (Haz3lcore.Id.t, Model.t) => Model.t;
  /* Gives each chat the title the function has for it; the model itself when
     no title changes. */
  let set_titles:
    (~title_of: Haz3lcore.Id.t => option(string), Model.t) => Model.t;
  let chats_to_list: Model.t => list(Chat.Model.t);
  let init: (~system_prompt: string, ~dev_notes: string) => Model.t;
  let derive_slash_menu_from_content:
    (~prev: option(Model.slash_menu_state), string) =>
    option(Model.slash_menu_state);
};
module Update: {
  module Action: {
    [@deriving (show({ with_path: false }), sexp, yojson)]
    type t =
      | SwitchChat(Haz3lcore.Id.t)
      | NewChat(string, string)
      | DeleteChat(Haz3lcore.Id.t)
      | SwitchScreen(Model.active_screen)
      | SaveTextBoxContent(string)
      | SlashMenuAdjustSelection(int)
      | ChatAction(Chat.Update.Action.t, Haz3lcore.Id.t);
  };
  let get: AgentResult.Result.t(Model.t) => Model.t;
  let update: (Action.t, Model.t) => AgentResult.Result.t(Model.t);
};

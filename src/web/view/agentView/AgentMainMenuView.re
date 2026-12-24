open Util;
open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Js_of_ocaml;
open Widgets;

let view =
    (~globals: Globals.t, ~signal: Editors.View.signal => Effect.t(unit))
    : Node.t => {
  let agent_globals = globals.settings.agent_globals;

  let format_price_per_million = (price: string): string => {
    // OpenRouter provides price per 1K tokens; scale to per million for readability
    switch (float_of_string_opt(price)) {
    | Some(p) =>
      let per_million = p *. 1000000.0;
      if (Float.equal(per_million, 0.0)) {
        "Free";
      } else {
        "$" ++ sprintf("%.4f", per_million);
      };
    | None => "Unknown"
    };
  };

  let inject_agent = (action: AgentGlobals.Update.action) =>
    globals.inject_global(Globals.Action.SetAgentGlobals(action));

  /* The key field is left to the browser: nothing renders into it, so what is
     being typed survives renders and is never written into the page. */
  let with_key_field = (~default, f) =>
    Js.Opt.case(
      Dom_html.document##getElementById(Js.string("agent-api-key-input")),
      () => default,
      el =>
        switch (Js.Opt.to_option(Dom_html.CoerceTo.input(el))) {
        | Some(field) => f(field)
        | None => default
        },
    );

  // API Key submit: the Enter button, or the Enter key in the field
  let submit_api_key = _ =>
    with_key_field(
      ~default=Effect.Ignore,
      field => {
        let empty_field = () => {
          field##.value := Js.string("");
          field##blur;
        };
        let action =
          switch (ApiKey.read_input(Js.to_string(field##.value))) {
          /* Nothing new to save */
          | Blank =>
            empty_field();
            AgentGlobals.Update.ReloadModels;
          | Key(key) =>
            empty_field();
            SetApiKey(Some(key));
          | Refused(refusal) =>
            /* Whatever is typed or pasted next replaces the refused text */
            field##select;
            SetKeyRefusal(Some(refusal));
          };
        Effect.Many([inject_agent(action), Effect.Stop_propagation]);
      },
    );

  // API Key keydown handler (submit on Enter)
  let handle_api_key_keydown = event => {
    let key = Js.Optdef.to_option(Js.Unsafe.get(event, "key"));
    switch (key) {
    | Some("Enter") => submit_api_key()
    | _ => Effect.Ignore
    };
  };

  let key_button = (~testid, label, action) =>
    Node.button(
      ~attrs=[
        clss(["named-menu-item"]),
        Attr.create("data-testid", testid),
        Attr.on_click_js_of_ocaml(_ =>
          Effect.Many([inject_agent(action), Effect.Stop_propagation])
        ),
      ],
      [text(label)],
    );

  let refusal_message = (refusal: ApiKey.refusal): string =>
    switch (refusal) {
    | HasSpace => "Key not saved: it has a space or a line break inside it."
    | HasUnusableCharacter => "Key not saved: it has a character that keys can't have, such as é or a curly quote."
    };

  // LLM selection handler — also routes back to the chat so the picker
  // doubles as the "change model" target from the in-chat shortcut.
  let set_active_llm = (llm_info: OpenRouter.AvailableLLMs.Model.llm_info) => {
    Effect.Many([
      globals.inject_global(
        Globals.Action.SetAgentGlobals(
          AgentGlobals.Update.SetActiveLlm(llm_info),
        ),
      ),
      globals.inject_global(
        Globals.Action.SetAgentGlobals(
          AgentGlobals.Update.SwitchInterface(
            AgentGlobals.Model.AgentChatInterface,
          ),
        ),
      ),
      Effect.Stop_propagation,
    ]);
  };

  // Model search filter handler
  let set_model_filter = (value: string) =>
    globals.inject_global(
      Globals.Action.SetAgentGlobals(
        AgentGlobals.Update.SetModelFilter(value),
      ),
    );

  // "Only free" toggle handler
  let set_only_free = (value: bool) =>
    globals.inject_global(
      Globals.Action.SetAgentGlobals(
        AgentGlobals.Update.SetOnlyFreeModels(value),
      ),
    );

  // Switch to chat interface handler
  let switch_to_chat = _ => {
    let switch_interface_action =
      Globals.Action.SetAgentGlobals(
        AgentGlobals.Update.SwitchInterface(
          AgentGlobals.Model.AgentChatInterface,
        ),
      );
    Effect.Many([
      globals.inject_global(switch_interface_action),
      Effect.Stop_propagation,
    ]);
  };

  // Current selected LLM info
  let (current_llm_name, current_llm_pricing) =
    switch (agent_globals.active_llm) {
    | Some(llm) =>
      let prompt = format_price_per_million(llm.pricing.prompt);
      let completion = format_price_per_million(llm.pricing.completion);
      (
        llm.name,
        "Prompt: " ++ prompt ++ " /M, Completion: " ++ completion ++ " /M",
      );
    | None => ("None selected", "Pricing: N/A")
    };

  div_c(
    "agent-main-menu",
    [
      // API Key Section
      div_c(
        "agent-main-menu-section",
        [
          div_c("agent-main-menu-label", [text("API Key")]),
          div_c(
            "agent-main-menu-info",
            [
              text("Get an OpenRouter API key "),
              a(
                ~attrs=[
                  Attr.href("https://openrouter.ai/settings/keys"),
                  Attr.target("_blank"),
                ],
                [text("here")],
              ),
              text("."),
            ],
          ),
          div_c(
            "agent-api-key-container",
            [
              input(
                ~attrs=[
                  Attr.id("agent-api-key-input"),
                  clss(["agent-api-key-input"]),
                  Attr.placeholder(
                    switch (agent_globals.api_key) {
                    | Some(_) =>
                      "Key "
                      ++ ApiKey.(
                           hint_of_slot(agent_globals.api_key)
                           |> hint_to_string
                         )
                      ++ " is set"
                    | None => "Enter your OpenRouter API key"
                    },
                  ),
                  Attr.type_("password"),
                  Attr.property("autocomplete", Js.Unsafe.inject("off")),
                  Attr.on_focus_js_of_ocaml(_ => {
                    Effect.Many([
                      signal(
                        Editors.View.MakeActive(Editors.Selection.Assistant),
                      ),
                      Effect.Stop_propagation,
                    ])
                  }),
                  Attr.on_keydown_js_of_ocaml(handle_api_key_keydown),
                  Attr.on_input_js_of_ocaml((_, _) =>
                    Option.is_some(agent_globals.key_refusal)
                      ? inject_agent(SetKeyRefusal(None)) : Effect.Ignore
                  ),
                  Attr.on_copy_js_of_ocaml(_ => Effect.Stop_propagation),
                  Attr.on_paste_js_of_ocaml(_ => Effect.Stop_propagation),
                  Attr.on_cut_js_of_ocaml(_ => Effect.Stop_propagation),
                ],
                (),
              ),
              div(
                ~attrs=[
                  clss(["named-menu-item"]),
                  Attr.on_click_js_of_ocaml(submit_api_key),
                  Attr.create("data-testid", "update-api-key-btn"),
                ],
                [button(None, _ => Effect.Ignore), div([text("Enter")])],
              ),
            ]
            @ (
              Option.is_some(agent_globals.api_key)
                ? [
                  key_button(
                    ~testid="remove-api-key-btn",
                    "Remove key",
                    RemoveApiKey,
                  ),
                ]
                : []
            ),
          ),
        ]
        @ Option.to_list(
            Option.map(agent_globals.key_refusal, ~f=refusal =>
              div(
                ~attrs=[
                  clss(["agent-api-key-refused"]),
                  Attr.create("role", "alert"),
                ],
                [text(refusal_message(refusal))],
              )
            ),
          ),
      ),
      // LLM Model Selection Section
      div_c(
        "agent-main-menu-section",
        [
          div_c("agent-main-menu-label", [text("LLM Model")]),
          div_c(
            "agent-main-menu-info",
            [
              text("See available OpenRouter models "),
              a(
                ~attrs=[
                  Attr.href("https://openrouter.ai/models"),
                  Attr.target("_blank"),
                ],
                [text("here")],
              ),
              text("."),
            ],
          ),
        ]
        @ (
          Option.is_some(agent_globals.api_key)
            ? [
              div([
                key_button(
                  ~testid="reload-models-btn",
                  "Reload models",
                  ReloadModels,
                ),
              ]),
            ]
            : []
        )
        @ [
          {
            let render_llm_item =
                (
                  ~tagline: option(string)=?,
                  llm: OpenRouter.AvailableLLMs.Model.llm_info,
                ) => {
              let is_active =
                Option.exists(agent_globals.active_llm, ~f=active =>
                  String.equal(active.id, llm.id)
                );
              let classes =
                ["llm-item"]
                @ (is_active ? ["active"] : [])
                @ (Option.is_some(tagline) ? ["llm-item-recommended"] : []);
              let prompt = format_price_per_million(llm.pricing.prompt);
              let completion =
                format_price_per_million(llm.pricing.completion);
              let name_children =
                OpenRouter.AvailableLLMs.is_free(llm)
                  ? [
                    text(llm.name),
                    Node.span(
                      ~attrs=[clss(["llm-free-marker"])],
                      [text(" *")],
                    ),
                  ]
                  : [text(llm.name)];
              let base_children = [
                div(
                  ~attrs=[clss(["llm-id"]), Attr.hidden],
                  [text(llm.id)],
                ),
                div_c("llm-name", name_children),
                div_c(
                  "llm-pricing",
                  [
                    text(
                      "Prompt: "
                      ++ prompt
                      ++ " /M, Completion: "
                      ++ completion
                      ++ " /M",
                    ),
                  ],
                ),
              ];
              let children =
                switch (tagline) {
                | Some(t) =>
                  base_children @ [div_c("llm-tagline", [text(t)])]
                | None => base_children
                };
              div(
                ~attrs=[
                  clss(classes),
                  Attr.on_click_js_of_ocaml(_ => set_active_llm(llm)),
                ],
                children,
              );
            };

            if (List.is_empty(agent_globals.available_llms)) {
              div_c(
                "llm-list-container",
                [
                  div_c(
                    "llm-empty",
                    [text("No models available - set API key first")],
                  ),
                ],
              );
            } else {
              // Preserve the curated declaration order (most capable → cheapest).
              let recommended =
                List.filter_map(
                  ~f=
                    ((id, _tagline)) =>
                      List.find(
                        ~f=
                          (llm: OpenRouter.AvailableLLMs.Model.llm_info) =>
                            String.equal(llm.id, id),
                        agent_globals.available_llms,
                      ),
                  OpenRouter.AvailableLLMs.recommended_entries,
                );
              let master_sorted =
                List.sort(
                  ~compare=
                    (
                      a: OpenRouter.AvailableLLMs.Model.llm_info,
                      b: OpenRouter.AvailableLLMs.Model.llm_info,
                    ) =>
                      String.compare(a.name, b.name),
                  agent_globals.available_llms,
                );
              let filter = agent_globals.model_filter;
              let master_filtered =
                List.filter(
                  ~f=
                    (llm: OpenRouter.AvailableLLMs.Model.llm_info) => {
                      let name_match =
                        String.length(filter) == 0
                        || StringUtil.subseq_search(llm.name, filter)
                        || StringUtil.subseq_search(llm.id, filter);
                      let free_match =
                        !agent_globals.only_free_models
                        || OpenRouter.AvailableLLMs.is_free(llm);
                      name_match && free_match;
                    },
                  master_sorted,
                );
              let section_header = (label: string) =>
                div_c("llm-section-header", [text(label)]);
              div_c(
                "llm-sections",
                (
                  List.is_empty(recommended)
                    ? []
                    : [
                      section_header("Recommended by the FP Lab"),
                      div(
                        ~attrs=[
                          clss([
                            "llm-list-container",
                            "llm-list-container-recommended",
                          ]),
                        ],
                        [
                          div_c(
                            "llm-list",
                            List.map(
                              ~f=
                                (llm: OpenRouter.AvailableLLMs.Model.llm_info) =>
                                  render_llm_item(
                                    ~tagline=?
                                      OpenRouter.AvailableLLMs.recommended_tagline(
                                        llm,
                                      ),
                                    llm,
                                  ),
                              recommended,
                            ),
                          ),
                        ],
                      ),
                    ]
                )
                @ [
                  section_header("All Models"),
                  div_c(
                    "llm-controls",
                    [
                      input(
                        ~attrs=[
                          Attr.id("agent-model-search-input"),
                          clss(["llm-search-input"]),
                          Attr.placeholder("Search models..."),
                          Attr.type_("text"),
                          Attr.property(
                            "autocomplete",
                            Js.Unsafe.inject("off"),
                          ),
                          Attr.value(agent_globals.model_filter),
                          Attr.on_focus_js_of_ocaml(_ =>
                            Effect.Many([
                              signal(
                                Editors.View.MakeActive(
                                  Editors.Selection.Assistant,
                                ),
                              ),
                              Effect.Stop_propagation,
                            ])
                          ),
                          Attr.on_input_js_of_ocaml((_, v) =>
                            set_model_filter(v)
                          ),
                          Attr.on_copy_js_of_ocaml(_ =>
                            Effect.Stop_propagation
                          ),
                          Attr.on_paste_js_of_ocaml(_ =>
                            Effect.Stop_propagation
                          ),
                          Attr.on_cut_js_of_ocaml(_ =>
                            Effect.Stop_propagation
                          ),
                        ],
                        (),
                      ),
                      div_c(
                        "llm-only-free-toggle",
                        [
                          Node.span(
                            ~attrs=[clss(["llm-only-free-label"])],
                            [
                              text("Free"),
                              Node.span(
                                ~attrs=[clss(["llm-free-marker"])],
                                [text(" *")],
                              ),
                            ],
                          ),
                          toggle(
                            ~tooltip="Show only free models",
                            "",
                            agent_globals.only_free_models,
                            _ =>
                            set_only_free(!agent_globals.only_free_models)
                          ),
                        ],
                      ),
                    ],
                  ),
                  div(
                    ~attrs=[
                      clss([
                        "llm-list-container",
                        "llm-list-container-master",
                      ]),
                    ],
                    [
                      List.is_empty(master_filtered)
                        ? div_c(
                            "llm-empty",
                            [
                              text(
                                agent_globals.only_free_models
                                && String.length(filter) == 0
                                  ? "No free models available"
                                  : "No models match your search",
                              ),
                            ],
                          )
                        : div_c(
                            "llm-list",
                            List.map(~f=render_llm_item, master_filtered),
                          ),
                    ],
                  ),
                  div_c(
                    "llm-free-footnote",
                    [
                      text(
                        "* Free models tend to be heavily rate-limited and often don't support tool calling, which is required by the Hazel coding agent.",
                      ),
                    ],
                  ),
                ],
              );
            };
          },
          div_c(
            "llm-current",
            [
              div_c("llm-current-label", [text("Current model")]),
              div_c("llm-current-name", [text(current_llm_name)]),
              div_c("llm-current-pricing", [text(current_llm_pricing)]),
            ],
          ),
        ],
      ),
      // Confirm Settings Button
      div_c(
        "confirm-settings-button-container",
        [
          div(
            ~attrs=[
              clss(["confirm-settings-button"]),
              Attr.on_click_js_of_ocaml(switch_to_chat),
            ],
            [text("Confirm Settings")],
          ),
        ],
      ),
    ],
  );
};

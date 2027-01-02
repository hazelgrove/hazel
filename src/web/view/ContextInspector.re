open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

open Haz3lcore;

let alias_view = (s: string): Node.t =>
  span_c("typ-alias-view", [text(s)]);

let jump_to = entry => Globals.Update.JumpToTile(Language.Ctx.get_id(entry));

/* The type that an entry's row shows, if it has one. */
let typ_of = (entry: Language.Ctx.entry): option(CodeViewable.own_typ) =>
  switch (entry) {
  | VarEntry({ typ, _ })
  | LivelitEntry({ expansion_t: typ, _ })
  | TVarEntry({ kind: Singleton(typ), _ }) =>
    Some({
      typ,
      of_constructor: false,
    })
  | ConstructorEntry({ typ, _ }) =>
    Some({
      typ,
      of_constructor: true,
    })
  | TheoremEntry(_)
  | TVarEntry({ kind: Abstract | Called(_), _ }) => None
  };

/* [ctx]: the context that the panel shows, which [entry] is in. [beside]: the
   names in all its rows. */
type allocation = {
  budget: int,
  rows: int,
  search: bool,
  reveal: Language.Id.Set.t,
  prelude: bool,
};
let context_entry_view =
    (
      ~globals,
      ~width,
      ~scope: option(allocation)=None,
      ~ctx: Language.Ctx.t,
      ~beside,
      entry: Language.Ctx.entry,
    )
    : Node.t => {
  let id = Language.Ctx.get_id(entry);
  let key = "context:" ++ Language.Id.to_string(id);
  let name = ScopeOutline.name(entry);
  let module_entry =
    Option.is_some(scope) && ScopeOutline.is_module(ctx, entry);
  let outline: TypeOutlineView.place =
    switch ((width: option(int))) {
    | None => Context(id)
    | Some(columns) =>
      switch (scope) {
      | Some({ budget, rows, search, reveal, _ }) =>
        let columns =
          max(16, columns - String.length(name) - (module_entry ? 16 : 8));
        Scope({
          key: key ++ (search ? ":filtered" : ""),
          width: columns,
          rows,
          budget,
          modules: module_entry,
          reveal: module_entry ? reveal : Language.Id.Set.empty,
        });
      | None => Panel(key, columns, 5)
      }
    };
  let view_type = (~ctx=ctx, ~of_constructor=false, ty) =>
    CodeViewable.view_typ(
      ~outline,
      ~globals,
      ~settings=CodeViewable.code_view_settings,
      ~ctx,
      ~beside,
      ~of_constructor,
      ty,
    );
  let div_name = nodes =>
    if (Option.exists(scope, ~f=scope => scope.prelude)
        || Language.Id.equal(id, Language.Id.invalid)) {
      div(~attrs=[clss(["name"])], nodes);
    } else {
      button(
        ~attrs=[
          clss(["name"]),
          Attr.type_("button"),
          Attr.title("Jump to " ++ name),
          Attr.create("aria-label", "Jump to " ++ name),
          Attr.on_click(_ =>
            Effect.Many([
              Effect.Stop_propagation,
              globals.inject_global(jump_to(entry)),
            ])
          ),
        ],
        nodes,
      );
    };
  /* Render a type alias entry as a declaration:
       `type Name(a, b) = body` for parameterized aliases,
       `type Name = body` for non-parameterized,
       `Name :: Type` for abstract type variables.
     Strip the outer `Rec(_, _)` of a self-referential alias, whose
     displayed name binds the recursive reference implicitly — but only
     when the `Rec` binds this very entry (same type variable, same
     binding id). Any other `Rec` (one copied from another alias, say)
     is shown as written, as stripping it would leave its binder's
     references unbound.
     Emit the `type` keyword and the alias name in a single
     `div_name` flex child so the parent's `gap: 0.5em` doesn't
     widen the gap between them. */
  let typ_keyword = span_c("typ-keyword", [text("type ")]);
  let view_tvar_entry =
      ({ name: tvar, id, kind, typ_kind, _ }: Language.Ctx.tvar_entry)
      : list(Node.t) => {
    let name = Language.TyVar.written(tvar);
    let ctx = Language.Naming.defining(ctx, tvar);
    switch (kind) {
    | Abstract
    | Called(_) => [
        div_name([alias_view(name)]),
        div_c("seperator", [text("::")]),
        Kind.view(~globals, ~ctx, ~typ_kind, kind),
      ]
    | Singleton(ty) =>
      let unwrapped = Language.Naming.alias_body(~id, ~name=tvar, ty);
      switch (Language.Typ.term_of(unwrapped)) {
      | TypAbs(binder, body) => [
          div_name([
            typ_keyword,
            alias_view(
              name
              ++ "("
              /* The binders and not [binder], which may have parentheses of
                 its own: `abs (a, b) -> …`. */
              ++ (
                Language.TPat.binders_of(binder)
                |> List.map(~f=Language.Typ.pretty_print_tvar)
                |> String.concat(~sep=", ")
              )
              ++ ")",
            ),
          ]),
          div_c("seperator", [text("=")]),
          /* The parameters are shown beside the name, and not in the body. */
          view_type(
            ~ctx=
              Language.Typ.bind_binders(
                ctx,
                Language.TPat.binders_of(binder),
              ),
            body,
          ),
        ]
      /* Only a type function has parameters to show beside the name. */
      | _ => [
          div_name([typ_keyword, alias_view(name)]),
          div_c("seperator", [text("=")]),
          view_type(~ctx, unwrapped),
        ]
      };
    };
  };
  let attrs = [clss(["context-entry", "code"])];
  let own_type = () =>
    typ_of(entry)
    |> Option.map(~f=({ typ, of_constructor }: CodeViewable.own_typ) =>
         view_type(~of_constructor, typ)
       )
    |> Option.to_list;
  switch (entry) {
  | VarEntry({ name, _ })
  | ConstructorEntry({ name, _ }) =>
    div(
      ~attrs,
      [
        div_name([
          text(
            (module_entry ? "module " : "") ++ Language.TyVar.written(name),
          ),
        ]),
        div_c("seperator", [text(":")]),
        ...own_type(),
      ],
    )
  | TVarEntry(tvar_entry) => div(~attrs, view_tvar_entry(tvar_entry))
  | LivelitEntry({ name, _ }) =>
    div(
      ~attrs=[clss(["context-entry", "code", "livelit-entry"])],
      [
        div_name([text("^" ++ name)]),
        div_c("seperator", [text(":")]),
        ...own_type(),
      ],
    )
  | TheoremEntry({ name, _ }) =>
    div(
      ~attrs,
      [
        div_name([text(name)]),
        div(~attrs=[clss(["seperator"])], [text(":")]),
        text("theorem"),
      ],
    )
  };
};

let ctx_sorts_view = (~width=?, ~globals, ctx: Language.Ctx.t): list(Node.t) => {
  let entries =
    (
      ctx
      |> Language.Ctx.filter_shadowed
      |> Language.Ctx.filter_stepper_filter_variables
    ).
      entries
    |> List.rev;
  let beside =
    CodeViewable.names_beside(
      ~globals,
      ctx,
      List.filter_map(entries, ~f=typ_of),
    );
  List.map(entries, ~f=context_entry_view(~width, ~globals, ~ctx, ~beside));
};

let ctx_view = (~width=?, ~globals, ctx: Language.Ctx.t): Node.t =>
  div_c("context-inspector", ctx_sorts_view(~width?, ~globals, ctx));

/* A search has temporary pages and folds of its own. Closing the search
   restores the original view. Individual types are keyed by their binding
   and source in TypeOutlineView. */
let choices = () => (
  ref(ValueOutline.no_folds),
  ref(ValueOutline.no_folds),
  ref(ScopeOutline.closed),
);
let regular = ref(choices());
let search_choices = () => (
  ref(ValueOutline.no_folds),
  ref(ValueOutline.no_folds),
  ref(ValueOutline.no_folds),
);
let filtering = ref(search_choices());
let query = ref("");
/* Keep the projected type of a search hit while that search and context
   are in use. TypeOutlineView stores its folds by physical type. */
let searches = Util.PhysMemo.create();
let editor = ref("");
let in_editor = key =>
  if (!String.equal(editor^, key)) {
    editor := key;
    query := "";
    Util.PhysMemo.clear(searches);
    regular := choices();
    filtering := search_choices();
  };
let search = (~globals: Globals.t) =>
  input(
    ~attrs=[
      Attr.id("context-search"),
      Attr.type_("search"),
      Attr.placeholder("Search names and module members"),
      Attr.create(
        "aria-label",
        "Search names, module members and the prelude",
      ),
      Attr.value(query^),
      Attr.on_input_js_of_ocaml((_, value) => {
        query := value;
        Util.PhysMemo.clear(searches);
        filtering := search_choices();
        globals.inject_global(Redraw);
      }),
      Attr.on_paste_js_of_ocaml(_ => Effect.Stop_propagation),
      Attr.on_copy_js_of_ocaml(_ => Effect.Stop_propagation),
      Attr.on_cut_js_of_ocaml(_ => Effect.Stop_propagation),
    ],
    (),
  );

let sections = (~width, ~rows, ~query, ctx) => {
  let (local, given) = ScopeOutline.split(ctx);
  let (filter, revealed) =
    if (String.is_empty(query)) {
      (Fn.id, ref(Language.Id.Set.empty));
    } else {
      let last =
        Util.PhysMemo.find_or_add(searches, ctx, ~compute=() =>
          ref(("", Fn.id, ref(Language.Id.Set.empty)))
        );
      let (prev, _, _) = last^;
      if (!String.equal(prev, query)) {
        let revealed = ref(Language.Id.Set.empty);
        last :=
          (
            query,
            ScopeOutline.search(~reveal=revealed, ~ctx, ~query),
            revealed,
          );
      };
      let (_, filter, revealed) = last^;
      (filter, revealed);
    };
  let (modules, names) =
    List.partition_tf(filter(local), ~f=ScopeOutline.is_module(ctx));
  let (here, there, prelude) =
    String.is_empty(query) ? regular^ : filtering^;
  let available = ref(rows - 1);
  let section = (~show_empty=false, ~fit_rows=?, kind, state, entries) =>
    if (List.is_empty(entries) && !show_empty) {
      [];
    } else {
      let layout =
        ScopeOutline.layout(
          ~width,
          ~rows,
          ~fit_rows=Option.value(fit_rows, ~default=max(4, available^)),
          ~folds=state^,
          kind,
          entries,
        );
      available := available^ - ValueOutline.rows(layout);
      [(kind, state, layout)];
    };
  let local = section(Local, here, names);
  let modules = section(Modules, there, modules);
  let builtin =
    switch (given) {
    | None => []
    | Some(_) when ValueOutline.closed(prelude^, "") =>
      section(~show_empty=true, Prelude, prelude, [])
    | Some(entries) =>
      /* Opening Prelude by hand outside search reveals a full page. */
      let fit_rows = String.is_empty(query) ? Some(1) : None;
      section(~fit_rows?, Prelude, prelude, filter(Lazy.force(entries)));
    };
  (available^, revealed^, local @ modules @ builtin);
};

let tree = (~globals: Globals.t, ~query, ~width, ~rows, ctx) => {
  let (remaining, reveal, groups) = sections(~width, ~rows, ~query, ctx);
  let entries =
    ScopeOutline.bindings(List.map(groups, ~f=((_, _, layout)) => layout));
  let beside =
    CodeViewable.names_beside(
      ~globals,
      ctx,
      List.filter_map(entries, ~f=typ_of),
    );
  let height = max(1, 1 + remaining / max(1, List.length(entries)));
  let draw = ((kind, state, layout)) => {
    let prelude =
      switch (kind) {
      | ScopeOutline.Prelude => true
      | ScopeOutline.Local
      | ScopeOutline.Modules => false
      };
    let change = (key, choice) => {
      state := ValueOutline.change(state^, key, choice);
      globals.inject_global(Redraw);
    };
    let view_inline = entry =>
      context_entry_view(
        ~globals,
        ~width=Some(width),
        ~scope=
          Some({
            budget: height,
            rows,
            search: !String.is_empty(query),
            reveal,
            prelude,
          }),
        ~ctx,
        ~beside,
        entry,
      );
    div(
      ~attrs=[
        clss(["context-section"]),
        Attr.create("role", "group"),
        Attr.create("aria-label", ScopeOutline.title(kind)),
      ],
      [
        ValueOutlineView.mk(
          ~change,
          ~view_inline,
          ~view_seg=seg => CodeViewable.view_segment(~globals, seg),
          layout,
        ),
      ],
    );
  };
  div_c(
    "context-inspector",
    List.is_empty(groups)
      ? [
        div(
          ~attrs=[Attr.create("role", "status")],
          [text("No matching names")],
        ),
      ]
      : List.map(groups, ~f=draw),
  );
};

let view =
    (
      ~width=80,
      ~rows=16,
      ~globals: Globals.t,
      ci: option(Language.Statics.Info.t),
    )
    : Node.t => {
  switch (ci) {
  | Some(ci) when globals.settings.context_inspector =>
    div_c(
      "context-browser",
      [
        search(~globals),
        tree(
          ~globals,
          ~query=String.strip(query^),
          ~width,
          ~rows,
          Language.Info.ctx_of(ci),
        ),
      ],
    )
  | Some(_)
  | None => div([text("Place the cursor on a term to see its context.")])
  };
};

open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

/* Inline `span` (not a `div`) so an alias name placed alongside
   another inline node — e.g. the `type` keyword — sits on the same
   line. The parent `.context-entry` is `display: flex` so it
   shrinks to its single-line content; only the wrapper line as a
   whole is wrapped/expanded on hover. */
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

/* How types print in Gamma: on one line, as the bar prints them */
let print_settings: Haz3lcore.ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: true,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: false,
  show_unknown_as_hole: true,
  use_literal_lexemes: false,
  hole_tiles: false,
  project_tables: false,
  show_implicit_quantifiers: true,
  cut_types: true,
};

/* About how many columns of code an entry shows on its one line: the
   CSS's max-width (18em) in code columns, less the unfold toggle's. An
   entry longer than this is cut off, and gets a toggle to show it whole. */
let line_columns = 27;

/* An unfolded entry lays its type out to this many columns. Gamma's box
   has no width of its own (it is as wide as its entries), so an unfolded
   entry widens it: up to 60 columns, fewer on a narrow window. */
let unfold_columns = (globals: Globals.t): int =>
  max(line_columns, min(60, CodeViewable.window_columns(globals)));

/* Which entry an unfold is for. Not the binding's id alone: the prelude's
   entries share one. */
let entry_key = (entry: Language.Ctx.entry): string => {
  let name =
    switch (entry) {
    | TVarEntry({ name, _ }) => "type " ++ Language.TyVar.written(name)
    | VarEntry({ name, _ })
    | TheoremEntry({ name, _ })
    | ConstructorEntry({ name, _ }) => name
    | LivelitEntry({ name, _ }) => "^" ++ name
    };
  name ++ "@" ++ Haz3lcore.Id.to_string(Language.Ctx.get_id(entry));
};

/* Whether each entry is too long for its line, so gets a toggle: by
   entry_key, and while the entry's type stays the same object, as statics
   keeps an unchanged context's types. So a redraw measures no type again. */
let measured: Stdlib.Hashtbl.t(string, (Language.Typ.t, bool)) =
  Stdlib.Hashtbl.create(256);

let is_long = (~key, ~head: string, typ: Language.Typ.t): bool =>
  switch (Stdlib.Hashtbl.find_opt(measured, key)) {
  | Some((typ', long)) when phys_equal(typ', typ) => long
  | Some(_)
  | None =>
    let columns =
      Util.Unicode.length(head)
      + 2
      + Util.Unicode.length(
          Haz3lcore.Printer.of_segment(
            Haz3lcore.TypToSegment.typ_to_segment(
              ~settings=print_settings,
              typ,
            ),
          ),
        );
    let long = columns > line_columns;
    Stdlib.Hashtbl.replace(measured, key, (typ, long));
    long;
  };

let no_toggle = div(~attrs=[clss(["unfold", "none"])], []);

/* The toggle of a long entry (not the row, whose click jumps to the binding),
   which shows the type whole, laid out under the name, so the names stay in a
   column. */
let unfold_toggle = (~globals: Globals.t, ~unfolded, key): Node.t =>
  div(
    ~attrs=[
      clss(["unfold", unfolded ? "open" : "closed"]),
      Attr.title(
        unfolded
          ? "Show the type on one line"
          : "Show the whole type, on several lines",
      ),
      Attr.on_click(_ =>
        Effect.Many([
          Effect.Stop_propagation,
          globals.inject_global(ToggleContextUnfold(key)),
        ])
      ),
    ],
    [],
  );

/* [ctx]: the context that the panel shows, which [entry] is in. [beside]: the
   names in all its rows. */
let context_entry_view =
    (
      ~globals: Globals.t,
      ~ctx: Language.Ctx.t,
      ~beside,
      entry: Language.Ctx.entry,
    )
    : Node.t => {
  let key = entry_key(entry);
  let settings = unfolded => {
    ...print_settings,
    inline: !unfolded,
  };
  let view_type = (~ctx=ctx, ~of_constructor=false, ~unfolded, ty) =>
    div(
      ~attrs=[
        clss(["context-entry-type"]),
        Attr.on_click(_ => Effect.Stop_propagation),
      ],
      [
        TypeSourceView.view(
          ~globals,
          ~ctx,
          ~beside,
          ~binder=Language.Ctx.get_id(entry),
          ~of_constructor,
          ~settings=settings(unfolded),
          ~lay_out=
            unfolded
              ? CodeViewable.lay_out(~width=unfold_columns(globals)) : Fn.id,
          ty,
        ),
      ],
    );
  let row = (~classes=[], nodes) =>
    div(
      ~attrs=[
        Attr.on_click_js_of_ocaml(_ =>
          globals.inject_global(jump_to(entry))
        ),
        clss(["context-entry", "code"] @ classes),
      ],
      nodes,
    );
  let untyped_row = nodes => row([no_toggle, ...nodes]);
  let typed_row =
      (~classes=[], ~ctx=ctx, ~of_constructor=false, ~head, ~name, ~sep, ty) => {
    let long = is_long(~key, ~head, ty);
    let unfolded =
      long
      && List.mem(globals.live.context_unfolded, key, ~equal=String.equal);
    let toggle = long ? unfold_toggle(~globals, ~unfolded, key) : no_toggle;
    let typ = view_type(~ctx, ~of_constructor, ~unfolded, ty);
    let sep = div_c("seperator", [text(sep)]);
    unfolded
      ? row(
          ~classes=classes @ ["unfolded"],
          [
            div_c("entry-head", [toggle, name, sep]),
            div_c("entry-typ", [typ]),
          ],
        )
      : row(~classes, [toggle, name, sep, typ]);
  };
  let div_name = div(~attrs=[clss(["name"])]);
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
      : Node.t => {
    let name = Language.TyVar.written(tvar);
    switch (kind) {
    | Abstract
    | Called(_) =>
      untyped_row([
        div_name([alias_view(name)]),
        div_c("seperator", [text("::")]),
        Kind.view(~globals, ~ctx, ~typ_kind, kind),
      ])
    | Singleton(ty) =>
      let unwrapped =
        switch (Language.Typ.term_of(ty)) {
        | Rec(binder, body)
            when
              Option.equal(
                Language.TyVar.equal,
                Language.TPat.tyvar_of_utpat(binder),
                Some(tvar),
              )
              && Language.Id.equal(Language.TPat.rep_id(binder), id) => body
        /* Not this alias's own `rec` wrapper: show the type as it is. */
        | _ => ty
        };
      switch (Language.Typ.term_of(unwrapped)) {
      | TypAbs(binder, body) =>
        /* The binders and not [binder], which may have parentheses of its
           own: `abs (a, b) -> …`. The parameters are shown beside the name,
           and not in the body. */
        let binders = Language.TPat.binders_of(binder);
        let head =
          name
          ++ "("
          ++ (
            List.map(binders, ~f=Language.Typ.pretty_print_tvar)
            |> String.concat(~sep=", ")
          )
          ++ ")";
        typed_row(
          ~ctx=Language.Typ.bind_binders(ctx, binders),
          ~head="type " ++ head,
          ~name=div_name([typ_keyword, alias_view(head)]),
          ~sep="=",
          body,
        );
      /* Only a type function has parameters to show beside the name. */
      | _ =>
        typed_row(
          ~head="type " ++ name,
          ~name=div_name([typ_keyword, alias_view(name)]),
          ~sep="=",
          unwrapped,
        )
      };
    };
  };
  switch (entry) {
  | VarEntry({ name, typ, _ }) =>
    typed_row(~head=name, ~name=div_name([text(name)]), ~sep=":", typ)
  | ConstructorEntry({ name, typ, _ }) =>
    typed_row(
      ~of_constructor=true,
      ~head=name,
      ~name=div_name([text(name)]),
      ~sep=":",
      typ,
    )
  | TVarEntry(tvar_entry) => view_tvar_entry(tvar_entry)
  | LivelitEntry({ name, expansion_t, _ }) =>
    let name = "^" ++ name;
    typed_row(
      ~classes=["livelit-entry"],
      ~head=name,
      ~name=div_name([text(name)]),
      ~sep=":",
      expansion_t,
    );
  | TheoremEntry({ name, _ }) =>
    div(
      ~attrs=[
        Attr.on_click(_ => globals.inject_global(jump_to(entry))),
        clss(["context-entry", "code"]),
      ],
      [
        div_name([text(name)]),
        div(~attrs=[clss(["seperator"])], [text(":")]),
        text("theorem"),
      ],
    )
  };
};

let ctx_sorts_view = (~globals, ctx: Language.Ctx.t): list(Node.t) => {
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
  List.map(entries, ~f=context_entry_view(~globals, ~ctx, ~beside));
};

let ctx_view = (~globals, ctx: Language.Ctx.t): Node.t =>
  div_c("context-inspector", ctx_sorts_view(~globals, ctx));

let view = (~globals: Globals.t, ci: option(Language.Statics.Info.t)): Node.t => {
  let clss =
    clss(
      ["context-inspector"]
      @ (globals.settings.context_inspector ? ["visible"] : []),
    );
  switch (ci) {
  | Some(ci) when globals.settings.context_inspector =>
    div(~attrs=[clss], ctx_sorts_view(~globals, Language.Info.ctx_of(ci)))
  | _ => div([])
  };
};

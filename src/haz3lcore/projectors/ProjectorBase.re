open Util;
open Virtual_dom.Vdom;
open Language;

/* This descibes the API for projectors: GUIs which
 * can replace part of the program syntax and perform
 * actions on that underlying syntax, as well as
 * mainting their own custom state. The comments below
 * detail the procedure of defining a new projector.
 *
 * See zipper/projectors/ for examples
 * of currently available projectors */

/* The type of syntax which a projector can replace: a segment, the
 * pieces of the term the projector stands for. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax = Base.segment;

/* Global actions available to handlers in all projectors */
type external_action =
  | SampleFocus(Action.sample_focus)
  | Probe(Action.probe) /* Probe actions like StepInto */
  | Remove /* Remove projector entirely */
  | Escape(Util.Direction.t) /* Pass focus to parent editor */
  | EscapeToLineEnd(ProjectorCore.Kind.t) /* Pass focus to parent editor, move to end of line */
  | SetSyntax(Base.segment) /* Set underlying syntax */
  /* Set the underlying syntax to a term, printed. With [true], a splice in
     the term whose id the old syntax has is the old splice, its code as
     the user has it. */
  | SetTerm(Any.t, bool)
  | JoinTextLines(int, int, Direction.t) /* Delete the final linebreak and return to a string */
  | FocusById(Util.Id.t); /* Focus a projector by its term id */

/* Syntax utility functions/values for projector use,
 * provided here to resolve cyclic dependency issues */
[@deriving (show({ with_path: false }), sexp, yojson)]
type utility = {
  /* Convert a segment to a term */
  seg_to_term: Base.segment => option(Any.t),
  /* Whether implicit quantifiers / type instantiations are shown */
  show_implicit_quantifiers: bool,
  /* Convert an expression to a segment that shows it. A long type in it can be
   * cut (Typ.cut_to_show), so syntax with types in it is set by lift_syntax. */
  exp_to_seg: (~inline: bool, Exp.t) => Base.segment,
  /* Convert a label to a segment, in backticks if its name needs them */
  label_to_seg: (~inline: bool, Label.t) => Base.segment,
  /* Convert a type to a segment, in the form every type is shown in (see
   * TypToSegment) where [ctx] is in scope. There is no converter for terms
   * of any sort, as it would show a type in another form than the cursor
   * inspector does. */
  typ_to_seg: (~inline: bool, ~ctx: Ctx.t, Typ.t) => Base.segment,
  /* The same for a type, reporting the ids of the tokens that
   * [against] does not account for -- for a projector that colours the parts
   * of a type some other type did not supply. The two come together because
   * the ids name nodes preparing adds, and describe that one segment. */
  typ_to_seg_with_diff_ids:
    (~inline: bool, ~ctx: Ctx.t, ~against: Typ.t, Typ.t) =>
    (Base.segment, Id.Set.t),
  seg_to_string: Base.segment => string,
  /* Code as text, parsed as an expression: None if it does not parse. */
  string_to_exp: string => option(Language.Exp.t),
  /* Lifts term->term functions to syntax->syntax. This will
   * proactively attempt to parenthesize resulting non-single
   * piece terms. As such, sorts that do not have parentheses
   * (currently all degenerate cases) will throw an error */
  lift_syntax:
    (~inline: bool, Any.t => Any.t, Base.segment) => option(Base.segment),
};

module Focusable = {
  /* Can the projector take focus, in the sense of handling
   * keyboard input? If so, how can it take focus? */

  /* Callbacks for projectors to react to getting focus */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus_keyboard = (Id.t, Direction.t) => unit;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type focus_pointer = Id.t => unit;

  /* If keyboard is not None, the projector can get focus
   * from keyboard arrow movement into it. If pointer is
   * not None, it can get focus from pointer interaction */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = {
    pointer: option(focus_pointer),
    keyboard: option(focus_keyboard),
  };

  /* Default: A projector that cannot take focus */
  let non: t = {
    pointer: None,
    keyboard: None,
  };
};

/* External info proivded to all projectors */
[@deriving (show({ with_path: false }), sexp, yojson)]
type info = {
  /* The id of the projector, equal to the id of the root
   * term of the syntax, provided directly here for convenience.
   * This is mostly intended to be used as a persistent unique
   * identifier to allow individual projectors to distiguish
   * their DOM nodes. */
  id: Id.t,
  /* The syntax underlying the projector. Currently this
   * is a single piece representing a complete term, but
   * this may be relaxed in the future. */
  syntax: Base.segment,
  /* Static information about the syntax including type
   * information. Statics may be disabled by the user;
   * this case (None) must be handled by projector authors */
  statics: option(Language.Statics.Info.t),
  /* The statics of any term in the program, by its id: for a projector
   * whose syntax means something only with terms elsewhere, as a defined
   * livelit's use needs its definition and the lets that uses. */
  statics_at: Id.t => option(Language.Statics.Info.t),
  /* Dynamic information about the syntax including
   * live values of the syntax. Dynamics may be
   * disabled by the user; this case (None) must be
   * handled by projector authors */
  dynamics: option(Language.Dynamics.Info.t),
  /* The samples of any probed term in the program, by its id: for a
   * livelit's view, which reads the values its splices had in the run. */
  dynamics_at: Id.t => option(list(Language.Sample.t)),
  /* The elaborated sub-expression at this projector's ID.
   * Available when statics/elaboration is enabled. The elaborated
   * form has labels inserted/rearranged by the elaborator. */
  elaborated: option(Language.Exp.t),
  /* Syntax utility functions/values for projector use,
   * provided here to resolve cyclic dependency issues */
  utility,
};

/* A projector-reported error, e.g. "can't render as table" */
type error = {message: string};

/* A context-menu item a projector contributes when the editor's context
 * menu is opened with the caret in one of the projector's own splices
 * (e.g. a table's row and column operations). Only the innermost projector
 * holding the splice is asked, so for a table in a table's cell the menu
 * shows the inner table's items. From #2415. */
type context_action = {
  label: string,
  action: external_action,
};

/* A replacement for the projector's underlying syntax, returned by [init].
 * A projector that changes its syntax as it is projected should prefer
 * [Term]: the term it wants (e.g. list items in splices), which is printed
 * to a segment as SetTerm does for later edits. [Syntax] is for a
 * projector that needs to say which pieces. From #2415. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type init_override =
  | Term(Any.t)
  | Syntax(Base.segment);

module View = {
  /* A projector has an inline view, which replaces the underlying
   * syntax. Optionally, it may have an overlay view, which is shown
   * in the same place, but above most base editor decorations
   * including the inline views of all other projectors; an offside
   * view, which is rendered at the end of the base editor line
   * containing the projector; and/or a below view, which is rendered
   * starting on the line *after* the projector's line at the left
   * edge of the editor pane. Use below in combination with a
   * Tab(n) placeholder so the framework reserves the rows. */
  type t = {
    inline: Node.t,
    overlay: option(Node.t),
    offside: option(Node.t),
    below: option(Node.t),
    /* If true, the projector div gets the "error" class,
     * triggering the dashed red SVG border from proj-base.css */
    error: bool,
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type status = {
    kind: ProjectorCore.Kind.t,
    sort: Sort.t, /* What sort does the parent editor attribute to the projector? */
    /* Is the parent editor the selected one? Exercises may draw a program,
     * and so a projector, in two cells. */
    editor_active: bool,
    indication: option(Direction.t), /* Is the parent editor caret adjacent? */
    selected: bool, /* Is the projector contained within a selection? */
    error: bool, /* Is there an error mark on the projector? */
    warning: bool /* Is there a warning mark on the projector? */
  };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type seg =
    (
      ~background: bool=?,
      ~classes: Id.t => list(string)=?,
      ~text_only: bool=?,
      /* Only the box and the tokens in it: a third less DOM, for many small
         pieces of code */
      ~bare: bool=?,
      Sort.t,
      Base.segment
    ) =>
    Node.t;

  /* The view of a splice, by its id: a sub-editor of its own. A thunk, so
   * that only the splices a projector places are drawn. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type splice_view = Id.t => Node.t;

  /* The size of a splice's content, measured in its own frame. */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type splice_size = Id.t => Util.Size.t;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type args('model, 'action) = {
    model: 'model,
    info,
    /* A callback for the projector's own actions */
    local: 'action => Ui_effect.t(unit),
    /* A callback for parent editor actions */
    parent: external_action => Ui_effect.t(unit),
    /* Creates a non-interactive embedded syntax view,
     * provided here to address a dependency cycle */
    view_seg: seg,
    /* Views of the splices in this projector's syntax, for it to place */
    splice_view,
    /* Sizes of those splices' contents */
    splice_size,
    /* The splices in this projector's syntax, in order, not those of a
     * projector in it */
    splices: list(Base.splice),
    /* Parent editor context on the projector */
    status,
    /* Core settings for feature flags */
    core_settings: Language.CoreSettings.t,
  };

  let mk = (~overlay=None, ~offside=None, ~below=None, ~error=false, inline) => {
    inline,
    overlay,
    offside,
    below,
    error,
  };
};

/* To add a new projector:
 * 1. Create a new module implementing Projector (e.g. FoldProj)
 * 2. Add an entry for it in ProjectorCore.Kind.t
 * 3. Register the module in ProjectorInit.to_module
 * 4. If you want to expose the projector via a keyboard
 *    shortcut, add a Project(...) entry in Keyboard.re
 * 5. If you want to expose the projector in the projector
 *    panel bottom bar UI, update ProjectorCore.Kind.name,
 *    ProjectorCore.Kind.of_name, and ProjectorCore.projectors
 * 6. If you want to manually manage the projector as part of
 *    the update cycle, use the implementation of the
 *    SetIndicated action in ProjectorPerform as a guide
 *    for how to add/remove projectors in an editor */
module type Projector = {
  /* The internal model type of the projector which will
   * be serialized and persisted. Use `unit` if you don't
   * need other state beyond the underlying syntax */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model;
  /* An internal action type to be used in actions which
   * update the model. Use `unit` if the basic projector
   * actions (type `action`) above suffice */
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action;
  /* Init should return None if the projector doesn't want
   * to handle the provided term. Otherwise, it should
   * return the desired initial state of the model, and a
   * replacement for the underlying syntax if it wants one.
   * [init] is given the segment that was selected as well as
   * its term. [Some(Term(t))] stores [t], printed, as the
   * projector's syntax, as SetTerm does; [Some(Syntax(seg))]
   * stores [seg]; [None] keeps the selected syntax. */
  let init: (Any.t, Base.segment) => option((model, option(init_override)));
  /* Does this projector have some notion of internal
   * positions, whose handling should override the editor
   * caret & keyboard handlers? If so, provide handlers
   * here (see Focusable for more information) */
  let focusable: Focusable.t;
  /* Whether this projector needs type-elaborated syntax.
   *
   * Some projectors (e.g. TableProj) require syntactic features
   * that only exist after elaboration — for example, auto-labels
   * inserted by `Typ.align_entries` during type-directed
   * elaboration. Without elaboration, a list of unlabeled tuples
   * like `[("Alice", 12)]` has no labeled entries, so the
   * projector can't determine column headers.
   *
   * When this flag is true:
   *
   * 1. At init time (`ProjectorPerform.init`), the elaborated
   *    sub-expression is validated via `init` but the original
   *    syntax is stored unchanged. The projector's syntax is
   *    never replaced with the elaborated form.
   *
   * 2. At render time, `info.elaborated` is populated with the
   *    elaborated sub-expression (looked up by the inner
   *    expression's ID). The projector uses this for rendering.
   *    If the elaborated form becomes incompatible (e.g. the
   *    surrounding type changes), the projector shows an error.
   *
   * 3. When the projector is removed, `pr.syntax` (the original
   *    user syntax) is restored directly.
   *
   * 4. The context menu also checks the elaborated form when
   *    deciding applicability, so the menu item appears even
   *    when the raw syntax wouldn't pass `init`.
   *
   * If elaboration is unavailable (e.g. during trigger-based
   * invocation before statics have run), the elaborated path
   * is skipped and the projector falls back to the raw syntax. */
  let elaborate_syntax: bool;
  /* Renders the DOM views for the projector */
  let view: View.args(model, action) => View.t;
  /* The space left for the projector in the base editor. A projector that
   * draws its splices sizes itself around them, by [splice_size]. */
  let placeholder: (model, info, View.splice_size) => ProjectorCore.Shape.t;
  /* The row, from the top of the placeholder, at which each of the
   * projector's splices is drawn, so that decorations of the root frame can
   * line up with a splice's content. The empty map if it has no splices, or
   * places them where rows say nothing. */
  let splice_rows: (model, info, View.splice_size) => Id.Map.t(int);
  /* Update the local projector model given an action */
  let update: (model, info, action) => model;
  /* Report an error if the projector can't render properly */
  let error: (model, info) => option(error);
  /* Context-menu items for the menu opened with the caret in the
   * projector's splice [splice] (see context_action); [] if it has
   * none. */
  let context_actions: (model, info, ~splice: Id.t) => list(context_action);
};

/* A cooked projector is the same as the base module
 * signature except model & action are serialized so
 * they may be used by the Editor without it having
 * specialized knowledge of projector internals */
module type Cooked =
  Projector with type model = string and type action = string;

module Cook = (C: Projector) : Cooked => {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = string;
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action = string;
  let serialize_m = m => m |> C.sexp_of_model |> Sexplib.Sexp.to_string;
  let deserialize_m = s => s |> Sexplib.Sexp.of_string |> C.model_of_sexp;
  let serialize_a = a => a |> C.sexp_of_action |> Sexplib.Sexp.to_string;
  let deserialize_a = s => s |> Sexplib.Sexp.of_string |> C.action_of_sexp;
  let init = (any, syntax) =>
    C.init(any, syntax)
    |> Option.map(~f=((model, override)) => (serialize_m(model), override));
  let focusable = C.focusable;
  let elaborate_syntax = C.elaborate_syntax;
  let view = (args: View.args(model, action)) =>
    C.view({
      model: deserialize_m(args.model),
      info: args.info,
      local: a => args.local(serialize_a(a)),
      parent: args.parent,
      view_seg: args.view_seg,
      splice_view: args.splice_view,
      splice_size: args.splice_size,
      splices: args.splices,
      status: args.status,
      core_settings: args.core_settings,
    });
  /* Memoize the per-refractor sexp parse by exact model string (called on
   * every shape refresh, mostly with unchanged strings). Bounded cache. */
  let placeholder_models: Hashtbl.t(string, C.model) =
    Hashtbl.create(~size=32, (module String));
  let parse_model_memo = (s: string): C.model =>
    switch (Hashtbl.find(placeholder_models, s)) {
    | Some(m) => m
    | None =>
      if (Hashtbl.length(placeholder_models) > 512) {
        Hashtbl.clear(placeholder_models);
      };
      let m = deserialize_m(s);
      Hashtbl.set(placeholder_models, ~key=s, ~data=m);
      m;
    };
  let placeholder = (m, info, splice_size) =>
    C.placeholder(parse_model_memo(m), info, splice_size);
  let splice_rows = (m, info, splice_size) =>
    C.splice_rows(parse_model_memo(m), info, splice_size);
  let update = (m, i, a) =>
    C.update(m |> deserialize_m, i, a |> deserialize_a) |> serialize_m;
  let error = (m, i) => C.error(m |> deserialize_m, i);
  let context_actions = (m, i, ~splice) =>
    C.context_actions(m |> deserialize_m, i, ~splice);
};

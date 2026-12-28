open Virtual_dom.Vdom;
open Node;
open ProjectorBase;
open Language;
open Util;

/* The expectation statics holds a term to, where it holds it to one. A term in
   synthetic position is held to none: statics writes Unknown(SynSwitch) for the
   expectation there, and that is the absence of one, not an unknown type. */
let expected_ty = (info: Info.t): option(Typ.t) =>
  switch (info) {
  | InfoExp({ ana, _ })
  | InfoPat({ ana, _ }) => Typ.is_syn(ana) ? None : Some(ana)
  | _ => None
  };

/* The type of what is written: not its elab syn type, which is settled on
   the expected type exactly where the two disagree. */
let self_ty = (info: Info.t): option(Typ.t) =>
  switch (info) {
  | InfoExp({ syn_ty, _ })
  | InfoPat({ syn_ty, _ }) => Some(syn_ty)
  | _ => None
  };

let totalize_ty = (expected_ty: option(Typ.t)): Typ.t =>
  switch (expected_ty) {
  | Some(expected_ty) => expected_ty
  | None => Typ.fresh(Unknown(Internal))
  };

module M: Projector = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model =
    | Expected
    | Self
    | Dynamic;

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | ToggleDisplay;

  let init = (any: Any.t): option(model) => {
    switch (any) {
    | Exp(_)
    | Pat(_) => Some(Expected)
    | Any () => Some(Expected) /* Grout don't have sorts rn */
    | _ => None
    };
  };

  let elaborate_syntax = false;
  let focusable = Focusable.non;

  /* Whether the two readings are the same type. Not (==): that compares ids
     too, and statics builds types with Typ.temp, so two types it built
     compare equal on the Id.invalid sentinel while a written annotation --
     carrying its own tokens' ids -- never equals its synthesized twin. An
     expression with no expectation has nothing to agree with. */
  let readings_agree = (statics: Info.t): bool =>
    switch (self_ty(statics), expected_ty(statics)) {
    | (Some(self), Some(expected)) => Typ.fast_equal(self, expected)
    | _ => false
    };

  /* What the cell shows: the model says which reading was asked for, this
     says which it came to. The dynamic reading carries the static type
     beside the one runtime supplied, since colouring names the tokens the
     static type does not account for; None where runtime supplied nothing,
     which is not the same as its having supplied `?`. */
  type content =
    | FromRuntime({
        dynamic: option(Typ.t),
        static: Typ.t,
      })
    | OfSelf
    | OfExpected(Typ.t);

  /* The arrow, its tooltip and the content are one decision, so one cascade
     settles all three and none can drift from the others. */
  type reading = {
    glyph: string,
    description: string,
    content,
  };

  let samples_of = (info: info): list(Sample.t) =>
    Option.value_map(
      info.dynamics, ~default=[], ~f=(dynamics: Dynamics.Info.t) =>
      dynamics.samples
    );

  let reading =
      (~samples: list(Sample.t), model: model, statics: Info.t): reading => {
    let self = () => {
      glyph: "⇒",
      description: "Self type",
      content: OfSelf,
    };
    switch (model) {
    | Dynamic => {
        glyph: "⇓",
        description: "Dynamic type (from runtime values)",
        content:
          FromRuntime({
            dynamic:
              DynamicTypInfer.dynamic_typ_of_samples(
                ~ctx=Info.ctx_of(statics),
                samples,
              ),
            static: totalize_ty(self_ty(statics)),
          }),
      }
    /* ↔ not ⇔: the bundled font has no bidirectional double arrow, and a
       fallback renders differently per browser (see proj-type.css). */
    | _ when readings_agree(statics) => {
        glyph: "↔",
        description: "Self type matches expected type",
        content: OfSelf,
      }
    | Self => self()
    | Expected =>
      switch (expected_ty(statics)) {
      | None => self()
      | Some(expected) => {
          glyph: "⇐",
          description: "Expected type",
          content: OfExpected(expected),
        }
      }
    };
  };

  /* A click on the glyph cycles the reading. A double-click is two clicks, so
     two toggles: its dblclick stops here, to keep the offside's own toggle out
     of it however soon the page is drawn again. A click also focuses the
     surrounding offside, which has a tabindex; Space and Enter still edit the
     code, as neither it nor the glyph handles keys. */
  let mode_view = (~local, glyph, description) =>
    div(
      ~attrs=[
        Attr.classes(["mode"]),
        Attr.title(description),
        Attr.on_click_js_of_ocaml(_ => local(ToggleDisplay)),
        Attr.on_double_click_js_of_ocaml(_ => Effect.Stop_propagation),
      ],
      [text(glyph)],
    );

  let typ_view = (content, ~statics, view_typ: View.typ) => {
    let ctx = Info.typ_ctx_of(statics);
    let static_cell = expected => {
      let unsaid = ConstructorStaticsHelpers.typ_if_unsaid(statics);
      let self = Option.first_some(unsaid, self_ty(statics));
      let together =
        Option.map(
          Option.both(self, expected_ty(statics)), ~f=((syn, ana)) =>
          [syn, ana]
        );
      switch (expected) {
      | Some(typ) => view_typ(~ctx, ~together?, typ)
      | None =>
        view_typ(
          ~ctx,
          ~of_constructor=Option.is_some(unsaid),
          ~together?,
          totalize_ty(self),
        )
      };
    };
    let cell =
      switch (content) {
      /* Colour against the inferred instance, even when Self would
         show the constructor's declaration. */
      | FromRuntime({ dynamic: Some(typ), static }) =>
        view_typ(~ctx, ~against=static, typ)
      | OfExpected(typ) => static_cell(Some(typ))
      | OfSelf
      | FromRuntime({ dynamic: None, _ }) => static_cell(None)
      };
    div(~attrs=[Attr.classes(["type-cell"])], [cell]);
  };

  /* Statics are absent when the user has turned them off, and briefly while
     an edit is being checked. Say so rather than showing `?`, which would
     claim the type is unknown when what is unknown is whether we looked. */
  let unavailable_view = () =>
    div(
      ~attrs=[
        Attr.classes(["type-cell"]),
        Attr.title("No type information for this expression"),
      ],
      [text("unavailable")],
    );

  /* Skip Self when it would show the same ↔ reading as Expected, so every
     toggle moves to a visually distinct reading. */
  let update = (model, info, a: action) => {
    let has_expected =
      Option.bind(info.statics, ~f=expected_ty) |> Option.is_some;
    let agree = Option.exists(info.statics, ~f=readings_agree);
    switch (a, model) {
    | (ToggleDisplay, Expected) =>
      if (has_expected && !agree) {
        Self;
      } else {
        Dynamic;
      }
    | (ToggleDisplay, Self) => Dynamic
    | (ToggleDisplay, Dynamic) => if (has_expected) {Expected} else {Self}
    };
  };

  let placeholder = (_, _) => ProjectorCore.Shape.default;
  let error = (_, _): option(ProjectorBase.error) => None;

  let view = ({ model, info, local, view_typ, _ }: View.args(model, action)) =>
    View.{
      inline: div([]),
      offside:
        Some(
          div(
            ~attrs=[
              Attr.id(Id.cls(info.id)),
              Attr.tabindex(0),
              Attr.classes(["offside"]),
              Attr.on_double_click_js_of_ocaml(_ => local(ToggleDisplay)),
            ],
            switch (info.statics) {
            | None => [unavailable_view()]
            | Some(statics) =>
              let { glyph, description, content } =
                reading(~samples=samples_of(info), model, statics);
              [
                mode_view(~local, glyph, description),
                typ_view(content, view_typ, ~statics),
              ];
            },
          ),
        ),
      overlay: None,
      below: None,
      error: false,
    };
};

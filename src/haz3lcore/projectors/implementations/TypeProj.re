open Virtual_dom.Vdom;
open Node;
open ProjectorBase;
open Language;
open Util;

/* The type of what is written: not its elab syn type, which is settled on
   the expected type exactly where the two disagree. */
let self_ty = (info: Info.t): option(Typ.t) =>
  switch (info) {
  | InfoExp({ syn_ty, _ })
  | InfoPat({ syn_ty, _ }) => Some(syn_ty)
  | _ => None
  };

let readings = (statics: Info.t) =>
  switch (statics) {
  | InfoExp(e) => Some(TypeReadings.exp(e))
  | InfoPat(p) => Some(TypeReadings.pat(p))
  /* A probe can be put on a hole before its sort is known. */
  | _ => None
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

  /* If the inspector gives only one reading, both stored modes show
     it. An edit can leave either mode on the term. */
  let static_reading = (model: model, types: TypeReadings.types) => {
    let self = (own: TypeReadings.own) => ("⇒", "Self type", own);
    let plain = (typ): TypeReadings.own => {
      typ,
      of_constructor: false,
    };
    let expected = typ => ("⇐", "Expected type", plain(typ));
    switch (types) {
    | Self(own) => self(own)
    | Expected(ty) => expected(ty)
    /* The bundled font has no bidirectional double arrow (proj-type.css). */
    | Equal(ty) => ("↔", "Self type matches expected type", plain(ty))
    | Consistent(own, ana) =>
      Poly.equal(model, Expected) ? expected(ana) : self(own)
    | Inconsistent(syn, ana) =>
      Poly.equal(model, Expected) ? expected(ana) : self(plain(syn))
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

  let typ_view =
      (
        ~model,
        ~local,
        info: info,
        statics,
        readings: TypeReadings.t,
        view_typ: View.typ,
      ) => {
    let (glyph, description, own) = static_reading(model, readings.types);
    let from_statics = () =>
      view_typ(
        ~ctx=readings.ctx,
        ~together=?TypeReadings.together(readings),
        ~of_constructor=own.of_constructor,
        own.typ,
      );
    let (glyph, description, cell) =
      switch (model) {
      | Self
      | Expected => (glyph, description, from_statics())
      | Dynamic =>
        let samples =
          Option.value_map(
            info.dynamics, ~default=[], ~f=(d: Dynamics.Info.t) =>
            d.samples
          );
        let cell =
          switch (
            DynamicTypInfer.dynamic_typ_of_samples(
              ~ctx=Info.ctx_of(statics),
              samples,
            )
          ) {
          /* Compare against the inferred instance even if the declaration is
             what shows. When nothing ran, keep the same names and links. */
          | Some(typ) =>
            view_typ(
              ~ctx=Info.typ_ctx_of(statics),
              ~against=?self_ty(statics),
              typ,
            )
          | None => from_statics()
          };
        ("⇓", "Dynamic type (from runtime values)", cell);
      };
    [
      mode_view(~local, glyph, description),
      div(~attrs=[Attr.classes(["type-cell"])], [cell]),
    ];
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

  /* Cycle over just the readings that the inspector distinguishes. */
  let update = (model, info: info, ToggleDisplay) =>
    switch (model, Option.bind(info.statics, ~f=readings)) {
    | (Dynamic, _) => Expected
    | (Expected, Some({ types: Consistent(_) | Inconsistent(_), _ })) => Self
    | (Expected, Some({ types: Self(_) | Expected(_) | Equal(_), _ }) | None)
    | (Self, _) => Dynamic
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
              switch (readings(statics)) {
              | Some(readings) =>
                typ_view(~model, ~local, info, statics, readings, view_typ)
              | None => [unavailable_view()]
              }
            },
          ),
        ),
      overlay: None,
      below: None,
      below_rows: None,
      error: false,
    };
};

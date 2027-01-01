open Virtual_dom.Vdom;
open Node;
open ProjectorBase;
open Language;
open Util;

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

let readings = (statics: Info.t) =>
  switch (statics) {
  | InfoExp(e) => Some(TypeReadings.exp(e))
  | InfoPat(p) => Some(TypeReadings.pat(p))
  /* A probe can be put on a hole before its sort is known. */
  | _ => None
  };

let analysable = (statics: option(Info.t)): bool =>
  Option.bind(statics, ~f=expected_ty) |> Option.is_some;

[@deriving (show({ with_path: false }), sexp, yojson)]
type side =
  | Expected
  | Self
  | Dynamic;

[@deriving (show({ with_path: false }), sexp, yojson)]
type probe = {
  side,
  pinned: bool,
  folds: list(TypFold.t),
};

let mk = (side: side): probe => {
  side,
  pinned: false,
  folds: [],
};

let to_side: side => option(Slicer.side) =
  fun
  | Expected => Some(Ana)
  | Self => Some(Syn)
  | Dynamic => None;

let of_side: Slicer.side => side =
  fun
  | Ana => Expected
  | Syn => Self;

let is_binder = (info: Info.t): bool =>
  switch (Info.cls_of(info)) {
  | Pat(Var | Wild | ApFunc) => true
  | _ => false
  };

let expects_nothing_of_its_own = (info: Info.t): bool =>
  switch (readings(info), expected_ty(info)) {
  | (Some({ types: Self(_), _ }), Some(ana)) =>
    Typ.is_syn_plus(ana) || Typ.is_unknown(Typ.strip_wrappers(ana))
  | _ => false
  };

let analysable = (statics: option(Info.t)): bool =>
  analysable(statics)
  && !Option.exists(statics, ~f=expects_nothing_of_its_own);

let sides = (statics: option(Info.t)): list(side) =>
  switch (analysable(statics), Option.exists(statics, ~f=is_binder)) {
  | (true, true) => [Expected, Dynamic]
  | (true, false) => [Expected, Self, Dynamic]
  | (false, _) => [Self, Dynamic]
  };

let effective = (statics: option(Info.t), s: side): side =>
  switch (s) {
  | Dynamic => Dynamic
  | Expected
  | Self =>
    let sides = sides(statics);
    List.mem(sides, s, ~equal=Poly.equal) ? s : List.hd_exn(sides);
  };

let distinct =
    (statics: option(Info.t), ps: list(probe)): list((int, probe)) =>
  List.mapi(ps, ~f=(i, p) => (i, p))
  |> List.fold(~init=[], ~f=(kept, (_, p: probe) as next) =>
       List.exists(kept, ~f=((_, q: probe)) =>
         Poly.equal(effective(statics, q.side), effective(statics, p.side))
       )
         ? kept : kept @ [next]
     );

let equal_side = (a: side, b: side): bool => Poly.equal(a, b);

module M = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type model = list(probe);

  let model_of_sexp = s =>
    try(model_of_sexp(s)) {
    | _ => [
        mk(
          try(side_of_sexp(s)) {
          | _ => Expected
          },
        ),
      ]
    };

  [@deriving (show({ with_path: false }), sexp, yojson)]
  type action =
    | ToggleDisplay(int)
    | TogglePin(int)
    | SetFolds(int, list(TypFold.t));

  let init = (any: Any.t): option(model) => {
    switch (any) {
    | Exp(_)
    | Pat(_)
    | Any () => Some([mk(Expected)]) /* Grout don't have sorts rn */
    | _ => None
    };
  };

  let elaborate_syntax = false;
  let focusable = Focusable.non;

  type content =
    | FromRuntime({
        dynamic: option(Typ.t),
        static: TypeReadings.own,
      })
    | OfTyp(TypeReadings.own);

  /* The arrow, its tooltip and the content are one decision, so one cascade
     settles all three and none can drift from the others. */
  type reading = {
    glyph: string,
    description: string,
    content,
  };

  let samples_of = (info: info): list(Sample.t) =>
    switch (info.dynamics) {
    | None => []
    | Some(dynamics: Dynamics.Info.t) => dynamics.samples
    };

  let self_reading = (statics: Info.t): TypeReadings.own => {
    let plain = (typ): TypeReadings.own => {
      typ,
      of_constructor: false,
    };
    switch (readings(statics)) {
    | Some({ types: Self(own) | Consistent(own, _), _ }) => own
    | Some({ types: Equal(typ) | Inconsistent(typ, _), _ }) => plain(typ)
    | Some({ types: Expected(_), _ })
    | None =>
      plain(
        self_ty(statics)
        |> Option.value(~default=Unknown(Internal) |> Typ.temp),
      )
    };
  };

  let expected_reading = (statics: Info.t): option(Typ.t) =>
    switch (readings(statics)) {
    | Some({
        types:
          Expected(typ) | Equal(typ) | Consistent(_, typ) |
          Inconsistent(_, typ),
        _,
      }) =>
      Some(typ)
    | Some({ types: Self(_), _ })
    | None => expected_ty(statics)
    };

  let reading =
      (~samples: list(Sample.t), model: side, statics: Info.t): reading => {
    let self = self_reading(statics);
    let of_self = () => {
      glyph: "⇒",
      description: "Self type",
      content: OfTyp(self),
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
            static: self,
          }),
      }
    | Self => of_self()
    | Expected =>
      switch (expected_reading(statics)) {
      | None => of_self()
      | Some(typ) => {
          glyph: "⇐",
          description: "Expected type",
          content:
            OfTyp({
              typ,
              of_constructor: false,
            }),
        }
      }
    };
  };

  let mode_view = (~toggle, glyph, description) =>
    div(
      ~attrs=[
        Attr.classes(["mode"]),
        Attr.title(description),
        Attr.on_click_js_of_ocaml(_ => toggle()),
        Attr.on_double_click_js_of_ocaml(_ => Effect.Stop_propagation),
      ],
      [text(glyph)],
    );

  let typ_view = (content, statics: Info.t, view_typ: View.typ): Node.t => {
    let from_statics = (own: TypeReadings.own) =>
      switch (readings(statics)) {
      | Some(readings) =>
        view_typ(
          ~ctx=readings.ctx,
          ~together=?TypeReadings.together(readings),
          ~of_constructor=own.of_constructor,
          own.typ,
        )
      | None => view_typ(~ctx=Info.typ_ctx_of(statics), own.typ)
      };
    let cell =
      switch (content) {
      /* Compare against the inferred instance even if the declaration is
         what shows. When nothing ran, keep the same names and links. */
      | FromRuntime({ dynamic: Some(typ), _ }) =>
        view_typ(
          ~ctx=Info.typ_ctx_of(statics),
          ~against=?self_ty(statics),
          typ,
        )
      | FromRuntime({ dynamic: None, static: own })
      | OfTyp(own) => from_statics(own)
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

  let at = (i: int, f: probe => probe, model: model): model =>
    List.mapi(model, ~f=(j, p) => j == i ? f(p) : p);

  let next_side = (statics: option(Info.t), side: side): side => {
    let all = sides(statics);
    let rest =
      List.drop_while(all, ~f=s => !Poly.equal(s, effective(statics, side)));
    switch (rest) {
    | [_, next, ..._] => next
    | _ => List.hd_exn(all)
    };
  };

  let update = (model, info, a: action) => {
    switch (a) {
    | ToggleDisplay(i) =>
      let flipped =
        at(
          i,
          p =>
            {
              ...p,
              side: next_side(info.statics, p.side),
              folds: [],
            },
          model,
        );
      let sides = List.map(flipped, ~f=p => p.side);
      List.contains_dup(sides, ~compare=Poly.compare) ? model : flipped;
    | TogglePin(i) =>
      at(
        i,
        p =>
          {
            ...p,
            pinned: !p.pinned,
          },
        model,
      )
    | SetFolds(i, folds) =>
      at(
        i,
        p =>
          {
            ...p,
            folds,
          },
        model,
      )
    };
  };

  let placeholder = (_, _) => ProjectorCore.Shape.default;
  let error = (_, _): option(ProjectorBase.error) => None;

  let pin_view = (~local, key: JointProbeMarks.key, i: int, p: probe): Node.t =>
    div(
      ~attrs=[
        Attr.classes(["pin-dot"] @ (p.pinned ? ["on"] : [])),
        Attr.title(
          p.pinned
            ? "pinned: part of the joint slice; click to unpin"
            : "unpinned: click to pin into the joint slice",
        ),
        Attr.on_pointerdown(_ => {
          JointProbeMarks.release^(p.pinned ? [key] : []);
          Effect.Many([Effect.Stop_propagation, local(TogglePin(i))]);
        }),
      ],
      [],
    );

  let remove_view = (key: option(JointProbeMarks.key), id: Id.t): Node.t =>
    div(
      ~attrs=[
        Attr.classes(["probe-x"]),
        Attr.title("remove this probe"),
        Attr.on_pointerdown(_ =>
          Effect.Many([
            Effect.Stop_propagation,
            switch (key) {
            | Some(k) => JointProbeMarks.remove^(k)
            | None => JointProbeMarks.remove_dynamic^(id)
            },
          ])
        ),
      ],
      [text("×")],
    );

  let probe_view =
      (~local, ~info: info, ~view_typ: View.typ, i: int, p: probe) => {
    let side = effective(info.statics, p.side);
    let key: option(JointProbeMarks.key) =
      to_side(side) |> Option.map(~f=s => (info.id, s));
    let look = Option.bind(key, ~f=JointProbeMarks.find);
    let hover = k =>
      switch (key) {
      | Some(_) =>
        JointProbeMarks.hover^(k);
        Effect.Ignore;
      | None => Effect.Ignore
      };
    let read =
      Option.map(info.statics, ~f=statics =>
        (statics, reading(~samples=samples_of(info), side, statics))
      );
    let cells =
      switch (read) {
      | None => [unavailable_view()]
      | Some((statics, { glyph, description, content })) =>
        let sliced =
          switch (key, content) {
          | (Some((_, probed) as k), OfTyp(own)) when !own.of_constructor =>
            let typ =
              (
                switch (probed) {
                | Slicer.Syn => self_ty(statics)
                | Ana => expected_ty(statics)
                }
              )
              |> Option.value(~default=own.typ);
            let read = readings(statics);
            JointProbeMarks.render^(
              k,
              {
                typ: own.typ,
                ctx:
                  Option.value_map(
                    read, ~default=Info.typ_ctx_of(statics), ~f=r =>
                    r.ctx
                  ),
                together: Option.bind(read, ~f=TypeReadings.together),
                of_constructor: own.of_constructor,
              },
              typ,
              p.folds,
              folds =>
              local(SetFolds(i, folds))
            );
          | _ => None
          };
        [
          mode_view(
            ~toggle=() => local(ToggleDisplay(i)),
            glyph,
            description,
          ),
          switch (sliced) {
          | Some(node) =>
            div(~attrs=[Attr.classes(["type-cell"])], [node])
          | None => typ_view(content, statics, view_typ)
          },
        ];
      };
    let pin = Option.to_list(key) |> List.map(~f=pin_view(~local, _, i, p));
    let remove = [remove_view(key, info.id)];
    div(
      ~attrs=[
        Attr.classes(
          ["statics-probe"]
          @ (
            switch (to_side(side)) {
            | Some(Syn) => ["probe-syn"]
            | Some(Ana) => ["probe-ana"]
            | None => []
            }
          )
          @ (p.pinned ? ["probe-pinned"] : ["probe-unpinned"])
          @ (
            switch (look) {
            | Some({ hovered: true, _ }) => ["probe-hovered"]
            | _ => []
            }
          )
          @ (
            switch (look) {
            | Some({ influenced: true, _ }) => ["joint-influenced"]
            | _ => []
            }
          ),
        ),
        Attr.on_mouseenter(_ => hover(key)),
        Attr.on_mouseleave(_ => hover(None)),
      ],
      cells @ pin @ remove,
    );
  };

  let view = ({ model, info, local, view_typ, _ }: View.args(model, action)) =>
    View.{
      inline: div([]),
      offside:
        Some(
          div(
            ~attrs=[
              Attr.id(Id.cls(info.id)),
              Attr.tabindex(0),
              Attr.classes(["offside", "statics-probes"]),
            ],
            distinct(info.statics, model)
            |> List.map(~f=((i, p)) =>
                 probe_view(~local, ~info, ~view_typ, i, p)
               ),
          ),
        ),
      overlay: None,
      below: None,
      error: false,
    };
};

let decode = (model: string): list(probe) =>
  try(model |> Sexplib.Sexp.of_string |> M.model_of_sexp) {
  | _ => [mk(Expected)]
  };

let encode = (ps: list(probe)): string =>
  ps |> M.sexp_of_model |> Sexplib.Sexp.to_string;

let offside_cols = (model: string, statics: option(Info.t)): int =>
  decode(model)
  |> List.fold(~init=0, ~f=(acc, p: probe) =>
       acc
       + 4
       + (
         (
           switch (effective(statics, p.side), statics) {
           | (Expected, Some(info)) => expected_ty(info)
           | (_, Some(info)) => self_ty(info)
           | (_, None) => None
           }
         )
         |> Option.value(~default=Typ.fresh(Unknown(Internal)))
         |> Typ.pretty_print
         |> String.length
       )
     );

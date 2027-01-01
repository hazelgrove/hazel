/* A clickable type with folds, drawn as read-only code: plain or alt click picks a source, right click opens its menu, ctrl click runs the fold cycle. */

open Poly;
open Js_of_ocaml;
open Virtual_dom.Vdom;
open Node;
open Language;

type path = list(int);

type click = {
  at: path,
  ctrl: bool,
  alt: bool,
};

type look = {
  tint: path => option(string),
  demand: option(TypSlice.t),
};

let plain = {
  tint: _ => None,
  demand: None,
};

type part = {
  at: path,
  fold: bool,
};

let fold_token = "\xe2\x8b\xb1";

let rec same_shape = (a: Typ.t, b: Typ.t): bool => {
  let a = Typ.strip_wrappers(a);
  let b = Typ.strip_wrappers(b);
  let names = t => List.map(TypGap.entries(t), ~f=TypGap.entry_name);
  Typ.cls_of_term(a.term) == Typ.cls_of_term(b.term)
  && names(a) == names(b)
  && List.equal(same_shape, TypGap.children(a), TypGap.children(b));
};

let as_written = (~shown: Typ.t, typ: Typ.t): (path, Typ.t) =>
  if (same_shape(shown, typ)) {
    ([], shown);
  } else {
    switch (ImplicitQuantification.split_implicit_poly(typ)) {
    | Some((_, body)) when same_shape(shown, body) => ([0], shown)
    | _ => ([], typ)
    };
  };

let placed =
    (~folds: list(TypFold.t), ~from: path, typ: Typ.t)
    : (Typ.t, Id.Map.t(part)) => {
  let parts = ref(Id.Map.empty);
  let fresh = (~fold=false, at: path, n: int): list(Id.t) => {
    let ids = List.init(n, ~f=_ => Id.mk());
    parts :=
      List.fold(ids, ~init=parts^, ~f=(acc, id) =>
        Id.Map.set(
          acc,
          ~key=id,
          ~data={
            at,
            fold,
          },
        )
      );
    ids;
  };
  let own = (~fold=false, at: path, ty: Typ.t): Typ.t => {
    ...ty,
    annotation: {
      ...ty.annotation,
      ids: fresh(~fold, at, max(1, Haz3lcore.PadIds.necessary_ids(ty))),
    },
  };
  let folded = (at: path): Typ.t =>
    own(~fold=true, at, Typ.temp(Var(TyVar.of_written(fold_token))));
  let all_own = (at: path, ty: Typ.t): Typ.t =>
    Typ.map_term(~f_typ=(continue, t) => continue(own(at, t)), ty);
  let own_label = (at: path, label: Label.t): Label.t => {
    ...label,
    annotation: {
      ...label.annotation,
      ids: fresh(at, 1),
    },
  };
  let rec go = (p: path, ty: Typ.t): Typ.t => {
    let ty = Typ.strip_wrappers(ty);
    switch (TypFold.at(folds, p)) {
    | Some({ kind: Gone, _ }) => folded(p)
    | fold =>
      let child = (c: int, t: Typ.t): Typ.t =>
        fold != None ? folded(p @ [c]) : go(p @ [c], t);
      let rebuilt = (term: Typ.term): Typ.t => {
        ...ty,
        term,
      };
      switch (ty.term) {
      | Prod(entries) =>
        let entry = (i, entry: TypGap.entry): TypGap.entry => {
          let value = child(2 * i + 1, TupleEntry.value(entry));
          switch (entry) {
          | Unlabeled(_) => Unlabeled(value)
          | Labeled(eq, label, _) =>
            let at = p @ [2 * i];
            Labeled(
              {
                ...eq,
                ids: fresh(at, max(1, List.length(eq.ids))),
              },
              own_label(at, label),
              value,
            );
          };
        };
        own(p, rebuilt(Prod(List.mapi(entries, ~f=entry))));
      | TypParamAp(head, arg) =>
        own(p, rebuilt(TypParamAp(all_own(p, head), child(1, arg))))
      | ProdProjection(item, label) =>
        own(
          p,
          rebuilt(ProdProjection(child(0, item), own_label(p, label))),
        )
      | Sum(variants) =>
        let variant = (i, v: ConstructorMap.variant(Typ.t)) =>
          switch (v) {
          | Variant(name, ann, payload) =>
            ConstructorMap.Variant(
              name,
              {
                ...ann,
                ids: fresh(p, Option.is_some(payload) ? 2 : 1),
              },
              Option.map(payload, ~f=child(2 * i + 1)),
            )
          | BadEntry(_) => v
          };
        own(p, rebuilt(Sum(List.mapi(variants, ~f=variant))));
      | _ => own(p, TypGap.rebuild(ty, child))
      };
    };
  };
  let is_folded =
    switch (TypFold.at(folds, [])) {
    | Some({ kind: Gone, _ }) => true
    | _ => false
    };
  let typ = is_folded ? folded([]) : go(from, typ);
  (typ, parts^);
};

let view =
    (
      ~globals: Globals.t,
      ~shown_as as
        { typ: shown, ctx, together, of_constructor }: Haz3lcore.JointProbeMarks.shown_as,
      ~look: look=plain,
      ~on_click: click => Ui_effect.t(unit),
      ~on_menu: (path, float, float) => Ui_effect.t(unit),
      ~folds: list(TypFold.t),
      typ: Typ.t,
    )
    : Node.t => {
  let (from, typ) = as_written(~shown, typ);
  let (typ, parts) = placed(~folds, ~from, typ);
  let demanded =
    Option.map(look.demand, ~f=TypSlice.paths) |> Option.value(~default=[]);
  let shapes = (id: Id.t): list(list(string)) =>
    switch (Id.Map.find(parts, id)) {
    | None => []
    | Some({ fold: true, _ }) => [["st-fold"]]
    | Some({ at, _ }) =>
      switch (look.tint(at)) {
      | Some(tint) => [["st-source", "pick-" ++ tint]]
      | None => []
      }
    };
  let slice =
    Id.Map.fold(
      parts,
      ~init=Id.Set.empty,
      ~f=(~key as id, ~data as { at, fold }, slice) =>
      !fold && List.mem(demanded, at, ~equal=Poly.equal)
        ? Id.Set.add(slice, id) : slice
    );
  let decorate = (id: Id.t, _: option(Id.t)): option(list(Attr.t)) =>
    Id.Map.find(parts, id)
    |> Option.map(~f=({ at, _ }) =>
         [
           Attr.classes(["st-atom"]),
           Attr.on_pointerdown(_ => Effect.Stop_propagation),
           Attr.on_mousedown_js_of_ocaml(evt => {
             Dom.preventDefault(evt);
             Effect.Stop_propagation;
           }),
           Attr.on_click_js_of_ocaml(evt => {
             Dom.preventDefault(evt);
             Effect.Many([
               Effect.Stop_propagation,
               on_click({
                 at,
                 ctrl:
                   Js.to_bool(evt##.ctrlKey) || Js.to_bool(evt##.metaKey),
                 alt: Js.to_bool(evt##.altKey),
               }),
             ]);
           }),
           Attr.on_contextmenu_js_of_ocaml(evt => {
             Dom.preventDefault(evt);
             Effect.Many([
               Effect.Stop_propagation,
               on_menu(
                 at,
                 Js.to_float(evt##.clientX),
                 Js.to_float(evt##.clientY),
               ),
             ]);
           }),
         ]
       );
  span(
    ~attrs=[Attr.classes(["slice-type"])],
    [
      CodeViewable.view_typ(
        ~globals,
        ~settings=CodeViewable.code_view_settings,
        ~ctx,
        ~together?,
        ~of_constructor,
        ~decorate,
        ~draw=
          (~classes as _=?, ~extras=?, ~globals, segment) =>
            CodeViewable.view_shaped(
              ~extras?,
              ~slice,
              ~shapes,
              ~globals,
              segment,
            ),
        typ,
      ),
    ],
  );
};

let draw_in_probes =
    (
      ~globals: Globals.t,
      ~held: list((Id.t, string)),
      ~pick: (JointLive.node, path) => Ui_effect.t(unit),
      ~menu: (JointLive.node, path, float, float) => Ui_effect.t(unit),
    )
    : unit =>
  Haz3lcore.JointProbeMarks.render :=
    (
      (k, shown_as, typ, folds, set_folds) => {
        let ty = JointSlicing.core_type(k, typ);
        let (demand, shown) = JointSlicing.probe_shape(ty, folds);
        Some(
          view(
            ~globals,
            ~shown_as,
            ~look={
              tint: JointSlicing.tint_of(ty, held),
              demand,
            },
            ~on_click=
              c =>
                c.ctrl
                  ? set_folds(TypFold.cycle(ty, folds, c.at))
                  : pick(k, c.at),
            ~on_menu=menu(k),
            ~folds=shown,
            ty,
          ),
        );
      }
    );

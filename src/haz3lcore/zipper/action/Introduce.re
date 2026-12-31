open Language;
open Poly;

/* The type whose form is introduced where an expression of type [ana] is
   expected. A `typfun` is written only for a `poly` that was: under an implicit
   one the form that the user means is that of its body. A pattern has no form
   under a `poly`, whoever wrote it. */
let introduced_type = (ctx: Ctx.t, ana: Typ.t): Typ.t =>
  snd(ImplicitQuantification.under_implicit_polys(ctx, ana));

/* Predicates for checking if a type can be introduced: [introduced_type] for
   an expression, the type's own head for a pattern.
   Used by ContextMenu to show/hide the Introduce action. */
let can_introduce_exp_type = (ty: Typ.t): bool =>
  switch (Typ.written_term(ty)) {
  | Arrow(_, _)
  | Prod(_)
  | List(_)
  | Poly(_, _)
  | Atom(String) => true
  | Sum([_]) => true /* Single-variant sum only */
  | _ => false
  };

let can_introduce_pat_type = (ty: Typ.t): bool =>
  switch (Typ.written_term(ty)) {
  | Prod(_) => true
  | Sum([_]) => true /* Single-variant sum only */
  | _ => false
  };

module type Introducable = {
  type t;
  let parse: Segment.t => t;
  let is_hole: t => bool;

  /**
 * Introduces a new term of the specified type.
 *
 * @param ty - The type of the term to be introduced.
 * @return An optional tuple containing:
 *   - The newly introduced term, which represents the expression to be introduced when the action is triggered on a hole of that type.
 *   - The `Id.t` which indicates the element the cursor should be on after the new term is introduced.
 *   - A boolean indicating whether the cursor should move one to the left after the term is generated.
       This is useful for cases where the cursor should be placed inside of an term like inside of an empty list or string.
 *   Returns `None` if the introduction fails, meaning there is no form for that type.
 */
  let introduce: Typ.t => option((t, Id.t, bool));
  let to_segment: (~settings: ExpToSegment.Settings.t, t, bool) => Segment.t;
};

module IntroducePat: Introducable with type t = Pat.t = {
  type t = Pat.t;
  let parse = selection =>
    MakeTerm.(pat(unsorted(Pat, Segment.skel(selection), selection)));
  let is_hole = (pat: Pat.t) => {
    switch (pat.term) {
    | EmptyHole => true
    | _ => false
    };
  };

  let introduce = (ty: Typ.t) =>
    (
      IdTagged.FreshGrammar.(
        Pat.(
          switch (Language.Typ.written_term(ty)) {
          | Prod([]) =>
            Some(
              tuple([]) |> (pat => (pat, List.hd_exn(pat.annotation.ids))),
            )
          /* holes under the product's labels, as for an expression */
          | Prod([t, ...ts]) =>
            let tuple_entry = (t: TupleEntry.t(TermBase.Typ.t)) => {
              let hole = empty_hole();
              (
                switch (TupleEntry.known_label_name(t)) {
                | Some(l) => labeled(l, hole)
                | None => Unlabeled(hole)
                },
                List.hd_exn(hole.annotation.ids),
              );
            };
            let (head_element, head_id) = tuple_entry(t);
            Some((
              tuple_entries([
                head_element,
                ...List.map(~f=t => t |> tuple_entry |> fst, ts),
              ]),
              head_id,
            ));
          | Sum([Variant(c, _, None)]) =>
            Some(
              constructor(c, None)
              |> (pat => (pat, List.hd_exn(pat.annotation.ids))),
            )
          | Sum([Variant(c, _, Some(_))]) =>
            Some(
              empty_hole()
              |> (
                pat => (
                  ap(constructor(c, None), pat),
                  List.hd_exn(pat.annotation.ids),
                )
              ),
            )

          | Sum(_)
          | Unknown(_)
          | Atom(_)
          | DrvQuoteTy(_)
          | Var(_)
          | List(_)
          | Arrow(_)
          | TypAbs(_)
          | TypParamAp(_)
          | TypTuple(_)
          | Deferral
          | Label(_)
          | Parens(_)
          | Projector(_)
          | Rec(_)
          | Poly(_)
          | Path(_)
          | ProdProjection(_)
          | ProdExtension(_)
          | Sig(_)
          | TypeMember(_) => None
          }
        )
      ):
        option((Pat.t, Id.t))
    )
    |> Option.map(~f=((a, b)) => (a, b, false));
  let to_segment = (~settings, pattern, already_parenthesized) =>
    ExpToSegment.any_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~already_paren=already_parenthesized,
      ~settings,
      Pat(pattern),
    );
};

module IntroduceExp: Introducable with type t = Exp.t = {
  type t = Exp.t;
  let parse = selection =>
    MakeTerm.(exp(unsorted(Exp, Segment.skel(selection), selection)));
  let is_hole = (exp: Exp.t) => {
    switch (exp.term) {
    | EmptyHole => true
    | _ => false
    };
  };
  let introduce = (ty: Typ.t) =>
    IdTagged.FreshGrammar.(
      Exp.(
        switch (Language.Typ.written_term(ty)) {
        | Arrow(_, _) =>
          let cursor_pat = Pat.empty_hole();
          Some((
            fn(cursor_pat, empty_hole(), None, None),
            List.hd_exn(cursor_pat.annotation.ids),
            false,
          ));
        | Prod([]) =>
          Some(
            tuple([])
            |> (exp => (exp, List.hd_exn(exp.annotation.ids), false)),
          )
        | Prod([t, ...ts]) =>
          let tuple_entry = (t: TupleEntry.t(TermBase.Typ.t)) => {
            let hole = empty_hole();
            (
              switch (TupleEntry.known_label_name(t)) {
              | Some(l) => labeled(l, hole)
              | None => Unlabeled(hole)
              },
              List.hd_exn(hole.annotation.ids),
            );
          };

          let (head_element, head_id) = tuple_entry(t);

          Some((
            tuple_entries([
              head_element,
              ...List.map(~f=t => t |> tuple_entry |> fst, ts),
            ]),
            head_id,
            false,
          ));
        | Sum([Variant(c, _, None)]) =>
          Some(
            constructor(c, None)
            |> (exp => (exp, List.hd_exn(exp.annotation.ids), false)),
          )
        | Sum([Variant(c, _, Some(_))]) =>
          Some(
            empty_hole()
            |> (
              exp => (
                ap(Forward, constructor(c, None), exp),
                List.hd_exn(exp.annotation.ids),
                false,
              )
            ),
          )
        | Poly(tpat, _) =>
          /* One binder for each of the type's, named as there, since a type
             application supplies them all at once. The caret goes to the
             first hole: a binder the type leaves unnamed, or the body. */
          let binders =
            List.map(Language.TPat.binders_of(tpat), ~f=binder =>
              switch (Language.TPat.tyvar_of_utpat(binder)) {
              | Some(name) => TPat.var(TyVar.written(name))
              | None => TPat.empty_hole()
              }
            );
          let body = empty_hole();
          let unnamed =
            List.find(binders, ~f=binder =>
              Option.is_none(Language.TPat.tyvar_of_utpat(binder))
            );
          let caret_id =
            switch (unnamed) {
            | Some(binder) => List.hd_exn(binder.annotation.ids)
            | None => List.hd_exn(body.annotation.ids)
            };
          let binder =
            switch (binders) {
            | [binder] => binder
            | []
            | [_, _, ..._] => TPat.tuple(binders)
            };
          Some((typ_fun(binder, body, None), caret_id, false));
        | List(_) =>
          Some(
            list_lit(~ty=Language.Typ.unsettled, [])
            |> (exp => (exp, List.hd_exn(exp.annotation.ids), true)),
          )
        | Atom(String) =>
          Some(
            string("")
            |> (exp => (exp, List.hd_exn(exp.annotation.ids), true)),
          )
        | Atom(Int | SInt | Nat | Float | Bool)
        | Sum(_)
        | Unknown(_)
        | DrvQuoteTy(_)
        | Var(_)
        | TypAbs(_)
        | TypParamAp(_)
        | TypTuple(_)
        | Deferral
        | Label(_)
        | Parens(_)
        | Projector(_)
        | Rec(_)
        | Path(_)
        | ProdProjection(_)
        | ProdExtension(_)
        | Sig(_)
        | TypeMember(_) => None
        }
      )
    )
    |> Option.map(~f=((a, b, c)) => (a, b, c));
  let to_segment = (~settings, expression, already_parenthesized) =>
    ExpToSegment.exp_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~already_paren=already_parenthesized,
      ~settings,
      expression,
    );
};

module Make =
       (I: Introducable)
       : {
         let introduce: (Zipper.t, Typ.t) => option(Zipper.t);
       } => {
  let rec move_right_until_id = (id: Id.t, z: Zipper.t): Zipper.t =>
    ZipperBase.MapPiece.left_sib_has_id(z, id)
      ? z
      : (
        switch (Zipper.move(Right, z)) {
        | None => z
        | Some(z) => move_right_until_id(id, z)
        }
      );

  let already_parenthesized = (z: Zipper.t) => {
    let sibs = Siblings.trim_secondary(ZipperBase.sibs_with_sel(z));
    let parent = Ancestors.parent(z.relatives.ancestors);
    Option.value_map(parent, ~default=false, ~f=(a: Ancestor.t) =>
      Form.has_label_of(a.form, Parens)
    )
    && sibs
    |> (((l, r)) => l @ r)
    |> List.length(_) == 1;
  };

  let add_segment_to_zipper = (move_left, id, seg, z: Zipper.t) => {
    let owed =
      List.concat_map(z.selection.content, ~f=(p: Piece.t) =>
        switch (p) {
        | Grout(g) => List.map(Grout.owed_spaces(g), ~f=Piece.secondary)
        | Tile(_)
        | Secondary(_)
        | Projector(_) => []
        }
      );
    let seg = owed @ seg;
    /* Keep existing spacing except where the two tokens would lex as
       one (infun, thenfun, funA). A parent delimiter counts too. */
    let (l, r) =
      Zipper.generalized_neighbors({
        ...z,
        selection: Selection.empty,
      });
    let gap = (l, r) =>
      switch (
        Option.bind(l, ~f=SpaceNormalize.last_token),
        Option.bind(r, ~f=SpaceNormalize.first_token),
      ) {
      | (Some(a), Some(b)) when SpaceNormalize.joins(a, b) => [
          SpaceNormalize.space(),
        ]
      | _ => []
      };
    let seg = gap(l, List.hd(seg)) @ seg @ gap(List.last(seg), r);
    z
    |> Zipper.replace_selected(Left, seg)
    |> move_right_until_id(id, _)
    |> (move_left ? Util.OptUtil.replace(Move.local(ByChar, Left)) : Fn.id);
  };

  let introduce = (z: Zipper.t, ty: Typ.t) => {
    open Util.OptUtil.Syntax;
    let selection = z.selection.content;
    let selected_term = I.parse(selection);

    // This is to prevent replacing an pattern that is not an empty hole
    let* _ = I.is_hole(selected_term) ? Some() : None;

    let+ (term, id, move_left) = I.introduce(ty);

    let seg =
      I.to_segment(
        ~settings={
          secondary: AutoFormat,
          parenthesization: Defensive,
          label_format: QuoteWhenNecessary,
          inline: true,
          fold_case_clauses: false,
          project_tables: false,
          show_ascriptions: true,
          fold_fn_bodies: `NoFold,
          hide_fixpoints: false,
          show_filters: true,
          show_unknown_as_hole: true,
          use_literal_lexemes: true,
          hole_tiles: false,
          show_implicit_quantifiers: true,
          cut_types: false,
        },
        term,
        already_parenthesized(z),
      );

    add_segment_to_zipper(move_left, id, seg, z);
  };
};

let introduce = (ci: option(Info.t), z: Zipper.t) => {
  switch (ci) {
  | None => None
  | Some(
      InfoExp({
        cls: Exp(EmptyHole),
        message: Exp(Common(Ana(Consistent({ ana, _ })))),
        ctx,
        _,
      }),
    ) =>
    module IE = Make(IntroduceExp);
    IE.introduce(z, introduced_type(ctx, ana));

  | Some(
      InfoPat({
        cls: Pat(EmptyHole),
        message: Pat(Common(Ana(Consistent({ ana, _ })))),
        ctx,
        _,
      }),
    ) =>
    module IP = Make(IntroducePat);
    IP.introduce(z, MatchedTyp.head(ctx, ana));
  /* What is introduced follows from the type that is expected, and only a
     hole for an expression or a pattern has one. */
  | _ => None
  };
};

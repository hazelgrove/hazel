/* Folds for a type named by Naming in the scope of the whole. Ask the
   printer for the labels, declaration heads, one-line and atomic forms.
   A row break goes beside a separator, never through a token. */
open Language;
open ValueOutline;

let text = Printer.of_segment(~holes="?");
let slot = Typ.temp(Var(TyVar.of_written("…")));
let prefix = (~settings, item) => {
  let named = Sig.map_typ(_ => slot, item);
  TypToSegment.named_to_segment(~settings, Typ.fresh(Sig(Open([named]))))
  |> text
  |> String.chop_prefix_if_exists(~prefix="{")
  |> String.chop_suffix_if_exists(~suffix="}")
  |> String.strip
  |> String.chop_suffix(~suffix="…")
  |> Option.map(~f=s =>
       String.is_suffix(s, ~suffix=":")
         ? String.chop_suffix_exn(s, ~suffix=":") ++ " : " : s
     );
};

/* Ask the parenthesizer about just the exposed operator. A shared
   argument can be far larger than the visible rows. Tuples already have
   their own delimiters. */
let operand = (~settings: ExpToSegment.Settings.t, place, t: Typ.t) => {
  let outer =
    switch (t.term) {
    | Prod(_)
    | Parens(_) => slot
    | Arrow(_)
    | ProdExtension(_)
    | Poly(_)
    | Rec(_)
    | TypAbs(_) =>
      Abbreviate.small_type(~limit=16, t)
        ? t : TypWalk.map_parts(_ => slot, t)
    | Sum([_, ..._]) =>
      Abbreviate.small_type(~limit=16, t)
        ? t : Typ.temp(Sum([BadEntry(slot)]))
    | Unknown(Hole(MultiHole(_))) =>
      Abbreviate.small_type(~limit=16, t)
        ? t : Typ.temp(Unknown(Hole(MultiHole([Typ(slot), Typ(slot)]))))
    | TypTuple(_) =>
      Abbreviate.small_type(~limit=16, t)
        ? t : Typ.temp(TypTuple([slot, slot]))
    | Sum([])
    | Unknown(
        SynSwitch | Internal | Erased(_) | Hole(Invalid(_) | EmptyHole),
      )
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | TypParamAp(_)
    | Deferral
    | Label(_)
    | Projector(_)
    | ProdProjection(_)
    | Sig(_)
    | TypeMember(_)
    | Path(_) => Abbreviate.small_type(~limit=16, t) ? t : slot
    };
  let grouped =
    ExpToSegment.group_operand(
      ~parenthesization=settings.parenthesization,
      place,
      outer,
    );
  phys_equal(grouped, outer) ? t : Typ.fresh(Parens(t));
};

let fragment = (~compare=false, seg) =>
  leaf(
    ~segment=?compare ? Some(seg) : None,
    ~inline=_ => Some(text(Lazy.force(seg))),
    width => Lazy.force(seg) |> PrettySegment.prettify(~width),
  );

let rec make =
        (~compare, ~reveal, ~already_paren=false, ~settings, ~ctx, ty: Typ.t) => {
  let print = t =>
    TypToSegment.named_to_segment(~already_paren, ~settings, t);
  let child = (~ctx=ctx, ~already_paren=false, t) =>
    make(~compare, ~reveal, ~already_paren, ~settings, ~ctx, t);
  let visible = Id.Set.mem(reveal, Typ.rep_id(ty));
  let inline = limit =>
    !(compare && Typ.is_sig(ty)) && Abbreviate.small_type(~limit, ty)
      ? Some(text(print(ty))) : None;
  let atom = () =>
    leaf(~reveal=visible, ~inline, width =>
      print(ty) |> PrettySegment.prettify(~width)
    );
  let parts = (~noun=?, ~opener, ~closer, ~separator="", ~child, xs) =>
    group(
      ~reveal=visible,
      ~noun?,
      ~inline,
      ~opener,
      ~closer,
      ~separator,
      ~child,
      xs,
    );
  let one = t => ("", child(t));
  let enclosed = t => ("", child(~already_paren=true, t));
  let entry = (ctx, item: Sig.t) => {
    let whole = () => (
      "",
      fragment(
        ~compare,
        lazy(ExpToSegment.any_to_segment(~settings, ~ctx, Sig(item))),
      ),
    );
    switch (Sig.typ_of_item(item)) {
    | Some(t) when !Sig.has_unknown_type(item) =>
      switch (prefix(~settings, item)) {
      | Some(p) => (p, child(~ctx, t))
      | None => whole()
      }
    | Some(_)
    | None => whole()
    };
  };
  let component = (~single, it: TupleEntry.t(Typ.t)) => {
    let body = child(operand(~settings, Entry, TupleEntry.value(it)));
    switch (it) {
    | Unlabeled(_) => (single ? "_ = " : "", body)
    | Labeled(_, l, _) =>
      let seg = lazy(ExpToSegment.any_to_segment(~settings, ~ctx, Label(l)));
      let label = text(Lazy.force(seg)) ++ " = ";
      (label, compare ? with_label_segment(seg, " = ", body) : body);
    };
  };
  let variant = (v: ConstructorMap.variant(Typ.t)) =>
    switch (v) {
    | BadEntry(t) => one(operand(~settings, SumEntry, t))
    | Variant(name, ann, None) => (
        "",
        fragment(
          ~compare,
          lazy(
            print(
              IdTagged.mk_internal(
                ann.ids,
                Var(TyVar.of_written(name)): Typ.term,
              ),
            )
          ),
        ),
      )
    | Variant(name, _, Some(t)) =>
      let inline = limit =>
        Abbreviate.small_type(~limit, t)
          ? Some(
              text(print(Typ.fresh(Sum([v]))))
              |> String.chop_prefix_if_exists(~prefix="+")
              |> String.strip,
            )
          : None;
      (
        "",
        group(
          ~reveal=Id.Set.mem(reveal, Typ.rep_id(t)),
          ~inline=limit => compare ? None : inline(limit),
          ~opener=name ++ "(",
          ~closer=")",
          ~separator="",
          ~child=enclosed,
          [t],
        ),
      );
    };
  let node =
    switch (ty.term) {
    | Sig(s) when !List.is_empty(Sig.items(s)) =>
      group_by(
        ~reveal=visible,
        ~inline,
        ~opener="{",
        ~closer="}",
        ~separator=";",
        ~noun="member",
        ~children=items => Naming.in_signature(ctx, items, ~f=entry),
        Sig.items(s),
      )
    | Prod([_, ...rest] as xs) =>
      parts(
        ~opener=already_paren ? "" : "(",
        ~closer=already_paren ? "" : ")",
        ~separator=",",
        ~child=component(~single=List.is_empty(rest)),
        xs,
      )
    | Sum([_, ..._] as xs) =>
      /* TypToSegment pads one id per variant at PadIds.pad_typ_ids.
         Consequently a displayed sum always has its leading plus, even
         when the inferred type came with a single id. */
      parts(
        ~opener="+",
        ~closer="",
        ~separator=" +",
        ~noun="variant",
        ~child=variant,
        xs,
      )
    | Arrow(arg, result) =>
      let side = ((place, t)) => one(operand(~settings, place, t));
      parts(
        ~opener="",
        ~closer="",
        ~separator=" ->",
        ~child=side,
        [(ExpToSegment.Argument, arg), (Result, result)],
      );
    | List(t) => parts(~opener="[", ~closer="]", ~child=one, [t])
    | Parens(t) => parts(~opener="(", ~closer=")", ~child=enclosed, [t])
    | Sig(_)
    | Prod([])
    | Sum([])
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | TypAbs(_, _)
    | TypParamAp(_, _)
    | TypTuple(_)
    | Deferral
    | Label(_)
    | Projector(_, _)
    | Rec(_, _)
    | Poly(_, _)
    | ProdProjection(_, _)
    | ProdExtension(_, _)
    | TypeMember(_)
    | Path(_) =>
      switch (Naming.definition(ctx, ty)) {
      | None => atom()
      | Some(def) =>
        let name = text(print(ty));
        let ref_node =
          group(
            ~inline,
            ~reference=name,
            ~opener=name ++ " =",
            ~closer="",
            ~separator="",
            ~child=
              t =>
                (
                  "",
                  child(
                    Naming.called_applied(ctx, Lazy.force(t))
                    |> Typ.members_as_written,
                  ),
                ),
            [def],
          );
        compare ? with_segment(lazy(print(ty)), ref_node) : ref_node;
      }
    };
  already_paren
    ? compare ? with_segment(lazy(print(ty)), node) : node
    : from((ctx, ty), node);
};
let make = (~compare=false, ~reveal=Id.Set.empty, ~settings, ~ctx, ty) =>
  from(
    (ctx, ty),
    make(~compare, ~reveal, ~settings, ~ctx, Typ.members_as_written(ty)),
  );

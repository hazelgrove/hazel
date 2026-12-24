/* Ascription Transitions */
open Util.OptUtil.Syntax;

/*
 Handles the transition of type ascriptions.
 In the case of a stuck ascription, it will return None.

 Ascriptions should be propagated inside of expressions when consistent.
 e.g. [1, 2] : [Int] -> [1 : Int, 2 : Int]

 IMPORTANT: This module does NOT assume types are pre-normalized. Types in
 ascription nodes may be compact Var references (e.g., Var("HTML")) rather
 than expanded structural forms (e.g., Rec("HTML", Sum(47 ctrs))). All
 structural pattern matching on types must go through weak_head_normalize
 first. This design:
   1. Enables the Var-Var fast path in Typ.meet for post-eval statics
   2. Keeps eval output compact (better display, smaller serialization)
   3. Is the first step toward full type closures (Option B) where each
      type carries its own resolution context

 ID PRESERVATION FOR PROBES:
 When an ascription transition transforms an expression, we preserve the original
 expression's ID. This is critical for the probe system, which tracks expressions
 by ID in probe_map.

 The general principle: any case that returns Some(...) should preserve the ID of
 the expression being ascribed (`e` from the outer `Asc(e, t)` pattern). We do this
 either by returning `Some(e)` directly, or by using `IdTagged.fast_copy(DHExp.rep_id(e), ...)`
 when constructing a new expression structure.
 */

/* Builtin context for type resolution, set once at startup via set_ctx.
   Types in Asc nodes may be compact Var references (e.g., Var("HTML"))
   that need resolution for structural matching. This is a ref rather
   than a direct import to break a dependency cycle (Ascriptions →
   Builtins → ... → Unboxing → Ascriptions); it is set once at
   module-load time by Evaluator's top-level initializer and is
   constant afterwards — it contains only builtin type aliases. */
let ctx_ref: ref(Ctx.t) = ref(Ctx.empty);

/* A compact reference may also be a PATH into a builtin module, `Html.T`
   (the constructor annotations of the Html/Attr/Cmd/Sub modules). Resolving
   one walks the module's signature, so the result is memoized per path;
   the builtin context is constant after set_ctx, which clears the memo. */
let path_memo: Stdlib.Hashtbl.t((TyVar.t, string), Typ.t) =
  Stdlib.Hashtbl.create(16);

/* Whether a constructor's own type is consistent with the type it is
   ascribed, remembered by the two types' Merkle hashes (TypHash). A
   livelit's view builds a tree of Html nodes, each a constructor
   application ascribed Html.T, and each asked is_consistent of two copies
   of the whole Html sum type -- a full meet, every node, every step: 88% of
   a Polygons click in Firefox. The copies are fresh objects, so physical
   identity misses; their hashes do not. The builtin context is constant
   (set_ctx clears this), and is_consistent ignores an Unknown's provenance,
   as the hash does, so the answer depends only on the two hashes. */
let consistent_memo: Stdlib.Hashtbl.t((TypHash.t, TypHash.t), bool) =
  Stdlib.Hashtbl.create(64);
let consistent_by_hash = (a: Typ.t, b: Typ.t, compute: unit => bool): bool =>
  switch (TypHash.hash(a), TypHash.hash(b)) {
  | (Some(ha), Some(hb)) =>
    let key = (ha, hb);
    switch (Stdlib.Hashtbl.find_opt(consistent_memo, key)) {
    | Some(r) => r
    | None =>
      let r = compute();
      if (Stdlib.Hashtbl.length(consistent_memo) > 4096) {
        Stdlib.Hashtbl.reset(consistent_memo);
      };
      Stdlib.Hashtbl.replace(consistent_memo, key, r);
      r;
    };
  | _ => compute()
  };
/* Typ.unroll of a resolved type, remembered per type object. Every Html
   node a view builds is ascribed Html.T, which resolves (path_memo) to the
   same Rec over a sum of 47 constructors each time, and unrolling it
   substitutes through the whole sum: on the Scenes slide's woods, a sixth
   of the picture view's time was this one unrolling, done again for each
   node. Unrolling depends only on the type. */
let unroll_memo: Util.IdentityTable.t(Typ.t, option(Typ.t)) =
  Util.IdentityTable.create();
let unrolled = (t: Typ.t): option(Typ.t) =>
  switch (Util.IdentityTable.find_opt(unroll_memo, t)) {
  | Some(u) => u
  | None =>
    let u = Typ.unroll(t);
    Util.IdentityTable.replace(unroll_memo, t, u);
    u;
  };
/* Data values already found to have a type, by the type's hash. A push
   through a value that already has the type gives the value back, but it
   still walks all of it. A value is pushed through at every call of a
   function whose parameter is annotated (`fun x : T -> ...`), so one value
   given to several such functions is walked at each, and a recursive one
   over a list is given the list's tail each time, so the walks over one
   list add up to the square of its length. (A function annotated at its
   let, `let f : A -> B = fun x -> ...`, is not pushed through on its
   recursive calls.) Values are immutable, so once a walk gives a value
   back, that value has the type for good, and the next push through it is
   one lookup.

   Keyed by the value's term, which a variable lookup keeps when it copies
   the value's outer record (fast_copy). A list's tail is a new ListLit
   (Unboxing) around the same OCaml list cells, so a list is keyed by its
   cells, and when a list has the type, so has every tail of it. The
   builtin context is constant (set_ctx clears this), as for
   consistent_memo. */
let has_type: ref(Util.IdentityTable.t(Obj.t, list(TypHash.t))) =
  ref(Util.IdentityTable.create());
/* Only values with parts are remembered: an atom or a bare constructor
   is checked in one match, cheaper than a lookup, and remembering every
   number in a picture's points cost more than it saved in Firefox. */
let type_key = (d: DHExp.t): option(Obj.t) =>
  switch (DHExp.term_of(d)) {
  | ListLit([_, ..._] as ds) => Some(Obj.repr(ds))
  | ListLit([])
  | Atom(_)
  | Constructor(_) => None
  | term => Obj.is_block(Obj.repr(term)) ? Some(Obj.repr(term)) : None
  };
let known_to_have = (d: DHExp.t, t: Typ.t): bool =>
  switch (type_key(d), TypHash.hash(t)) {
  | (Some(k), Some(h)) =>
    switch (Util.IdentityTable.find_opt(has_type^, k)) {
    | Some(hs) => List.mem(hs, h, ~equal=Poly.equal)
    | None => false
    }
  | _ => false
  };
let remember_has = (key: Obj.t, h: TypHash.t): unit => {
  let hs =
    Util.IdentityTable.find_opt(has_type^, key) |> Option.value(~default=[]);
  if (!List.mem(hs, h, ~equal=Poly.equal)) {
    Util.IdentityTable.replace(has_type^, key, [h, ...hs]);
  };
};
/* After a recursive push of Asc(e, t): if it gave e back, e has t. */
let noted = (e: DHExp.t, t: Typ.t, r: option(DHExp.t)): option(DHExp.t) => {
  switch (r, TypHash.hash(t)) {
  | (Some(r'), Some(h)) when phys_equal(r', e) =>
    switch (DHExp.term_of(e)) {
    | ListLit([_, ..._] as ds) =>
      let rec tails = (l: list(DHExp.t)) =>
        switch (l) {
        | [] => ()
        | [_, ...tl] =>
          remember_has(Obj.repr(l), h);
          tails(tl);
        };
      tails(ds);
    | _ =>
      switch (type_key(e)) {
      | Some(k) => remember_has(k, h)
      | None => ()
      }
    }
  | _ => ()
  };
  r;
};
let set_ctx = (ctx: Ctx.t) => {
  ctx_ref := ctx;
  Stdlib.Hashtbl.reset(path_memo);
  Stdlib.Hashtbl.reset(consistent_memo);
  has_type := Util.IdentityTable.create();
};
let resolve = (ctx: Ctx.t, t: Typ.t): Typ.t =>
  switch (Typ.term_of(t)) {
  | ProdProjection({ term: Var(m), _ }, { term: Label(l), _ }) =>
    switch (Stdlib.Hashtbl.find_opt(path_memo, (m, l))) {
    | Some(r) => r
    | None =>
      let r = Typ.weak_head_normalize(ctx, t);
      Stdlib.Hashtbl.replace(path_memo, (m, l), r);
      r;
    }
  | _ => Typ.weak_head_normalize(ctx, t)
  };

/* Whether pushing an ascription through a list's or tuple's parts gave
   back the very same parts. Then the value already had the type -- plain
   data, well typed, no function to wrap -- and the push gives the value
   itself rather than a copy of it: the same objects, so what is kept by
   identity downstream (the view's call memo) still knows them. Only a
   recursive push can give a part back unchanged; a stepwise one wraps
   each part in a new ascription. */
let unchanged = (ds: list(DHExp.t), ds': list(DHExp.t)): bool =>
  List.for_all2_exn(ds, ds', ~f=(d, d') => phys_equal(d, d'));

/* Whether [ty_rec], resolved and unrolled, is consistent with [ty]. A
   self-loop has no unrolling and is consistent with nothing. */
let unrolled_consistent = (ctx: Ctx.t, ty_rec: Typ.t, ty: Typ.t): bool =>
  switch (Typ.unroll(Typ.weak_head_normalize(ctx, ty_rec))) {
  | Some(ty_rec) => Typ.is_consistent(ctx, ty_rec, ty)
  | None => false
  };

/* (#2873's review, bug 6) Whether a value the action builtins made, by its
   internal constructor (BuiltinsAct), is one of the Named type [name]: a
   cell is a Cell or a CellIn, an action a JS or an ST, an object's handle
   an Obj, an array's a Floats32In. Any other pairing is a failed cast, as
   for any other value under the wrong type. */
/* the constructors of a livelit's UpdateCmd (BuiltinsADT.update_cmd) */
let update_cmd_constructors = [
  "Pure",
  "Bind",
  "NewSplice",
  "SetSplice",
  "NewForeign",
  "SetForeign",
  "GetForeign",
];

let internal_fits = (c: string, name: string): bool =>
  switch (name) {
  | "Cell"
  | "CellIn" => String.equal(c, "%Cell")
  | "JS"
  | "ST" =>
    List.mem(
      ["%Pure", "%Bind", "%Get", "%Set", "%Each", "%Fields", "%New"],
      c,
      ~equal=String.equal,
    )
  | "Obj" => String.is_prefix(c, ~prefix="%obj:")
  | "Floats32In" => String.is_prefix(c, ~prefix="%arr:")
  | _ => false
  };

/* A recursive push through a value known to have the type gives it back
   without walking it (has_type). */
let rec transition = (~recursive=false, d: DHExp.t): option(DHExp.t) =>
  switch (DHExp.term_of(d)) {
  | Asc(e, t) when recursive && known_to_have(e, t) => Some(e)
  | Asc(e, t) when recursive => noted(e, t, step(~recursive, d))
  | _ => step(~recursive, d)
  }
and step = (~recursive: bool, d: DHExp.t): option(DHExp.t) => {
  let ctx = ctx_ref^;
  let recur = (d: DHExp.t): DHExp.t =>
    if (recursive) {
      transition(~recursive, d) |> Option.value(~default=d);
    } else {
      d;
    };
  switch (DHExp.term_of(d)) {
  | Asc(e, t) =>
    /* Resolve the type for structural matching. Types may be Var("HTML")
       which needs weak_head_normalize to get the structural form (Rec/Sum/Arrow).
       The ORIGINAL compact type `t` is preserved in newly created Asc nodes.
       A self-loop ascribes nothing, so the ascription is stuck. */
    let t_resolved = resolve(ctx, t);
    let* t_unrolled = unrolled(t_resolved);
    switch (DHExp.term_of(e), Typ.term_of(t_unrolled)) {
    // This is only necessary because sometimes we add two ascriptions and aren't marking it as a non-value
    | (Asc(e', t'), _) =>
      let* t_u = Typ.unroll(t);
      let* t' = Typ.unroll(t');
      let+ t = Typ.meet(ctx, t_u, t');
      recur(
        IdTagged.fast_copy(DHExp.rep_id(e), Asc(e', t) |> DHExp.fresh),
      );
    | (_, Parens(t)) =>
      /* An impossible case: types are normalized before they come to
         transitions. e as it is, not a fresh copy: its id is kept, as
         everywhere here, and an e that already has the type comes back
         as itself. */
      transition(~recursive, Asc(e, t) |> DHExp.fresh)
    | (Closure(ce, d), t) =>
      transition(~recursive, Asc(d, t |> Typ.fresh) |> DHExp.fresh)
      |> Option.map(~f=d => Closure(ce, d) |> DHExp.fresh)
    /* (Matthew and Cyrus, 12-24) JS(T) and a livelit's UpdateCmd(U) are
       consistent (Typ.meet): a JS computation (an internal constructor the
       action builtins made) passes a cast to UpdateCmd, and a command (an
       UpdateCmd constructor) a cast to JS, each as it is, for the livelit
       runner to walk */
    | (Ap(Forward, { term: Constructor(c, _), _ }, _), _)
    | (Constructor(c, _), _)
        when
          String.is_prefix(c, ~prefix="%")
          && Option.is_some(Typ.update_cmd_payload(t_resolved)) =>
      internal_fits(c, "JS") ? Some(e) : None
    | (Ap(Forward, { term: Constructor(c, _), _ }, _), Named("JS", _))
    | (Constructor(c, _), Named("JS", _))
        when List.mem(update_cmd_constructors, c, ~equal=String.equal) =>
      Some(e)
    | (Fun(p, body, closure_ty, name), Arrow(t1, t2)) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          IdTagged.FreshGrammar.(
            Exp.(fn(Pat.(asc(p, t1)), asc(body, t2), closure_ty, name))
          ),
        ),
      )
    | (TupLabel({ term: ExplicitNonlabel, _ }, inner), _) =>
      Some(recur(Asc(inner, t) |> DHExp.fresh))
    | (TupLabel(l, inner), TupLabel(_l2, inner_ty)) =>
      // TODO Figure out what to do if the labels don't match
      let inner' = recur(Asc(inner, inner_ty) |> DHExp.fresh);
      phys_equal(inner', inner)
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              TupLabel(l, inner') |> DHExp.fresh,
            ),
          );
    | (Module(items), Sig(s)) =>
      /* Sealing: keep the signature's type members, then the module's other
         type items a hole item in the signature lets it keep, then the
         signature's value members, in signature order, ascribing each to
         its declared type, and, when a hole item in the signature could
         declare them, the module's other value members as they are. A module still evaluating leaves the ascription stuck. A
         member the module lacks is a hole: statics allows that only when a
         hole item stands in for it. */
      let members =
        Typ.sig_members(s)
        |> List.filter_map(~f=(m: Sig.member) =>
             switch (m) {
             | Val(x, ty) => Some((x, ty))
             | TypeManifest(_)
             | TypeAbstract(_) => None
             }
           );
      /* A type item sealing drops, one shadowed by a later item of its name
         or one the signature neither declares nor lets a hole item keep, is
         replaced in later items by its definition, so the sealed module
         mentions no type it does not bind, and a member of the same name
         placed first cannot capture a mention. */
      let is_type_member = name =>
        List.exists(Typ.sig_members(s), ~f=(m: Sig.member) =>
          switch (m) {
          | TypeManifest(member, _)
          | TypeAbstract(member) => String.equal(member, name)
          | Val(_) => false
          }
        );
      let type_name = (item: Mod.t) =>
        switch (item.term) {
        | ModType({ term: Var(n), _ }, _) => Some(TyVar.written(n))
        | ModType(_)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_)
        | ModExp(_)
        | ModuleMod(_)
        | ModVal(_) => None
        };
      let kept_type = (i, name) =>
        !
          List.existsi(items, ~f=(j, later) =>
            j > i
            && Option.equal(String.equal, type_name(later), Some(name))
          )
        && (is_type_member(name) || Sig.has_hole_item(Sig.items(s)));
      let substituted = () =>
        List.foldi(
          items,
          ~init=([], []),
          ~f=(i, (items, dropped), item: Mod.t) => {
            let in_typ = ty =>
              List.fold(dropped, ~init=ty, ~f=(ty, (tp, def)) =>
                Typ.subst(def, tp, ty)
              );
            let in_exp = d =>
              List.fold(dropped, ~init=d, ~f=(d, (tp, def)) =>
                DHExp.ty_subst(~into_closures=true, def, tp, d)
              );
            switch (item.term) {
            | ModType(tp, ty) =>
              let def = in_typ(ty);
              let dropped =
                List.filter(dropped, ~f=((tp', _)) =>
                  !
                    Option.equal(
                      TyVar.equal,
                      TPat.tyvar_of_utpat(tp'),
                      TPat.tyvar_of_utpat(tp),
                    )
                );
              let dropped =
                switch (type_name(item)) {
                | Some(name) when !kept_type(i, name) => [
                    /* Mentions name the item by its site. */
                    (
                      TPat.rename(
                        Typ.named_at(
                          TyVar.of_written(name),
                          TPat.rep_id(tp),
                        ),
                        tp,
                      ),
                      def,
                    ),
                    ...dropped,
                  ]
                | Some(_)
                | None => dropped
                };
              (
                [
                  {
                    ...item,
                    term: (ModType(tp, def): TermBase.mod_term),
                  },
                  ...items,
                ],
                dropped,
              );
            | ModVal(x, d) => (
                [
                  {
                    ...item,
                    term: (ModVal(x, in_exp(d)): TermBase.mod_term),
                  },
                  ...items,
                ],
                dropped,
              )
            | Invalid(_)
            | EmptyHole
            | MultiHole(_)
            | ModLet(_)
            | ModExp(_)
            | ModuleMod(_) => ([item, ...items], dropped)
            };
          },
        )
        |> fst
        |> List.rev;
      /* Substitution keeps each item's kind, so whether the module is a
         value is read before it: a module still evaluating is not walked. */
      let picked =
        switch (Mod.value_bindings(items)) {
        | None => None
        | Some(_) =>
          let items = substituted();
          Mod.value_bindings(items)
          |> Option.map(~f=bindings => {
               let declared =
                 members
                 |> List.map(~f=((x, ty)) => {
                      let d =
                        switch (
                          Util.ListUtil.assoc_opt_by(
                            String.equal,
                            x,
                            bindings,
                          )
                        ) {
                        | Some(v) => recur(Asc(v, ty) |> DHExp.fresh)
                        | None => DHExp.fresh(EmptyHole)
                        };
                      Mod.fresh(ModVal(x, d));
                    });
               let undeclared =
                 Sig.has_hole_item(Sig.items(s))
                   ? bindings
                     |> List.filter(~f=((x, _)) =>
                          !
                            List.exists(
                              ~f=((y, _)) => String.equal(x, y),
                              members,
                            )
                        )
                     |> List.map(~f=((x, v)) => Mod.fresh(ModVal(x, v)))
                   : [];
               let type_members =
                 Typ.sig_members(s)
                 |> List.filter_map(~f=(m: Sig.member) =>
                      switch (m) {
                      | TypeManifest(name, ty) =>
                        Some(
                          Mod.fresh(
                            ModType(
                              TPat.fresh(Var(TyVar.of_written(name))),
                              ty,
                            ),
                          ),
                        )
                      /* an abstract member has no runtime content */
                      | TypeAbstract(_)
                      | Val(_) => None
                      }
                    );
               let extra_types =
                 List.filteri(items, ~f=(i, item) =>
                   switch (type_name(item)) {
                   | Some(name) =>
                     kept_type(i, name) && !is_type_member(name)
                   | None => false
                   }
                 );
               type_members @ extra_types @ declared @ undeclared;
             });
        };
      switch (picked) {
      | Some(items') =>
        Some(
          IdTagged.fast_copy(
            DHExp.rep_id(e),
            Module(items') |> DHExp.fresh,
          ),
        )
      | None => None
      };
    | (Tuple(es), Prod(tys)) when List.length(es) == List.length(tys) =>
      let es' =
        List.map2_exn(es, tys, ~f=(e, ty) =>
          recur(Asc(e, ty) |> DHExp.fresh)
        );
      unchanged(es, es')
        ? Some(e)
        : Some(
            IdTagged.fast_copy(DHExp.rep_id(e), Tuple(es') |> DHExp.fresh),
          );
    | (_, Unknown(_)) => Some(e)
    | (Atom(value), Atom(typ)) =>
      switch (value, typ) {
      | (Int(_), Int)
      | (String(_), String)
      | (Nat(_), Nat)
      | (Float(_), Float)
      | (SInt(_), SInt)
      | (Bool(_), Bool) => Some(e)
      | (Int(_), _)
      | (String(_), _)
      | (Nat(_), _)
      | (Float(_), _)
      | (SInt(_), _)
      | (Bool(_), _) => None
      }
    | (ListLit(ds), List(ty)) =>
      let ds' = List.map(~f=d => recur(Asc(d, ty) |> DHExp.fresh), ds);
      unchanged(ds, ds')
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              ListLit(ds') |> DHExp.fresh,
            ),
          );
    | (Cons(d1, d2), List(ty)) =>
      let d1' = recur(Asc(d1, ty) |> DHExp.fresh);
      let d2' = recur(Asc(d2, t) |> DHExp.fresh);
      phys_equal(d1', d1) && phys_equal(d2', d2)
        ? Some(e)
        : Some(
            IdTagged.fast_copy(
              DHExp.rep_id(e),
              Cons(d1', d2') |> DHExp.fresh,
            ),
          );
    | (TypFun(tp, body, name), Poly(_, t')) =>
      let new_ty: Typ.t =
        switch (TPat.tyvar_of_utpat(tp)) {
        | Some(tyvar) => Var(tyvar) |> Typ.temp
        | None => Unknown(Internal) |> Typ.temp
        };
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          TypFun(
            tp,
            recur(Asc(body, Typ.open_with(new_ty, t')) |> DHExp.fresh),
            name,
          )
          |> DHExp.fresh,
        ),
      );
    | (If(cond, e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          If(
            recur(cond),
            recur(Asc(e1, t) |> DHExp.fresh),
            recur(Asc(e2, t) |> DHExp.fresh),
          )
          |> DHExp.fresh,
        ),
      )
    | (Match(scrut, rules), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Match(
            scrut,
            List.map(
              ~f=((p, body)) => (p, Asc(body, t) |> DHExp.fresh),
              rules,
            ),
          )
          |> DHExp.fresh,
        ),
      )
    | (
        Ap(
          Forward,
          {
            term: Constructor(c, Some(Some({ term: Arrow(_, sumt), _ }))),
            _,
          } as con,
          payload,
        ),
        Sum(m) as sumt',
      )
        when
          consistent_by_hash(sumt, t, () =>
            unrolled_consistent(ctx, sumt, sumt' |> Typ.temp)
          ) =>
      let entry = ConstructorMap.get_entry(c, m);
      switch (entry) {
      | Some(Some(t')) =>
        let payload' = recur(Asc(payload, t') |> DHExp.fresh);
        phys_equal(payload', payload)
          ? Some(e)
          : Some(
              IdTagged.fast_copy(
                DHExp.rep_id(e),
                Ap(Forward, con, payload') |> DHExp.fresh,
              ),
            );
      | Some(None)
      | None => None
      };
    | (Constructor(_, Some(Some(ct))), t')
        /* by hash, keyed as for an applied constructor above (the
           constructor's type and the ascription's): every Html leaf a
           view builds asks this of the same two types. The constructor's
           own type may be a compact alias of a recursive builtin sum
           (Null : JSON): unrolled_consistent resolves it the way the
           ascription's type was, or the unrolled target never reads as
           consistent and the cast sticks */
        when
          consistent_by_hash(ct, t, () =>
            unrolled_consistent(ctx, ct, t' |> Typ.temp)
          ) =>
      Some(e)
    /* a cell or an action the builtins made (an internal constructor,
       %Cell, %Get, %Bind, ...) under Cell(T) or JS(T): the parameter is erased here, so it passes a cast
       between consistent ones as it is, but only under its own kind of
       Named type (internal_fits): a cell under JS(T) is stuck, a cast error */
    | (Ap(Forward, { term: Constructor(c, _), _ }, _), Named(name, _))
    | (Constructor(c, _), Named(name, _))
        when String.is_prefix(c, ~prefix="%") =>
      internal_fits(c, name) ? Some(e) : None
    | (ProofObject(e1), ProofOf(e2)) when Exp.fast_equal(e1, e2) =>
      Some(
        IdTagged.fast_copy(DHExp.rep_id(e), ProofObject(e1) |> DHExp.fresh),
      )
    | (Test(_), Prod([])) => Some(e)
    /* A quotation is a value of type Exp. */
    | (Quote(_), _)
        when
          Typ.is_consistent(
            ctx,
            t,
            Typ.temp(Var(TyVar.of_written("Exp")): Typ.term),
          ) =>
      Some(e)
    // These are non-value cases we're handling to process ascriptions as early as possible
    | (BinOp(bin_op, _, _), _) =>
      switch (Operators.semantics_of_bin_op(bin_op)) {
      | DefinedPoly(Equals | NotEquals)
          when Typ.is_consistent(ctx, t, Atom(Bool) |> Typ.temp) =>
        Some(e)
      | Defined(_, _, ty_out, _)
          when
            Typ.is_consistent(
              ctx,
              t,
              Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp,
            ) =>
        Some(e)
      | Undefined(_)
      | DefinedPoly(_)
      | Defined(_) => None
      }
    | (UnOp(un_op, _), _) =>
      switch (Operators.semantics_of_un_op(un_op)) {
      | Defined(_, ty_out, _)
          when
            Typ.is_consistent(
              ctx,
              t,
              Atom(Atom.cls_of_kind(ty_out)) |> Typ.temp,
            ) =>
        Some(e)
      | Undefined(_)
      | Defined(_) => None
      }
    | (ListConcat(d1, d2), List(_)) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          ListConcat(
            recur(Asc(d1, t) |> DHExp.fresh),
            recur(Asc(d2, t) |> DHExp.fresh),
          )
          |> DHExp.fresh,
        ),
      )
    | (Let(p, e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Let(p, e1, Asc(e2, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    /* A bind's type IS its body's type -- both are M(b) -- so an
       ascription on the whole pushes into the body, as Let's does. */
    | (Bind(p, e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Bind(p, e1, Asc(e2, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    | (Seq(e1, e2), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Seq(e1, Asc(e2, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    | (Parens(pe), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Parens(Asc(pe, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    | (Projector(data, pe), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Projector(data, Asc(pe, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    | (Splice(pe), _) =>
      Some(
        IdTagged.fast_copy(
          DHExp.rep_id(e),
          Splice(Asc(pe, t) |> DHExp.fresh) |> DHExp.fresh,
        ),
      )
    // We _could_ do this, but it would be a bit weird
    | (Use(_), _) // I'm scaredto do Use because the type-directed literals might make this look weird in the stepper
    | (BuiltinFun(_), _)
    | (FixF(_), _)
    | (TypAp(_), _)
    | (Filter(_), _)
    | (TyAlias(_), _)
    | (Theorem(_), _)
    | (Forall(_), _) => None
    // These are non-value cases we don't want to handle
    | (EmptyHole, _)
    | (DynamicErrorHole(_), _)
    | (Dot(_), _)
    | (Undefined, _)
    | (Invalid(_), _)
    | (MultiHole(_), _)
    | (Label(_), _)
    | (ExplicitNonlabel, _)
    | (Var(_), _)
    | (Ap(_), _)
    | (DeferredAp(_), _)
    | (Deferral(_), _)
    | (LivelitName(_), _)
    | (TupleExtension(_, _), _)
    | (ListConcat(_), _) => None
    // These are handled above and must have the wrong type
    | (Atom(_), _)
    | (DrvQuote(_), _)
    | (ListLit(_), _)
    | (TupLabel(_), _)
    | (Tuple(_), _)
    | (Fun(_), _)
    | (TypFun(_), _)
    | (Test(_), _)
    | (Quote(_), _)
    | (Unquote(_), _)
    | (HintedTest(_), _)
    | (Cons(_), _)
    | (ProofObject(_), _)
    | (Constructor(_), _)
    | (Module(_), _)
    | (ModuleExp(_), _) => None
    };
  | _ => None
  };
};

let rec push_all = (d: DHExp.t): DHExp.t => {
  switch (transition(~recursive=true, d)) {
  | Some(d'') => push_all(d'')
  | None => d
  };
};

/* An ascription pushed all the way through a value. That builds a copy of
   the value, every list cell and tuple field, in a single step, so it is
   not even a step count, and a value crosses many typed boundaries. The
   woods' picture, given to view_box(pic : Picture) and to shape_nodes,
   was copied whole, 15,500 nodes, at each one. The copies were new
   objects, so the view's call memo put each in form again for its keys,
   three times a redraw.

   A value that comes back unchanged already had the type, and is
   remembered as having it (has_type), so it is walked once. */
let transition_multiple = push_all;

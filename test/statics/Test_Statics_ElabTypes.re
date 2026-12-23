/* What statics records as the type of an expression's elaboration
   (`elab_syn_ty`) is the type the elaboration has.

   STATEMENT. For each expression of a program, with a mark or without: the type
   that its elaboration has by what is in it, read where evaluation reads it,
   which knows no names, is the one recorded. If more was recorded, a value would
   go on under a type that it was never cast to.

   [type_of] below finds that type again. It takes nothing from statics but the
   elaborated term: the type a constructor carries, that of a cast, and those of
   variables from what they are bound to, as evaluation binds them. It expects
   nothing of a term, as statics does, so nothing can be read into it. */

open Language;

/* The type of a term; None where this does not say. */
type found = option(Typ.t);

/* What there is to say of a node: its type, or that its parts, of which it is to
   be one type, are of these. */
type said =
  | Type(Typ.t)
  | Types(list(Typ.t));

let unknown: Typ.t = Unknown(Internal) |> Typ.temp;
let temp = Typ.temp;

let head = (ty: Typ.t): Typ.term =>
  Typ.unroll(ty) |> Option.value(~default=ty) |> Typ.term_of;

/* Whether [a] says all that [b] does, and whether they say the same. */
let at_least = (a: Typ.t, b: Typ.t): bool =>
  Typ.is_more_precise(Ctx.empty, a, b);
let is_unknown = (ty: Typ.t): bool =>
  switch (ty.term) {
  | Unknown(_) => true
  | _ => false
  };
let agree = (a: Typ.t, b: Typ.t): bool => at_least(a, b) && at_least(b, a);

/* What the variables of a pattern are bound to, matched with a value of type
   [ty], as Ascriptions and PatternMatch do. */
let rec bound = (p: Pat.t, ty: found): list((Var.t, found)) =>
  switch (p.term) {
  | Var(x) => [(x, ty)]
  | Asc(p, ty) => bound(p, Some(ty))
  | Parens(p)
  | Projector(_, p) => bound(p, ty)
  | TupLabel(_, p) =>
    let inner =
      switch (Option.map(ty, ~f=Typ.term_of)) {
      | Some(TupLabel(_, ty)) => Some(ty)
      | _ => ty
      };
    bound(p, inner);
  | Tuple(ps) =>
    let tys =
      switch (Option.map(ty, ~f=head)) {
      | Some(Prod(tys)) when List.length(tys) == List.length(ps) =>
        List.map(tys, ~f=Option.some)
      | Some(Unknown(_)) => List.map(ps, ~f=_ => Some(unknown))
      | _ => List.map(ps, ~f=_ => None)
      };
    List.concat(List.map2_exn(ps, tys, ~f=bound));
  | ListLit(ps) => List.concat_map(ps, ~f=bound(_, element(ty)))
  | Cons(p1, p2) => bound(p1, element(ty)) @ bound(p2, ty)
  | Ap(fn, p) =>
    let payload =
      switch (Option.map(ty, ~f=head), Pat.ctr_name(fn)) {
      | (Some(Sum(entries)), Some(c)) =>
        Option.join(ConstructorMap.get_entry(c, entries))
      | (Some(Unknown(_)), _) => Some(unknown)
      | _ => None
      };
    bound(p, payload);
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | ExplicitNonlabel
  | Atom(_)
  | Constructor(_)
  | Label(_) => []
  }
and element = (ty: found): found =>
  switch (Option.map(ty, ~f=head)) {
  | Some(List(ty)) => Some(ty)
  | Some(Unknown(_)) => Some(unknown)
  | _ => None
  };

/* The type that the argument of a function is cast to by its pattern. */
let rec cast_by = (p: Pat.t): Typ.t =>
  switch (p.term) {
  | Asc(_, ty) => ty
  | Parens(p)
  | Projector(_, p) => cast_by(p)
  | TupLabel({ term: Label(l), _ }, p) =>
    TupLabel(Label(l) |> temp, cast_by(p)) |> temp
  | Tuple(ps) => Prod(List.map(ps, ~f=cast_by)) |> temp
  | _ => unknown
  };

/* [at]: told of each node and its type. */
let rec type_of =
        (~at: (Exp.t, said) => unit, env: list((Var.t, found)), e: Exp.t)
        : found => {
  open Util.OptUtil.Syntax;
  let go = type_of(~at, env);
  /* The one type of all of these. */
  let one = (tys: list(found)): found =>
    switch (Option.all(tys)) {
    | None
    | Some([]) => None
    | Some([ty, ...tys]) =>
      if (List.for_all(tys, ~f=agree(ty))) {
        Some(ty);
      } else {
        at(e, Types([ty, ...tys]));
        None;
      }
    };
  let ty: found =
    switch (e.term) {
    | Atom(c) => Some(Atom(Atom.cls_of_t(c)) |> temp)
    | EmptyHole
    | Undefined => Some(unknown)
    | Var(x) => Option.join(List.Assoc.find(env, x, ~equal=String.equal))
    | Constructor(_, Some(Some(ty))) => Some(ty)
    | Asc(e, ty) =>
      ignore(go(e));
      Some(ty);
    | Parens(e)
    | Projector(_, e) => go(e)
    | Tuple(es) =>
      let+ tys = Option.all(List.map(es, ~f=go));
      Prod(tys) |> temp;
    | TupLabel(l, e) =>
      let* ty = go(e);
      switch (l.term) {
      | Label(name) => Some(TupLabel(Label(name) |> temp, ty) |> temp)
      | _ => None
      };
    /* It carries the type its elements were cast to. */
    | ListLit((es, ty)) =>
      let ty = Option.value(ty, ~default=unknown);
      let+ ty = one([Some(ty), ...List.map(es, ~f=go)]);
      List(ty) |> temp;
    | Cons(e1, e2) =>
      let hd = go(e1);
      let tl = go(e2);
      let list = Option.map(hd, ~f=ty => List(ty) |> temp);
      one([list, tl]);
    | ListConcat(e1, e2) =>
      let ty1 = go(e1);
      let ty2 = go(e2);
      one([ty1, ty2]);
    | If(e0, e1, e2) =>
      ignore(go(e0));
      let ty1 = go(e1);
      let ty2 = go(e2);
      one([ty1, ty2]);
    | Match(scrut, rules) =>
      let scrut = go(scrut);
      List.map(rules, ~f=((p, e)) =>
        type_of(~at, bound(p, scrut) @ env, e)
      )
      |> one;
    | Let(p, def, body) =>
      let def = go(def);
      type_of(~at, bound(p, def) @ env, body);
    | FixF(p, def, _) =>
      /* It is bound to itself, by a pattern that has its type written. */
      let written =
        switch (Pat.strip_wrappers(p).term) {
        | Asc(_, ty) => Some(ty)
        | _ => None
        };
      type_of(~at, bound(p, written) @ env, def);
    /* It says what its parameter is, and has to cast its argument to that if
       it takes something of it. */
    | Fun(p, _, Some(ty), _)
        when !List.is_empty(Pat.bindings(p)) && !at_least(cast_by(p), ty) =>
      at(e, Types([cast_by(p), ty]));
      None;
    | Fun(p, body, Some(ty), _) =>
      let+ out = type_of(~at, bound(p, Some(ty)) @ env, body);
      Arrow(ty, out) |> temp;
    | TypFun(tp, body, _) =>
      let+ ty = go(body);
      Poly(tp, ty) |> temp;
    | TypAp(fn, arg) =>
      let* fn = go(fn);
      switch (head(fn)) {
      | Poly(tp, body) => Some(Typ.subst(arg, tp, body))
      | Unknown(_) => Some(unknown)
      | _ => None
      };
    | Ap(_, fn, arg) =>
      let arg_ty = go(arg);
      let* fn_ty = go(fn);
      switch (head(fn_ty)) {
      /* What the parameter is taken to be. It can be more, but not where
         the callee may be a constructor: a list in the argument carries the type
         of its elements. */
      | Arrow(ty_in, out) =>
        switch (arg_ty) {
        | Some(ty)
            when
              !(
                Option.is_none(Typ.get_sum_constructors(Ctx.empty, out))
                || is_unknown(ty_in)
                  ? at_least(ty, ty_in) : agree(ty, ty_in)
              ) =>
          at(e, Types([ty, ty_in]))
        | Some(_)
        | None => ()
        };
        Some(out);
      | Unknown(_) => Some(unknown)
      | _ => None
      };
    | Seq(e1, e2) =>
      ignore(go(e1));
      go(e2);
    | BinOp(op, e1, e2) =>
      ignore(go(e1));
      ignore(go(e2));
      switch (Operators.semantics_of_bin_op(op)) {
      | Defined(_, _, out, _) => Some(Atom(Atom.cls_of_kind(out)) |> temp)
      | DefinedPoly(_) => Some(Atom(Bool) |> temp)
      | Undefined(_) => None
      };
    | UnOp(op, e) =>
      ignore(go(e));
      switch (Operators.semantics_of_un_op(op)) {
      | Defined(_, out, _) => Some(Atom(Atom.cls_of_kind(out)) |> temp)
      | Undefined(_) => None
      };
    | Test(e)
    | HintedTest(e, _) =>
      ignore(go(e));
      Some(Prod([]) |> temp);
    | Closure(_, e)
    | Filter(_, e) => go(e)
    | _ => None
    };
  Option.iter(ty, ~f=ty => at(e, Type(ty)));
  ty;
};

let text = (e: Exp.t): string =>
  Haz3lcore.ExpToSegment.(
    exp_to_segment(
      ~settings={
        ...
          Settings.of_core(
            ~inline=true,
            ~fold_fn_bodies=`NoFold,
            CoreSettings.off,
          ),
        show_ascriptions: true,
      },
      e,
    )
  )
  |> EditingPrelude.print_seg;

/* The expressions of a program whose elaboration does not have the type that
   statics recorded, as text; without [exactly], or more. */
let differing =
    (~exactly=true, info_map: Statics.Map.t, elab: Exp.t): list(string) => {
  let said = Hashtbl.create((module Id));
  /* What is said first of a node is of its parts. */
  let at = (e, says) =>
    ignore(
      Hashtbl.add(said, ~key=Exp.rep_id(e), ~data=says): [
                                                           | `Duplicate
                                                           | `Ok
                                                         ],
    );
  let builtins =
    List.filter_map(
      Builtins.ctx_init(Some(Operators.default_mode)).entries,
      ~f=
        fun
        /* What some give depends on more of the arguments than their type. */
        | Ctx.VarEntry({ name, custom_statics: Some(_), _ }) =>
          Some((name, None))
        | VarEntry({ name, typ, custom_statics: None, _ }) =>
          Some((name, Some(Typ.normalize(Builtins.ctx_init(None), typ))))
        | ConstructorEntry(_)
        | TVarEntry(_)
        | LivelitEntry(_) => None,
    );
  ignore(type_of(~at, builtins, elab): found);
  let differences = ref([]);
  Id.Map.iter(
    ~f=
      fun
      | Info.InfoExp({ elab_term, elab_syn_ty, ctx, _ }) => {
          let recorded = Typ.normalize(ctx, elab_syn_ty);
          let differ = types =>
            differences :=
              [
                Printf.sprintf(
                  "%s\n  is of type %s\n  and statics says %s",
                  text(elab_term),
                  List.map(types, ~f=Typ.pretty_print)
                  |> String.concat(~sep=" and "),
                  Typ.pretty_print(recorded),
                ),
                ...differences^,
              ];
          switch (Hashtbl.find(said, Exp.rep_id(elab_term))) {
          | None => ()
          | Some(Types(types)) => differ(types)
          | Some(Type(ty)) =>
            if (!(exactly ? agree(ty, recorded) : at_least(ty, recorded))) {
              differ([ty]);
            }
          };
        }
      | InfoDrv(_)
      | InfoPat(_)
      | InfoTyp(_)
      | InfoTPat(_)
      | InfoMod(_)
      | InfoSig(_)
      | InfoMPat(_)
      | Secondary(_) => (),
    info_map,
  );
  List.sort(differences^, ~compare=(a, b) =>
    Int.compare(String.length(a), String.length(b))
  );
};

/* The programs of the documentation have far more forms than those above. A
   member of a module with a type of its own can be recorded with less. */
let slides =
  Alcotest.(
    test_case(
      "the elaborations of the documentation have their types", `Quick, () =>
      List.iter(
        Docslides.Slides.all_slides,
        ~f=((name, slide: Haz3lcore.PersistentZipper.t)) => {
          let exp =
            Haz3lcore.Parser.to_term(slide.backup_text, ~root=Exp)
            |> Option.value_exn;
          let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
          check(
            list(string),
            name,
            [],
            differing(~exactly=false, info_map, elab),
          );
        },
      )
    )
  );

let tests = ("Statics.ElabTypes", [slides]);

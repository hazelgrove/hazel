/**
  Verification of a derivation step against a rule spec.

  Given a [RuleSpec.t] (produced by [RuleSpec.of_spec]) and a concrete
  conclusion/premises drawn from the user's derivation, [verify] returns a list
  of [failure]s describing why the step does not match, or the empty list if it
  checks. [go_spec] walks the spec and the syntax in lockstep, binding
  all occurrences of each spec-side variable; [go_test] then runs
  the rule's side-conditions (e.g. membership, equality) over those bindings.
 */
open Util;
open RuleSpec;

/* A [specced] is a spec term paired with the concrete term it was matched
   against during verification. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type specced = (Drv.Any.t, Drv.Any.t);

let show_linked = ((spec, syntax): specced): string =>
  sprintf(
    "[*%s*](%s)",
    switch (spec) {
    | Exp({ term: Var(s), _ })
    | Pat({ term: Var(s), _ })
    | Typ({ term: Var(s), _ })
    | TPat({ term: Var(s), _ }) => s
    | _ => "term"
    },
    syntax |> Drv.Any.rep_id |> Id.to_string,
  );

/* Side conditions read the first complete match for each variable,
   or an incomplete match if there is no complete one. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type map = [@opaque] String.Map.t(specced);

[@deriving (show({ with_path: false }), sexp, yojson)]
type failure =
  | Mismatch(int, int) // expected, actual
  | FailMatch(specced)
  | NotEqual(specced, specced)
  | FailUnbox(specced, Drv.Any.cls)
  | FailTest(map, test);

exception Unreachable;

/* Whether each of [ps] can have one of [qs] for itself that it fits: a
   matching in a bipartite graph, found by augmenting paths. */
let each_has_own = (~fits, ps, qs): bool => {
  let qs = Array.of_list(qs);
  let owner = Array.create(~len=Array.length(qs), None);
  /* Gives [p] a free one, or one whose owner can move to another. */
  let rec place = (tried, p) =>
    Array.existsi(qs, ~f=(i, q) =>
      !tried[i]
      && fits(p, q)
      && {
        tried[i] = true;
        let is_free =
          switch (owner[i]) {
          | None => true
          | Some(p') => place(tried, p')
          };
        if (is_free) {
          owner[i] = Some(p);
        };
        is_free;
      }
    );
  List.for_all(ps, ~f=p =>
    place(Array.create(~len=Array.length(qs), false), p)
  );
};

let is_complete = p => !DrvTerm.Any.contains_hole(Exp(p));
let distinct = (ctx: list(Drv.Exp.t)) =>
  List.fold(ctx, ~init=[], ~f=(ctx, p) =>
    Drv.Exp.mem_ctx(p, ctx) ? ctx : [p, ...ctx]
  );

/* Whether filling the holes can make two contexts equal as sets. Any number
   of hypotheses can be filled to be the same as one without holes in the
   other context. Each of the rest needs a partner of its own there. (If each
   side can be matched into the other, one matching does both.)

   A yes is always right. A no is right unless both contexts have hypotheses
   with holes; then two of one context might be filled to be the same as one
   with a hole in the other, as in [?, ?] and [?], and this says no. */
let fillable_ctx =
    (~added, ctx1: list(Drv.Exp.t), ctx2: list(Drv.Exp.t)): bool => {
  let fits = Drv.Exp.eq(~skip_hole=true);
  let (ctx1, ctx2) = (distinct(ctx1), distinct(ctx2));
  let fits_in = (ctx, ctx') => {
    let complete = List.filter(ctx', ~f=is_complete);
    ctx
    |> List.filter(~f=p => !List.exists(complete, ~f=fits(p)))
    |> each_has_own(~fits, _, ctx');
  };
  /* An outer assumption can disappear by taking a newly bound key.
     It remains available for matching a different key in the body.
     Only the new binding can supply a body entry at its own key. */
  let shadowed = (~skip_hole, p) =>
    List.exists(added, ~f=q => Drv.Exp.eq_key(~skip_hole, q, p));
  let required =
    List.filter(ctx2, ~f=p =>
      is_complete(p)
      || !shadowed(~skip_hole=true, p)
      || shadowed(~skip_hole=false, p)
    );
  List.for_all(ctx1, ~f=p =>
    !shadowed(~skip_hole=false, p) || List.exists(added, ~f=fits(p))
  )
  && fits_in(ctx1, ctx2)
  && fits_in(required, ctx1);
};

/* A slot represents one hypothesis of the common set. Record which
   contexts already supply it. A whole blank can supply any missing slot,
   but a structured hypothesis must agree with every member of its slot.
   When checking a context extension, [body] adds the body context, whose
   entries only cover slots that are not shadowed by [added]. */
let common_slots = (~body=?, contexts, required) => {
  let blank = p => DrvTerm.Any.is_hole(Exp(p));
  let body_idx = List.length(contexts);
  let shadowed = (~skip_hole, p) =>
    switch (body) {
    | None => false
    | Some((added, _, _, _)) =>
      List.exists(added, ~f=q => Drv.Exp.eq_key(~skip_hole, q, p))
    };
  let slot_shadowed = members =>
    List.exists(members, ~f=shadowed(~skip_hole=false));
  let slot_survives = members =>
    List.exists(members, ~f=p => !shadowed(~skip_hole=true, p));
  let (body_rem, body_optional, body_required) =
    switch (body) {
    | None => ([], [], [])
    | Some((_, rem, opt, req)) => (rem, opt, req)
    };
  let all_blanks =
    List.map(contexts, ~f=List.filter(~f=blank))
    @ (Option.is_some(body) ? [List.filter(body_rem, ~f=blank)] : []);
  let slots =
    List.map(
      required,
      ~f=p => {
        let present =
          List.filter_mapi(contexts, ~f=(i, ctx) =>
            Drv.Exp.mem_ctx(p, ctx) ? Some(i) : None
          );
        let present =
          Option.is_some(body)
          && !shadowed(~skip_hole=false, p)
          && Drv.Exp.mem_ctx(p, body_rem)
            ? [body_idx, ...present] : present;
        ([p], present);
      },
    );
  let body_partial =
    Option.is_some(body)
      ? List.filter_map(body_rem, ~f=p =>
          is_complete(p)
          || blank(p)
          || List.exists(body_optional, ~f=phys_equal(p))
            ? None : Some((body_idx, p))
        )
      : [];
  let partial =
    List.concat_mapi(contexts, ~f=(i, ctx) =>
      List.filter_map(ctx, ~f=p =>
        is_complete(p) || blank(p) ? None : Some((i, p))
      )
    )
    @ body_partial;
  let fits = (members, p) =>
    List.for_all(members, ~f=Drv.Exp.eq(~skip_hole=true, p));
  let can_join = (i, p, (members, seen)) =>
    fits(members, p)
    && (
      Int.equal(i, body_idx)
        ? !slot_shadowed(members)
        : !shadowed(~skip_hole=false, p)
          || !List.mem(seen, body_idx, ~equal=Int.equal)
    );
  /* A flexible entry might have taken the only slot another entry can
     fill. Before continuing, match the missing slots of each context
     to distinct remaining entries, including its whole blanks. */
  let covered = (slots, remaining) =>
    List.for_alli(
      all_blanks,
      ~f=(i, holes) => {
        let is_body = Int.equal(i, body_idx);
        let missing =
          List.filter_map(slots, ~f=((members, seen)) =>
            List.mem(seen, i, ~equal=Int.equal)
            || is_body
            && !slot_survives(members)
              ? None : Some(members)
          );
        List.length(missing) <= List.length(holes)
        || {
          let available =
            List.filter_map(remaining, ~f=((j, p)) =>
              Int.equal(i, j) ? Some(p) : None
            )
            @ (is_body ? body_optional : [])
            @ holes;
          List.length(missing) <= List.length(available)
          && each_has_own(~fits, missing, available);
        };
      },
    );
  let rec place = (slots, remaining) =>
    switch (remaining) {
    | [] => covered(slots, [])
    | [(i, p), ...rest] =>
      let rec choose = (before, after) =>
        switch (after) {
        | [] =>
          let room_in_outers =
            List.for_all(contexts, ~f=ctx =>
              List.length(slots) < List.length(ctx)
            );
          let room_in_body =
            switch (body) {
            | None => true
            | Some(_) =>
              !Int.equal(i, body_idx)
              && shadowed(~skip_hole=true, p)
              || List.count(slots, ~f=((members, seen)) =>
                   slot_survives(members)
                   || List.mem(seen, body_idx, ~equal=Int.equal)
                 )
              < List.length(body_rem)
            };
          room_in_outers
          && room_in_body
          && place([([p], [i]), ...slots], rest);
        | [(members, seen) as slot, ...others] =>
          can_join(i, p, slot)
          && place(
               [
                 ([p, ...members], [i, ...seen]),
                 ...List.rev_append(before, others),
               ],
               rest,
             )
          || choose([slot, ...before], others)
        };
      covered(slots, remaining) && choose([], slots);
    };
  /* The matching precheck already covers every required hypothesis.
     If the remaining entries can all duplicate one of them, no new
     slot is needed and there is no reason to enumerate assignments. */
  let (flexible, extra) =
    List.partition_tf(
      partial,
      ~f=((i, p)) => {
        let target = Int.equal(i, body_idx) ? body_required : required;
        List.exists(target, ~f=Drv.Exp.eq(~skip_hole=true, p));
      },
    );
  /* Reserve space for entries that cannot fit any required hypothesis
     before trying permutations of those that can. */
  List.is_empty(extra) || place(slots, extra @ flexible);
};

/* Whether some shared filling of [outers] extends by [added] to [body]. */
let fillable_extension =
    (~added, outers: list(list(Drv.Exp.t)), body: list(Drv.Exp.t)): bool => {
  let fits = Drv.Exp.eq(~skip_hole=true);
  let blank = p => DrvTerm.Any.is_hole(Exp(p));
  let shadowed = (~skip_hole, p) =>
    List.exists(added, ~f=q => Drv.Exp.eq_key(~skip_hole, q, p));
  let body = distinct(body);
  let outers = List.map(outers, ~f=distinct);
  let (cat1, rest) = List.partition_tf(body, ~f=shadowed(~skip_hole=false));
  List.for_all(cat1, ~f=b => List.exists(added, ~f=fits(b)))
  && {
    let need_partner =
      List.filter(added, ~f=a => !List.exists(cat1, ~f=fits(a)));
    /* Each newly bound hypothesis without an explicit key in [body] must
       consume one distinct blank or blank-key entry from [rest]. */
    let rec consume = (need, pool) =>
      switch (need) {
      | [] => [pool]
      | [a, ...more] =>
        let rec pick = (~seen_blank=false, before, after) =>
          switch (after) {
          | [] => []
          | [b, ...tl] =>
            let is_b = blank(b);
            let here =
              !(is_b && seen_blank) && fits(a, b)
                ? consume(more, List.rev_append(before, tl)) : [];
            here @ pick(~seen_blank=seen_blank || is_b, [b, ...before], tl);
          };
        pick([], pool);
      };
    let can_dup_added = b =>
      List.exists(added, ~f=a => is_complete(a) && fits(a, b))
      || List.exists(cat1, ~f=c => is_complete(c) && fits(c, b));
    let check_rem = body_rem => {
      let required =
        List.filter(body_rem, ~f=is_complete)
        @ List.concat_map(outers, ~f=List.filter(~f=is_complete))
        |> distinct;
      let body_required =
        List.filter(required, ~f=p => !shadowed(~skip_hole=true, p));
      let body_optional =
        List.filter(body_rem, ~f=b =>
          !is_complete(b) && !blank(b) && can_dup_added(b)
        );
      List.for_all(outers, ~f=each_has_own(~fits, required))
      && each_has_own(~fits, body_required, body_rem)
      && common_slots(
           ~body=(added, body_rem, body_optional, body_required),
           outers,
           required,
         );
    };
    List.exists(consume(need_partner, rest), ~f=check_rem);
  };
};

let concrete_contexts = (group: list(specced)) =>
  List.filter_map(
    group,
    ~f=
      fun
      | (_, Exp({ term: Ctx(ctx), _ })) as matched => Some((matched, ctx))
      /* Only concrete context lists constrain the available slots. */
      | _ => None,
  );

/* With three or more incomplete occurrences, different pairs can use
   the same blank for different hypotheses. Check the whole group. */
let conflicting_context = (group: list(specced)) =>
  switch (concrete_contexts(group)) {
  | [(matched, _), _, _, ..._] as contexts =>
    let contexts = List.map(contexts, ~f=snd);
    let required =
      List.concat_map(contexts, ~f=List.filter(~f=is_complete)) |> distinct;
    let fits = Drv.Exp.eq(~skip_hole=true);
    List.for_all(contexts, ~f=each_has_own(~fits, required))
    && common_slots(contexts, required)
      ? None : Some(FailMatch(matched));
  | []
  | [_]
  | [_, _] => None
  };

let agree_ctx = (~skip_hole, ~added, a, b) =>
  skip_hole ? fillable_ctx(~added, a, b) : Drv.Exp.eq_ctx(a, b);

/* Whether two occurrences of a spec-side variable matched the same thing. */
let agree = (~skip_hole, syntax: Drv.Any.t, syntax': Drv.Any.t): bool =>
  switch (syntax, syntax') {
  | (Exp({ term: Ctx(ctx), _ }), Exp({ term: Ctx(ctx'), _ })) =>
    agree_ctx(~skip_hole, ~added=[], ctx, ctx')
  | (Exp(_) | Pat(_) | Typ(_) | TPat(_), _) =>
    Drv.Any.eq(syntax, syntax', ~skip_hole)
  };

/* A blank can fit incompatible premises. Keep each incomplete match
   until a complete occurrence fixes the variable for the whole step. */
let incomplete = ((_, syntax)) => DrvTerm.Any.contains_hole(syntax);

type matches = String.Map.t(list(specced));

/* Walk a spec term and the concrete syntax in lockstep:
   - atomic specs (e.g. [Truth]) must match the syntax exactly;
   - spec-side [Var(name)]s are looked up in [matches] and either bound, or
     required to match their previous bindings (yielding [NotEqual] on a
     mismatch);
   - shape mismatches produce [FailMatch]. */
let rec go_spec
        : ((matches, list(failure)), specced) => (matches, list(failure)) =
        ((map, res) as info, (spec, syntax) as specced) => {
  let go_exp = (spec, syntax) =>
    go_spec(_, (Exp(spec), Exp(syntax)): specced);
  let go_pat = (spec, syntax) =>
    go_spec(_, (Pat(spec), Pat(syntax)): specced);
  let go_typ = (spec, syntax) =>
    go_spec(_, (Typ(spec), Typ(syntax)): specced);
  let go_tpat = (spec, syntax) =>
    go_spec(_, (TPat(spec), TPat(syntax)): specced);
  let failunbox = (map, [FailMatch(specced), ...res]);
  let register = s => {
    let previous = Map.find_multi(map, s);
    let res =
      List.fold(previous, ~init=res, ~f=(res, (_, other) as prior) =>
        agree(~skip_hole=false, syntax, other)
          ? res : [NotEqual(specced, prior), ...res]
      );
    let map =
      switch (previous) {
      | [first, ..._] when !incomplete(first) => map
      | _ when List.is_empty(previous) || incomplete(specced) =>
        Map.add_multi(map, ~key=s, ~data=specced)
      | _ => Map.set(map, ~key=s, ~data=[specced])
      };
    (map, res);
  };
  switch (spec, syntax) {
  | (Exp(spec), Exp(syntax)) =>
    switch (Drv.Exp.term_of(spec), Drv.Exp.term_of(syntax)) {
    | (Hole(_), _) => raise(Unreachable)
    | (Quote(_), _) => raise(Unreachable)
    | (Var(s), _) => register(s)
    | (Parens(_), _) => raise(Unreachable)
    | (Tuple(_), _) => raise(Unreachable)
    | (Val(sa), Val(a)) => info |> go_exp(sa, a)
    | (Val(_), _) => failunbox
    | (Eval(sa, sb), Eval(a, b)) => info |> go_exp(sa, a) |> go_exp(sb, b)
    | (Eval(_), _) => failunbox
    | (Entail(sa, sb), Entail(a, b)) =>
      info |> go_exp(sa, a) |> go_exp(sb, b)
    | (Entail(_), _) => failunbox
    | (Consistent(sa, sb), Consistent(a, b)) =>
      info |> go_typ(sa, a) |> go_typ(sb, b)
    | (Consistent(_), _) => failunbox
    | (MatchedArrow(sa, sb), MatchedArrow(a, b)) =>
      info |> go_typ(sa, a) |> go_typ(sb, b)
    | (MatchedArrow(_), _) => failunbox
    | (MatchedProd(sa, sb), MatchedProd(a, b)) =>
      info |> go_typ(sa, a) |> go_typ(sb, b)
    | (MatchedProd(_), _) => failunbox
    | (MatchedSum(sa, sb), MatchedSum(a, b)) =>
      info |> go_typ(sa, a) |> go_typ(sb, b)
    | (MatchedSum(_), _) => failunbox
    | (Ctx(_), _) => raise(Unreachable)
    | (Cons(_), _) => raise(Unreachable)
    | (Concat(_), _) => raise(Unreachable)
    | (Type(sa), Type(a)) => info |> go_typ(sa, a)
    | (Type(_), _) => failunbox
    | (HasType(sa, sb), HasType(a, b)) =>
      info |> go_exp(sa, a) |> go_typ(sb, b)
    | (HasType(_), _) => failunbox
    | (Syn(sa, sb), Syn(a, b)) => info |> go_exp(sa, a) |> go_typ(sb, b)
    | (Syn(_), _) => failunbox
    | (Ana(sa, sb), Ana(a, b)) => info |> go_exp(sa, a) |> go_typ(sb, b)
    | (Ana(_), _) => failunbox
    | (And(sa, sb), And(a, b)) => info |> go_exp(sa, a) |> go_exp(sb, b)
    | (And(_), _) => failunbox
    | (Or(sa, sb), Or(a, b)) => info |> go_exp(sa, a) |> go_exp(sb, b)
    | (Or(_), _) => failunbox
    | (Impl(sa, sb), Impl(a, b)) => info |> go_exp(sa, a) |> go_exp(sb, b)
    | (Impl(_), _) => failunbox
    | (Truth, Truth) => info
    | (Truth, _) => failunbox
    | (Falsity, Falsity) => info
    | (Falsity, _) => failunbox
    | (NumLit(_), _) => raise(Unreachable)
    | (Neg(sa), Neg(a)) => info |> go_exp(sa, a)
    | (Neg(_), _) => failunbox
    | (BinOp(sop, sa, sb), BinOp(op, a, b))
        when DrvGrammar.equal_op_bin(sop, op) =>
      info |> go_exp(sa, a) |> go_exp(sb, b)
    | (BinOp(_), _) => failunbox
    | (True, True) => info
    | (True, _) => failunbox
    | (False, False) => info
    | (False, _) => failunbox
    | (If(sa, sb, sc), If(a, b, c)) =>
      info |> go_exp(sa, a) |> go_exp(sb, b) |> go_exp(sc, c)
    | (If(_), _) => failunbox
    | (Let(sp, sa, sb), Let(p, a, b)) =>
      info |> go_pat(sp, p) |> go_exp(sa, a) |> go_exp(sb, b)
    | (Let(_), _) => failunbox
    | (Fix(sp, sa), Fix(p, a)) => info |> go_pat(sp, p) |> go_exp(sa, a)
    | (Fix(_), _) => failunbox
    | (Fun(sp, sa), Fun(p, a)) => info |> go_pat(sp, p) |> go_exp(sa, a)
    | (Fun(_), _) => failunbox
    | (Ap(sa, sb), Ap(a, b)) => info |> go_exp(sa, a) |> go_exp(sb, b)
    | (Ap(_), _) => failunbox
    | (Pair(sa, sb), Pair(a, b)) => info |> go_exp(sa, a) |> go_exp(sb, b)
    | (Pair(_), _) => failunbox
    | (Triv, Triv) => info
    | (Triv, _) => failunbox
    | (PrjL(sa), PrjL(a)) => info |> go_exp(sa, a)
    | (PrjL(_), _) => failunbox
    | (PrjR(sa), PrjR(a)) => info |> go_exp(sa, a)
    | (PrjR(_), _) => failunbox
    | (InjL(sa), InjL(a)) => info |> go_exp(sa, a)
    | (InjL(_), _) => failunbox
    | (InjR(sa), InjR(a)) => info |> go_exp(sa, a)
    | (InjR(_), _) => failunbox
    | (Case(sa, sb, sc, sd, se), Case(a, b, c, d, e)) =>
      info
      |> go_exp(sa, a)
      |> go_pat(sb, b)
      |> go_exp(sc, c)
      |> go_pat(sd, d)
      |> go_exp(se, e)
    | (Case(_), _) => failunbox
    | (Roll(sa), Roll(a)) => info |> go_exp(sa, a)
    | (Roll(_), _) => failunbox
    | (Unroll(sa), Unroll(a)) => info |> go_exp(sa, a)
    | (Unroll(_), _) => failunbox
    | (ExpHole, ExpHole) => info
    | (ExpHole, _) => failunbox
    }
  | (Exp(_), _) => raise(Unreachable)
  | (Pat(spec), Pat(syntax)) =>
    switch (Drv.Pat.term_of(spec), Drv.Pat.term_of(syntax)) {
    | (Hole(_), _) => raise(Unreachable)
    | (Quote(_), _) => raise(Unreachable)
    | (Var(s), _) => register(s)
    | (Parens(_), _) => raise(Unreachable)
    | (Cast(sp, sa), Cast(p, a)) => info |> go_pat(sp, p) |> go_typ(sa, a)
    | (Cast(_), _) => failunbox
    | (InjL(sp), InjL(p)) => info |> go_pat(sp, p)
    | (InjL(_), _) => failunbox
    | (InjR(sp), InjR(p)) => info |> go_pat(sp, p)
    | (InjR(_), _) => failunbox
    | (Pair(sp, sq), Pair(p, q)) => info |> go_pat(sp, p) |> go_pat(sq, q)
    | (Pair(_), _) => failunbox
    }
  | (Pat(_), _) => raise(Unreachable)
  | (Typ(spec), Typ(syntax)) =>
    switch (Drv.Typ.term_of(spec), Drv.Typ.term_of(syntax)) {
    | (Hole(_), _) => raise(Unreachable)
    | (Quote(_), _) => raise(Unreachable)
    | (Var(s), _) => register(s)
    | (Parens(_), _) => raise(Unreachable)
    | (Num, Num) => info
    | (Num, _) => failunbox
    | (Bool, Bool) => info
    | (Bool, _) => failunbox
    | (Arrow(sa, sb), Arrow(a, b)) =>
      info |> go_typ(sa, a) |> go_typ(sb, b)
    | (Arrow(_), _) => failunbox
    | (Prod(sa, sb), Prod(a, b)) => info |> go_typ(sa, a) |> go_typ(sb, b)
    | (Prod(_), _) => failunbox
    | (Unit, Unit) => info
    | (Unit, _) => failunbox
    | (Sum(sa, sb), Sum(a, b)) => info |> go_typ(sa, a) |> go_typ(sb, b)
    | (Sum(_), _) => failunbox
    | (Rec(sp, sa), Rec(p, a)) => info |> go_tpat(sp, p) |> go_typ(sa, a)
    | (Rec(_), _) => failunbox
    | (TypHole, TypHole) => info
    | (TypHole, _) => failunbox
    }
  | (Typ(_), _) => raise(Unreachable)
  | (TPat(spec), TPat(syntax)) =>
    switch (Drv.TPat.term_of(spec), Drv.TPat.term_of(syntax)) {
    | (Hole(_), _) => raise(Unreachable)
    | (Quote(_), _) => raise(Unreachable)
    | (Var(s), _) => register(s)
    }
  | (TPat(_), _) => raise(Unreachable)
  };
};

/* When checking an extension, a missing binder can shadow an existing
   key, coincide with a sibling binder or be fresh. Names outside those
   in the step and those already chosen are interchangeable. */
let binder_choices = (~matches=String.Map.empty, map: map, chosen) => {
  let in_match: specced => list(string) =
    fun
    | (_, Pat(p)) => Set.to_list(Drv.Pat.bound_vars(p))
    | (_, Exp({ term: Ctx(ctx), _ })) =>
      List.filter_map(ctx, ~f=(p: Drv.Exp.t) =>
        switch (p.term) {
        | HasType({ term: Var(x), _ }, _) => Some(x)
        /* A binder only adds a variable typing assumption, so no other
           key can coincide with it. */
        | _ => None
        }
      )
    /* Only the patterns and contexts in the extension constrain its keys. */
    | _ => [];
  let sources =
    Map.is_empty(matches) ? Map.data(map) : List.concat(Map.data(matches));
  let names =
    Map.data(chosen)
    @ List.concat_map(sources, ~f=in_match)
    |> List.dedup_and_sort(~compare=String.compare);
  [Var.free_name("x", names), ...names];
};

/* Evaluate a side-condition [test] against a binding [map] produced by
   [go_spec]. Returns [None] if the test passes, [Some(failure)] otherwise. */
let rec check_test =
        (
          ~matches=String.Map.empty,
          ~chosen=String.Map.empty,
          ~skip_hole,
          map: map,
          test: test,
        )
        : option(failure) => {
  exception MissingBinder(string);
  exception Failure(failure);
  let lookup = s => Map.find(map, s) |> OptUtil.get_or_raise(Unreachable);
  let exp_of_specced: specced => Drv.Exp.t =
    fun
    | (_, Exp(syntax)) => syntax
    | _ => raise(Unreachable);
  let pat_of_specced: specced => Drv.Pat.t =
    fun
    | (_, Pat(syntax)) => syntax
    | _ => raise(Unreachable);
  let typ_of_specced: specced => Drv.Typ.t =
    fun
    | (_, Typ(syntax)) => syntax
    | _ => raise(Unreachable);
  let tpat_of_specced: specced => Drv.TPat.t =
    fun
    | (_, TPat(syntax)) => syntax
    | _ => raise(Unreachable);
  /* Evaluation erases annotations. Typing rules either match the
     annotation explicitly or check it against the type of the binding. */
  let binder = (s, ~init, ~annotation) => {
    let (spec, _) as specced = lookup(s);
    let rec name = (p, acc) =>
      switch (Drv.Pat.term_of(p)) {
      | Var(x) => (x, acc)
      | Parens(p) => name(p, acc)
      | Cast(p, t) => name(p, annotation(acc, spec, t))
      | Hole(_) when skip_hole =>
        switch (Map.find(chosen, s)) {
        | Some(x) => (x, acc)
        | None => raise(MissingBinder(s))
        }
      | Hole(_)
      | Quote(_)
      | InjL(_)
      | InjR(_)
      | Pair(_) => raise(Failure(FailUnbox((spec, Pat(p)), Pat(Var))))
      };
    name(pat_of_specced(specced), init);
  };
  let rec go: type a. RuleFormula.t(a) => a = formula =>
    switch (formula.term) {
    | LookUpExp(s) => s |> lookup |> exp_of_specced
    | LookUpPat(s) => s |> lookup |> pat_of_specced
    | LookUpTyp(s) => s |> lookup |> typ_of_specced
    | LookUpTPat(s) => s |> lookup |> tpat_of_specced
    | UnboxCtx({ term: LookUpExp(s), _ }) =>
      let specced = lookup(s);
      switch (Drv.Exp.term_of(exp_of_specced(specced))) {
      | Ctx(syntax) => syntax
      | _ => raise(Failure(FailUnbox(specced, Exp(Ctx))))
      };
    | UnboxCtx(_) => raise(Unreachable)
    | UnboxNumLit({ term: LookUpExp(s), _ }) =>
      let specced = lookup(s);
      switch (Drv.Exp.term_of(exp_of_specced(specced))) {
      | NumLit(i) => i
      | Neg({ term: NumLit(i), _ }) => Bigint.neg(i)
      | _ => raise(Failure(FailUnbox(specced, Exp(NumLit))))
      };
    | UnboxNumLit(_) => raise(Unreachable)
    | UnboxExpVar({ term: LookUpExp(s), _ }) =>
      let specced = lookup(s);
      let rec f = e =>
        switch (Drv.Exp.term_of(e)) {
        | Var(s) => s
        | Parens(e) => f(e)
        | Hole(_)
        | Quote(_)
        | Tuple(_)
        | Val(_)
        | Eval(_)
        | Entail(_)
        | Consistent(_)
        | MatchedArrow(_)
        | MatchedProd(_)
        | MatchedSum(_)
        | Ctx(_)
        | Cons(_)
        | Concat(_)
        | Type(_)
        | HasType(_)
        | Syn(_)
        | Ana(_)
        | And(_)
        | Or(_)
        | Impl(_)
        | Truth
        | Falsity
        | NumLit(_)
        | Neg(_)
        | BinOp(_)
        | True
        | False
        | If(_)
        | Let(_)
        | Fix(_)
        | Fun(_)
        | Ap(_)
        | Pair(_)
        | Triv
        | PrjL(_)
        | PrjR(_)
        | InjL(_)
        | InjR(_)
        | Case(_)
        | Roll(_)
        | Unroll(_)
        | ExpHole => raise(Failure(FailUnbox(specced, Exp(Var))))
        };
      f(exp_of_specced(specced));
    | UnboxExpVar(_) => raise(Unreachable)
    | UnboxPatVar({ term: LookUpPat(s), _ }) =>
      fst(binder(s, ~init=(), ~annotation=(_, _, _) => ()))
    /* Listed because [Bigint.t] is abstract, so the compiler cannot tell
       that a number is never a pattern. */
    | UnboxPatVar({
        term: UnboxNumLit(_) | Neg(_) | Plus(_) | Minus(_) | Times(_),
        _,
      })
    | UnboxTPatVar({
        term: UnboxNumLit(_) | Neg(_) | Plus(_) | Minus(_) | Times(_),
        _,
      }) =>
      raise(Unreachable)
    | UnboxTypVar({ term: LookUpTyp(s), _ }) =>
      let specced = lookup(s);
      switch (Drv.Typ.term_of(typ_of_specced(specced))) {
      | Var(s) => s
      | _ => raise(Failure(FailUnbox(specced, Typ(Var))))
      };
    | UnboxTypVar(_) => raise(Unreachable)
    | UnboxTPatVar({ term: LookUpTPat(s), _ }) =>
      let specced = lookup(s);
      switch (Drv.TPat.term_of(tpat_of_specced(specced))) {
      | Var(s) => s
      | Hole(_)
      | Quote(_) => raise(Failure(FailUnbox(specced, TPat(Var))))
      };
    | ExpVar(s) => Var(go(s)) |> Drv.Exp.fresh
    | HasType(e, t) => HasType(go(e), go(t)) |> Drv.Exp.fresh
    | Binds(mode, { term: LookUpPat(x), _ }, { term: LookUpTyp(t), _ }) =>
      let expected = lookup(t);
      let typ = typ_of_specced(expected);
      let annotation = (typ, spec, ann) =>
        switch (mode) {
        | `Plain => raise(Failure(FailUnbox(lookup(x), Pat(Var))))
        | `Check =>
          if (!Drv.Typ.eq(ann, typ, ~skip_hole)) {
            raise(Failure(NotEqual((spec, Typ(ann)), expected)));
          };
          /* The annotation and the premise constrain the same binding.
             The body must agree with what is known in either one. */
          skip_hole ? Drv.Typ.fill(typ, ann) : typ;
        };
      let (x, typ) = binder(x, ~init=typ, ~annotation);
      HasType(Drv.Exp.fresh(Var(x)), typ) |> Drv.Exp.fresh;
    | Binds(_) => raise(Unreachable)
    | Type(t) => Type(go(t)) |> Drv.Exp.fresh
    | Fix(p, e) => Fix(go(p), go(e)) |> Drv.Exp.fresh
    | Subst(e, p, e') => Drv.Exp.subst(go(e), go(p), go(e'))
    | SubstPair((v1, v2), (x, y), e) =>
      Drv.Exp.subst_pair((go(v1), go(v2)), (go(x), go(y)), go(e))
    | Ctx(e) => Ctx(go(e)) |> Drv.Exp.fresh
    | Cons(_) =>
      let (ctx, _, _) = extension(formula);
      ctx;
    | Neg(e) => Bigint.neg(go(e))
    | Plus(e1, e2) => Bigint.(go(e1) + go(e2))
    | Minus(e1, e2) => Bigint.(go(e1) - go(e2))
    | Times(e1, e2) => Bigint.(go(e1) * go(e2))
    | TypVar(s) => Var(go(s)) |> Drv.Typ.fresh
    | Rec(t, a) => Rec(go(t), go(a)) |> Drv.Typ.fresh
    | Glb(a, b) => Drv.Typ.glb(go(a), go(b))
    | SubstTy(v, x, e) => Drv.Typ.subst(go(v), go(x), go(e))
    | Ignore(a) => go(a) |> (_ => true)
    | Gt(a, b) => Bigint.(go(a) > go(b))
    | Lt(a, b) => Bigint.(go(a) < go(b))
    | Eq(a, b) => Bigint.equal(go(a), go(b))
    | NotGt(a, b) => Bigint.(go(a) <= go(b))
    | NotLt(a, b) => Bigint.(go(a) >= go(b))
    | NotEq(a, b) => !Bigint.equal(go(a), go(b))
    | EqExp(a, b) => Drv.Exp.eq(go(a), go(b), ~skip_hole=false)
    | EqCtx(a, b) =>
      let (ctx, added, outers) = extension(b);
      let body = go(a);
      if (skip_hole) {
        switch (outers) {
        | [_, _, ..._] => fillable_extension(~added, outers, body)
        | []
        | [_] => fillable_ctx(~added, body, ctx)
        };
      } else {
        Drv.Exp.eq_ctx(body, ctx);
      };
    | EqTyp(a, b) => Drv.Typ.eq(go(a), go(b), ~skip_hole=false)
    | Mem(a, b) => Drv.Exp.mem_ctx(go(a), go(b))
    | Subset(a, b) => Drv.Exp.subset_ctx(go(a), go(b))
    }
  and extension
      : RuleFormula.t(RuleFormula.ctx_t) =>
        (RuleFormula.ctx_t, RuleFormula.ctx_t, list(RuleFormula.ctx_t)) =
      formula =>
    switch (formula.term) {
    | Cons(e, rest) =>
      let (ctx, added, outers) = extension(rest);
      let binding = go(e);
      (
        Drv.Exp.cons_ctx(ctx, binding),
        Drv.Exp.cons_ctx(added, binding),
        outers,
      );
    | UnboxCtx({ term: LookUpExp(s), _ }) =>
      let ctx = go(formula);
      let outers =
        Map.find_multi(matches, s) |> concrete_contexts |> List.map(~f=snd);
      (ctx, [], outers);
    | UnboxCtx(_) => (go(formula), [], [])
    | UnboxNumLit(_)
    | Neg(_)
    | Plus(_)
    | Minus(_)
    | Times(_) => raise(Unreachable)
    };
  try(go(test) ? None : Some(FailTest(map, test))) {
  | Failure(failure) => Some(failure)
  | MissingBinder(s) =>
    let possible = x =>
      check_test(
        ~matches,
        ~chosen=Map.set(chosen, ~key=s, ~data=x),
        ~skip_hole,
        map,
        test,
      )
      |> Option.is_none;
    List.exists(binder_choices(~matches, map, chosen), ~f=possible)
      ? None : Some(FailTest(map, test));
  };
};

/* A blank binder, annotation or outer context can interrupt EqCtx.
   Retry with blanks allowed against every outer occurrence, keeping the
   original location for the editor when a shared filling agrees. */
let go_test_with = (~matches=String.Map.empty, map, test: test) =>
  switch (check_test(~skip_hole=false, map, test), test.term) {
  | (
      (
        Some(NotEqual(_, _)) |
        Some(FailUnbox((_, Pat({ term: Hole(_), _ })), Pat(Var))) |
        Some(FailTest(_, _))
      ) as original,
      EqCtx({ term: UnboxCtx({ term: LookUpExp(body_sym), _ }), _ }, _),
    ) =>
    switch (check_test(~matches, ~skip_hole=true, map, test)) {
    | None => original
    | Some(FailTest(_, _)) =>
      /* FailTest carries only the representative [map], so
         [partial_correct_specced] cannot recheck multiple outer occurrences.
         When [map] alone looks fillable, report [FailMatch] on the body
         context so the step is rejected as wrong. */
      Option.is_none(check_test(~skip_hole=true, map, test))
        ? Some(FailMatch(Map.find_exn(map, body_sym)))
        : Some(FailTest(map, test))
    | Some(_) as failure => failure
    }
  | (
      (
        Some(NotEqual(_, _)) |
        Some(FailUnbox((_, Pat({ term: Hole(_), _ })), Pat(Var)))
      ) as mismatch,
      EqCtx(_),
    ) =>
    switch (check_test(~matches, ~skip_hole=true, map, test)) {
    | None => mismatch
    | Some(_) as failure => failure
    }
  /* No other result interrupted a context extension at a blank binder,
     annotation or incomplete context, so preserve the original outcome. */
  | (result, _) => result
  };

let go_test = (map, test: test) => go_test_with(map, test);

type res = list(failure);

/* If this failure corresponds to a "partially correct" outcome — i.e. the
   user's syntax contains a hole in the position we were trying to match —
   return the [specced] that locates the hole. Otherwise return [None]. */
let partial_correct_specced: failure => option(specced) =
  fun
  | FailMatch((_, syntax) as specced)
  | FailUnbox((_, syntax) as specced, _) =>
    DrvTerm.Any.is_hole(syntax) ? Some(specced) : None
  | NotEqual((_, syntax1) as specced1, (_, syntax2) as specced2) =>
    agree(~skip_hole=true, syntax1, syntax2)
      ? DrvTerm.Any.contains_hole(syntax1)
          ? Some(specced1) : Some(specced2)
      : None
  | FailTest(map, { term: EqCtx(_), _ } as test) =>
    /* Keep the actual hole for the editor, even when it occurs in an
       input to the computed context rather than in the body context. */
    RuleFormula.get_symbols(test)
    |> List.map(~f=Map.find_exn(map))
    |> List.find(~f=incomplete)
    |> Option.filter(~f=_ =>
         Option.is_none(check_test(~skip_hole=true, map, test))
       )
  | Mismatch(_, _)
  | FailTest(_, _) => None;

/* If every failure in [res] is "partially correct", return one of the hole
   [specced]s; otherwise [None]. Requires [res] to be non-empty. */
let all_partial_correct: res => option(specced) = res => {
  let ss = List.map(~f=partial_correct_specced, res);
  List.exists(~f=Option.is_none, ss) ? None : List.hd_exn(ss);
};

let verify: (t, (Drv.Exp.t, list(Drv.Exp.t))) => res =
    ({ concl, prems, tests }, (concl_syntax, prems_syntax)) => {
  let rec go_specs = (xs, ys, acc) =>
    switch (xs, ys) {
    | ([x, ...xs], [y, ...ys]) =>
      go_specs(xs, ys, go_spec(acc, (Exp(x), Exp(y))))
    | _ => acc
    };
  let (matches, res) =
    go_specs(
      [concl, ...prems],
      [concl_syntax, ...prems_syntax],
      (String.Map.empty, []),
    );
  let res =
    switch (List.find_map(Map.data(matches), ~f=conflicting_context)) {
    | Some(failure) => res @ [failure]
    | None => res
    };
  let (m, n) = (List.length(prems), List.length(prems_syntax));
  if (m != n) {
    res @ [Mismatch(m, n)];
  } else if (List.is_empty(tests)
             || !List.is_empty(res)
             && Option.is_none(all_partial_correct(res))) {
    res;
  } else {
    /* In an annotated rule the annotation and the premise can supply
       different parts of the binding type. They have already agreed
       modulo blanks. Keep the source id for the editor. */
    let representative = (group: list(specced)): specced => {
      let first = List.hd_exn(group);
      switch (first, List.tl_exn(group)) {
      | ((spec, Typ(t)), [_, ..._] as rest) =>
        let combined =
          List.fold(rest, ~init=t, ~f=(t, (_, syntax)) =>
            switch (syntax) {
            | Typ(other) => Drv.Typ.fill(t, other)
            | Exp(_)
            | Pat(_)
            | TPat(_) => raise(Unreachable)
            }
          );
        (
          spec,
          Typ({
            ...t,
            term: combined.term,
          }),
        );
      | ((_, Typ(_) | Exp(_) | Pat(_) | TPat(_)), _) => first
      };
    };
    let map = Map.map(matches, ~f=representative);
    /* A partial match need not block a side condition. Missing syntax can
       leave symbols unbound, and only EqCtx can compare incomplete inputs. */
    let ready = (test: test) =>
      List.is_empty(res)
      || List.for_all(RuleFormula.get_symbols(test), ~f=s =>
           Option.exists(Map.find(map, s), ~f=matched =>
             switch (test.term) {
             | EqCtx(_) => true
             | _ => !incomplete(matched)
             }
           )
         );
    let failures =
      List.filter_map(tests, ~f=test =>
        ready(test) ? go_test_with(~matches, map, test) : None
      );
    res @ List.rev(failures);
  };
};

/* Debug helper: print every rule's spec (premises, conclusion, test count)
   to stdout. Handy when adding or tweaking a rule. */
let __print_all_specs_and_tests = () => {
  Rule.all
  |> List.iter(~f=rule => {
       let Spec.{ concl, prems, tests } = of_spec(rule);
       List.iter(
         ~f=prem => print_endline("  " ++ Drv.Exp.show(prem)),
         prems,
       );
       List.iter(~f=_test => print_endline("  {Test} "), tests);
       print_endline(
         "——————————————————————["
         ++ Rule.show(rule)
         ++ "]\n  "
         ++ Drv.Exp.show(concl)
         ++ "\n",
       );
     });
};

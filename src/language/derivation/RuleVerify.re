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

/* Whether at least [List.length(ps) - blanks] of [ps] can each have one of
   [qs] for itself that it fits (leaving the rest for whole blanks): a maximum
   matching in a bipartite graph, found by augmenting paths. */
let each_has_own = (~fits, ~blanks=0, ps, qs): bool => {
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
  let rec go = (spare, ps) =>
    switch (ps) {
    | [] => true
    | [p, ...rest] =>
      if (place(Array.create(~len=Array.length(qs), false), p)) {
        go(spare, rest);
      } else if (spare > 0) {
        go(spare - 1, rest);
      } else {
        false;
      }
    };
  go(blanks, ps);
};

let is_complete = p => !DrvTerm.Any.contains_hole(Exp(p));

let shadowed = (~added, ~skip_hole, p) =>
  List.exists(added, ~f=q => Drv.Exp.eq_key(~skip_hole, q, p));

let is_keyed = (p: Drv.Exp.t): bool =>
  switch (p.term) {
  | HasType(k, _)
  | Syn(k, _)
  | Ana(k, _) => is_complete(k)
  /* Only typing-judgement hypotheses with a complete key are shadowed by
     key in cons_ctx; any other proposition is replaced only when equal. */
  | _ => false
  };

let key_shadowed_by = (a: Drv.Exp.t, p: Drv.Exp.t): bool =>
  switch (a.term, p.term) {
  | (HasType(k, _), HasType(e, _))
  | (Syn(k, _), Syn(e, _))
  | (Ana(k, _), Ana(e, _)) =>
    is_complete(k) && Drv.Exp.eq(~skip_hole=true, k, e)
  /* Only matching typing-judgement forms shadow by key. */
  | _ => false
  };

type slot_kind =
  | Surviving
  | Shadowed
  | Added({
      in_outer: bool,
      keyed: bool,
    });

type slot = {
  kind: slot_kind,
  members: list(Drv.Exp.t),
  seen: list(int),
};

let equal_slot_kind = (a, b) =>
  switch (a, b) {
  | (Surviving, Surviving)
  | (Shadowed, Shadowed) => true
  | (Added({ in_outer: o1, keyed: k1 }), Added({ in_outer: o2, keyed: k2 })) =>
    Bool.equal(o1, o2) && Bool.equal(k1, k2)
  | (Surviving | Shadowed | Added(_), _) => false
  };

let add_seen = (i: int, seen: list(int)): list(int) => {
  let rec go =
    fun
    | [] => [i]
    | [x, ...xs] as l =>
      if (Int.equal(i, x)) {
        l;
      } else if (i < x) {
        [i, ...l];
      } else {
        [x, ...go(xs)];
      };
  go(seen);
};

/* Whether one common set [S] fills every context in [outers], and (when
   [extension = Some((added, body))]) [extends(added, S)] fills [body].

   Every hypothesis of [S] or [extends(added, S)] occupies one slot:
   - [Surviving]: in [S] and not shadowed by [added] (required in every outer
     context and in [body]);
   - [Shadowed]: in [S] and key-shadowed by [added] (required in every outer
     context, absent from [body]);
   - [Added]: introduced by [added] (required in [body], and in every outer
     context if a non-keyed outer entry coincides with it). */
let common_slots = (~extension=?, outers: list(list(Drv.Exp.t))): bool => {
  let blank = p => DrvTerm.Any.is_hole(Exp(p));
  let fits = (members, p) =>
    List.for_all(members, ~f=Drv.Exp.eq(~skip_hole=true, p));
  let (added, body_opt) =
    switch (extension) {
    | None => ([], None)
    | Some((added, body)) => (added, Some(body))
    };
  let n_outers = List.length(outers);
  let body_idx = Option.map(body_opt, ~f=_ => n_outers);
  let is_body = i => Option.exists(body_idx, ~f=Int.equal(i));
  /* Split each context once into deduplicated complete entries, partial
     structured entries, and whole blanks. Duplicate partial entries stay
     distinct because they may be filled differently. */
  let classify = ctx =>
    List.fold(ctx, ~init=([], [], 0), ~f=((comp, part, blanks), p) =>
      if (blank(p)) {
        (comp, part, blanks + 1);
      } else if (is_complete(p)) {
        Drv.Exp.mem_ctx(p, comp)
          ? (comp, part, blanks) : ([p, ...comp], part, blanks);
      } else {
        (comp, [p, ...part], blanks);
      }
    );
  let outer_info = List.map(outers, ~f=classify);
  let body_info = Option.map(body_opt, ~f=classify);
  let size = ((comp, part, blanks)) =>
    List.length(comp) + List.length(part) + blanks;
  let outer_cap =
    List.map(outer_info, ~f=size)
    |> List.min_elt(~compare=Int.compare)
    |> Option.value(~default=0);
  let body_cap = Option.map(body_info, ~f=size);
  let all_blanks =
    List.map(outer_info, ~f=((_, _, b)) => b)
    @ Option.value_map(body_info, ~default=[], ~f=((_, _, b)) => [b]);
  let outer_blanks = List.map(outer_info, ~f=((_, _, b)) => b);
  let body_blanks =
    Option.value_map(body_info, ~default=0, ~f=((_, _, b)) => b);
  let required_in_outer = slot =>
    switch (slot.kind) {
    | Surviving
    | Shadowed
    | Added({ in_outer: true, _ }) => true
    | Added({ in_outer: false, _ }) => false
    };
  let required_in_body = slot =>
    switch (slot.kind) {
    | Surviving
    | Added(_) => true
    | Shadowed => false
    };
  let required_in = (i, slot) =>
    is_body(i) ? required_in_body(slot) : required_in_outer(slot);
  let key_shadowable = p => List.exists(added, ~f=a => key_shadowed_by(a, p));
  let can_join = (~outer_slots, i, p, slot) =>
    fits(slot.members, p)
    && (
      switch (slot.kind) {
      | Surviving => !shadowed(~added, ~skip_hole=false, p)
      | Shadowed =>
        !is_body(i)
        && List.exists(added, ~f=a =>
             key_shadowed_by(a, p)
             && List.for_all(slot.members, ~f=key_shadowed_by(a))
           )
      | Added({ in_outer, keyed }) =>
        is_body(i) || !keyed && (in_outer || outer_slots < outer_cap)
      }
    );
  let join = (i, p, slot) => {
    let kind =
      switch (slot.kind) {
      | Surviving => Surviving
      | Shadowed => Shadowed
      | Added({ in_outer, keyed }) =>
        Added({
          in_outer: in_outer || !is_body(i),
          keyed,
        })
      };
    {
      kind,
      members: [p, ...slot.members],
      seen: add_seen(i, slot.seen),
    };
  };
  let merge_exact = (kind, i, p, slots) => {
    let rec go =
      fun
      | [] => [
          {
            kind,
            members: [p],
            seen: [i],
          },
        ]
      | [slot, ...rest]
          when
            equal_slot_kind(slot.kind, kind)
            && List.exists(slot.members, ~f=Drv.Exp.eq(~skip_hole=false, p)) => [
          {
            ...slot,
            seen: add_seen(i, slot.seen),
          },
          ...rest,
        ]
      | [slot, ...rest] => [slot, ...go(rest)];
    go(slots);
  };
  /* Place all [added] slots and every complete entry whose slot kind is
     uniquely determined. Complete body entries that could fit an incomplete
     non-keyed [added] entry stay in [remaining] for the search. */
  let init_slots =
    List.map(added, ~f=a =>
      {
        kind:
          Added({
            in_outer: false,
            keyed: is_keyed(a),
          }),
        members: [a],
        seen: [],
      }
    );
  let (init_slots, outer_comp_rem) =
    List.foldi(
      outer_info, ~init=(init_slots, []), ~f=(i, acc, (comp, _, _)) =>
      List.fold(comp, ~init=acc, ~f=((slots, rem), p) =>
        if (!shadowed(~added, ~skip_hole=false, p)) {
          /* A complete outer entry that fits an incomplete non-keyed
             [added] entry may either survive or coincide with it. */
          if (List.exists(added, ~f=a =>
                !is_keyed(a) && Drv.Exp.eq(~skip_hole=true, a, p)
              )) {
            (slots, [(i, p), ...rem]);
          } else {
            (merge_exact(Surviving, i, p, slots), rem);
          };
        } else if (key_shadowable(p)) {
          (merge_exact(Shadowed, i, p, slots), rem);
        } else {
          /* Complete non-keyed outer entry equal to an [added] entry. */
          let slots =
            List.map(slots, ~f=slot =>
              switch (slot.kind) {
              | Added({ keyed: false, _ })
                  when
                    List.exists(
                      slot.members,
                      ~f=Drv.Exp.eq(~skip_hole=false, p),
                    ) =>
                join(i, p, slot)
              | Surviving
              | Shadowed
              | Added(_) => slot
              }
            );
          (slots, rem);
        }
      )
    );
  let body_setup =
    switch (body_info, body_idx) {
    | (Some((comp, part, _)), Some(bi)) =>
      let rec go = (slots, rem, cs) =>
        switch (cs) {
        | [] => Some((slots, rem))
        | [p, ...rest] =>
          if (shadowed(~added, ~skip_hole=false, p)) {
            let matching =
              List.filter_mapi(slots, ~f=(idx, slot) =>
                switch (slot.kind) {
                | Added(_) when fits(slot.members, p) => Some(idx)
                | Surviving
                | Shadowed
                | Added(_) => None
                }
              );
            switch (matching) {
            | [] => None
            | [idx] =>
              let slots =
                List.mapi(slots, ~f=(j, slot) =>
                  Int.equal(j, idx) ? join(bi, p, slot) : slot
                );
              go(slots, rem, rest);
            | [_, _, ..._] => go(slots, [(bi, p), ...rem], rest)
            };
          } else if (!List.exists(added, ~f=Drv.Exp.eq(~skip_hole=true, p))) {
            go(merge_exact(Surviving, bi, p, slots), rem, rest);
          } else {
            go(slots, [(bi, p), ...rem], rest);
          }
        };
      go(init_slots, List.map(part, ~f=p => (bi, p)), comp);
    | (None, _)
    | (_, None) => Some((init_slots, []))
    };
  switch (body_setup) {
  | None => false
  | Some((slots, body_rem)) =>
    let remaining =
      outer_comp_rem
      @ List.concat_mapi(outer_info, ~f=(i, (_, part, _)) =>
          List.map(part, ~f=p => (i, p))
        )
      @ body_rem;
    let count_outer = List.count(~f=required_in_outer);
    let count_body = List.count(~f=required_in_body);
    let within_cap = slots =>
      count_outer(slots) <= outer_cap
      && Option.for_all(body_cap, ~f=cap => count_body(slots) <= cap);
    /* Every context must be able to cover its currently missing slots with
       distinct remaining structured entries and whole blanks. */
    let covered = (slots, remaining) => {
      let outer_slots = count_outer(slots);
      List.for_alli(
        all_blanks,
        ~f=(i, n_blanks) => {
          let missing =
            List.filter(slots, ~f=slot =>
              required_in(i, slot)
              && !List.mem(slot.seen, i, ~equal=Int.equal)
            );
          let n_missing = List.length(missing);
          n_missing <= n_blanks
          || {
            let available =
              List.filter_map(remaining, ~f=((j, p)) =>
                Int.equal(i, j) ? Some(p) : None
              );
            n_missing <= List.length(available)
            + n_blanks
            && each_has_own(
                 ~fits=(slot, p) => can_join(~outer_slots, i, p, slot),
                 ~blanks=n_blanks,
                 missing,
                 available,
               );
          };
        },
      );
    };
    let blanks_ok = slots => {
      let has_outer = List.exists(slots, ~f=required_in_outer);
      let any_outer_blank = List.exists(outer_blanks, ~f=b => b > 0);
      let all_outer_blank = List.for_all(outer_blanks, ~f=b => b > 0);
      let outer_ok =
        has_outer
        || !any_outer_blank
        || all_outer_blank
        && (
          Option.is_none(body_opt)
          || !List.is_empty(added)
          || body_blanks > 0
        );
      let body_ok =
        switch (body_opt) {
        | None => true
        | Some(_) =>
          List.exists(slots, ~f=required_in_body)
          || body_blanks == 0
          || all_outer_blank
        };
      outer_ok && body_ok;
    };
    let rec place = (slots, remaining) =>
      covered(slots, remaining)
      && (
        switch (remaining) {
        | [] => blanks_ok(slots)
        | [_, ..._] =>
          let outer_slots = count_outer(slots);
          let can_new_outer = outer_slots < outer_cap;
          let can_new_surv =
            can_new_outer
            && Option.for_all(body_cap, ~f=cap => count_body(slots) < cap);
          /* Choose the remaining entry with the fewest valid moves (MRV),
             breaking ties toward entries with the fewest compatible partners
             in another context. Zero fails immediately; one propagates. */
          let choices_of = (i, p) => {
            let existing =
              List.filter_mapi(slots, ~f=(idx, slot) =>
                can_join(~outer_slots, i, p, slot) ? Some(idx) : None
              );
            let new_surv =
              can_new_surv && !shadowed(~added, ~skip_hole=false, p);
            let new_shad = !is_body(i) && can_new_outer && key_shadowable(p);
            let deg =
              List.length(existing) + (new_surv ? 1 : 0) + (new_shad ? 1 : 0);
            (deg, existing, new_surv, new_shad);
          };
          let tightness = (i, p) =>
            List.foldi(all_blanks, ~init=Int.max_value, ~f=(j, acc, n_blanks) =>
              Int.equal(i, j)
                ? acc
                : {
                  let matches =
                    n_blanks
                    + List.count(remaining, ~f=((k, q)) =>
                        Int.equal(k, j) && Drv.Exp.eq(~skip_hole=true, p, q)
                      );
                  Int.min(acc, matches);
                }
            );
          let rec pick = (best, before, after) =>
            switch (after) {
            | [] => best
            | [(i, p) as entry, ...tl] =>
              let (deg, existing, new_surv, new_shad) = choices_of(i, p);
              let rest = List.rev_append(before, tl);
              if (deg <= 1) {
                Some((deg, 0, entry, rest, existing, new_surv, new_shad));
              } else {
                let tight =
                  switch (best) {
                  | Some((bdeg, _, _, _, _, _, _)) when bdeg < deg => Int.max_value
                  | None
                  | Some(_) => tightness(i, p)
                  };
                let better =
                  switch (best) {
                  | None => true
                  | Some((bdeg, btight, _, _, _, _, _)) =>
                    deg < bdeg || deg == bdeg && tight < btight
                  };
                let best =
                  better
                    ? Some((
                        deg,
                        tight,
                        entry,
                        rest,
                        existing,
                        new_surv,
                        new_shad,
                      ))
                    : best;
                pick(best, [entry, ...before], tl);
              };
            };
          switch (pick(None, [], remaining)) {
          | None => false
          | Some((0, _, _, _, _, _, _)) => false
          | Some((_, _, (i, p), rest, existing, new_surv, new_shad)) =>
            /* Two slots with the same kind, seen set, and compatibility
               against [rest] before and after joining [p] are symmetric. */
            let slots_arr = Array.of_list(slots);
            let (seen_already, unseen) =
              List.partition_tf(existing, ~f=idx =>
                List.mem(slots_arr[idx].seen, i, ~equal=Int.equal)
              );
            let try_slots = idxs => {
              let rec go = (tried, idxs) =>
                switch (idxs) {
                | [] => false
                | [idx, ...more] =>
                  let slot = slots_arr[idx];
                  let next = join(i, p, slot);
                  let next_outer =
                    outer_slots
                    + (
                      !required_in_outer(slot) && required_in_outer(next)
                        ? 1 : 0
                    );
                  let symmetric =
                    List.exists(tried, ~f=((prev, prev_next)) =>
                      equal_slot_kind(slot.kind, prev.kind)
                      && List.equal(Int.equal, slot.seen, prev.seen)
                      && List.for_all(rest, ~f=((j, q)) =>
                           Bool.equal(
                             can_join(~outer_slots, j, q, slot),
                             can_join(~outer_slots, j, q, prev),
                           )
                           && Bool.equal(
                                can_join(~outer_slots=next_outer, j, q, next),
                                can_join(
                                  ~outer_slots=next_outer,
                                  j,
                                  q,
                                  prev_next,
                                ),
                              )
                         )
                    );
                  if (symmetric) {
                    go(tried, more);
                  } else {
                    let updated =
                      List.mapi(slots, ~f=(k, s) =>
                        Int.equal(k, idx) ? next : s
                      );
                    place(updated, rest)
                    || go([(slot, next), ...tried], more);
                  };
                };
              go([], idxs);
            };
            /* Cover an unseen slot before opening a new one, and try
               duplicating an already-covered slot last. */
            try_slots(unseen)
            || new_surv
            && place(
                 [
                   {
                     kind: Surviving,
                     members: [p],
                     seen: [i],
                   },
                   ...slots,
                 ],
                 rest,
               )
            || new_shad
            && place(
                 [
                   {
                     kind: Shadowed,
                     members: [p],
                     seen: [i],
                   },
                   ...slots,
                 ],
                 rest,
               )
            || try_slots(seen_already);
          };
        }
      );
    within_cap(slots) && place(slots, remaining);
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
let conflicting_context = (group: list(specced)) => {
  let contexts = concrete_contexts(group);
  switch (contexts) {
  | [(matched, _), _, _, ..._] =>
    let contexts = List.map(contexts, ~f=snd);
    common_slots(contexts) ? None : Some(FailMatch(matched));
  | []
  | [_]
  | [_, _] => None
  };
};

let shared_extension = (~added, contexts, body) =>
  common_slots(~extension=(added, body), contexts);

/* Whether two occurrences of a spec-side variable matched the same thing. */
let agree = (~skip_hole, syntax: Drv.Any.t, syntax': Drv.Any.t): bool =>
  switch (syntax, syntax') {
  | (Exp({ term: Ctx(ctx), _ }), Exp({ term: Ctx(ctx'), _ })) =>
    skip_hole ? common_slots([ctx, ctx']) : Drv.Exp.eq_ctx(ctx, ctx')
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
let binder_choices = (~contexts, map: map, chosen) => {
  let in_context = ctx =>
    List.filter_map(ctx, ~f=(p: Drv.Exp.t) =>
      switch (p.term) {
      | HasType({ term: Var(x), _ }, _) => Some(x)
      /* A binder only adds a variable typing assumption, so no other
         key can coincide with it. */
      | _ => None
      }
    );
  let in_match: specced => list(string) =
    fun
    | (_, Pat(p)) => Set.to_list(Drv.Pat.bound_vars(p))
    | (_, Exp({ term: Ctx(ctx), _ })) => in_context(ctx)
    /* Only the patterns and contexts in the extension constrain its keys. */
    | _ => [];
  let names =
    Map.data(chosen)
    @ List.concat_map(contexts, ~f=in_context)
    @ List.concat_map(Map.data(map), ~f=in_match)
    |> List.dedup_and_sort(~compare=String.compare);
  [Var.free_name("x", names), ...names];
};

/* Evaluate a side-condition [test] against a binding [map] produced by
   [go_spec]. Returns [None] if the test passes, [Some(failure)] otherwise. */
let rec check_test =
        (
          ~chosen=String.Map.empty,
          ~contexts=[],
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
      let (base, added) = extension(formula);
      List.fold_right(added, ~init=base, ~f=(binding, ctx) =>
        Drv.Exp.cons_ctx(ctx, binding)
      );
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
      let (base, added) = extension(b);
      let body = go(a);
      if (skip_hole) {
        let outers =
          switch (contexts) {
          | [] => [base]
          | [_, ..._] => contexts
          };
        shared_extension(~added, outers, body);
      } else {
        let ctx =
          added
          @ List.filter(base, ~f=p => !shadowed(~added, ~skip_hole=false, p));
        Drv.Exp.eq_ctx(body, ctx);
      };
    | EqTyp(a, b) => Drv.Typ.eq(go(a), go(b), ~skip_hole=false)
    | Mem(a, b) => Drv.Exp.mem_ctx(go(a), go(b))
    | Subset(a, b) => Drv.Exp.subset_ctx(go(a), go(b))
    }
  and extension
      : RuleFormula.t(RuleFormula.ctx_t) =>
        (RuleFormula.ctx_t, RuleFormula.ctx_t) =
      formula =>
    switch (formula.term) {
    | Cons(e, rest) =>
      let (base, added) = extension(rest);
      let binding = go(e);
      (
        base,
        [
          binding,
          ...List.filter(added, ~f=p =>
               !Drv.Exp.eq_key(~skip_hole=false, binding, p)
             ),
        ],
      );
    | UnboxCtx(_) => (go(formula), [])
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
        ~chosen=Map.set(chosen, ~key=s, ~data=x),
        ~contexts,
        ~skip_hole,
        map,
        test,
      )
      |> Option.is_none;
    List.exists(binder_choices(~contexts, map, chosen), ~f=possible)
      ? None : Some(FailTest(map, test));
  };
};

/* A blank binder or annotation can interrupt EqCtx before it reaches
   the body. Retry these failures with blanks allowed, keeping the original
   location for the editor when the body agrees. */
let go_test = (map, test: test) =>
  switch (check_test(~skip_hole=false, map, test), test.term) {
  | (Some(NotEqual(_, _)) as mismatch, EqCtx(_))
  | (
      Some(FailUnbox((_, Pat({ term: Hole(_), _ })), Pat(Var))) as mismatch,
      EqCtx(_),
    ) =>
    switch (check_test(~skip_hole=true, map, test)) {
    | None => mismatch
    | Some(_) as failure => failure
    }
  /* No other result interrupted a context extension at a blank binder
     or annotation, so preserve the original outcome. */
  | (result, _) => result
  };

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
    /* Only an extension can hide assumptions from another occurrence
       of the outer context. Check those together before using the
       representative for the ordinary side condition and its location. */
    let conflict = (test: test) =>
      switch (test.term) {
      | EqCtx(_, outer) =>
        RuleFormula.get_symbols(outer)
        |> List.find_map(~f=s =>
             switch (concrete_contexts(Map.find_multi(matches, s))) {
             | [(matched, _), _, ..._] as group =>
               let contexts = List.map(group, ~f=snd);
               switch (check_test(~contexts, ~skip_hole=true, map, test)) {
               | Some(FailTest(_)) => Some(FailMatch(matched))
               /* A missing or malformed input has its own location. */
               | Some(_)
               | None => None
               };
             | []
             | [_] => None
             }
           )
      /* Other side conditions require complete inputs. */
      | _ => None
      };
    let failures =
      List.filter_map(tests, ~f=test =>
        !ready(test)
          ? None
          : (
            switch (conflict(test)) {
            | Some(_) as failure => failure
            | None => go_test(map, test)
            }
          )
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

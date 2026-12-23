open Haz3lcore;
open Language;
open Poly;

/* The known bugs of per-item statics that random and exhaustive edits meet
   all the time: which of them left an item stale. The properties go on
   without these, one line each in [name]; Test_PerItemLaw has the smallest
   example of each as a known bug. An item is excused only if what it reads
   leads to a change past a place where the bug loses it, so an item that
   reads what changed directly, or through aliases, is still a failure */

type bug =
  | Behind_module
  | Value_of_member
  | Expected_member
  | Renamed_member
  | Left_scope
  | Moved_binder
  | Operator
  | Hole_ids
  | Sum_in_signature
  | Parens
  | Nested_function
  | Proof
  | Derivation
  | Wrapped_root
  | Base_name;

let name =
  fun
  | Behind_module => "#2939 1: a type changed that a module's member names; the module's own entry reads the same (export_delta, ttransit)"
  | Value_of_member => "#2939 2: a module changed that a value's type `M.T` names; the value's users don't write it (export_delta)"
  | Expected_member => "#2939 3: a type changed that a module's signature expects of a member; the member doesn't write it (tfree_of_item, input_equal)"
  | Renamed_member => "a module's type member renamed: Typ.fast_equal takes `{ type T = Int }` for `{ type U = Int }`"
  | Left_scope => "the type of the program from an item down is as before an edit above it: it names a module it has left, or loses one it has not (summarize reads the ctx, sums_still doesn't compare it)"
  | Moved_binder => "an id that goes from one item to another, as a name does when its `let` comes apart: its info is dropped (step_chain's owners arm doesn't ask `claimed`)"
  | Operator => "an unknown operator typed between two operands: the item keeps its elaboration as a sequence (head_equal doesn't compare a multi-hole's lexeme)"
  | Hole_ids => "an undo gives a multi-hole's second join a new id: the item, kept by its first, has no info at the new one (head_equal doesn't compare the item's own ids)"
  | Sum_in_signature => "a sum in the signature of a module whose members are checked one by one: its constructors have no info (surrogate copies the type with new ids for all but them, and drops the copy's ids)"
  | Parens => "parentheses put around an alias's type or taken away: what a use of the alias shows (`T` or `Int`) is as it was (Typ.fast_equal ignores them)"
  | Nested_function => "a function's binder inside a pattern, as in `let (y, f(x)) = ...`: the unused variable's warning is not on the binder too (fun_wrapper_ids looks at the whole pattern only)"
  | Proof => "#2939 5: a value changed that an expression in a type names, or in a proof_object (co_ctx)"
  | Derivation => "#2939 6: a value changed that a derivation quotes (co_ctx)"
  | Wrapped_root => "#2939 7: the whole program a module literal in parentheses (chain_root)"
  | Base_name => "#2939 8: a sealed module whose type member takes a base type's name (names_meet)";

/* what is between an item and a change it depends on */
type via = {
  /* a module's signature */
  in_module: bool,
  /* a value of the type */
  in_value: bool,
  /* a name in a type, so a value's is a path's root */
  as_path: bool,
};

let entry_id = (e: Ctx.entry): option(Id.t) =>
  switch (e) {
  | VarEntry({ id, _ })
  | ConstructorEntry({ id, _ })
  | TVarEntry({ id, _ }) => Some(id)
  | LivelitEntry(_) => None
  };

/* the entries of [ctx] a key of d_free or d_tfree, or a type's variable,
   can stand for: by its binding site if it has one, else as written */
let entries = (ctx: Ctx.t, ~written: string, ~site: option(string)) => {
  let first = pick => Option.to_list(List.find(ctx.entries, ~f=pick));
  switch (site) {
  | Some(site) =>
    first(e =>
      Option.equal(
        String.equal,
        Option.map(~f=Id.to_string, entry_id(e)),
        Some(site),
      )
    )
  | None =>
    let named = e => String.equal(DefStatics.entry_name(e), written);
    first(
      fun
      | Ctx.VarEntry(_) as e => named(e)
      | TVarEntry(_)
      | ConstructorEntry(_)
      | LivelitEntry(_) => false,
    )
    @ first(
        fun
        | Ctx.TVarEntry(_) as e => named(e)
        | VarEntry(_)
        | ConstructorEntry(_)
        | LivelitEntry(_) => false,
      );
  };
};

let vars_of = (ty: Typ.t): list((string, option(string))) =>
  List.map(Typ.free_vars(ty), ~f=v =>
    (
      TyVar.written(v),
      switch (TyVar.site(v)) {
      | Some(Binder(id)) => Some(Id.to_string(id))
      | Some(Builtin | Opened(_))
      | None => None
      },
    )
  );

/* equal but for the names of type members (LayerCheck.same_type) */
let renamed = (a: Ctx.entry, b: Ctx.entry): bool =>
  switch (a, b) {
  | (VarEntry(a), VarEntry(b)) =>
    Id.equal(a.id, b.id) && Typ.fast_equal(a.typ, b.typ)
  | (
      TVarEntry({ kind: Singleton(x), id: a, _ }),
      TVarEntry({ kind: Singleton(y), id: b, _ }),
    ) =>
    Id.equal(a, b) && Typ.fast_equal(x, y)
  | (VarEntry(_) | TVarEntry(_) | ConstructorEntry(_) | LivelitEntry(_), _) =>
    false
  };

/* the bugs on the way from a name to a change, between the ctx an item was
   analyzed in and the one it has. [tainted]: binders of items already
   stale, whose readers are stale with them */
let causes =
    (
      ~seen: Ctx.t,
      ~now: Ctx.t,
      ~tainted: list((Id.t, list(bug))),
      via,
      start,
    )
    : list(bug) => {
  let visited = ref([]);
  let lost = via =>
    via.in_module ? [Behind_module] : via.in_value ? [Value_of_member] : [];
  let rec go = (via, (written, site)) =>
    if (List.mem(visited^, (written, site, via), ~equal=(==))) {
      [];
    } else {
      visited := [(written, site, via), ...visited^];
      let (a, b) = (
        entries(seen, ~written, ~site),
        entries(now, ~written, ~site),
      );
      switch (List.zip(a, b)) {
      /* added or deleted, behind what reads the same */
      | Unequal_lengths => lost(via)
      | Ok(pairs) => List.concat_map(~f=step(via), pairs)
      };
    }
  and step = (via, (a: Ctx.entry, b: Ctx.entry)) => {
    let taint =
      Option.bind(entry_id(b), ~f=id =>
        List.Assoc.find(tainted, id, ~equal=Id.equal)
      );
    switch (taint) {
    | Some(bugs) => bugs
    | None =>
      if (!LayerCheck.entry_equal(a, b)) {
        renamed(a, b)
          ? [Renamed_member]
          : (
            switch (b) {
            | VarEntry(_) => lost(via)
            | ConstructorEntry(_)
            | TVarEntry(_)
            | LivelitEntry(_) =>
              lost({
                ...via,
                in_value: false,
              })
            }
          );
      } else {
        let below = (via, ty) => List.concat_map(~f=go(via), vars_of(ty));
        switch (b) {
        | VarEntry({ typ, _ }) =>
          via.as_path
          || Option.is_some(Typ.as_sig(now, typ))
          || Option.is_some(Typ.as_sig(seen, typ))
            ? below(
                {
                  ...via,
                  in_module: true,
                },
                typ,
              )
            : below(
                {
                  ...via,
                  in_value: true,
                },
                typ,
              )
        | ConstructorEntry({ typ, _ })
        | TVarEntry({ kind: Singleton(typ), _ }) => below(via, typ)
        | TVarEntry({ kind: Abstract, _ })
        | LivelitEntry(_) => []
        };
      }
    };
  };
  go(via, start);
};

let key = (s: string): (string, option(string)) => {
  let s = String.chop_prefix_if_exists(s, ~prefix="#");
  switch (String.lsplit2(s, ~on='@')) {
  | Some((written, site)) => (written, Some(site))
  | None => (s, None)
  };
};

let reparenthesized = (a: Ctx.entry, b: Ctx.entry): bool =>
  switch (a, b) {
  | (
      TVarEntry({ kind: Singleton(x), id: a, _ }),
      TVarEntry({ kind: Singleton(y), id: b, _ }),
    ) =>
    Id.equal(a, b)
    && Typ.fast_equal(x, y)
    && !Equality.syntactic.typ(x, y)
    && Equality.(
         equality({
           ...syntactic_settings,
           ignore_parens: true,
         })
       ).
         typ(
         x,
         y,
       )
  | (VarEntry(_) | TVarEntry(_) | ConstructorEntry(_) | LivelitEntry(_), _) =>
    false
  };

/* the bugs [e] has whatever changed: forms whose statics doesn't say which
   values they name, and a type member by a base type's name. Each switch
   picks out a form and walks on, so a form it leaves out (`| _`) is at worst
   not excused */
let shapes = (e: Exp.t): list(bug) => {
  let out = ref([]);
  let f_exp = (cont, e: Exp.t) => {
    switch (e.term) {
    | ProofObject(_) => out := [Proof, ...out^]
    | DrvQuote(_) => out := [Derivation, ...out^]
    | _ => ()
    };
    cont(e);
  };
  /* an unfinished pattern, type or signature, with an expression in it */
  let broken = anys =>
    if (List.exists(
          anys,
          ~f=
            fun
            | (Exp(_): Any.t) => true
            | _ => false,
        )) {
      out := [Proof, ...out^];
    };
  let f_typ = (cont, t: Typ.t) => {
    switch (t.term) {
    | ProofOf(_) => out := [Proof, ...out^]
    | Unknown(Hole(MultiHole(anys))) => broken(anys)
    | _ => ()
    };
    cont(t);
  };
  let f_sig = (cont, s: Sig.t) => {
    switch (s.term) {
    | MultiHole(anys) => broken(anys)
    | _ => ()
    };
    cont(s);
  };
  let f_pat = (cont, p: Pat.t) => {
    switch (p.term) {
    | MultiHole(anys) => broken(anys)
    | _ => ()
    };
    cont(p);
  };
  let f_mpat = (cont, p: MPat.t) => {
    switch (p.term) {
    | MultiHole(anys) => broken(anys)
    | _ => ()
    };
    cont(p);
  };
  let f_mod = (cont, m: Mod.t) => {
    switch (m.term) {
    | ModType({ term: Var(n), _ }, _) when Ctx.is_base_typ(n) =>
      out := [Base_name, ...out^]
    | _ => ()
    };
    cont(m);
  };
  ignore(Exp.map_term(~f_exp, ~f_pat, ~f_typ, ~f_sig, ~f_mpat, ~f_mod, e));
  out^;
};

/* whether [e] has a function's binder that is not a `let`'s whole pattern */
let nested_function = (e: Exp.t): bool => {
  let found = ref(false);
  let rec is_ap = (p: Pat.t) =>
    switch (p.term) {
    | Ap(_) => true
    | Asc(p, _) => is_ap(p)
    | _ => false
    };
  let rec names_one = (p: Pat.t) =>
    switch (p.term) {
    | Var(_) => true
    | Ap(f, _) => names_one(f)
    | _ => false
    };
  let f_pat = (cont, p: Pat.t) => {
    switch (p.term) {
    | Ap(f, _) when !names_one(f) => found := true
    | Tuple(ps)
    | ListLit(ps) when List.exists(~f=is_ap, ps) => found := true
    | Parens(p)
    | TupLabel(_, p) when is_ap(p) => found := true
    | Cons(p, q) when is_ap(p) || is_ap(q) => found := true
    /* an ascription is the whole pattern's; the rest hold no pattern */
    | _ => ()
    };
    cont(p);
  };
  ignore(Exp.map_term(~f_pat, e));
  found^;
};

let rec all_items = (items: list(DefStatics.item)) =>
  List.concat_map(items, ~f=it => [it, ...all_items(it.d_members)]);

/* the signature's types a member of [holder] was checked against */
let expected = (holder: DefStatics.item, it: DefStatics.item): list(Typ.t) =>
  switch (holder.d_nest) {
  | Some({ n_memo: Some({ m_stands, _ }), _ }) =>
    switch (Id.Map.find(m_stands, it.d_id)) {
    | Some((_, _, input)) =>
      List.map(
        ~f=
          fun
          | Sig.Val(_, ty)
          | TypeManifest(_, ty) => ty,
        input.i_expected,
      )
    | None => []
    }
  | Some({ n_memo: None, _ })
  | None => []
  };

/* what [from] ([causes]) says of the names [it] reads */
let reads_of = (~from, it: DefStatics.item): list(bug) => {
  let read = (~as_path, k) =>
    from(
      {
        in_module: false,
        in_value: false,
        as_path,
      },
      key(k),
    );
  List.concat_map(~f=read(~as_path=false), it.d_free)
  @ List.concat_map(~f=read(~as_path=true), it.d_tfree);
};

/* the bugs that explain every difference of [r] ([t]'s), or the first
   infos none does. In an unfinished program ([apart]) a form comes apart
   and any part of one can become an item's, not only a name */
let explain =
    (~apart=false, t: DefStatics.t, r: LayerCheck.statics)
    : Result.t(list(bug), string) => {
  let is_warning = ((layer, _)) => layer == LayerCheck.Warnings;
  let nested =
    List.exists(~f=is_warning, r.diffs) && nested_function(t.term)
      ? [Nested_function] : [];
  let r =
    nested == []
      ? r
      : {
        ...r,
        diffs: List.filter(~f=d => !is_warning(d), r.diffs),
        at: List.filter(~f=d => !is_warning(d), r.at),
      };
  let wrapped =
    switch (t.term.term, DefStatics.strip(t.term).term) {
    | (Module(_), _) => []
    | (_, Module(_)) => [Wrapped_root]
    | (_, _) => []
    };
  let tainted = ref([]);
  let found = ref([]);
  let left = ref(List.map(~f=snd, r.at));
  let ctx_only = id =>
    List.for_all(r.at, ~f=((layer, id')) =>
      !Id.equal(id, id') || layer == LayerCheck.Context
    );
  let ctx_now = (it: DefStatics.item) =>
    switch (Id.Map.find(r.whole, it.d_id)) {
    | Some(i) => Info.ctx_of(i)
    | None => it.d_ctx_in
    };
  let rec go = (holder, items) =>
    List.iter(items, ~f=(it: DefStatics.item) =>
      if (List.exists(left^, ~f=Id.Map.mem(it.d_map))) {
        go(Some(it), it.d_members);
        let (seen, now) = (it.d_ctx_seen, ctx_now(it));
        let from = causes(~seen, ~now, ~tainted=tainted^);
        let reads = reads_of(~from, it);
        /* a type it is checked against, changed at any depth */
        let wanted = {
          let tys =
            Option.value_map(holder, ~default=[], ~f=h => expected(h, it));
          let hidden = {
            in_module: true,
            in_value: true,
            as_path: false,
          };
          List.concat_map(tys, ~f=ty =>
            List.concat_map(~f=from(hidden), vars_of(ty))
          )
          == []
            ? [] : [Expected_member];
        };
        /* the item is reused, node and all: its operator is the whole
           program's */
        let operator =
          Id.Map.existsi(it.d_map, ~f=(~key as id, ~data as mine) =>
            switch (mine, Id.Map.find(r.whole, id)) {
            | (
                Info.InfoExp({ user_term: a, _ }),
                Some(
                  InfoExp({ user_term: { term: MultiHole(_), _ } as b, _ }),
                ),
              ) =>
              a.annotation.lexeme != b.annotation.lexeme
            | _ => false
            }
          )
            ? [Operator] : [];
        let members = all_items(it.d_members);
        /* a member no info of which differs can still have given the item
           an old type */
        let through =
          List.concat_map(members, ~f=(m: DefStatics.item) =>
            DefStatics.ctx_stale(m)
              ? reads_of(
                  ~from=
                    causes(
                      ~seen=m.d_ctx_seen,
                      ~now=ctx_now(m),
                      ~tainted=tainted^,
                    ),
                  m,
                )
              : []
          );
        let inner =
          List.concat_map(members, ~f=(m: DefStatics.item) =>
            Option.value(
              ~default=[],
              List.Assoc.find(found^, m.d_id, ~equal=Id.equal),
            )
          );
        /* a type it has or is expected to have, by the old names. And an
           item that uses none of it isn't seen to be in an old ctx
           (ctx_stale), so its infos keep the old one */
        let misnamed =
          List.exists(r.at, ~f=((layer, id)) =>
            layer == LayerCheck.Types
            && Id.Map.mem(it.d_map, id)
            && Option.is_none(
                 Option.both(
                   Id.Map.find(r.whole, id),
                   Id.Map.find(t.merged, id),
                 )
                 |> Option.bind(~f=((a, b)) =>
                      LayerCheck.types(~same=Typ.fast_equal, a, b)
                    ),
               )
          )
            ? [Renamed_member] : [];
        let lagging =
          List.for_all(left^, ~f=id =>
            !Id.Map.mem(it.d_map, id)
            || Id.equal(id, it.d_id)
            || ctx_only(id)
          )
          && List.exists(left^, ~f=id =>
               Id.Map.mem(it.d_map, id) && ctx_only(id)
             )
          && List.exists(seen.entries, ~f=a =>
               List.exists(now.entries, ~f=b =>
                 (
                   renamed(a, b)
                   || Option.exists(entry_id(a), ~f=id =>
                        Option.equal(Id.equal, entry_id(b), Some(id))
                        && List.Assoc.mem(tainted^, id, ~equal=Id.equal)
                      )
                 )
                 && !LayerCheck.entry_equal(a, b)
               )
             )
            ? [Renamed_member] : [];
        let reparen =
          List.exists(seen.entries, ~f=a =>
            List.mem(
              it.d_tfree,
              DefStatics.entry_name(a),
              ~equal=String.equal,
            )
            && List.exists(now.entries, ~f=b => reparenthesized(a, b))
          )
            ? [Parens] : [];
        let bugs =
          operator
          @ reparen
          @ lagging
          @ misnamed
          @ reads
          @ wanted
          @ through
          @ inner
          @ shapes(it.d_node);
        if (bugs != []) {
          found := [(it.d_id, bugs), ...found^];
          tainted :=
            List.filter_map(
              ~f=e => Option.map(entry_id(e), ~f=id => (id, bugs)),
              it.d_exports,
            )
            @ tainted^;
          left := List.filter(left^, ~f=id => !Id.Map.mem(it.d_map, id));
        };
      }
    );
  go(None, t.items);
  let bugs = List.concat_map(~f=snd, found^);
  /* an item's root info says what the program below it is */
  let roots = List.map(all_items(t.items), ~f=it => it.d_id);
  let is_root = id => List.mem(roots, id, ~equal=Id.equal);
  /* every other info is right, so the types below are too, and only
     leaving the scope of a module that one of the two names went wrong */
  let all = all_items(t.items);
  /* an id an item has, whose info merging lost */
  let dropped = id =>
    !Id.Map.mem(t.merged, id)
    && List.exists(all, ~f=it =>
         Id.equal(it.d_id, id) || apart && Id.Map.mem(it.d_map, id)
       );
  /* what is below it has lost an ancestor */
  let orphan = id =>
    List.for_all(r.at, ~f=((layer, id')) =>
      !Id.equal(id, id') || layer == LayerCheck.Infos
    )
    && (
      switch (Id.Map.find(r.whole, id)) {
      | Some(i) => List.exists(Info.ancestors_of(i), ~f=dropped)
      | None => false
      }
    );
  let bugs = List.exists(left^, ~f=dropped) ? [Moved_binder, ...bugs] : bugs;
  left := List.filter(left^, ~f=id => !dropped(id) && !orphan(id));
  /* an id of an item's own that the item was kept without */
  let unkept = id =>
    !Id.Map.mem(t.merged, id)
    && (
      switch (Id.Map.find(r.whole, id)) {
      | Some(InfoExp({ user_term, _ })) =>
        let own = IdTagged.ids(user_term);
        List.exists(all, ~f=it =>
          List.mem(own, it.d_id, ~equal=Id.equal)
          && !List.mem(IdTagged.ids(it.d_node), id, ~equal=Id.equal)
        );
      | _ => false
      }
    );
  let bugs = List.exists(left^, ~f=unkept) ? [Hole_ids, ...bugs] : bugs;
  left := List.filter(left^, ~f=id => !unkept(id));
  let constructor = id =>
    !Id.Map.mem(t.merged, id)
    && (
      switch (Id.Map.find(r.whole, id)) {
      | Some(InfoTyp({ cls: Typ(Constructor), _ })) => true
      | _ => false
      }
    );
  let bugs =
    List.exists(left^, ~f=constructor) ? [Sum_in_signature, ...bugs] : bugs;
  left := List.filter(left^, ~f=id => !constructor(id));
  let left_scope = {
    let modules =
      List.concat_map(t.items, ~f=it => it.d_exports)
      |> List.filter_map(
           ~f=
             fun
             | Ctx.VarEntry({ name, _ }) => Some(TyVar.written(name))
             | ConstructorEntry(_)
             | TVarEntry(_)
             | LivelitEntry(_) => None,
         );
    let names_one = id =>
      List.exists([r.whole, t.merged], ~f=map =>
        switch (Id.Map.find(map, id)) {
        | Some(InfoExp({ syn_ty, _ })) =>
          List.exists(vars_of(syn_ty), ~f=((x, _)) =>
            List.mem(modules, x, ~equal=String.equal)
          )
        | _ => false
        }
      );
    left^ != []
    && List.for_all(r.at, ~f=((layer, id)) =>
         !List.mem(left^, id, ~equal=Id.equal) || layer == LayerCheck.Types
       )
    && List.for_all(left^, ~f=is_root)
    /* those above it have its type */
    && List.exists(left^, ~f=names_one);
  };
  let bugs = (left_scope ? [Left_scope] : []) @ nested @ bugs;
  let rest = bugs == [] ? left^ : List.filter(left^, ~f=id => !is_root(id));
  switch (rest, r.at, bugs) {
  | (_, _, _) when wrapped != [] => Ok(wrapped)
  | ([], [], _) when nested != [] && r.diffs == [] => Ok(nested)
  | ([], [_, ..._], _) =>
    Ok(List.dedup_and_sort(~compare=Poly.compare, bugs))
  /* differences only in what derivations report, whose ids are not infos'
     of the program's own; or in what an item without a difference in its
     infos gives the program, as an alias does its elaborated type */
  | ([], [], _) =>
    let reads =
      List.concat_map(all_items(t.items), ~f=it =>
        reads_of(
          ~from=causes(~seen=it.d_ctx_seen, ~now=ctx_now(it), ~tainted=[]),
          it,
        )
      );
    switch (reads @ shapes(t.term)) {
    | [] => Error("only what items add up to")
    | bugs => Ok(List.dedup_and_sort(~compare=Poly.compare, bugs))
    };
  | ([id, ..._], _, _) =>
    Error(
      switch (Id.Map.find(r.whole, id)) {
      | Some(i) => Cls.show(Info.cls_of(i))
      | None => Id.str8(id)
      },
    )
  };
};

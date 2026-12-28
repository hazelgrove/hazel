open Poly;
/* MAKETERM

     This parses tile structure into term structure.
     The language syntax, as determined by Form.re, is an
     open, data-driven system, so adding a syntactic form
     there will not trigger a static error here; you must
     remember to add a case below for each new form added
     to the syntax. If it can end a definition or join module members,
     check the cuts in ItemSpans and the corresponding composition in
     Incr below. Test_IncrementalLaw compares both reads after edits.

     WARNING: This module is still structurally in flux.
   */

open Util;
let secondary_text = Secondary.get_string;
open Language;

/* The dispatch payload of a root piece is its stored form id, with
 * TokInfix collapsed to Tok: the backup-infix bit is mold-only, the
 * token means the same thing. Compound identity is trusted as
 * spelled at edit time; a Tok's meaning is re-derived from its token
 * by the Token.is_* guards below, since a tile's stored sort can be
 * stale. Incomplete tiles match no compound arm (too few kids for
 * the arm's kid pattern) and parse as holes. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type head =
  | F(Form.t) /* tile */
  | ProjWrap /* projector: in-effect acts as a convex wrapping form */
  | Sec; /* secondary: no tokens */

let head: Piece.t => head =
  Piece.get(
    _ => Sec,
    /* grout: no tile can carry token " ", so Tok(" ") is
     * collision-free and parses as hole via is_hole_label below */
    _ => F(Tok(" ")),
    (t: Tile.t) =>
      F(
        switch (t.form) {
        | TokInfix(tok) => Tok(tok)
        | f => f
        },
      ),
    _ => ProjWrap,
  );

/* "()" is spelled both by the empty-tuple token (convex position)
 * and by the nullary-ap families (postfix); the two storages must
 * parse identically in each shape position, so every "()" arm
 * accepts both. */
let is_empty_tuple_form: Form.t => bool =
  fun
  | Tok(t)
  | TokInfix(t) => Token.is_empty_tuple(t)
  | Compound(ApEmpty) => true
  | Compound(_) => false;

[@deriving (show({ with_path: false }), sexp, yojson)]
type tile = (Id.t, (head, list(Any.t)));
[@deriving (show({ with_path: false }), sexp, yojson)]
type tiles = Aba.t(tile, Any.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type unsorted =
  | Op(tiles)
  | Pre(tiles, Any.t)
  | Post(Any.t, tiles)
  | Bin(Any.t, tiles, Any.t);

type t = {
  term: Exp.t,
  terms: TermMap.t,
  term_data: TermData.t,
  projectors: Id.Map.t(Piece.projector),
  projector_list: list(Id.t),
};

let is_nary =
    (
      is_sort: Any.t => option('sort),
      is_delim: Form.t => bool,
      (delims, kids): tiles,
    )
    : option(list('sort)) =>
  if (delims
      |> List.map(~f=snd)
      |> List.for_all(
           ~f=
             fun
             | (F(f), []) => is_delim(f)
             | _ => false,
         )) {
    kids |> List.map(~f=is_sort) |> Option.all;
  } else {
    None;
  };

/* the n-ary delimiter families (all arity 1) */
let is_comma_form: Form.t => bool =
  fun
  | Compound(Comma) => true
  | _ => false;
let is_plus_form: Form.t => bool =
  fun
  | Compound(Plus) => true
  | _ => false;
let is_semi_form: Form.t => bool =
  fun
  | Compound(CellJoin) => true
  | _ => false;

let is_tuple_exp = is_nary(Any.is_exp, is_comma_form);
let is_tuple_pat = is_nary(Any.is_pat, is_comma_form);
let is_tuple_typ = is_nary(Any.is_typ, is_comma_form);
let is_tuple_tpat = is_nary(Any.is_tpat, is_comma_form);
let is_tuple_drv_exp = is_nary(Any.is_drv_exp, is_comma_form);
let is_typ_bsum = is_nary(Any.is_typ, is_plus_form);
let is_mod_seq = is_nary(Any.is_mod, is_semi_form);
let is_sig_seq = is_nary(Any.is_sig, is_semi_form);

/* A term the parse builds around KID, which is not of the sort expected
   there. Like every term that has no tile of its own, it gets an id derived
   from what it is built from, not a fresh one, so that two parses of the same
   pieces agree. */
let cross_sort_hole = (hole: list(Any.t) => 'a, kid: Any.t): IdTagged.t('a) =>
  IdTagged.derived(~salt="cross-sort", Any.rep_id(kid), hole([kid]));

/* A definition up to and including its 'in'. The whole reader already
   has the body. When 'in' ends an item, Incr supplies it at the join. */
let definition: ((head, list(Any.t))) => option(Exp.t => Exp.term) =
  fun
  | (F(Compound(Let)), [Pat(p), Exp(d)]) => Some(b => Let(p, d, b))
  | (F(Compound(ModuleExp)), [MPat(p), Exp(d)]) =>
    Some(b => ModuleExp(p, d, b))
  | (F(Compound(Theorem)), [Pat(p), Exp(d)]) =>
    Some(b => Theorem(p, d, b))
  | (F(Compound(Use)), [Typ(t)]) => Some(b => Use(t, b))
  | (F(Compound(TypeAlias)), [TPat(p), Typ(t)]) =>
    Some(b => TyAlias(p, t, b))
  /* Forms are open data, so they cannot all be listed. None is always
     right: the form is then read by its own case, or as a hole, and its
     item is parsed with its body. */
  | _ => None;
let item_of_exp = (e: Exp.t): Mod.t =>
  IdTagged.derived(~salt="mod-exp", Exp.rep_id(e), ModExp(e): Mod.term);
let cross_sort_item = kid => item_of_exp(cross_sort_hole(Exp.hole, kid));

/* Flatten a module term into a list of module items.
   Module sequences (from semicolons) are stored as MultiHole([Mod(m1), Mod(m2)])
   during parsing and need to be flattened into a proper list for Module(items).
   Non-Mod children (from broken parse states during editing) are wrapped as
   module items to isolate breakage — valid items keep their statics. Only
   those made here need registering. Re-registering an unchanged member
   would give its ids two owners when the enclosing frame is replaced. */
let rec flatten_mod =
        (~register: Mod.t => unit=ignore, m: Mod.t): list(Mod.t) =>
  switch (m.term) {
  | MultiHole(kids) =>
    List.concat_map(
      kids,
      ~f=
        fun
        | Grammar.Mod(m) => flatten_mod(~register, m)
        | kid => {
            let item: Mod.t =
              switch (kid) {
              | Exp({ term: EmptyHole, annotation }) => {
                  term: EmptyHole,
                  annotation,
                }
              | Exp({ term: Invalid(s), annotation }) => {
                  term: Invalid(s),
                  annotation,
                }
              | Exp(e) => item_of_exp(e)
              | other => cross_sort_item(other)
              };
            register(item);
            [item];
          },
    )
  | ModLet(_, _)
  | ModType(_, _)
  | ModExp(_)
  | ModuleMod(_, _)
  | ModRenamed(_, _, _)
  | ModVal(_, _)
  | EmptyHole
  | Invalid(_) => [m]
  };

/* A module expression absorbs the IDs of its body's MultiHole. Usually
   these are semicolons. A single malformed member (e.g. a lone colon)
   can be a MultiHole too. These IDs belong to the enclosing level. */
let module_body_ids = (m: Mod.t) =>
  switch (m.term) {
  | MultiHole(_) => m.annotation.ids
  | ModLet(_, _)
  | ModType(_, _)
  | ModExp(_)
  | ModuleMod(_, _)
  | ModRenamed(_, _, _)
  | ModVal(_, _)
  | EmptyHole
  | Invalid(_) => []
  };

/* Flatten a signature term into a list of signature items.
   Signature sequences (from semicolons) are stored as MultiHole([Sig(s1), Sig(s2)])
   during parsing and need to be flattened into a proper list for Sig(items).
   Non-Sig children are wrapped to isolate breakage, as flatten_mod wraps a
   module's. A hole made of an operator (its lexeme: see item_op) stays one
   item, and so does one without items in it, which keeps its ids. */
let sig_sequence = (s: Sig.t) =>
  switch (s.term) {
  | MultiHole(kids) =>
    Option.is_none(s.annotation.lexeme)
    && List.exists(kids, ~f=kid => Option.is_some(Any.is_sig(kid)))
  | _ => false
  };

let rec flatten_sig = (s: TermBase.Sig.t): list(TermBase.Sig.t) =>
  switch (s.term) {
  | MultiHole(_) when !sig_sequence(s) => [s]
  | MultiHole(kids) =>
    List.concat_map(
      ~f=
        fun
        | (Grammar.Sig(s): TermBase.Any.t) => flatten_sig(s)
        | (
            Exp(_) | Pat(_) | Typ(_) | TPat(_) | Rul(_) | Drv(_) | Mod(_) |
            MPat(_) |
            Label(_) |
            Any(_)
          ) as other => [
            cross_sort_hole(Sig.hole, other),
          ],
      kids,
    )
  | SigLet(_)
  | SigType(_, _)
  | SigModule(_)
  | EmptyHole
  | Invalid(_) => [s]
  };

let is_rules = ((ts, kids): tiles): option(Aba.t(Pat.t, Exp.t)) => {
  open OptUtil.Syntax;
  let+ ps =
    (ts: list(tile))
    |> List.map(
         ~f=fun
            | (_, (F(Compound(Rule)), [Pat(p)])) => Some(p)
            | _ => None: tile => option(TermBase.pat_t),
       )
    |> Option.all
  and+ clauses =
    kids
    |> List.map(
         ~f=fun
            | Exp(clause) => Some(clause)
            | _ => None: TermBase.any_t => option(TermBase.exp_t),
       )
    |> Option.all;
  Aba.mk(ps, clauses);
};

/* A run of rules after what they match on, `e | p => e1 | ...` */
let rules_of = (tm: unsorted): option(Rul.term) =>
  switch (tm) {
  | Bin(Exp(scrut), tiles, Exp(last_clause)) =>
    is_rules(tiles)
    |> Option.map(~f=((ps, clauses)): Rul.term =>
         Rules(scrut, List.zip_exn(ps, clauses @ [last_clause]))
       )
  | Bin(_)
  | Op(_)
  | Pre(_)
  | Post(_) => None
  };

let is_drv_rules = ((ts, kids): tiles): option(Aba.t(Drv.Pat.t, Drv.Exp.t)) => {
  open OptUtil.Syntax;
  let+ ps =
    ts
    |> List.map(
         ~f=
           fun
           | (_, (F(Compound(Rule)), [Grammar.Drv(Pat(p))])) => Some(p)
           | _ => None,
       )
    |> Option.all
  and+ clauses =
    kids
    |> List.map(
         ~f=
           fun
           | Grammar.Drv(Exp(clause)) => Some(clause)
           | _ => None,
       )
    |> Option.all;
  Aba.mk(ps, clauses);
};

let ids_of_tiles = (tiles: tiles) => List.map(~f=fst, Aba.get_as(tiles));
let ids =
  fun
  | Op(tiles)
  | Pre(tiles, _)
  | Post(_, tiles)
  | Bin(_, tiles, _) => ids_of_tiles(tiles);

let kids_of_tile = ((_id, (_head, kids)): tile) => kids;
let kids_of_tiles = (tiles: tiles) =>
  tiles
  |> Aba.map_a(kids_of_tile)
  |> Aba.join(Fn.id, kid => [kid])
  |> List.concat;
/* Shard provenance for this parse. reset installs the completion masks
   before reading an item, including on the whole-program path. */
let shard_masks: ref(Id.Map.t(IdTagged.IdTag.incomplete_mask)) =
  ref(Id.Map.empty);

/* In a member list, a concave grout stands for a missing semicolon.
   It prints like one synthesized by completion, with no shards present. */
let member_ids = tm => {
  switch (tm) {
  | Bin(_, (ops, _), _) =>
    List.iter(
      ops,
      ~f=
        fun
        | (id, (F(Tok(" ")), [])) =>
          shard_masks :=
            Id.Map.set(
              shard_masks^,
              ~key=id,
              ~data={
                present: [],
                prefixes: [],
              },
            )
        | _ => (),
    )
  | Op(_)
  | Pre(_)
  | Post(_) => ()
  };
  /* A gap now binds more tightly than a written semicolon. When the
     members are flattened, put their omitted separators back in order
     with the written ones, so the module owns all their masks. */
  switch (tm) {
  | Bin(l, ([(_, (F(Compound(CellJoin)), [])), ..._], _) as ts, r)
      when !Id.Map.is_empty(shard_masks^) =>
    let missing = (annotation: IdTagged.IdTag.t) =>
      List.filter_map(annotation.incomplete, ~f=((id, mask)) =>
        List.is_empty(mask.present) ? Some(id) : None
      );
    let gaps = (kid: Any.t) =>
      switch (kid) {
      | Mod({ term: MultiHole(_), annotation }) => missing(annotation)
      | Sig(s) when sig_sequence(s) => missing(s.annotation)
      | _ => []
      };
    gaps(l) @ List.concat(Aba.join(t => [fst(t)], gaps, ts)) @ gaps(r);
  | _ => ids(tm)
  };
};

/* The subset of this term's tiles that were completed, with their
 * originally-present shards, for the annotation. */
let get_incomplete = (ids: list(Id.t)): IdTagged.IdTag.incomplete_tiles =>
  Id.Map.is_empty(shard_masks^)
    ? []
    : ids
      |> List.filter_map(~f=id =>
           Id.Map.find(shard_masks^, id) |> Option.map(~f=mask => (id, mask))
         );

/* The parens a hole keeps for a postfix `(…)` carry the paren tile's incomplete
   mask under that tile's id, so a `)` not yet typed isn't printed. */
let hole_parens_annotation = (id: Id.t): IdTagged.IdTag.t => {
  ...IdTagged.IdTag.hole_parens(id),
  incomplete: get_incomplete([id]),
};

let kids_of_unsorted =
  fun
  | Op(tiles) => kids_of_tiles(tiles)
  | Pre(tiles, r) => kids_of_tiles(tiles) @ [r]
  /* A one-argument application that falls back to a hole keeps its parens
     as a Parens node around the argument: the bare kids alone would print as
     `b c`, losing the `( )` tile (`x:a b(c) + 1` strands the type `b(c)` in
     expression position, where it has no form). */
  | Post(l, ([(id, (F(Compound(Parens | Ap)), [kid]))], [])) => {
      let annotation = hole_parens_annotation(id);
      let kid: Any.t =
        switch (kid) {
        | Exp(e) =>
          Exp({
            annotation,
            term: Parens(e),
          })
        | Pat(p) =>
          Pat({
            annotation,
            term: Parens(p),
          })
        | Typ(t) =>
          Typ({
            annotation,
            term: Parens(t),
          })
        /* the `(b)` of `type t(b) + u = …` */
        | TPat(tp) =>
          TPat({
            annotation,
            term: Parens(tp),
          })
        | Rul(_)
        | Drv(_)
        | Mod(_)
        | Sig(_)
        | MPat(_)
        | Label(_)
        | Any(_) => kid
        };
      [l, kid];
    }
  /* `f()` falling back to a hole: the `()` has no kid, so keep it as a unit
     in the head's sort (`?:1() l]` would otherwise print as `?:1 l]`). */
  | Post(l, ([(id, (F(f), []))], [])) when is_empty_tuple_form(f) => {
      let annotation = hole_parens_annotation(id);
      [
        l,
        switch (l) {
        | Pat(_) =>
          Pat({
            annotation,
            term: Tuple([]),
          })
        | Typ(_) =>
          Typ({
            annotation,
            term: Prod([]),
          })
        /* the other sorts have no unit of their own */
        | Exp(_)
        | TPat(_)
        | Rul(_)
        | Drv(_)
        | Mod(_)
        | Sig(_)
        | MPat(_)
        | Label(_)
        | Any(_) =>
          Exp({
            annotation,
            term: Tuple([]),
          })
        },
      ];
    }
  | Post(l, tiles) => [l] @ kids_of_tiles(tiles)
  | Bin(l, tiles, r) => [l] @ kids_of_tiles(tiles) @ [r];

// Need this map to collect all structural terms,
// not just the ones recognized in Statics.
// TODO unhack
let map: ref(TermMap.t) = ref(Id.Map.empty);

/* The segment a skeleton was made from. The skeleton names its pieces by
 * index, and List.nth for each of them would be quadratic, so they are in an
 * array too, one for all the terms of the segment. */
type level = Segment.SecondaryCollection.level;

/* The levels that collecting the secondary of this parse has read, so that the
 * parse need not make their arrays and skeletons again. Empty outside go_impl. */
let levels: ref(Segment.SecondaryCollection.levels) =
  ref(Stdlib.Hashtbl.create(1));

/* An entry counts only for the very segment it was read from. No program is
 * known in which two segments begin with the same id, but this is right even
 * then. */
let level_of = (seg: Segment.t): level => {
  let read =
    switch (seg) {
    | [p, ..._] => Stdlib.Hashtbl.find_opt(levels^, Piece.id(p))
    | [] => None
    };
  switch (read) {
  | Some(level) when phys_equal(level.seg, seg) => level
  | Some(_)
  | None => {
      seg,
      pieces: Array.of_list(seg),
      skel: None,
    }
  };
};

let has_concave_grout =
  Array.exists(~f=(p: Piece.t) =>
    switch (p) {
    | Grout({ shape: Concave, _ }) => true
    | Grout({ shape: Convex, _ })
    | Tile(_)
    | Secondary(_)
    | Projector(_) => false
    }
  );

/* Segment.skel(~sort, level.seg). The collected skeleton is at sort Exp, and
 * only Mod and Sig read a segment differently: at a concave grout. */
let skel_of = (~sort: Sort.t, level: level): Skel.t => {
  switch (level.skel) {
  | Some(skel)
      when
        !Sort.equal(sort, Sort.Mod)
        && !Sort.equal(sort, Sort.Sig)
        || !has_concave_grout(level.pieces) => skel
  | Some(_)
  | None => Segment.skel(~sort, level.seg)
  };
};
/* The sort of the first piece at the root, as Segment.sort_of */
let sort_of = (skel: Skel.t, level: level): Sort.t =>
  fst(Piece.sort(level.pieces[Aba.first_a(Skel.root(skel))]));

let term_data: ref(TermData.t) = ref(Id.Map.empty);
let record_term_data = (data, sort: Sort.t, level: level, skel: Skel.t): unit =>
  Aba.get_as(Skel.root(skel))
  |> List.iter(~f=i => {
       let p = level.pieces[i];
       data :=
         Id.Map.set(
           data^,
           ~key=Piece.id(p),
           ~data=TermData.mk(p, sort, skel, level.seg),
         );
     });

/* Map to collect projector ids */
let projectors: ref(Id.Map.t(Piece.projector)) = ref(Id.Map.empty);
/* Which outer piece contributed each projector. A level can be put
   back together in parse order without reading those pieces again. */
let projector_log: ref(list((Id.t, Id.t))) = ref([]);
let projector_ids = () => List.map(projector_log^, ~f=snd);

/* Map from tile IDs to their outer secondary (before, after) */
let secondary_map: ref(Segment.SecondaryCollection.secondary_map) =
  ref(Id.Map.empty);

/* Look up outer secondary for a term by its representative ID */
let get_secondary = (ids: list(Id.t)): IdTagged.IdTag.secondary_runs =>
  switch (ids) {
  | [id, ..._] =>
    Id.Map.find(secondary_map^, id)
    |> Option.value(~default=IdTagged.IdTag.empty_secondary)
  | [] => IdTagged.IdTag.empty_secondary
  };

/* A child may already have been read in full, or just grouped by
   its skeleton. The exact child matters: a let also has a pattern. */
type supplied =
  | Parsed(Any.t, list(Id.t))
  | Grouped(Skel.t);
type hook = {
  source: Segment.t,
  supplied,
};
let body_hooks: ref(Id.Map.t(hook)) = ref(Id.Map.empty);
let hook_for = (id, seg) =>
  Option.filter(Id.Map.find(body_hooks^, id), ~f=h
    /* ItemSpans.memo can retain this child across a rebuilt list.
       Reading it again would also give its entries to the parent, whose
       next replacement could erase the bindings of unchanged members. */
    => Segment.ptr_eq(h.source, seg));

/* Surface spelling of the token a *_term branch just parsed, when its
 * canonical print differs (int/float spellings, hole tokens), or the
 * operator a hole is made of (lone_op). Set by a branch after its kids
 * are built, and taken (and cleared) by the sort wrapper immediately
 * after — so the value can never leak across terms. */
let pending_lexeme: ref(option(string)) = ref(None);
let set_lexeme = (t: Token.t): unit => pending_lexeme := Some(t);
let take_lexeme = (): option(string) => {
  let l = pending_lexeme^;
  pending_lexeme := None;
  l;
};

/* Capture the spelling and masks while reading this item. A definition
   can get its body later, after the next item's parse has started. */
let surface = (~lexeme, ids) =>
  IdTagged.mk(
    ~incomplete=get_incomplete(ids),
    ~lexeme,
    ids,
    get_secondary(ids),
  );

/* Register the wrapped term under every id and build its annotation
 * from those same ids (present-shard masks, outer secondary, optional
 * surface lexeme). Callers take_lexeme() BEFORE calling, never inside:
 * exp's Drv-reparse branch relies on the top-of-exp take to discard a
 * lexeme set by a discarded unknown-op parse. */
let return = (wrap, ~lexeme=None, ids, term) => {
  let tm = surface(~lexeme, ids, term);
  map := TermMap.set_all(ids, wrap(tm), map^);
  tm;
};

/* An expression kept whole inside a hole of another sort. Both are built from
 * the same root tiles, so both carry the same ids, and `return` would record
 * the whitespace around those tiles on each: printing the term then doubles
 * it. The outer term owns it, so the kid gives it up. */
let hosted_exp = (e: Exp.t): Any.t =>
  Exp({
    ...e,
    annotation: {
      ...e.annotation,
      secondary: IdTagged.IdTag.empty_secondary,
    },
  });

/* The items of a signature's body. A stray form was in a hole with its ids
 * (hosted_exp), as an item; flatten_sig puts it into one with an id of its
 * own, so the ids are the form's again. */
let split_sig = (body: Sig.t) => {
  let items = flatten_sig(body);
  List.iter(items, ~f=item =>
    switch (item.term) {
    | MultiHole(kids) =>
      List.iter(kids, ~f=kid
        /* Restore only the entries masked by the enclosing item. A
           synthetic label around an expression has no tile of its own. */
        =>
          switch (TermMap.find(map^, Any.rep_id(kid))) {
          | Some(Sig(_)) => map := TermMap.set_all(Any.ids(kid), kid, map^)
          | _ => ()
          }
        )
    | SigLet(_)
    | SigType(_, _)
    | SigModule(_)
    | EmptyHole
    | Invalid(_) => ()
    }
  );
  /* The braces adopt exactly the separators that flatten_sig removes.
     A sequence can include a stray expression beside a declaration,
     as in `:{x\nlet y}`. The missing separator then belongs to the
     braces too, so its mask survives. */
  (items, sig_sequence(body) ? body.annotation.ids : []);
};

/* Track IDs that are "adopted" from inner terms into outer multi-tile forms.
 *
 * PROBLEM: List literals and case expressions are multi-tile forms where the
 * delimiters (`[`/`]`, `case`/`end`) combine with inner delimiters (commas,
 * `|`/`=>` rules) to form a single term. During bottom-up parsing, the inner
 * content is first parsed as a separate term (Tuple or Rules), creating
 * term_data entries. When the outer delimiters are matched, the inner term
 * is absorbed and its IDs become part of the outer term. However, the
 * term_data entries for these adopted IDs retain stale skeleton/segment info
 * from the inner term, breaking the invariant that term_data[id] reflects
 * the actual term that id belongs to.
 *
 * SOLUTION: Track adopted IDs at absorption points (ListLit, Match, ListLit
 * patterns), then consolidate their term_data entries to match the outer
 * term's data after parsing completes. This is O(k) where k is the number
 * of adopted IDs, rather than O(n) over all term_data entries.
 *
 * EXAMPLE: This inconsistency can cause issues for any code that relies on
 * term_data for spatial reasoning. For instance, with `[1, 2]` formatted as:
 *   [
 *     1, 2
 *   ]
 * The comma is first parsed as part of a Tuple on row 1, creating term_data
 * with a skeleton spanning only row 1. When `[`/`]` absorbs this into a
 * ListLit, the comma's term_data still has the Tuple's skeleton. MultiProbe
 * uses term_data to find terms ending on each row, so it sees a "phantom
 * tuple" on row 1 and selects it for probing, but Arms can't find the
 * correct term to draw decorations for. Consolidation fixes this by giving
 * the comma the ListLit's skeleton, so lookups return the correct spatial
 * extent.
 *
 * NOTE: This is somewhat ad-hoc - these absorption forms don't have first-class
 * syntactic support, so we handle them imperatively at each absorption site.
 * A cleaner solution would require richer syntax representation for multi-tile
 * forms, but this targeted fix avoids that complexity. */
let adopted_ids: ref(list(Id.t)) = ref([]);

/* A tuple owns its entries' `=` tiles, as it owns its commas */
let own_eq_tiles = (entries: list(TupleEntry.t('v)), tuple: Any.t): unit => {
  let eq_ids = TupleEntry.eq_ids(entries);
  map := TermMap.set_all(eq_ids, tuple, map^);
  adopted_ids := eq_ids @ adopted_ids^;
};

/* Strip a projector from a segment and log it in the map */
let log_projector = (outer, pr: Base.projector): unit => {
  projectors := Id.Map.set(projectors^, ~key=pr.id, ~data=pr);
  projector_log := [(outer, pr.id), ...projector_log^];
};

/* Convert IdTagged secondary to ConstructorMap secondary.
   Both use the same Secondary.t type, so this is just a type cast. */
let to_variant_secondary =
    (sec: IdTagged.IdTag.secondary_runs): ConstructorMap.secondary_runs => sec;

let parse_sum_term: Typ.t => ConstructorMap.variant(Typ.t) =
  fun
  | { term: Var(ctr), annotation: { ids, secondary, _ } } =>
    Variant(
      TyVar.written(ctr),
      {
        ids,
        secondary: to_variant_secondary(secondary),
        before_argument: [],
      },
      None,
    )
  | {
      term:
        TypParamAp(
          {
            term: Var(ctr),
            annotation:
              {
                ids: ids_ctr,
                secondary: (inner_before, before_argument),
                _,
              },
          },
          u,
        ),
      annotation: { ids: ids_ap, secondary: (_, outer_after), _ },
    } => {
      /* `Cons(a, b)` in a sum-type position is a *constructor variant* with
         a tuple payload, not a type-level multi-argument application. The
         outer parser produces `TypParamAp(Cons, TypTuple([a, b]))` because the
         comma-list looked like a multi-arg apply syntactically; here we
         unwrap the TypTuple back to a `Prod` so the payload is a regular
         tuple type, with its labeled entries. A payload defers nothing, so
         a `_` in it is an invalid type again. */
      let rec undefer_slot = (slot: Typ.t): Typ.t =>
        switch (slot.term) {
        | Deferral =>
          let slot: Typ.t = {
            ...slot,
            term: Unknown(Hole(Invalid(Token.wild))),
          };
          map := TermMap.set_all(IdTagged.ids(slot), Typ(slot), map^);
          slot;
        | Projector(pr, inner) =>
          let inner = undefer_slot(inner);
          let slot: Typ.t = {
            ...slot,
            term: Projector(pr, inner),
          };
          map := TermMap.set_all(IdTagged.ids(slot), Typ(slot), map^);
          slot;
        /* Only a deferral (possibly folded) is reverted in a constructor payload. */
        | _ => slot
        };
      let u = TypDeferral.map_slots(u, ~f=undefer_slot);
      let payload: Typ.t =
        switch (TypDeferral.group(u)) {
        | Some(ts) =>
          let entries = List.map(~f=Typ.entry_of_arg, ts);
          let payload: Typ.t = {
            term: Prod(entries),
            annotation: u.annotation,
          };
          map := TermMap.set_all(IdTagged.ids(payload), Typ(payload), map^);
          own_eq_tiles(entries, Typ(payload));
          payload;
        | None => u
        };
      Variant(
        TyVar.written(ctr),
        {
          ids: ids_ctr @ ids_ap,
          secondary: (inner_before, outer_after),
          before_argument,
        },
        Some(payload),
      );
    }
  /* Constructor applications in sum type definitions are implemented as having type sort;
     until they are reimplemented as their own sort, we must prevent these from being parsed
     into types, where they can go on to mess with statics. So typ_term reads one as a hole
     of the constructor and its parenthesized argument (its Post case), and it is recognized
     here, when a sum type definition is parsed. */
  | {
      term:
        Unknown(
          Hole(
            MultiHole([
              Typ({
                term: Var(ctr),
                annotation:
                  {
                    ids: ids_ctr,
                    secondary: (inner_before, before_argument),
                    _,
                  },
              }),
              Typ({
                term: Parens(u),
                annotation: { incomplete, _ } as parens,
              }),
            ]),
          ),
        ),
      annotation: { ids: [ap_id], secondary: (_, outer_after), _ },
    }
      /* Only a postfix keeps the opening token. In `A !!! (Int)` the parens
         belong to the right operand and the operator must survive. */
      when IdTagged.IdTag.is_hole_parens(parens) =>
    /* For constructor applications, use the inner before (constructor's leading space)
       and outer after (trailing space on the whole application) for round-tripping.
       An argument whose `)` is still to be typed carries the parens' mask, so
       the application prints without one. */
    Variant(
      TyVar.written(ctr),
      {
        ids: ids_ctr @ [ap_id],
        secondary: (inner_before, outer_after),
        before_argument,
      },
      Some({
        ...u,
        annotation: {
          ...u.annotation,
          incomplete: u.annotation.incomplete @ incomplete,
        },
      }),
    )
  /* Only a name or its application declares a constructor. Keep any
     other entry intact for the diagnostic and for printing. */
  | t => BadEntry(t);

/* Normalize the tpat kid of a `poly` / `abs` / `typfun` binder: a
   comma-separated binder list `a, b, …` arrives as a
   `MultiHole([TPat(a), TPat(b), …])` (see the `Bin` case of
   `tpat_term`) and is lifted to `Tuple([a, b, …])`, inside any
   parentheses, which are kept. Any other tpat is returned unchanged. */
/* A tpat `MultiHole` is a comma list only if its root tile is a comma:
   a concave grout (`a ⧖ b`, or juxtaposed `a b` in the editor) gives a
   `MultiHole` of the same shape, which must stay a hole. A projector on
   a `TPat` has no term node of its own (`ProjWrap`), so its id stands in
   for the folded segment and we unwrap it to inspect the inner root. */
let rec is_comma_piece = (p: Piece.t): bool =>
  switch (p) {
  | Tile(_) => Piece.is_comma(p)
  | Projector({ syntax, _ }) =>
    let seg = Piece.unparenthesize(syntax);
    switch (Segment.skel(seg)) {
    | Bin(_, root, _)
    | Op(root) =>
      switch (List.nth(seg, Aba.first_a(root))) {
      | Some(inner) => is_comma_piece(inner)
      | None => false
      }
    | Pre(_)
    | Post(_) => false
    };
  | Grout(_)
  | Secondary(_) => false
  };

let is_comma_tpat_list = (tp: TPat.t): bool =>
  switch (TermData.root_piece(IdTagged.rep_id(tp), term_data^)) {
  | Some(p) => is_comma_piece(p)
  | None => false
  };

let rec binder_of_tpat = (tpat: TPat.t): TPat.t =>
  switch (IdTagged.term_of(tpat)) {
  | MultiHole(els) when is_comma_tpat_list(tpat) =>
    /* A list of binders holds only type patterns, or it stays a hole. */
    switch (List.map(els, ~f=Any.is_tpat) |> Option.all) {
    | Some([_, ..._] as tps) => {
        ...tpat,
        term: Tuple(tps),
      }
    | Some([])
    | None => tpat
    }
  | Parens(inner) => {
      ...tpat,
      term: Parens(binder_of_tpat(inner)),
    }
  | MultiHole(_)
  | Var(_)
  | Param(_)
  | Tuple(_)
  | Invalid(_)
  | EmptyHole => tpat
  };

/* The token of a single-token form (grout's pseudo-token " " excluded):
   the lexeme an unknown-operator hole records. Label-derived, so a
   defined operator stranded at a foreign sort (a Compound) counts too. */
let op_lexeme = (f: Form.t): option(Token.t) =>
  switch (Form.label_of(f)) {
  | [t] when !String.equal(t, " ") => Some(t)
  | _ => None
  };

/* What the atom that a pattern's minus and literal fold into takes over from
   the literal: its ids; its whitespace, which the minus's tile, the atom's
   own, does not have; and as the lexeme everything written from the minus to
   the last digit. Its whitespace goes after the atom's own, and the lexeme
   tells how much of it stood before the digits (ExpToSegment.negative_pat). */
let adopt_literal = (~minus_id: Id.t, literal: Pat.t): list(Id.t) => {
  let { ids, secondary: (inside, after), lexeme, _ }: IdTagged.IdTag.t =
    literal.annotation;
  let (before, _) = get_secondary([minus_id]);
  secondary_map :=
    Id.Map.set(secondary_map^, ~key=minus_id, ~data=(before, inside @ after));
  Option.iter(lexeme, ~f=digits =>
    set_lexeme(
      String.concat(
        [
          "-",
          ...List.map(inside, ~f=(w: Secondary.t) =>
               secondary_text(w.content)
             ),
        ]
        @ [digits],
      ),
    )
  );
  adopted_ids := ids @ adopted_ids^;
  ids;
};

/* The operator a form is, when it is one single-token tile around its
   operands, or several of one operator between them (`x, y, z`). A hole made
   of such a form records the operator as its lexeme, whatever the operands'
   sorts, so the hole prints the operator back (`x !!! y`, `? !!! rec`, a
   stranded `:: x`): in an expression, a pattern, a type or a type pattern, and
   among a module's or a signature's items (item_op). A derivation's holes
   don't keep it. The elaborator reads the lexeme as a stuck application, so
   juxtaposition must not carry one: grout, whose pseudo-token is " ", has none
   (see op_lexeme). */
let lone_op: unsorted => option(Token.t) =
  fun
  | Pre(([(_, (F(f), []))], []), _) => op_lexeme(f)
  | Bin(_, ([(_, (F(f), [])), ...tiles], _), _)
      when
        List.for_all(tiles, ~f=((_, tile)) =>
          switch (tile) {
          | (F(f'), []) => Poly.equal(f, f')
          | _ => false
          }
        ) =>
    op_lexeme(f)
  | Op(_)
  | Pre(_)
  | Post(_)
  | Bin(_) => None;

/* The kids of a form no case reads, for the hole it becomes. Not only a
   read: it also records the form's operator, when it is one, as the
   pending lexeme (set_lexeme), which the hole's node then takes; so call
   it once, where the hole is made. */
let hole_kids = (tm: unsorted): list(Any.t) =>
  switch (rules_of(tm)) {
  /* Rules outside of a `case`, as those in the pattern of
     `case 1 | _ | _ => m => 1 end`, stay together, so that the hole prints
     their `|` and `=>` back. The whitespace is the hole's (see hosted_exp). */
  | Some(rules) =>
    let ids = ids(tm);
    [
      Rul({
        term: rules,
        annotation:
          IdTagged.IdTag.mk(
            ~incomplete=get_incomplete(ids),
            ids,
            IdTagged.IdTag.empty_secondary,
          ),
      }),
    ];
  | None =>
    Option.iter(~f=set_lexeme, lone_op(tm));
    kids_of_unsorted(tm);
  };

/* The operator a hole among a module's or a signature's items is made of.
   Such a hole stays one item, so that its print writes the operator back;
   any other is a run of items with junk between them, which flatten_mod
   and flatten_sig split so that the items still bind. The `;` between
   items is not one: splitting writes it back. */
let item_op = (tm: unsorted): option(Token.t) =>
  switch (tm) {
  | Bin(_, ([(_, (F(f), [])), ..._], _), _) when is_semi_form(f) => None
  | Op(_)
  | Pre(_)
  | Post(_)
  | Bin(_) =>
    /* only a token the printer writes back as an operator: a
       signature's stranded `let` is none */
    Option.filter(lone_op(tm), ~f=Form.is_op_lexeme)
  };

let is_hole_label = Form.is_hole_label;

/* A construct whose root tiles are all exp-only forms (if/then/else,
   case/end, ...) stranded in a non-exp context: no typ/pat pattern can
   match it, so without rerouting it falls to hole() and the tiles are
   dropped on print. Labels with a mold at the host sort (parens,
   lists, ->) are NOT rerouted — the sorted cases handle those. */
let is_exp_only_head = (~host: Sort.t, h: head): bool =>
  switch (h) {
  | F(f) =>
    let label = Form.label_of(f);
    List.length(label) >= 2
    && (
      switch (Form.base_candidates(label)) {
      | [] => false
      | cands =>
        List.exists(
          ~f=((_, m): (Form.t, Mold.t)) => Sort.equal(m.out, Sort.Exp),
          cands,
        )
        && List.for_all(
             ~f=((_, m): (Form.t, Mold.t)) => m.out != host,
             cands,
           )
      }
    );
  | ProjWrap
  | Sec => false
  };

let root_heads: unsorted => list(head) = tm => {
  let of_tiles = (tiles: tiles) =>
    Aba.get_as(tiles) |> List.map(~f=((_, (h, _))) => h);
  switch (tm) {
  | Op(tiles)
  | Pre(tiles, _)
  | Post(_, tiles)
  | Bin(_, tiles, _) => of_tiles(tiles)
  };
};

let all_exp_only = (~host: Sort.t, tm: unsorted): bool =>
  switch (root_heads(tm)) {
  | [] => false
  | heads => List.for_all(~f=is_exp_only_head(~host), heads)
  };

/* Would the reader keep this printed expression whole in a hole of
   the host sort? Check the root forms, as in all_exp_only. */
let hosts_expression = (~host, seg: Segment.t) =>
  try({
    let roots = Segment.skel(seg) |> Skel.root |> Aba.get_as;
    let pieces = Array.of_list(seg);
    List.for_all(roots, ~f=i => is_exp_only_head(~host, head(pieces[i])));
  }) {
  | Skel.Nonconvex_segment => false
  };

/* What an operator joins among the items of a module or a signature: a `?`
   there is a hole of an expression, as the hole that a missing operand leaves
   is. */
let is_exp_kid: Any.t => bool =
  fun
  | Exp(_) => true
  | _ => false;
let joined_by_op = (~only_exps=false, kids: list(Any.t)) => {
  let operands =
    List.map(kids, ~f=kid =>
      switch (kid) {
      | Grammar.Mod({ term: EmptyHole, annotation })
      | Sig({ term: EmptyHole, annotation }) =>
        Grammar.Exp({
          term: EmptyHole,
          annotation,
        })
      | _ => kid
      }
    );
  if (only_exps && !List.for_all(operands, ~f=is_exp_kid)) {
    kids;
  } else {
    /* Register changes of sort only when this reading was taken. */
    List.iter2_exn(kids, operands, ~f=(kid, operand) =>
      if (!phys_equal(kid, operand)) {
        map := TermMap.set_all(Any.ids(operand), operand, map^);
      }
    );
    operands;
  };
};
/* A kid at the expected sort, else the kid in a cross-sort hole */
let exp_kid = (kid: Any.t): Exp.t =>
  switch (kid) {
  | Exp(e) => e
  | Pat(_)
  | Typ(_)
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | MPat(_)
  | Label(_)
  | Any(_) => cross_sort_hole(Exp.hole, kid)
  };
let pat_kid = (kid: Any.t): Pat.t =>
  switch (kid) {
  | Pat(p) => p
  | Exp(_)
  | Typ(_)
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | MPat(_)
  | Label(_)
  | Any(_) => cross_sort_hole(Pat.hole, kid)
  };
let typ_kid = (kid: Any.t): Typ.t =>
  switch (kid) {
  | Typ(t) => t
  | Exp(_)
  | Pat(_)
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Sig(_)
  | MPat(_)
  | Label(_)
  | Any(_) => cross_sort_hole(Typ.hole, kid)
  };

/* What the comma case made a labeled entry is a singleton tuple again where
   the commas make no tuple: an element of a list literal, as in [l=32, 1],
   or an argument of a type application, as in T(a=Int, b) */
let standalone_entry =
    (
      ~tuple: list(TupleEntry.t(IdTagged.t('term))) => 'term,
      ~any: IdTagged.t('term) => Any.t,
      entry: TupleEntry.t(IdTagged.t('term)),
    )
    : IdTagged.t('term) =>
  switch (entry) {
  | Unlabeled(v) => v
  | Labeled(eq, l, v) =>
    let singleton: IdTagged.t('term) = {
      term: tuple([Labeled(IdTagged.IdTag.mk_internal(eq.ids), l, v)]),
      annotation: eq,
    };
    map := TermMap.set_all(eq.ids, any(singleton), map^);
    singleton;
  };

/* The argument of `T(…)` or `e@<…>` as parsed: a bare comma list supplies
   several arguments at once, one `TypTuple`, matching `T`'s tuple-arrow kind
   or `e`'s binder list, while `(a, b)` in its own parentheses is a single
   tuple argument. Each argument is a type of its own, so a labeled one is a
   tuple of one label, as it is in `T(a=Int)`. The `TypTuple` reuses the
   comma list's annotation so tile ids stay aligned. */
let typ_args = (arg: Typ.t): Typ.t =>
  switch (Typ.tuple_elements(arg)) {
  | Some(entries) =>
    let arg_of_entry =
      standalone_entry(
        ~tuple=(entries): Typ.term => Prod(entries),
        ~any=ty => Typ(ty),
      );
    let args: Typ.t = {
      term: TypTuple(List.map(~f=arg_of_entry, entries)),
      annotation: arg.annotation,
    };
    map := TermMap.set_all(IdTagged.ids(args), Typ(args), map^);
    args;
  | None => arg
  };

/* The argument of `T(…)`, with each slot written `_` deferred. A `_` is read
   before what it stands in, as the invalid type it is anywhere else. */
let typ_param_args = (arg: Typ.t): Typ.t => {
  let rec defer_slot = (slot: Typ.t): Typ.t =>
    switch (slot.term) {
    | Unknown(Hole(Invalid(t))) when Token.is_wild(t) =>
      let slot: Typ.t = {
        ...slot,
        term: Deferral,
      };
      map := TermMap.set_all(IdTagged.ids(slot), Typ(slot), map^);
      slot;
    | Projector(pr, inner) =>
      let inner = defer_slot(inner);
      let slot: Typ.t = {
        ...slot,
        term: Projector(pr, inner),
      };
      map := TermMap.set_all(IdTagged.ids(slot), Typ(slot), map^);
      slot;
    /* Only a `_` by itself (possibly folded) is deferred: see TypDeferral.is_deferral. */
    | _ => slot
    };
  typ_args(arg) |> TypDeferral.map_slots(~f=defer_slot);
};

let module_body = (skel, level: level) =>
  ItemSpans.grouped_body(level.pieces, skel);

let module_definition: unsorted => option(TermBase.Mod.term) =
  fun
  /* ModLet: let p = e - the pattern is inside the tile, expression is the body */
  | Pre(([(_id, (F(Compound(ModLet)), [Pat(p)]))], []), Exp(e)) =>
    Some(ModLet(p, e))
  /* ModuleMod: module M = e - MPat inside tile, expression is the body */
  | Pre(([(_id, (F(Compound(ModuleMod)), [MPat(mp)]))], []), Exp(e)) =>
    Some(ModuleMod(mp, e))
  /* ModType: type t = T - the tpat is inside the tile, type is the body */
  | Pre(([(_id, (F(Compound(ModType)), [TPat(tp)]))], []), Typ(ty)) =>
    Some(ModType(tp, ty))
  /* No other form binds a name in a module. */
  | _ => None;

/* Which sort an unresolved position reads at, and the sorts a root
   passes to its operands. The item parse restores the same term ranges
   in the enclosing level, using these rules too. */
let resolved = (skel, level) =>
  switch (sort_of(skel, level)) {
  | Any => Sort.Exp
  | s => s
  };

let between = (left, right) => {
  let (_, l) = Piece.nib_sorts(left);
  let (r, _) = Piece.nib_sorts(right);
  Sort.equal(l, r) ? l : Sort.Any;
};
let sides = root => {
  let (l, _) = Option.value_exn(Piece.nibs(Aba.first_a(root)));
  let (_, r) = Option.value_exn(Piece.nibs(Aba.last_a(root)));
  (l.sort, r.sort);
};

/* Visit a binary node's right operand first, making the order of
   projector actions explicit in both the parser and its outer frame. */
let binary_operands = (left, l, right, r) => ((right, r), (left, l));

let rec go_s = (~outer=?, s: Sort.t, skel: Skel.t, level: level): Any.t => {
  let unsorted = unsorted_in(~outer?);
  switch (s) {
  | Drv(drv) =>
    let (sort, read) = derivation(drv);
    read(unsorted(sort, skel, level));
  | Pat => Pat(pat(unsorted(Pat, skel, level)))
  | TPat => TPat(tpat(unsorted(TPat, skel, level)))
  | Typ => Typ(typ(unsorted(Typ, skel, level)))
  | Exp => Exp(exp(unsorted(Exp, skel, level)))
  | Rul => Rul(rul(unsorted(Rul, skel, level)))
  | Mod => Mod(mod_(unsorted(Mod, module_body(skel, level), level)))
  | Sig => Sig(sig_(unsorted(Sig, skel, level)))
  | MPat => MPat(mpat(unsorted(MPat, skel, level)))
  | Label =>
    /* Parse at the root tile's own sort, which is Label only for a real
       label: `x + y` left of a lone `=` stays an Exp and is not shown as
       misplaced. An unresolved root defaults to Exp, as below. */
    let root = resolved(skel, level);
    Label(label(root, unsorted(root, skel, level)));
  | Any => go_s(~outer?, resolved(skel, level), skel, level)
  };
}
/* Judgements, contexts and propositions are read as expressions.
   Use that same sort when recording a term's place in a larger frame. */
and derivation = (drv: DrvSort.t): (Sort.t, unsorted => Any.t) =>
  switch (drv) {
  | Jdmt
  | Ctx
  | Prop
  | Exp => (Drv(Exp), (tm => Drv(Exp(drv_exp(tm)))))
  | Pat => (Drv(Pat), (tm => Drv(Pat(drv_pat(tm)))))
  | Typ => (Drv(Typ), (tm => Drv(Typ(drv_typ(tm)))))
  | TPat => (Drv(TPat), (tm => Drv(TPat(drv_tpat(tm)))))
  }
and drv_exp = unsorted => {
  let (term, inner_ids) = drv_exp_term(unsorted);
  let ids = ids(unsorted) @ inner_ids;
  return(e => Drv(Exp(e)), ids, term);
}
and drv_exp_term: unsorted => (Drv.Exp.term, list(Id.t)) = {
  let ret = (tm: Drv.Exp.term) => (tm, []);
  let hole: unsorted => DrvTermBase.exp_term = unsorted =>
    Hole(Any.drv_hole(kids_of_unsorted(unsorted)));
  fun
  | Op(([(_id, t)], [])) as tm =>
    switch (t) {
    /* "()" must mean Triv under both its storages; this is the
     * nullary-ap one, Tok("()") hits is_empty_tuple below */
    | (F(Compound(ApEmpty)), []) => ret(Triv)
    | (F(Tok(t)), []) =>
      switch (t) {
      | "Truth" => ret(Truth)
      | "Falsity" => ret(Falsity)
      | "True" => ret(True)
      | "False" => ret(False)
      | _ when Token.is_wild(t) => ret(ExpHole)
      | _ when Token.is_empty_list(t) => ret(Ctx([]))
      | _ when Token.is_empty_tuple(t) => ret(Triv)
      | _ when Token.is_int(t) => ret(NumLit(Bigint.of_string(t)))
      | _
          when
            Token.is_var(t)
            && String.length(t) > 1
            && String.equal(String.sub(t, ~pos=0, ~len=1), "$") =>
        ret(Quote(t))
      | _ when Token.is_typ_var(t) => ret(Var(t))
      | _ => ret(hole(tm))
      }
    | (F(Compound(Val)), [Drv(Exp(e))]) => ret(Val(e))
    | (F(Compound(Valid)), [Drv(Typ(t))]) => ret(Type(t))
    | (F(Compound(ListLit)), [Drv(Exp(body))]) =>
      switch (body.term) {
      | Tuple(es) => (Ctx(es), IdTagged.ids(body))
      | Pair(e1, e2) => (Ctx([e1, e2]), IdTagged.ids(body))
      | _ => ret(Ctx([body]))
      }
    | (F(Compound(Parens)), [Drv(Exp(body))]) =>
      switch (body.term) {
      /* A standard Drv pair is parenthesised, so here we collapse
         [Parens(Tuple(e1, e2))] into [Pair(e1, e2)]. */
      | Tuple([e1, e2]) => (Pair(e1, e2), IdTagged.ids(body))
      | _ => ret(Parens(body))
      }
    | (F(Compound(Case)), [Drv(Exp(body))]) =>
      switch (body.term) {
      | Case(_) as term => (term, IdTagged.ids(body))
      | _ => ret(hole(tm))
      }
    | _ => ret(hole(tm))
    }
  | Bin(Drv(Exp(l)), ([(_id, (F(op), []))], []), Drv(Exp(r))) as tm =>
    switch (op) {
    | Compound(Eval) => ret(Eval(l, r))
    | Compound(Entail) => ret(Entail(l, r))
    | Compound(Comma) => ret(Tuple([l, r]))
    | Compound(Cons) => ret(Cons(l, r))
    | Compound(ListConcat) => ret(Concat(l, r))
    | Compound(And) => ret(And(l, r))
    | Compound(LogicalOrLegacy) => ret(Or(l, r))
    | Compound(Impl) => ret(Impl(l, r))
    | Compound(Plus) => ret(BinOp(Plus, l, r))
    | Compound(Minus) => ret(BinOp(Minus, l, r))
    | Compound(Times) => ret(BinOp(Times, l, r))
    | Compound(Equals) => ret(BinOp(Eq, l, r))
    | Compound(Lt) => ret(BinOp(Lt, l, r))
    | Compound(Gt) => ret(BinOp(Gt, l, r))
    | Compound(Dot) =>
      switch (r.term) {
      | Var("fst") => (PrjL(l), IdTagged.ids(r))
      | Var("snd") => (PrjR(l), IdTagged.ids(r))
      | _ => ret(hole(tm))
      }
    | _ => ret(hole(tm))
    }
  | Bin(Drv(Exp(l)), tiles, Drv(Exp(r))) as tm =>
    switch (is_tuple_drv_exp(tiles)) {
    | Some([]) => ret(Pair(l, r))
    | Some(between_kids) => ret(Tuple([l] @ between_kids @ [r]))
    | None =>
      switch (is_drv_rules(tiles)) {
      | Some(([x, y], [e1])) => ret(Case(l, x, e1, y, r))
      | _ => ret(hole(tm))
      }
    }
  | Bin(Drv(Exp(l)), ([(_id, (F(op), []))], []), Drv(Typ(r))) as tm =>
    switch (op) {
    | Compound(TypeAsc) => ret(HasType(l, r))
    | Compound(Syn) => ret(Syn(l, r))
    | Compound(Lte) => ret(Ana(l, r))
    | _ => ret(hole(tm))
    }
  | Pre(([(id, t)], []), Drv(Exp(r))) as tm =>
    switch (t) {
    | (F(Compound(UnaryMinus)), []) => ret(Neg(r))
    | (F(Compound(Not)), []) =>
      ret(
        Impl(
          r,
          IdTagged.derived(~salt="falsity", id, Falsity: Drv.Exp.term),
        ),
      )
    | (F(Compound(UnaryEntail)), []) =>
      ret(
        Entail(
          IdTagged.derived(~salt="empty-ctx", id, Ctx([]): Drv.Exp.term),
          r,
        ),
      )
    | (F(Compound(If)), [Drv(Exp(cond)), Drv(Exp(conseq))]) =>
      ret(If(cond, conseq, r))
    | (F(Compound(Let)), [Drv(Pat(pat)), Drv(Exp(def))]) =>
      ret(Let(pat, def, r))
    | (F(Compound(Fix)), [Drv(Pat(pat))]) => ret(Fix(pat, r))
    | (F(Compound(Fun)), [Drv(Pat(pat))]) => ret(Fun(pat, r))
    | _ => ret(hole(tm))
    }
  | Pre(([(_id, (hd, [Drv(Typ(l))]))], []), Drv(Typ(r))) as tm =>
    switch (hd) {
    | F(Compound(Consistent)) => ret(Consistent(l, r))
    | F(Compound(MatchedArrow)) => ret(MatchedArrow(l, r))
    | F(Compound(MatchedProd)) => ret(MatchedProd(l, r))
    | F(Compound(MatchedSum)) => ret(MatchedSum(l, r))
    | _ => ret(hole(tm))
    }
  | Post(Drv(Exp(l)), ([(_id, t)], [])) as tm =>
    switch (t) {
    | (F(Compound(Ap)), [Drv(Exp(r))]) =>
      switch (l.term) {
      | Var("L") => (InjL(r), IdTagged.ids(l))
      | Var("R") => (InjR(r), IdTagged.ids(l))
      | Var("roll") => (Roll(r), IdTagged.ids(l))
      | Var("unroll") => (Unroll(r), IdTagged.ids(l))
      | _ => ret(Ap(l, r))
      }
    | _ => ret(hole(tm))
    }
  | _ as tm => ret(hole(tm));
}
and drv_pat = unsorted => {
  let (term, inner_ids) = drv_pat_term(unsorted);
  let ids = ids(unsorted) @ inner_ids;
  return(p => Drv(Pat(p)), ids, term);
}
and drv_pat_term: unsorted => (Drv.Pat.term, list(Id.t)) = {
  let ret = (tm: Drv.Pat.term) => (tm, []);
  let hole: unsorted => DrvTermBase.pat_term = unsorted =>
    Hole(Any.drv_hole(kids_of_unsorted(unsorted)));
  fun
  | Op(([(_id, (F(Tok(t)), []))], [])) as tm =>
    switch (t) {
    | _
        when
          Token.is_var(t)
          && String.length(t) > 1
          && String.equal(String.sub(t, ~pos=0, ~len=1), "$") =>
      ret(Quote(t))
    | _ when Token.is_typ_var(t) => ret(Var(t))
    | _ => ret(hole(tm))
    }
  | Op(([(_id, (F(Compound(Parens)), [Drv(Pat(body))]))], [])) =>
    ret(Parens(body))
  | Post(Drv(Pat(l)), ([(_id, (F(Compound(Ap)), [Drv(Pat(r))]))], [])) as tm =>
    switch (l.term) {
    | Var("L") => (InjL(r), IdTagged.ids(l))
    | Var("R") => (InjR(r), IdTagged.ids(l))
    | _ => ret(hole(tm))
    }
  | Bin(
      Drv(Pat(l)),
      ([(_id, (F(Compound(TypeAsc)), []))], []),
      Drv(Typ(r)),
    ) =>
    ret(Cast(l, r))
  | Bin(
      Drv(Pat(l)),
      ([(_id, (F(Compound(Comma)), []))], []),
      Drv(Pat(r)),
    ) =>
    ret(Pair(l, r))
  | _ as tm => ret(hole(tm));
}

and drv_typ = unsorted => {
  let (term, inner_ids) = drv_typ_term(unsorted);
  let ids = ids(unsorted) @ inner_ids;
  return(ty => Drv(Typ(ty)), ids, term);
}
and drv_typ_term: unsorted => (Drv.Typ.term, list(Id.t)) = {
  let ret = (tm: Drv.Typ.term) => (tm, []);
  let hole: unsorted => DrvTermBase.typ_term = unsorted =>
    Hole(Any.drv_hole(kids_of_unsorted(unsorted)));
  fun
  | Op(([(_id, (F(Tok(t)), []))], [])) as tm =>
    switch (t) {
    | "Num" => ret(Num)
    | "Bool" => ret(Bool)
    | "1"
    | "Unit" => ret(Unit)
    | _ when Token.is_explicit_hole(t) || Token.is_implicit_hole_marker(t) =>
      ret(TypHole)
    | _
        when
          Token.is_var(t)
          && String.length(t) > 1
          && String.equal(String.sub(t, ~pos=0, ~len=1), "$") =>
      ret(Quote(t))
    | _ when Token.is_typ_var(t) => ret(Var(t))
    | _ => ret(hole(tm))
    }
  | Op(([(_id, (F(Compound(Parens)), [Drv(Typ(body))]))], [])) =>
    ret(Parens(body))
  | Pre(
      ([(_id, (F(Compound(Rec)), [Drv(TPat(p))]))], []),
      Drv(Typ(t)),
    ) =>
    ret(Rec(p, t))
  | Bin(Drv(Typ(l)), ([(_id, (F(op), []))], []), Drv(Typ(r))) as tm =>
    switch (op) {
    | Compound(TypeArrow) => ret(Arrow(l, r))
    | Compound(Times) => ret(Prod(l, r))
    | Compound(Plus) => ret(Sum(l, r))
    | _ => ret(hole(tm))
    }
  | _ as tm => ret(hole(tm));
}

and drv_tpat = unsorted => {
  let (term, inner_ids) = drv_tpat_term(unsorted);
  let ids = ids(unsorted) @ inner_ids;
  return(tpat => Drv(TPat(tpat)), ids, term);
}
and drv_tpat_term: unsorted => (Drv.TPat.term, list(Id.t)) = {
  let ret = (tm: Drv.TPat.term) => (tm, []);
  let hole: unsorted => DrvTermBase.tpat_term = unsorted =>
    Hole(Any.drv_hole(kids_of_unsorted(unsorted)));
  fun
  | Op(([(_id, (F(Tok(t)), []))], []))
      when
        Token.is_var(t)
        && String.length(t) > 1
        && String.equal(String.sub(t, ~pos=0, ~len=1), "$") =>
    ret(Quote(t))
  | Op(([(_id, (F(Tok(t)), []))], [])) when Token.is_typ_var(t) =>
    ret(Var(t))
  | _ as tm => ret(hole(tm));
}

and exp = unsorted => {
  let (term, inner_ids) = exp_term(unsorted);
  let lexeme = take_lexeme();
  /* The editor root can change while the expression itself is still sort
     [Exp]; when an [Exp]-sort traversal trips over a Drv child we get a
     [MultiHole([Drv(_), ...])], which we intercept and re-parse at the
     [Drv(Exp)] level. */
  switch (term) {
  | MultiHole([Drv(_), ..._]) =>
    let (term, inner_ids) = drv_exp_term(unsorted);
    let ids = ids(unsorted) @ inner_ids;
    let exp = return(e => Drv(Exp(e)), ids, term);
    IdTagged.derived(
      ~salt="drv-quote",
      Drv.Exp.rep_id(exp),
      DrvQuote(Exp(exp), Jdmt): Exp.term,
    );
  | _ =>
    let ids = ids(unsorted) @ inner_ids;
    let e: TermBase.exp_t = return(e => Exp(e), ~lexeme, ids, term);
    switch (term) {
    /* A partial application takes them over from its argument tuple */
    | Tuple(entries)
    | DeferredAp(_, entries) => own_eq_tiles(entries, Exp(e))
    | _ => ()
    };
    e;
  };
}
and exp_term: unsorted => (Exp.term, list(Id.t)) = {
  let ret = (tm: Exp.term) => (tm, []);
  /* An orphan closer can enclose a module definition in expression
     parens. Keep the whole item, with secondary on the outer hole only. */
  let hole = (tm: unsorted): Exp.term =>
    switch (module_definition(tm)) {
    | Some(item) =>
      let ids = ids(tm);
      let m =
        IdTagged.mk(
          ~incomplete=get_incomplete(ids),
          ids,
          IdTagged.IdTag.empty_secondary,
          item,
        );
      MultiHole([Mod(m)]);
    | None => Exp.hole(hole_kids(tm))
    };
  fun
  | Op(tiles) as tm =>
    switch (tiles) {
    // single-tile case
    | ([(_id, t)], []) =>
      switch (t) {
      | (F(f), []) when is_empty_tuple_form(f) => ret(Tuple([]))
      | (F(Tok(t)), []) when Token.is_wild(t) => ret(Deferral(OutsideAp))
      | (F(Tok(t)), []) when Token.is_empty_list(t) =>
        ret(ListLit(([], Typ.unsettled)))
      | (F(Tok(t)), []) when Token.is_empty_module(t) => ret(Module([]))
      | (F(Tok(t)), []) when Token.is_bool(t) =>
        ret(Atom(Bool(bool_of_string(t))))
      | (F(Tok(t)), []) when Token.is_undefined(t) => ret(Undefined)
      | (F(Tok(t)), []) when Token.is_int(t) =>
        set_lexeme(t);
        ret(Atom(Int(Bigint.of_string(t))));
      | (F(Tok(t)), []) when Token.is_string(t) =>
        ret(Atom(String(Token.strip_quotes(t))))
      | (F(Tok(t)), []) when Token.is_quoted_label(t) =>
        set_lexeme(t);
        ret(LabelLit(Token.strip_quotes(~quote=Token.label_delim, t)));
      | (F(Tok(t)), []) when Token.is_float(t) =>
        set_lexeme(t);
        ret(Atom(Float(float_of_string(t))));
      | (F(Tok(t)), []) when Token.is_livelit(t) =>
        ret(LivelitName(Token.parse_livelit(t)))
      | (F(Tok(t)), []) when Token.is_var(t) => ret(Var(t))
      | (F(Tok(t)), []) when Token.is_ctr(t) => ret(Constructor(t, None))
      | (F(Compound(ModBody)), [Mod(body)]) =>
        let ids = module_body_ids(body);
        adopted_ids := ids @ adopted_ids^;
        let register = item =>
          map := TermMap.set_all(IdTagged.ids(item), Mod(item), map^);
        (Module(flatten_mod(~register, body)), ids);
      | (F(Compound(ModBody)), [Exp(body)]) => ret(Parens(body))
      | (F(Compound(ModBody)), [Sig(body)]) =>
        /* A signature's braces where an expression goes (`1 : w { x } + 2`):
           each item is one of the module, as a hole; see the cross-sort parens
           case, and the module's above for the ids of the `;`s. */
        let (items, ids) = split_sig(body);
        adopted_ids := ids @ adopted_ids^;
        (Module(List.map(items, ~f=s => cross_sort_item(Sig(s)))), ids);
      | (F(Compound(Parens)), [Exp(body)]) => ret(Parens(body))
      | (F(Compound(Parens)), [kid]) =>
        /* A cross-sort kid (orphan-closer completion) parses at the
           tile's sort, not Exp; hole() would drop the tile and strand
           its shard mask. */
        ret(Parens(exp_kid(kid)))
      | (ProjWrap, [Exp(body)]) => ret(body.term)
      | (F(Compound(ListLit)), [kid]) =>
        /* ListLit absorption: inner Tuple's comma IDs become part of ListLit.
           ID order: [bracket_id] @ comma_ids (outer first, then adopted).
           IMPORTANT: Must align with ExpToSegment.exp_to_pretty ListLit case,
           which expects List.hd = bracket, List.tl = commas.
           A cross-sort kid (see the parens case) becomes a MultiHole,
           which takes the last arm. */
        let body = exp_kid(kid);
        switch (body) {
        | { term: Tuple([Labeled(_)]), _ } =>
          /* Single labeled element: body IS the synthesized singleton
             wrapper carrying the = tile's id — keep it whole so the
             printer's singleton-unwrap restores the id (adopting its
             ids as comma ids would strand them: a one-element list
             has no commas) */
          ret(ListLit(([body], Typ.unsettled)))
        | { term: Tuple([]), _ } =>
          /* Unit literal body: [()] is a one-element list of unit, not
             an empty element list (#1792) */
          ret(ListLit(([body], Typ.unsettled)))
        | { annotation: { ids, _ }, term: Tuple(es) } =>
          adopted_ids := ids @ adopted_ids^;
          let element =
            standalone_entry(
              ~tuple=(es): Exp.term => Tuple(es),
              ~any=e => Exp(e),
            );
          (ListLit((List.map(~f=element, es), Typ.unsettled)), ids);
        /* Only a tuple's commas separate elements, so a body of any other
           form is the one element */
        | term => ret(ListLit(([term], Typ.unsettled)))
        };
      | (F(Compound(Test)), [Exp(test)]) => ret(Test(test))
      | (F(Compound(ProofObject)), [Exp(proof)]) =>
        ret(ProofObject(proof))
      | (F(Compound(HintedTest)), [Exp(hint), Exp(test)]) =>
        ret(HintedTest(test, hint))
      | (F(Compound(Case)), [Rul({ term, annotation: { ids, _ } })]) =>
        /* Match absorption: inner Rules' |/=> IDs become part of Match.
           ID order: [case_end_id] @ rule_ids (outer first, then adopted).
           IMPORTANT: Must align with ExpToSegment.exp_to_pretty Match case,
           which expects List.hd = case/end, List.tl = rules. */
        switch (term) {
        | Rules(scrut, rules) =>
          adopted_ids := ids @ adopted_ids^;
          (Match(scrut, rules), ids);
        // If the rule parser is correct, below should be impossible
        | MultiHole(anys) => (MultiHole(anys), ids)
        | Invalid(string) => (Invalid(string), ids)
        }
      /* The [of_*] / [end] delimiters lift a Drv term back up to sort Exp
         by wrapping it in a [DrvQuote] node tagged with its derivation sort. */
      | (F(Compound(OfJdmt)), [Drv(Exp(j))]) =>
        ret(DrvQuote(Exp(j), Jdmt))
      | (F(Compound(OfCtx)), [Drv(Exp(c))]) =>
        ret(DrvQuote(Exp(c), Ctx))
      | (F(Compound(OfProp)), [Drv(Exp(p))]) =>
        ret(DrvQuote(Exp(p), Prop))
      | (F(Compound(OfAlfaExp)), [Drv(Exp(e))]) =>
        ret(DrvQuote(Exp(e), Exp))
      | (F(Compound(OfAlfaTyp)), [Drv(Typ(t))]) =>
        ret(DrvQuote(Typ(t), Typ))
      | (F(Compound(OfAlfaPat)), [Drv(Pat(p))]) =>
        ret(DrvQuote(Pat(p), Pat))
      | (F(Compound(OfAlfaTPat)), [Drv(TPat(tp))]) =>
        ret(DrvQuote(TPat(tp), TPat))
      | (F(Tok(t)), []) when is_hole_label(t) =>
        set_lexeme(t);
        ret(hole(tm));
      | (F(Tok(t)), [])
          when !String.equal(t, " ") && !Token.is_explicit_hole(t) =>
        ret(Invalid(t))
      | _ => ret(hole(tm))
      }
    | _ => ret(hole(tm))
    }
  | Pre(tiles, Exp(r)) as tm =>
    switch (tiles) {
    | ([(_id, t)], []) =>
      ret(
        switch (t) {
        | (F(Compound(UnaryMinus)), []) => UnOp(Int(Minus), r)
        | (F(Compound(Not)), []) => UnOp(Bool(Not), r)
        | (F(Compound(Fun)), [Pat(pat)]) => Fun(pat, r, None, None)
        | (F(Compound(Forall)), [Pat(pat)]) => Forall(pat, r)
        | (F(Compound(Fix)), [Pat(pat)]) => FixF(pat, r, None)
        /* `typfun a, b -> e` is one `TypFun` over `TPat.Tuple([a, b])` */
        | (F(Compound(TypFun)), [TPat(tpat)]) =>
          TypFun(binder_of_tpat(tpat), r, None)
        | (F(Compound(FilterHide)), [Exp(filter)]) =>
          Filter(
            Filter({
              act: (Eval, One),
              pat: filter,
            }),
            r,
          )
        | (F(Compound(FilterEval)), [Exp(filter)]) =>
          Filter(
            Filter({
              act: (Eval, All),
              pat: filter,
            }),
            r,
          )
        | (F(Compound(FilterPause)), [Exp(filter)]) =>
          Filter(
            Filter({
              act: (Step, One),
              pat: filter,
            }),
            r,
          )
        | (F(Compound(FilterDebug)), [Exp(filter)]) =>
          Filter(
            Filter({
              act: (Step, All),
              pat: filter,
            }),
            r,
          )
        | (F(Compound(If)), [Exp(cond), Exp(conseq)]) =>
          If(cond, conseq, r)
        | _ =>
          switch (definition(t)) {
          | Some(bind) => bind(r)
          | None => hole(tm)
          }
        },
      )
    | _ => ret(hole(tm))
    }
  | Post(Exp(l), tiles) as tm =>
    switch (tiles) {
    | ([(_id, t)], []) =>
      switch (t) {
      | (F(f), []) when is_empty_tuple_form(f) =>
        ret(
          Ap(
            Forward,
            l,
            {
              /* Flag id is a shared sentinel, not a tile id — looking it
                 up in the secondary map would fetch unrelated runs */
              annotation: IdTagged.IdTag.mk_internal([Id.nullary_ap_flag]),
              term: Tuple([]),
            },
          ),
        )
      | (F(Compound(Ap)), [Exp(arg)]) =>
        let use_deferral = (arg: Exp.t): Exp.t => {
          let deferral_ids = IdTagged.ids(arg);
          {
            annotation:
              IdTagged.IdTag.mk(deferral_ids, get_secondary(deferral_ids)),
            term: Deferral(InAp),
          };
        };
        switch (arg.term) {
        | Var(l) when Token.is_livelit(l) =>
          ret(LivelitName(Token.parse_livelit(l)))
        | _ when Exp.is_deferral(arg) =>
          ret(DeferredAp(l, [Unlabeled(use_deferral(arg))]))
        | Tuple(es)
            when
              List.exists(~f=e => Exp.is_deferral(TupleEntry.value(e)), es) => (
            DeferredAp(
              l,
              List.map(
                es,
                ~f=
                  TupleEntry.map(arg =>
                    Exp.is_deferral(arg) ? use_deferral(arg) : arg
                  ),
              ),
            ),
            IdTagged.ids(arg),
          )
        | _ => ret(Ap(Forward, l, arg))
        };
      | (F(Compound(ApExpTyp)), [Typ(ty)]) =>
        ret(TypAp(l, typ_args(ty)))
      | _ => ret(hole(tm))
      }
    | _ => ret(hole(tm))
    }
  | Bin(Exp(l), tiles, Typ(r)) as tm =>
    switch (tiles) {
    | ([(_id, (F(Compound(TypeAsc)), []))], []) => ret(Asc(l, r))
    | _ => ret(hole(tm))
    }
  | Bin(Label(l), ([(id, (F(Compound(TupleLabeled)), []))], []), Exp(r)) =>
    /* A labeled entry is a singleton tuple until a comma absorbs it; the
       tuple's annotation is the `=` tile's */
    ret(Tuple([Labeled(IdTagged.IdTag.mk_internal([id]), l, r)]))
  | Bin(Exp(l), ([(_id, (F(Compound(Dot)), []))], []), Label(r)) =>
    ret(Dot(l, r))
  | Bin(Exp(l), tiles, Exp(r)) as tm =>
    switch (is_tuple_exp(tiles)) {
    | Some(between_kids) =>
      let tuple_children: list(TupleEntry.t(Exp.t)) =
        [l]
        @ between_kids
        @ [r]
        |> List.map(~f=(child: Exp.t) =>
             switch (child) {
             /* a labeled entry carries over its singleton tuple's
                annotation, the `=` tile's */
             | { term: Tuple([Labeled(_, l, v)]), annotation } =>
               Grammar.Labeled(annotation, l, v)
             | _ => Unlabeled(child)
             }
           );
      ret(Tuple(tuple_children));
    | None =>
      switch (tiles) {
      | ([(_id, (op, []))], []) =>
        ret(
          switch (op) {
          | F(Compound(Plus)) => BinOp(Int(Plus), l, r)
          | F(Compound(Minus)) => BinOp(Int(Minus), l, r)
          | F(Compound(Times)) => BinOp(Int(Times), l, r)
          | F(Compound(Power)) => BinOp(Int(Power), l, r)
          | F(Compound(Divide)) => BinOp(Int(Divide), l, r)
          | F(Compound(Lt)) => BinOp(Int(LessThan), l, r)
          | F(Compound(Gt)) => BinOp(Int(GreaterThan), l, r)
          | F(Compound(Lte)) => BinOp(Int(LessThanOrEqual), l, r)
          | F(Compound(Gte)) => BinOp(Int(GreaterThanOrEqual), l, r)
          | F(Compound(Equals)) => BinOp(Poly(Equals), l, r)
          | F(Compound(NotEquals)) => BinOp(Poly(NotEquals), l, r)
          | F(Compound(FPlus)) => BinOp(Float(Plus), l, r)
          | F(Compound(FMinus)) => BinOp(Float(Minus), l, r)
          | F(Compound(FTimes)) => BinOp(Float(Times), l, r)
          | F(Compound(FDivide)) => BinOp(Float(Divide), l, r)
          | F(Compound(FPower)) => BinOp(Float(Power), l, r)
          | F(Compound(FLt)) => BinOp(Float(LessThan), l, r)
          | F(Compound(FGt)) => BinOp(Float(GreaterThan), l, r)
          | F(Compound(FLte)) => BinOp(Float(LessThanOrEqual), l, r)
          | F(Compound(FGte)) => BinOp(Float(GreaterThanOrEqual), l, r)
          | F(Compound(FEquals)) => BinOp(Float(Equals), l, r)
          | F(Compound(FNotEquals)) => BinOp(Float(NotEquals), l, r)
          | F(Compound(LogicalAnd)) => BinOp(Bool(And), l, r)
          | F(Compound(LogicalOr)) => BinOp(Bool(Or), l, r)
          | F(Compound(Cons)) => Cons(l, r, Typ.unsettled)
          | F(Compound(CellJoin)) => Seq(l, r)
          | F(Compound(StringConcat)) => BinOp(String(Concat), l, r)
          | F(Compound(TupleExtension)) => TupleExtension(l, r)
          | F(Compound(Pipeline)) => Ap(Reverse, r, l)
          | F(Compound(ListConcat)) => ListConcat(l, r, Typ.unsettled)
          /* An unknown infix operator: its kids survive as a MultiHole
             and its token as the lexeme (see lone_op), printed back by
             ExpToSegment and elaborated as a stuck application. */
          | _ => hole(tm)
          },
        )
      | _ => ret(hole(tm))
      }
    }
  | (Pre(_) | Post(_) | Bin(_)) as tm => ret(hole(tm));
}
and pat = unsorted => {
  let (term, inner_ids) = pat_term(unsorted);
  let lexeme = take_lexeme();
  let ids = ids(unsorted) @ inner_ids;

  let p = return(p => Pat(p), ~lexeme, ids, term);
  switch (term) {
  | Tuple(entries) => own_eq_tiles(entries, Pat(p))
  | _ => ()
  };
  p;
}
and pat_term: unsorted => (Pat.term, list(Id.t)) = {
  let ret = (term: Pat.term) => (term, []);
  let hole = unsorted => Pat.hole(hole_kids(unsorted));
  fun
  | tm when all_exp_only(~host=Sort.Pat, tm) =>
    /* see typ_term: exp-only forms stranded in pattern context */
    ret(MultiHole([hosted_exp(exp(tm))]))
  | Op(tiles) as tm =>
    switch (tiles) {
    | ([(_id, tile)], []) =>
      switch (tile) {
      | (F(f), []) when is_empty_tuple_form(f) => ret(Tuple([]))
      | (F(Tok(t)), []) when Token.is_empty_list(t) => ret(ListLit([]))
      | (F(Tok(t)), []) when Token.is_bool(t) =>
        ret(Atom(Bool(bool_of_string(t))))
      | (F(Tok(t)), []) when Token.is_float(t) =>
        set_lexeme(t);
        ret(Atom(Float(float_of_string(t))));
      | (F(Tok(t)), []) when Token.is_int(t) =>
        set_lexeme(t);
        ret(Atom(Int(Bigint.of_string(t))));
      | (F(Tok(t)), []) when Token.is_string(t) =>
        ret(Atom(String(Token.strip_quotes(t))))
      | (F(Tok(t)), []) when Token.is_quoted_label(t) =>
        set_lexeme(t);
        ret(LabelLit(Token.strip_quotes(~quote=Token.label_delim, t)));
      | (F(Tok(t)), []) when Token.is_var(t) => ret(Var(t))
      | (F(Tok(t)), []) when Token.is_wild(t) => ret(Wild)
      | (F(Tok(t)), []) when Token.is_ctr(t) => ret(Constructor(t, None))
      | (F(Compound(Parens)), [kid]) =>
        /* Cross-sort kids: see the exp case */
        ret(Parens(pat_kid(kid)))
      | (ProjWrap, [Pat(body)]) => ret(body.term)
      | (F(Compound(ListLit)), [kid]) =>
        /* ListLit pattern absorption: inner Tuple's comma IDs become part of ListLit.
           ID order: [bracket_id] @ comma_ids (outer first, then adopted).
           IMPORTANT: Must align with ExpToSegment.pat_to_pretty ListLit case,
           which expects List.hd = bracket, List.tl = commas.
           A cross-sort kid (see the exp case) becomes a MultiHole, which
           takes the last arm. */
        let body = pat_kid(kid);
        switch (body) {
        | { term: Tuple([]), _ } =>
          /* Unit literal body: [()] is a one-element list of unit, not
             an empty element list (#1792) */
          ret(ListLit([body]))
        | { term: Tuple(ps), annotation: { ids, _ } } =>
          adopted_ids := ids @ adopted_ids^;
          let element =
            standalone_entry(
              ~tuple=(ps): Pat.term => Tuple(ps),
              ~any=p => Pat(p),
            );
          (ListLit(List.map(~f=element, ps)), ids);
        /* Only a tuple's commas separate elements, so a body of any other
           form is the one element */
        | term => ret(ListLit([term]))
        };
      | (F(Tok(t)), []) when is_hole_label(t) =>
        set_lexeme(t);
        ret(hole(tm));
      | (F(Tok(t)), []) => ret(Invalid(t))
      | _ => ret(hole(tm))
      }
    | _ => ret(hole(tm))
    }
  | Post(Pat(l), tiles) as tm =>
    switch (tiles) {
    | ([(_id, t)], []) =>
      ret(
        switch (t) {
        | (F(f), []) when is_empty_tuple_form(f) =>
          Ap(
            l,
            {
              annotation: {
                ids: [Id.nullary_ap_flag],
                secondary: ([], []),
                incomplete: [],
                lexeme: None,
                called: Names([]),
              },
              term: Tuple([]),
            },
          )
        | (F(Compound(Ap)), [Pat(arg)]) => Ap(l, arg)
        | _ => hole(tm)
        },
      )
    | _ => ret(hole(tm))
    }
  | Bin(Pat(p), tiles, Typ(ty)) as tm =>
    switch (tiles) {
    | ([(_id, (F(Compound(TypeAsc)), []))], []) => ret(Asc(p, ty))
    | _ => ret(hole(tm))
    }
  | Bin(Label(l), ([(id, (F(Compound(TupleLabeled)), []))], []), Pat(r)) =>
    /* as in exp_term */
    ret(Tuple([Labeled(IdTagged.IdTag.mk_internal([id]), l, r)]))
  | Bin(Pat(l), tiles, Pat(r)) as tm =>
    switch (is_tuple_pat(tiles)) {
    | Some(between_kids) =>
      let tuple_children =
        [l]
        @ between_kids
        @ [r]
        |> List.map(~f=(child: Pat.t) =>
             switch (child) {
             /* as in exp_term */
             | { term: Tuple([Labeled(_, l, v)]), annotation } =>
               Grammar.Labeled(annotation, l, v)
             | _ => Unlabeled(child)
             }
           );
      ret(Tuple(tuple_children));
    | None =>
      switch (tiles) {
      | ([(_id, (F(Compound(Cons)), []))], []) => ret(Cons(l, r))
      | _ => ret(hole(tm))
      }
    }
  | Pre(tiles, Pat(r)) as tm =>
    switch (tiles) {
    | ([(id, (F(Compound(UnaryMinus)), []))], []) =>
      /* Negative literal patterns: the pattern grammar has no unary ops,
         and a matched value is a plain negative atom, so fold the minus
         into the literal. The float fold is exact: IEEE negation only
         flips the sign bit and correctly-rounded decimal conversion
         commutes with sign, so -. parse(s) == parse("-" ++ s). The
         literal's ids are adopted, as in ListLit absorption, and so are
         its whitespace and spelling (adopt_literal). Any other operand
         (`-x`) stays in a hole carrying the minus as its lexeme, as any
         stranded prefix operator does (see lone_op): the pattern grammar
         has no form for the minus to be, and the other literals have no
         negation. */
      switch (r.term) {
      /* A literal has one minus: `- - 1` is a minus before `-1`. */
      | Atom(Int(_) | Float(_))
          when
            Option.exists(
              r.annotation.lexeme,
              ~f=String.is_prefix(~prefix="-"),
            ) =>
        ret(hole(tm))
      | Atom(Int(n)) => (
          Atom(Int(Bigint.neg(n))),
          adopt_literal(~minus_id=id, r),
        )
      | Atom(Float(f)) => (
          Atom(Float(-. f)),
          adopt_literal(~minus_id=id, r),
        )
      | Atom(Bool(_) | String(_) | SInt(_) | Nat(_))
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | Wild
      | ListLit(_)
      | Constructor(_)
      | Cons(_)
      | Var(_)
      | Tuple(_)
      | LabelLit(_)
      | Parens(_)
      | Projector(_)
      | Ap(_)
      | Asc(_) => ret(hole(tm))
      }
    | _ => ret(hole(tm))
    }
  | (Pre(_) | Post(_) | Bin(_)) as tm => ret(hole(tm));
}
and typ = unsorted => {
  let (term, inner_ids) = typ_term(unsorted);
  let lexeme = take_lexeme();
  let ids = ids(unsorted) @ inner_ids;
  let t = return(ty => Typ(ty), ~lexeme, ids, term);
  switch (term) {
  | Prod(entries) => own_eq_tiles(entries, Typ(t))
  /* The `=`s belong to the entries of a tuple type, and only that has
     entries. */
  | _ => ()
  };
  t;
}
and typ_term: unsorted => (Typ.term, list(Id.t)) = {
  let ret = (term: Typ.term) => (term, []);
  let hole = unsorted => Typ.hole(hole_kids(unsorted));
  fun
  | tm when all_exp_only(~host=Sort.Typ, tm) =>
    /* exp-only forms stranded in type context (`? : if ? then ? else
       ?` mid-edit) parse as exp inside a hole wrapper, keeping their
       tiles, ids, and shard masks printable */
    ret(Unknown(Hole(MultiHole([hosted_exp(exp(tm))]))))
  | Op(tiles) as tm =>
    switch (tiles) {
    | ([(_id, (F(Compound(ModBody)), [Sig(body)]))], []) =>
      let (items, ids) = split_sig(body);
      adopted_ids := ids @ adopted_ids^;
      (Sig(Open(items)), ids);
    | ([(_id, tile)], []) =>
      /* Atomic type spellings (base atoms, Void, Drv quote types):
       * table-driven via BaseAtom (see Language.BaseAtom.table) */
      let base_atom =
        switch (tile) {
        | (F(Tok(t)), []) => Language.BaseAtom.typ_term_of(t)
        | _ => None
        };
      ret(
        switch (base_atom, tile) {
        | (_, (F(f), [])) when is_empty_tuple_form(f) => Prod([])
        | (_, (F(Tok(t)), [])) when Token.is_empty_module(t) =>
          Sig(Open([]))
        | (Some(term), _) => term
        | (_, (F(Tok("_")), [])) => Unknown(Hole(Invalid("_")))
        | (_, (F(Compound(ProofOf)), [Exp(exp)])) => ProofOf(exp)
        | (_, (F(Tok(t)), [])) when Token.is_typ_var(t) =>
          Var(TyVar.of_written(t))
        | (_, (F(Tok(t)), [])) when Token.is_quoted_label(t) =>
          set_lexeme(t);
          Label(Token.strip_quotes(~quote=Token.label_delim, t));
        | (_, (F(Compound(Parens)), [kid])) =>
          /* Cross-sort kids: see the exp case */
          Parens(typ_kid(kid))
        | (_, (ProjWrap, [Typ(body)])) => body.term
        | (_, (F(Compound(ListLit)), [kid])) => List(typ_kid(kid))
        | (_, (F(Tok(t)), [])) when is_hole_label(t) =>
          set_lexeme(t);
          hole(tm);
        | (_, (F(Tok(t)), [])) => Unknown(Hole(Invalid(t)))
        | _ => hole(tm)
        },
      );
    | _ => ret(hole(tm))
    }
  | Post(l, tiles) as tm =>
    switch (tiles) {
    /* `T(a)` / `T(a, b)`: type-level application. In a sum,
       `parse_sum_term` reads a constructor-headed application back as
       a variant with a payload. */
    | ([(id, (F(Compound(Parens | Ap)), [Typ(arg)]))], [])
        when
          List.is_empty(get_incomplete([id]))
          && Option.is_some(Any.is_typ(l)) =>
      switch (l) {
      | Typ(t) => ret(TypParamAp(t, typ_param_args(arg)))
      /* The guard admits only a type as the callee, so anything else is not a
         type application. */
      | _ => ret(hole(tm))
      }
    | ([(id, (F(Compound(Parens | Ap)), [kid]))], []) =>
      /* An application still to be closed, or one of or to a stranded
         term. Keep the parens tile as a juxtaposed kid so it reprints (hole()
         would drop it, and `A(y)` would print as `A y`). parse_sum_term reads
         an unclosed `A(Int` in a sum from this shape. */
      let t = typ_kid(l);
      let arg = typ_kid(kid);
      ret(
        Unknown(
          Hole(
            MultiHole([
              Typ(t),
              Typ({
                annotation: hole_parens_annotation(id),
                term: Parens(arg),
              }),
            ]),
          ),
        ),
      );
    | _ => ret(hole(tm))
    }
  /* poly and rec have to be before sum so that they bind tighter.
   * Thus `rec A -> Left(A) + Right(B)` get parsed as `rec A -> (Left(A) + Right(B))`
   * If this is below the case for sum, then it gets parsed as an invalid form. */
  /* `abs a -> t`: type-level type function (alias bodies like
     `type Option = abs a -> + None + Some(a)`). As with `poly`, a
     binder list `a, b` becomes one binder `TPat.Tuple([a, b])`. */
  | Pre(([(_id, (F(Compound(TypAbs)), [TPat(tpat)]))], []), Typ(t)) =>
    ret(TypAbs(binder_of_tpat(tpat), t))
  | Pre(([(_id, (F(Compound(Poly)), [TPat(tpat)]))], []), Typ(t)) =>
    ret(Poly(binder_of_tpat(tpat), t))
  | Pre(([(_id, (F(Compound(Rec)), [TPat(tpat)]))], []), Typ(t)) =>
    ret(Rec(tpat, t))
  /* `Void` is the empty sum as an atom, not a `+ A + B` tail to splice:
     `+ Void` is one bad entry, as Menhir reads it. */
  | Pre(
      tiles,
      Typ({ term: Sum([_, ..._] as t0), annotation: { ids, _ } }),
    ) as tm
      when !ConstructorMap.has_leading_plus(~ids, t0) =>
    /* Only a sum without its own leading plus can take this one.
       In + + A the inner sum is an entry of the outer sum. */
    switch (tiles) {
    | ([(_, (F(Compound(SumSingle)), []))], []) =>
      adopted_ids := ids @ adopted_ids^;
      (Sum(t0), ids);
    | _ => ret(hole(tm))
    }
  | Pre(tiles, Typ(t)) as tm =>
    switch (tiles) {
    | ([(_, (F(Compound(SumSingle)), []))], []) =>
      ret(Sum([parse_sum_term(t)]))
    /* Tiles that make no form, whichever they are, are kept in a hole. */
    | _ => ret(hole(tm))
    }
  | Bin(Label(l), ([(id, (F(Compound(TupleLabeled)), []))], []), Typ(r)) =>
    /* as in exp_term */
    ret(Prod([Labeled(IdTagged.IdTag.mk_internal([id]), l, r)]))
  | Bin(Typ(l), ([(_id, (F(Compound(Dot)), []))], []), Label(r)) =>
    ret(ProdProjection(l, r))
  | Bin(Typ(l), tiles, Typ(r)) as tm =>
    switch (is_typ_bsum(tiles)) {
    | Some(between_kids) =>
      ret(Sum(List.map(~f=parse_sum_term, [l] @ between_kids @ [r])))
    | None =>
      switch (is_tuple_typ(tiles)) {
      | Some(between_kids) =>
        let tuple_children =
          [l]
          @ between_kids
          @ [r]
          |> List.map(~f=(child: Typ.t) =>
               switch (child) {
               /* as in exp_term */
               | { term: Prod([Labeled(_, l, v)]), annotation } =>
                 Grammar.Labeled(annotation, l, v)
               | _ => Unlabeled(child)
               }
             );

        ret(Prod(tuple_children));
      | None =>
        switch (tiles) {
        | ([(_id, (F(Compound(TypeArrow)), []))], []) =>
          ret(Arrow(l, r))
        | ([(_id, (F(Compound(TupleExtension)), []))], []) =>
          ret(ProdExtension(l, r))
        | _ => ret(hole(tm))
        }
      }
    }
  | (Pre(_) | Bin(_)) as tm => ret(hole(tm));
}
and tpat = unsorted => {
  let term = tpat_term(unsorted);
  let lexeme = take_lexeme();
  /* In `T(a, b)` the commas live on the params MultiHole that
     `tpat_term` flattens into `Param`'s list; keep their ids on the
     `Param` so the cursor on a `,` finds the alias head. */
  let extra_ids =
    switch (unsorted) {
    | Post(
        TPat(_),
        ([(_, (F(Compound(Ap | Parens)), [TPat(params)]))], []),
      ) =>
      switch (params.term) {
      | MultiHole(_) => IdTagged.ids(params)
      /* Only a comma list has `,` ids to carry over to the `Param`. */
      | _ => []
      }
    /* Without a parameter list there are no `,` ids to carry over. */
    | _ => []
    };
  let ids = ids(unsorted) @ extra_ids;
  return(ty => TPat(ty), ~lexeme, ids, term);
}
and tpat_term: unsorted => TPat.term = {
  let ret = (term: TPat.term) => term;
  let hole = unsorted => TPat.hole(hole_kids(unsorted));
  let params_of_tpat = (tp: TPat.t): option(list(TPat.t)) =>
    switch (tp.term) {
    | MultiHole(things) when is_comma_tpat_list(tp) =>
      things |> List.map(~f=Any.is_tpat) |> Option.all
    /* Anything but a comma list is exactly one parameter. */
    | _ => Some([tp])
    };
  fun
  | tm when all_exp_only(~host=Sort.TPat, tm) =>
    /* Keep the expression's delimiters, as in pat_term. */
    ret(MultiHole([hosted_exp(exp(tm))]))
  | Op(tiles) as tm =>
    switch (tiles) {
    | ([(_id, tile)], []) =>
      ret(
        switch (tile) {
        | (F(Tok(t)), []) when Token.is_typ_var(t) =>
          Var(TyVar.of_written(t))
        | (F(Tok(t)), []) when is_hole_label(t) =>
          set_lexeme(t);
          hole(tm);
        | (F(Tok(t)), []) => Invalid(t)
        | (ProjWrap, [TPat(body)]) => body.term
        /* `Parens` is transparent to the semantics but gives the
           parens tiles their own node in the info map */
        | (F(Compound(Parens)), [TPat(body)]) => Parens(body)
        | _ => hole(tm)
        },
      )
    | _ => ret(hole(tm))
    }
  | Post(TPat(head), tiles) as tm =>
    switch (tiles) {
    | ([(_id, (F(Compound(Ap | Parens)), [TPat(params)]))], []) =>
      switch (params_of_tpat(params)) {
      | Some(params) => ret(Param(head, params))
      | None => ret(hole(tm))
      }
    /* A parameter list is the only postfix a pattern head takes, so anything
       else is malformed. */
    | _ => ret(hole(tm))
    }
  | Bin(TPat(t1), tiles, TPat(t2)) as tm =>
    switch (is_tuple_tpat(tiles)) {
    | Some(between_kids) =>
      /* A list that no binder takes (binder_of_tpat, params_of_tpat) stays a
         hole, which prints its comma. */
      set_lexeme(",");
      ret(
        MultiHole(
          [Grammar.TPat(t1)]
          @ List.map(~f=(tpat: TPat.t) => Grammar.TPat(tpat), between_kids)
          @ [Grammar.TPat(t2)],
        ),
      );
    | None => ret(hole(tm))
    }
  | (Pre(_) | Post(_) | Bin(_)) as tm => ret(hole(tm));
}
/* Phase 1.2: Module parsing - placeholder implementation */
and mod_ = unsorted => {
  let term = mod_term(unsorted);
  let lexeme = take_lexeme();
  let ids = member_ids(unsorted);
  return(m => Mod(m), ~lexeme, ids, term);
}
and mod_term: unsorted => TermBase.Mod.term = {
  let ret = (term: TermBase.Mod.term) => term;
  let hole = unsorted => Mod.hole(kids_of_unsorted(unsorted));
  let as_mod_exp = (tm: unsorted): TermBase.Mod.term => {
    let e = exp(tm);
    switch (e.term) {
    | EmptyHole => hole(tm)
    /* A hole holding a module item is a run of items with junk in it
       (`{ module x = ? x + x }`): flatten_mod splits it, so the items still
       bind. One holding only expressions (`x !!! y`), or made of an
       operator (see item_op), is one item, its expression a MultiHole
       that keeps the operator and its error. */
    | MultiHole(_) =>
      let holds_item =
        List.exists(kids_of_unsorted(tm), ~f=kid =>
          Option.is_some(Any.is_mod(kid))
        );
      switch (tm) {
      | Bin(_)
      | Pre(_)
      | Post(_) =>
        holds_item && Option.is_none(item_op(tm))
          ? hole(tm)
          : ModExp(
              switch (e.term) {
              | MultiHole(kids) => {
                  ...e,
                  term: MultiHole(joined_by_op(kids)),
                }
              | _ => e
              },
            )
      | Op(_) => hole(tm)
      };
    /* As in every other sort. A token has no children, so `hole` would make
       it an empty hole and lose its text. */
    | Invalid(s) => Invalid(s)
    /* Any expression can be an item; only the holes above have a form of
       their own in this sort. */
    | _ => ModExp(e)
    };
  };
  fun
  | Pre(_) as tm =>
    switch (module_definition(tm)) {
    | Some(item) => item
    | None => as_mod_exp(tm)
    }
  | Op(tiles) as tm =>
    switch (tiles) {
    | ([(_id, tile)], []) =>
      switch (tile) {
      | (F(Tok(t)), []) when is_hole_label(t) =>
        set_lexeme(t);
        ret(hole(tm));
      /* Only a hole needs the item's own lexeme. Every other single
         tile is an expression candidate, so exp owns its recognition
         and recovery, including for new forms. */
      | _ => ret(as_mod_exp(tm))
      }
    | _ => ret(hole(tm))
    }
  /* ModSeq: semicolon-separated module items (like tuples with commas) */
  | Bin(Mod(m1), tiles, Mod(m2)) =>
    switch (is_mod_seq(tiles)) {
    | Some(between_kids) =>
      /* Flatten all mod items into MultiHole, like tuples flatten into Tuple */
      let all_items =
        [Grammar.Mod(m1)]
        @ List.map(~f=m => Grammar.Mod(m), between_kids)
        @ [Grammar.Mod(m2)];
      ret(MultiHole(all_items));
    | None => ret(hole(Bin(Mod(m1), tiles, Mod(m2))))
    }
  /* Wrap as ModExp whenever `exp` can form a real term (including
     `e:T` = Bin(Exp, Typ)); only true leftovers become a hole, which
     flatten_mod would split into separate items. */
  | (Bin(_) | Post(_)) as tm => ret(as_mod_exp(tm));
}
and sig_ = unsorted => {
  let term = sig_term(unsorted);
  let lexeme = take_lexeme();
  let ids = member_ids(unsorted);
  return(s => Sig(s), ~lexeme, ids, term);
}
and sig_term: unsorted => TermBase.Sig.term = {
  let ret = (term: TermBase.Sig.term) => term;
  /* As hole_kids does, this records an operator the form is as the
     pending lexeme, for the hole's node to take. */
  let hole = (tm: unsorted) => {
    let kids = kids_of_unsorted(tm);
    switch (item_op(tm)) {
    | Some(op) =>
      set_lexeme(op);
      Sig.hole(joined_by_op(kids));
    /* A gap can join a stranded expression to an explicit `?`, now
       molded as a signature item. Keep the operands of that one broken
       expression together. A declaration or a semicolon still splits it. */
    | None
        when
          List.exists(kids, ~f=is_exp_kid)
          && List.for_all(
               root_heads(tm),
               ~f=
                 fun
                 | F(Tok(" ")) => true
                 | _ => false,
             ) =>
      Sig.hole(joined_by_op(~only_exps=true, kids))
    | None => Sig.hole(kids)
    };
  };
  /* An expression is no item: it is kept whole in a broken one. */
  let hosted = tm => ret(MultiHole([hosted_exp(exp(tm))]));
  fun
  | tm when all_exp_only(~host=Sort.Sig, tm) =>
    /* see typ_term: an expression's form stranded among signature items
       (`{ let x; w let y }` reads the second `let` as an expression's)
       stays whole inside a hole, keeping its keyword and its marks */
    hosted(tm)
  | Op(tiles) as tm =>
    switch (tiles) {
    | ([(_id, tile)], []) =>
      switch (tile) {
      | (F(Tok(t)), []) when is_hole_label(t) =>
        set_lexeme(t);
        ret(hole(tm));
      | (F(Tok(t)), []) => ret(Invalid(t))
      | (F(Compound(_)), _) => hosted(tm)
      | _ => ret(hole(tm))
      }
    | _ => ret(hole(tm))
    }
  /* SigSeq: semicolon-separated signature items */
  | Bin(Sig(s1), tiles, Sig(s2)) =>
    switch (is_sig_seq(tiles)) {
    | Some(between_kids) =>
      let sig_to_any = (s): TermBase.Any.t => Grammar.Sig(s);
      let all_items =
        [sig_to_any(s1)]
        @ List.map(~f=sig_to_any, between_kids)
        @ [sig_to_any(s2)];
      ret(MultiHole(all_items));
    | None => ret(hole(Bin(Sig(s1), tiles, Sig(s2))))
    }
  /* SigLet: let p - the pattern is the body */
  | Pre(([(_id, (F(Compound(SigLet)), []))], []), Pat(p)) =>
    ret(SigLet(p))
  /* SigType: type t = T - the tpat is inside the tile, type is the body */
  | Pre(([(_id, (F(Compound(ModType)), [TPat(tp)]))], []), Typ(ty)) =>
    ret(SigType(tp, ty))
  /* SigModule: module m : S - the module name pattern is the body */
  | Pre(([(_id, (F(Compound(SigModule)), []))], []), MPat(mp)) =>
    ret(SigModule(mp))
  | (Bin(Exp(_), _, Exp(_) | Label(_)) | Pre(_, Exp(_)) | Post(Exp(_), _)) as tm =>
    hosted(tm)
  | (Pre(_) | Post(_) | Bin(_)) as tm => ret(hole(tm));
}
and mpat = unsorted => {
  let term = mpat_term(unsorted);
  let lexeme = take_lexeme();
  let ids = ids(unsorted);
  return(mp => MPat(mp), ~lexeme, ids, term);
}
and mpat_term: unsorted => TermBase.MPat.term = {
  let ret = (term: TermBase.MPat.term) => term;
  let hole = unsorted => MPat.hole(hole_kids(unsorted));
  fun
  | tm when all_exp_only(~host=Sort.MPat, tm) =>
    /* Keep the expression's delimiters, as in pat_term. */
    ret(MultiHole([hosted_exp(exp(tm))]))
  | Op(tiles) as tm =>
    switch (tiles) {
    | ([(_id, (F(Tok(t)), []))], [])
        when Token.is_var(t) || Token.is_ctr(t) =>
      ret(Var(t))
    | ([(_id, (F(Tok(t)), []))], []) when is_hole_label(t) =>
      set_lexeme(t);
      ret(hole(tm));
    | ([(_id, (F(Tok(t)), []))], []) => ret(Invalid(t))
    | _ => ret(hole(tm))
    }
  | Bin(MPat(mp), tiles, Typ(ty)) as tm =>
    switch (tiles) {
    | ([(_id, (F(Compound(TypeAsc)), []))], []) => ret(Asc(mp, ty))
    | _ => ret(hole(tm))
    }
  | (Pre(_) | Post(_) | Bin(_)) as tm => ret(hole(tm));
}

/* `root` is the sort of the unsorted's own root tile */
and label = (root: Sort.t, unsorted) =>
  switch (non_label(root, unsorted)) {
  | Some(any) =>
    /* The tiles belong to the term they form, which prints them back; the
       label around it shares that term's ids and is not in the syntax */
    IdTagged.mk_internal(
      Any.ids(any),
      Grammar.MultiHole([any]): TermBase.Label.term,
    )
  | None =>
    let term = label_term(unsorted);
    let lexeme = take_lexeme();
    let ids = ids(unsorted);
    return(l => Label(l), ~lexeme, ids, term);
  }
/* Something other than a single token in label position, such as `x + y`
   or `[x]` left of a lone `=`, as the term of its root tile's sort */
and non_label = (root: Sort.t, unsorted): option(Any.t) =>
  switch (unsorted) {
  | Op(([(_, (F(Tok(_)), []))], [])) => None
  | _ =>
    switch (root) {
    | Exp => Some(Exp(exp(unsorted)))
    | Pat => Some(Pat(pat(unsorted)))
    | Typ => Some(Typ(typ(unsorted)))
    | TPat => Some(TPat(tpat(unsorted)))
    | Rul => Some(Rul(rul(unsorted)))
    | Mod => Some(Mod(mod_(unsorted)))
    | Sig => Some(Sig(sig_(unsorted)))
    | MPat => Some(MPat(mpat(unsorted)))
    | Drv(d) => Some(snd(derivation(d), unsorted))
    | Label
    | Any => None
    }
  }
and label_term: unsorted => TermBase.Label.term = {
  let ret = (term: TermBase.Label.term) => term;
  let hole = unsorted => Label.hole(hole_kids(unsorted));
  fun
  | Op(tiles) as tm =>
    switch (tiles) {
    | ([(_id, (F(Tok(t)), []))], []) when Token.is_label_name(t) =>
      ret(Label(t))
    | ([(_id, (F(Tok(t)), []))], []) when Token.is_quoted_label(t) =>
      set_lexeme(t);
      ret(Label(Token.strip_quotes(~quote=Token.label_delim, t)));
    | ([(_id, (F(Tok(t)), []))], []) when Token.is_wild(t) =>
      ret(ExplicitNonlabel)
    | ([(_id, (F(Tok(t)), []))], []) when is_hole_label(t) =>
      set_lexeme(t);
      ret(hole(tm));
    | ([(_id, (F(Tok(t)), []))], []) => ret(Invalid(t))
    | _ => ret(hole(tm))
    }
  | (Pre(_) | Post(_) | Bin(_)) as tm => ret(hole(tm));
}

and rul = (unsorted): Rul.t => {
  let e = exp(unsorted);
  let mk = (term: Rul.term, ids): Rul.t => {
    term,
    annotation:
      IdTagged.IdTag.mk(
        ~incomplete=get_incomplete(ids),
        ids,
        get_secondary(ids),
      ),
  };
  switch (e.term, rules_of(unsorted)) {
  | (MultiHole(_), Some(rules)) => mk(rules, ids(unsorted))
  /* No rule tiles to adopt. Rul.ids uses the scrutinee's ids when
     asked for the ids of rules without delimiters. */
  | _ => mk(Rules(e, []), [])
  };
}

and unsorted_in =
    (~outer=?, ~operand=?, sort: Sort.t, skel: Skel.t, level: level): unsorted => {
  /* Remove projectors. We do this here as opposed to removing
   * them in an external call to save a whole-syntax pass. */
  let tile_kids = (p: Piece.t): list(Any.t) => {
    let outer = Option.value(outer, ~default=Piece.id(p));
    switch (p) {
    | Secondary(_)
    | Grout(_) => []
    | Projector({ id, kind, model, syntax, _ } as pr) =>
      log_projector(outer, pr);
      let sort = Piece.sort(syntax) |> fst;
      let seg = Piece.unparenthesize(syntax);
      let level = level_of(seg);
      let inner = go_s(~outer, sort, skel_of(~sort=Exp, level), level);
      /* Construct Projector term with proper annotation, preserving
       * projector metadata (kind, model) in the term for round-tripping */
      let projector_data: Grammar.projector_data = {
        kind,
        model,
      };
      /* No whitespace here. The projector piece is the root of the term this
       * kid ends up in, and `return` records the whitespace around it there:
       * either that term replaces this one (same sort), or it is a hole
       * holding this one (say, a string in type position), and recording it
       * on both would print it twice. */
      let annotation =
        IdTagged.IdTag.mk(
          ~incomplete=get_incomplete([id]),
          [id],
          IdTagged.IdTag.empty_secondary,
        );
      let wrapped: Any.t =
        switch (inner) {
        | Exp(e) =>
          Exp({
            term: Projector(projector_data, e),
            annotation,
          })
        | Pat(p) =>
          Pat({
            term: Projector(projector_data, p),
            annotation,
          })
        | Typ(t) =>
          Typ({
            term: Projector(projector_data, t),
            annotation,
          })
        /* These sorts have no Projector term */
        | TPat(_)
        | Rul(_)
        | Drv(_)
        | Mod(_)
        | Sig(_)
        | MPat(_)
        | Label(_)
        | Any(_) => inner
        };
      [wrapped];
    | Tile({ id, shards, children, _ } as t) =>
      Aba.aba_triples(Aba.mk(shards, children))
      |> List.map(~f=((l, kid, r)) =>
           switch (hook_for(id, kid)) {
           | Some({ supplied: Parsed(value, plist), _ }) =>
             /* The shell adopts the member separators, including their masks. */
             switch (value) {
             | Mod(body) =>
               List.iter(body.annotation.incomplete, ~f=((key, data)) =>
                 shard_masks := Id.Map.set(shard_masks^, ~key, ~data)
               )
             | _ => ()
             };
             projector_log :=
               List.map(~f=id => (outer, id), plist) @ projector_log^;
             value;
           | Some({ supplied: Grouped(_), _ })
           | None =>
             let s =
               l + 1 == r ? List.nth_exn(Tile.mold(t).in_, l) : Sort.Any;
             let level = level_of(kid);
             go_s(~outer, s, skel_of(~sort=s, level), level);
           }
         )
    };
  };
  let visit = (s, skel) => go_s(~outer?, s, skel, level);

  /* Capture term ranges */
  record_term_data(term_data, sort, level, skel);

  let root: Aba.t(Piece.t, Skel.t) =
    Skel.root(skel) |> Aba.map_a(i => level.pieces[i]);

  // maintaining this alternating ordered structure
  // for handling incomplete forms later
  let tiles =
    root
    |> Aba.map_abas(((p_l, kid, p_r)) => {visit(between(p_l, p_r), kid)})
    |> Aba.map_a(p
         // TODO throw proper exception
         => (Piece.id(p), (head(p), tile_kids(p))));

  let (l_sort, r_sort) = sides(root);
  /* In a derivation, an operator that stands in for the rest of a delimiter
     (the `-` of `->`) makes no term, only parts. A part without a form at its
     sort, as the `1` of `fun x - 1 -> x`, is the expression that it was molded
     as (Segment.remold_stray): read as a pattern, nothing would be left. */
  let operand_sort = (s: Sort.t, operand: Skel.t): Sort.t =>
    switch (Aba.first_a(root), s) {
    | (Tile(t), Drv(_))
        when
          Form.is_infix_delimiter_prefix_mold(Tile.mold(t))
          && Sort.equal(sort_of(operand, level), Drv(Exp)) =>
      Drv(Exp)
    | _ => s
    };

  switch (skel) {
  | Op(_) => Op(tiles)
  | Pre(_, r) =>
    Pre(
      tiles,
      Option.value_or_thunk(operand, ~default=() => visit(r_sort, r)),
    )
  | Post(l, _) => Post(visit(l_sort, l), tiles)
  | Bin(l, _, r) =>
    let ((rs, r), (ls, l)) = binary_operands(l_sort, l, r_sort, r);
    let r = visit(operand_sort(rs, r), r);
    let l = visit(operand_sort(ls, l), l);
    Bin(l, tiles, r);
  };
};

let unsorted = (sort: Sort.t, skel: Skel.t, seg: Segment.t): unsorted =>
  unsorted_in(sort, skel, level_of(seg));

/* Consolidate term_data for adopted IDs (see adopted_ids comment above).
 * Updates each adopted ID's term_data entry to match the rep_id's entry,
 * giving adopted IDs the correct skeleton/segment of the outer term.
 *
 * IMPORTANT: We preserve the original root_piece and sort for each adopted ID.
 * root_piece: identifies the actual tile, needed by Arms.tiles_data for decoration.
 * sort: the tile's own sort context (e.g. Mod for semicolons inside Module body),
 * needed by Code.re's sort-consistency check.
 * Only skel and base_seg should be updated to match the outer term. */
let adopt = (td: TermData.t, id, rep, own: option(TermData.data)) =>
  switch (Id.Map.find(td, rep)) {
  | None => td
  | Some(data) =>
    let data =
      switch (own) {
      | Some(o) =>
        TermData.{
          ...data,
          root_piece: o.root_piece,
          sort: o.sort,
        }
      | None => data
      };
    Id.Map.set(td, ~key=id, ~data);
  };

let consolidate_adopted = (): unit => {
  let last_rep = ref(None);
  List.iter(adopted_ids^, ~f=id =>
    Option.iter(
      Id.Map.find(map^, id),
      ~f=term => {
        let rep = Language.Any.rep_id(term);
        let rep_data =
          switch (last_rep^) {
          | Some((r, d)) when Id.equal(r, rep) => d
          | Some(_)
          | None =>
            let d = Id.Map.find(term_data^, rep);
            last_rep := Some((rep, d));
            d;
          };
        Option.iter(
          rep_data,
          ~f=data => {
            let data =
              switch (Id.Map.find(term_data^, id)) {
              | Some(o) =>
                TermData.{
                  ...data,
                  root_piece: o.root_piece,
                  sort: o.sort,
                }
              | None => data
              };
            term_data := Id.Map.set(term_data^, ~key=id, ~data);
            if (Id.equal(id, rep)) {
              last_rep := Some((rep, Some(data)));
            };
          },
        );
      },
    )
  );
};

/* Every parse leaves these empty, even if it raises: the next must not see
 * them, and they would keep the parsed syntax alive. */
let reset = (~masks=Id.Map.empty, ()) => {
  body_hooks := Id.Map.empty;
  map := TermMap.empty;
  term_data := Id.Map.empty;
  projectors := Id.Map.empty;
  projector_log := [];
  adopted_ids := [];
  levels := Stdlib.Hashtbl.create(1);
  secondary_map := Id.Map.empty;
  shard_masks := masks;
  pending_lexeme := None;
};

/* Start a whole or an item parse. The outer call resets all the
   accumulators again when the caller has read the maps, including on
   failure. A hook supplies a member level the caller has already read. */
let fresh =
    (~masks, ~hooks=Id.Map.empty, ~parsed_operand=?, ~skel=?, seg, read) => {
  reset(~masks, ());
  body_hooks := hooks;
  secondary_map :=
    Segment.SecondaryCollection.collect(
      ~levels=levels^,
      ~parsed_operand?,
      ~child_read=
        (id, seg) =>
          switch (hook_for(id, seg)) {
          | None => Read
          | Some({ supplied: Parsed(_), _ }) => Skip
          | Some({ supplied: Grouped(sk), _ }) => Known(sk)
          },
      ~skel?,
      seg,
    );
  read();
};

/* A whole parse of SEG by READ, which makes the program's term. ~masks carries
 * shard provenance from canonical completion (tile id -> originally-present
 * shard indices); it cannot be folded into a segment-keyed memo because the
 * same completed segment can arise from different visible segments with
 * different masks. */
let parse =
    (
      ~masks: Id.Map.t(IdTagged.IdTag.incomplete_mask),
      seg: Segment.t,
      read: unit => Exp.t,
    )
    : t => {
  Fun.protect(
    ~finally=() => reset(),
    () => {
      let term = fresh(~masks, seg, read);
      consolidate_adopted();
      {
        term,
        term_data: term_data^,
        terms: map^,
        projectors: projectors^,
        projector_list: projector_ids(),
      };
    },
  );
};

/* Unmemoized parse of a program that is an expression */
let go_impl = (~masks=Id.Map.empty, seg: Segment.t): t =>
  parse(~masks, seg, () =>
    exp(unsorted(Exp, skel_of(~sort=Exp, level_of(seg)), seg))
  );

/* The module that a program of members alone is read as. Its id is derived from
   the first member's: the same for a document from parse to parse, and distinct
   across documents, but for the empty ones, which share one. */
let empty_mod_wrap_id: Id.t = Id.mk_str("empty-module-root");
let wrap_module = (items: list(Mod.t)): Exp.t => {
  let module_: Exp.term = Module(items);
  switch (items) {
  | [first, ..._] =>
    IdTagged.derived(~salt="module-root", Mod.rep_id(first), module_)
  | [] => IdTagged.mk_internal([empty_mod_wrap_id], module_)
  };
};

/* Unmemoized parse of a program that is a module's members, which [go_impl]
   would misread */
let go_mod_root_impl = (~masks=Id.Map.empty, seg: Segment.t): t =>
  parse(
    ~masks,
    seg,
    () => {
      let level = level_of(seg);
      let members =
        go_s(Mod, skel_of(~sort=Mod, level), level)
        |> Any.is_mod
        |> Option.value_exn;
      let term = wrap_module(flatten_mod(members));
      map := TermMap.set_all(IdTagged.ids(term), Exp(term), map^);
      term;
    },
  );

let is_large_seg = ProgramMemo.is_large;

let for_projection =
  /* Returns Nul() unless segment represents a well-structured term in isolation.
   * This means that the term is complete, modulo non-empty holes and sort errors.
   * Specifically, it ensures there are no incomplete tiles in the segment, and
   * that no contained sub-segment is non-convex. However, there can still be convex
   * holes, singleton multiholes representing sort errors, non-singleton multiholes
   * representing missing infix operators, and invalid tokens.
   * The bound is larger than go's: a key is one projector's syntax, and
   * drawing a page asks for every projector on it. */
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=1000,
    (seg: Segment.t) =>
    if (!Segment.deep_tile_complete(seg)) {
      None; /* Returns None if any subsegment contains incomplete tiles */
    } else if (Segment.is_padded(seg)) {
      None; /* Returns None if the segment has secondary around it */
    } else {
      switch (Segment.skel(seg)) {
      | exception _ => None /* Returns None if any subsegment is non-convex */
      | skel =>
        let sort = Segment.sort_of(skel, seg);
        Fun.protect(
          ~finally=() => reset(),
          () => {
            let unsorted = unsorted(sort, skel, seg);
            /* A bare tuple is no term in isolation, as its commas belong to
             * the brackets around it. That is so of no other form, whatever
             * it is: hence the second arm of each match on a term below. */
            switch (sort) {
            | Drv(_) =>
              switch (drv_exp(unsorted)) {
              | { term: Tuple(_), _ } => None
              | e => Some(Grammar.Drv(Exp(e)))
              }
            | Exp =>
              switch (exp(unsorted)) {
              | { term: Tuple(_), _ } => None
              | e => Some(Grammar.Exp(e))
              }
            | Pat =>
              switch (pat(unsorted)) {
              | { term: Tuple(_), _ } => None
              | p => Some(Pat(p))
              }
            | Typ =>
              switch (typ(unsorted)) {
              | { term: Prod(_), _ } => None
              | t => Some(Typ(t))
              }
            | TPat => Some(TPat(tpat(unsorted)))
            /* Rul case below prevents returning pseudo-terms
             * consisting of case scrutinee + rule(s) */
            | Rul => None
            | Mod => Some(Mod(mod_(unsorted)))
            | Sig => Some(Sig(sig_(unsorted)))
            | MPat => Some(MPat(mpat(unsorted)))
            | Label => Some(Label(label(sort, unsorted)))
            /* Default unresolved sort to Exp, matching go_s above.
             * Reject bare Tuple(_) for the same reason as the Exp
             * branch: at top level it isn't well-structured in
             * isolation. */
            | Any =>
              switch (exp(unsorted)) {
              | { term: Tuple(_), _ } => None
              | e => Some(Grammar.Exp(e))
              }
            };
          },
        );
      };
    }
  );

/* Each item parses alone. A trailing operand that belongs to the next
   item gets a temporary hole, replaced when the items are composed. */
module Incr = {
  /* Count both whole-program reads and module bodies that could not
     be composed. A broken edit is routine, so neither logs to the page. */
  let fell_back = ref(0);
  exception Unparseable_item(string);
  exception Recompose;
  /* Tests can refuse the join after all its items have been read. */
  let refuse_join = ref(None);
  let check_join = sort =>
    if (Option.exists(refuse_join^, ~f=Sort.equal(sort))) {
      raise(Recompose);
    };

  /* Count reads where they begin, including an unsuccessful attempt. */
  let full_analyzed = ref(0);
  let terms_added = ref(0);

  /* Each item is read in isolation. Its two temporary operands are
     removed before combining the item maps (scrub), and the terminal
     expression must supply its own body. Neither id can escape into the
     program. Computing a UUID from every delimiter dominated a cold read. */
  let head_grout = Id.mk_str("MakeTerm: temporary head");
  let body_grout = Id.mk_str("MakeTerm: temporary body");

  /* At a cut after in or ; the right operand belongs to the next
     item. Supply the stand-in before building the skeleton. Trying
     without it first would throw once per definition on a paste.
     As with an affix at the caret, trailing trivia has no shape. */
  let read_item = (~masks, ~hooks, ~parsed_operand=?, pieces: Segment.t, read) => {
    if (List.is_empty(pieces)) {
      raise(Unparseable_item("empty item"));
    };
    let (ps, hole) =
      switch (Segment.end_hole(~id=() => body_grout, pieces)) {
      | None => (pieces, None)
      | Some(hole) => (pieces @ [hole], Some(Piece.id(hole)))
      };
    incr(full_analyzed);
    switch (Segment.skel(ps)) {
    | skel => (
        fresh(~masks, ~hooks, ~parsed_operand?, ~skel, ps, () =>
          read(ps, skel)
        ),
        hole,
      )
    | exception (Skel.Nonconvex_segment | Skel.Input_contains_secondary) =>
      raise(Unparseable_item("item won't parse alone"))
    };
  };

  /* [ps]'s leading trivia, its separator if it opens with a missing `;`'s
     grout, and the pieces after that */
  let lead_sep = (ps: Segment.t): option((Segment.t, Piece.t, Segment.t)) => {
    let rec go = (trivia, ps: Segment.t) =>
      switch (ps) {
      | [p, ...ps] when Piece.is_secondary(p) => go([p, ...trivia], ps)
      | [Grout({ shape: Concave, _ }) as sep, ...ps] =>
        Some((List.rev(trivia), sep, ps))
      | []
      | [
          Tile(_) | Projector(_) | Secondary(_) | Grout({ shape: Convex, _ }),
          ..._,
        ] =>
        None
      };
    go([], ps);
  };

  /* A broken item is itself a MultiHole. Until the enclosing level is
     composed we need that actual term, including its entry in the term
     map. Split only on separators, as in [compose_members]. The final
     module conversion can then flatten and wrap all other children. */
  let is_sep = (p: Piece.t) =>
    switch (p) {
    | Tile(t) => Tile.is_semi(t) && Sort.equal(t.sort, Sort.Mod)
    | Grout({ shape: Concave, _ }) => true
    | Grout({ shape: Convex, _ })
    | Projector(_)
    | Secondary(_) => false
    };
  let separators = (pieces, root) =>
    List.for_all(Aba.get_as(root), ~f=i => is_sep(pieces[i]));

  let stray_close = (p: Piece.t) =>
    switch (p) {
    | Tile({ shards: [i], _ }) => i > 0
    | Tile(_)
    | Grout(_)
    | Projector(_)
    | Secondary(_) => false
    };

  /* Read the operands of a member list, leaving its separators to the
     enclosing level. Flattening a partial module here would lose the
     difference between an expression and a module member wrapping it.
     A leading or trailing separator needs a temporary operand to build
     the skeleton. Drop it and return its id to scrub from the maps. */
  let parse_item_mod =
      (
        ~masks=Id.Map.empty,
        ~hooks=Id.Map.empty,
        ~run,
        ~after_sep,
        pieces: Segment.t,
      ) => {
    /* derived from the separator, so two parses of the same pieces agree */
    let (pieces, head) =
      switch (lead_sep(pieces)) {
      | Some((trivia, sep, rest)) =>
        let id = head_grout;
        (
          trivia @ [Piece.Grout(Grout.mk(~id, Convex)), sep, ...rest],
          [id],
        );
      | None => (pieces, [])
      };
    let posts = ref([]);
    let (items, hole) =
      read_item(
        ~masks,
        ~hooks,
        /* Like a parsed child, the run has already collected its own
           secondary. If [read] cannot use it we reject this whole read. */
        ~parsed_operand=?Option.map(run, ~f=((anchor, _, _)) => anchor),
        pieces,
        (ps, _) => {
          let level = level_of(ps);
          let piece = i => level.pieces[i];
          let pending = ref(run);
          let rec read = (follows, sort, sk: Skel.t, rest) => {
            let sk =
              follows || Sort.equal(sort, Sort.Mod)
                ? module_body(sk, level) : sk;
            switch (sk) {
            | Bin(l, root, r) when separators(level.pieces, root) =>
              let root = Aba.map_a(piece, root);
              let (left, right) = sides(root);
              let rest = read(false, right, r, rest);
              let rest =
                List.fold_right(
                  Aba.aba_triples(root),
                  ~init=rest,
                  ~f=((p, child, q), rest) =>
                  read(false, between(p, q), child, rest)
                );
              read(follows, left, l, rest);
            /* In [a; b)] the closer reads [a; b] at Exp but the preceding
               separator still reads b at Mod. Only the left edge of this
               slice can reach that separator. Join the Post there. */
            | Post(l, ([i], [])) when follows && stray_close(piece(i)) =>
              let id = Piece.id(piece(i));
              posts := [(id, get_secondary([id])), ...posts^];
              read(true, Mod, l, rest);
            | Pre(([i], []), r) when Option.is_some(pending^) =>
              /* A member has its expression on the right, in this very
                 segment. Supply it only if the ordinary skeleton agrees
                 on both ends. A stray closer can move the cut. */
              let (anchor, last, operand) = Option.value_exn(pending^);
              if (!Id.equal(Piece.id(piece(i)), anchor)
                  || !Id.equal(Piece.id(piece(snd(Skel.range(r)))), last)
                  || !(follows || Sort.equal(sort, Mod))) {
                raise(Recompose);
              };
              pending := None;
              [
                (Mod(mod_(unsorted_in(~operand, Mod, sk, level))): Any.t),
                ...rest,
              ];
            | Op(_)
            | Pre(_)
            | Post(_)
            | Bin(_) => [go_s(follows ? Mod : sort, sk, level), ...rest]
            };
          };
          let result = read(after_sep, Mod, skel_of(~sort=Mod, level), []);
          if (Option.is_some(pending^)) {
            raise(Recompose);
          };
          result;
        },
      );
    let stands_in = (id, leaf) =>
      List.mem(Any.ids(leaf), id, ~equal=Id.equal);
    let items =
      switch (head, items) {
      | ([], _) => items
      | ([h], [m, ...ms]) when stands_in(h, m) => ms
      | _ => raise(Unparseable_item("mod item lost its separator"))
      };
    switch (hole) {
    | None => (items, head, posts^)
    | Some(id) =>
      switch (ListUtil.split_last_opt(items)) {
      | Some((items, last)) when stands_in(id, last) => (
          items,
          [id, ...head],
          posts^,
        )
      | _ => raise(Unparseable_item("mod item absorbed its `;`"))
      }
    };
  };

  /* [e] with [acc] in its synthetic body hole, plus the hole's rebuilt
     ancestors, outermost first (the term map must hold them grafted).
     The hole can be anywhere, e.g. under a fun, if or operator. */
  let graft_at = (hole_id: Id.t, acc: Exp.t, e: Exp.t): (Exp.t, list(Exp.t)) => {
    let is_hole = (e: Exp.t) =>
      List.mem(e.annotation.ids, hole_id, ~equal=Poly.equal);
    let path = ref([]);
    let found = ref(false);
    let keep = (_, x) => x;
    /* off the hole's path, the original node */
    let f_exp = (descend, e: Exp.t) =>
      if (found^) {
        e;
      } else if (is_hole(e)) {
        found := true;
        acc;
      } else {
        let e' = descend(e);
        if (found^) {
          path := [e', ...path^];
          e';
        } else {
          e;
        };
      };
    let e =
      Exp.map_term(
        ~f_exp,
        ~f_pat=keep,
        ~f_typ=keep,
        ~f_tpat=keep,
        ~f_mod=keep,
        ~f_sig=keep,
        ~f_mpat=keep,
        ~f_label=keep,
        e,
      );
    if (! found^) {
      raise(Unparseable_item("body hole not found"));
    };
    (e, path^);
  };

  type expression =
    | Definition(Exp.t => Exp.t)
    | Parsed(Exp.t, option(Id.t))
    | Member;

  /* If the stand-in is the definition's immediate body, wait for the
     real body. Walking the already parsed header with Exp.map_term here
     would copy a node for every enclosing let on a deferred key. */
  let expression = (u: unsorted, hole) => {
    let parse = () => Parsed(exp(u), hole);
    switch (u, hole) {
    | (Pre(([(id, t)], []), Exp(body)), Some(h))
        when Id.equal(Exp.rep_id(body), h) =>
      switch (definition(t)) {
      | Some(bind) =>
        let finish = surface(~lexeme=None, [id]);
        Definition(b => finish(bind(b)));
      | None => parse()
      }
    /* Any item can be parsed with its stand-in and grafted later. The case
       above only saves that walk. */
    | _ => parse()
    };
  };

  type bindings = {
    f_map: TermMap.t,
    f_td: TermData.t,
    f_proj: Id.Map.t(Base.projector),
  };
  type child = {
    piece: Piece.t,
    hook,
    bindings,
  };
  /* one item's parse. Its maps hold its own bindings: a definition's
     leave out the items inside it (their entries hold them), and an item's
     leave out what its level supplies, its `;`'s term (the module's, once
     composed) and its top pieces' TermData (the level's frame) */
  type entry_full = {
    f_pieces: Segment.t,
    f_exp: expression,
    f_operands: list(Any.t), /* Mod mode; [] in Exp mode */
    bindings,
    children: list(child),
    /* Its projectors, including those in members, by enclosing piece. */
    f_plist: list((Id.t, Id.t)),
    /* ids adopted by a term whose rep is one of the item's top pieces,
       redone against its level's frame: (id, rep, its own TermData) */
    f_adopted: list((Id.t, Id.t, option(TermData.data))),
    /* The level supplies the separator and crossing closer terms. */
    f_seps: list(Id.t),
    f_posts: list((Id.t, IdTagged.IdTag.secondary_runs)),
    f_level: option(nested_level),
    f_collection: option((Segment.t, Skel.t)),
  }
  and nested_level = {
    anchor: Id.t,
    sort: Sort.t,
    kids: list((Id.t, entry_full)),
    level: (Segment.t, Skel.t),
    /* After a failed join the shell owns the whole body's map. Keep
       the individual members for the next edit, outside that union. */
    joined: bool,
  };

  /* Kept only in the bounded program memo. Each union contains the
     entries' own bindings, before the fixups for the enclosing level. */
  type cache = {
    root: Sort.t,
    entries: list((Id.t, entry_full)),
    terms: TermMap.t,
    term_data: TermData.t,
    projectors: Id.Map.t(Base.projector),
    pieces: Segment.t,
    skel: Skel.t,
  };

  /* what a level's union loses and gains: entries, each by its own
     bindings */
  type delta = {
    gone: list(bindings),
    come: list(bindings),
  };

  let rec subtree = (e: entry_full): list(bindings) => [
    e.bindings,
    ...List.rev_append(
         List.map(e.children, ~f=(c: child) => c.bindings),
         kids_subtree(e),
       ),
  ]
  and kids_subtree = (e: entry_full): list(bindings) =>
    switch (e.f_level) {
    | Some({ joined: true, kids, _ }) =>
      List.concat_map(~f=((_, k)) => subtree(k), kids)
    | Some({ joined: false, _ })
    | None => []
    };

  /* go_incr: go's full record composed per item. per-item parses differ
     from go only in the frames of the levels cut into items, which
     record_top_frame, compose_exp and the adopted ids' redo replay; parity
     with go_impl and go_mod_root_impl is checked in IncrementalCheck */

  /* strip the synthetic grouts from captured maps: go never sees them,
     so nothing keyed by them may survive into the union */
  let scrub = (grouts: list(Id.t), (m, td)) =>
    List.fold_left(
      ~f=((m, td), g) => (Id.Map.remove(m, g), Id.Map.remove(td, g)),
      ~init=(m, td),
      grouts,
    );

  /* Level skeletons retained across edits, counted for tests. */
  let skels_kept = ref(0);

  let keep_skel = (~prev, seg) =>
    Option.map(
      Skel.reuse(~prev, seg),
      ~f=sk => {
        incr(skels_kept);
        sk;
      },
    );
  let reskel = (~sort, ~prev, seg) =>
    Option.value_or_thunk(keep_skel(~prev, seg), ~default=() =>
      Segment.skel(~sort, seg)
    );

  let frame_level = (~skel, lv: ItemSpans.level): level => {
    seg: lv.seg,
    pieces: lv.pieces,
    skel: Some(skel),
  };

  /* An item's own skeleton stops where the next item starts. Restore
     the outer frame (not the children) against the whole level. */
  let record_top_frame =
      (~skel: Skel.t, ~entries, td0: TermData.t, lv: ItemSpans.level) => {
    /* go_s conses as it visits, not in the order of item spans. In
       particular a chain of semicolons visits middle operands, then
       right, then left. Replay the groups in that same frame walk. */
    let groups =
      List.fold(entries, ~init=Id.Map.empty, ~f=(m, (_, e)) =>
        List.fold(
          e.f_plist,
          ~init=m,
          ~f=(m, (outer, id)) => {
            let tail = Option.value(Id.Map.find(m, outer), ~default=[]);
            Id.Map.set(m, ~key=outer, ~data=[id, ...tail]);
          },
        )
      );
    let has_groups = !Id.Map.is_empty(groups);
    let ids = ref([]);
    let td = ref(td0);
    let level = frame_level(~skel, lv);
    let record_group = (p: Piece.t) =>
      Option.iter(Id.Map.find(groups, Piece.id(p)), ~f=g =>
        ids := List.rev_append(g, ids^)
      );
    /* The right operand of a semicolon can span the rest of the file.
       Keep the postponed left operands off the worker's call stack. */
    let rec visit = (s: Sort.t, skel: Skel.t, rest): unit => {
      let s =
        switch (s) {
        | Label
        | Any => resolved(skel, level)
        | sort => sort
        };
      let s =
        switch (s) {
        | Drv(d) => fst(derivation(d))
        | sort => sort
        };
      let skel = Sort.equal(s, Sort.Mod) ? module_body(skel, level) : skel;
      switch (skel) {
      | Op(([i], [])) =>
        let p = lv.pieces[i];
        td :=
          Id.Map.set(
            td^,
            ~key=Piece.id(p),
            ~data=TermData.mk(p, s, skel, level.seg),
          );
        if (has_groups) {
          record_group(p);
        };
        switch (rest) {
        | [] => ()
        | [(sort, next), ...rest] => visit(sort, next, rest)
        };
      | Pre(([i], []), r) =>
        let p = lv.pieces[i];
        td :=
          Id.Map.set(
            td^,
            ~key=Piece.id(p),
            ~data=TermData.mk(p, s, skel, level.seg),
          );
        if (has_groups) {
          record_group(p);
        };
        visit(snd(Piece.nib_sorts(p)), r, rest);
      | Post(l, ([i], [])) =>
        let p = lv.pieces[i];
        td :=
          Id.Map.set(
            td^,
            ~key=Piece.id(p),
            ~data=TermData.mk(p, s, skel, level.seg),
          );
        if (has_groups) {
          record_group(p);
        };
        visit(fst(Piece.nib_sorts(p)), l, rest);
      | Op(_)
      | Pre(_)
      | Post(_)
      | Bin(_) =>
        record_term_data(td, s, level, skel);
        let (ops, mids) = Skel.root(skel);
        let rec visit_mids = (ops, mids) =>
          switch (ops, mids) {
          | ([i, j, ...ops_tl], [kid, ...mids_tl]) =>
            visit(between(lv.pieces[i], lv.pieces[j]), kid, []);
            visit_mids([j, ...ops_tl], mids_tl);
          | _ => ()
          };
        visit_mids(ops, mids);
        if (has_groups) {
          List.iter(ops, ~f=i => record_group(lv.pieces[i]));
        };
        switch (skel) {
        | Op(_) =>
          switch (rest) {
          | [] => ()
          | [(sort, next), ...rest] => visit(sort, next, rest)
          }
        | Pre(_, r) =>
          let right = snd(Piece.nib_sorts(lv.pieces[List.last_exn(ops)]));
          visit(right, r, rest);
        | Post(l, _) =>
          let left = fst(Piece.nib_sorts(lv.pieces[List.hd_exn(ops)]));
          visit(left, l, rest);
        | Bin(l, _, r) =>
          let left = fst(Piece.nib_sorts(lv.pieces[List.hd_exn(ops)]));
          let right = snd(Piece.nib_sorts(lv.pieces[List.last_exn(ops)]));
          let ((sort, first), second) = binary_operands(left, l, right, r);
          visit(sort, first, [second, ...rest]);
        };
      };
    };
    visit(lv.sort, skel, []);
    (td^, ids^);
  };

  let refix = (adopted, td) =>
    List.fold(adopted, ~init=td, ~f=(td, (id, rep, own)) =>
      adopt(td, id, rep, own)
    );

  /* Finish definitions from the inside out. A cut below another
     expression, e.g. a let under a fun, still needs the general graft.
     Enter the finished nodes in the map in the same order as go. */
  let compose_exp = (entries, terms) => {
    check_join(Exp);
    let (term, terms) =
      List.fold(
        List.rev(entries),
        ~init=(None, terms),
        ~f=((body, terms), (_, item)) => {
          let (term, path) =
            switch (item.f_exp, body) {
            | (Definition(bind), Some(body)) =>
              let e = bind(body);
              (e, [e]);
            | (Parsed(term, None), None) => (term, [])
            | (Definition(_) | Parsed(_, Some(_)), None) => raise(Recompose)
            | (Parsed(term, Some(id)), Some(body)) =>
              graft_at(id, body, term)
            | (Parsed(_, None), Some(_))
            | (Member, _) =>
              raise(Unparseable_item("inner item without a body hole"))
            };
          let terms =
            List.fold(List.rev(path), ~init=terms, ~f=(m, e: Exp.t) =>
              TermMap.set_all(e.annotation.ids, Exp(e), m)
            );
          (Some(term), terms);
        },
      );
    let term =
      switch (term) {
      | Some(term) => term
      | None => raise(Recompose)
      };
    (term, terms);
  };

  /* Rebuild only the member list's separator and closer nodes. Use the
     ordinary Mod and Exp rules in one fresh frame, retaining the terms
     whose ids the enclosing module will not adopt. */
  let compose_members =
      (
        ~masks,
        ~skel: Skel.t,
        ml: ItemSpans.level,
        kids: list((Id.t, entry_full)),
      )
      : (Any.t, TermMap.t) => {
    check_join(Mod);
    /* Visit the separator tree from the right, taking the members,
       separators and deferred closers in that same order. */
    let posts = ref([]);
    let rest = ref([]);
    let ends = ref([]);
    List.iter(
      kids,
      ~f=((_, e)) => {
        posts := List.rev_append(e.f_posts, posts^);
        rest := List.rev_append(e.f_operands, rest^);
        ends := List.rev_append(e.f_seps, ends^);
      },
    );
    let take = () =>
      switch (rest^) {
      | [m, ...ms] =>
        rest := ms;
        m;
      | [] => raise(Recompose)
      };
    let separator = p => {
      let id = Piece.id(p);
      switch (ends^) {
      | [i, ...is] when Id.equal(i, id) => ends := is
      | _ => raise(Recompose)
      };
      (id, (head(p), []));
    };
    reset(~masks, ());
    let piece = i => ml.pieces[i];
    let deferred = i =>
      switch (posts^) {
      | [(id, _), ..._] => Id.equal(id, Piece.id(piece(i)))
      | [] => false
      };
    let level = frame_level(~skel, ml);
    let join = (~top, sort: Sort.t, u): Any.t =>
      switch (sort) {
      | Mod =>
        let below = map^;
        let m = mod_(u);
        /* A module adopts its body's MultiHole ids. A closer at
           the very end can instead produce a ModExp, whose id
           still belongs to that term. */
        if (top && !List.is_empty(module_body_ids(m))) {
          map := below;
        };
        Mod(m);
      | Exp => Exp(exp(u))
      | Any
      | Label
      | Pat
      | Typ
      | TPat
      | Rul
      | Drv(_)
      | Sig
      | MPat => raise(Recompose)
      };
    let rec kid = (~top=false, sort: Sort.t, sk: Skel.t): Any.t => {
      let sort = Sort.equal(sort, Sort.Any) ? resolved(sk, level) : sort;
      let sk = Sort.equal(sort, Sort.Mod) ? module_body(sk, level) : sk;
      switch (sk) {
      | Bin(l, root, r) when separators(ml.pieces, root) =>
        let ps = Aba.map_a(piece, root);
        let (left, right) = sides(ps);
        let b = kid(right, r);
        let last = separator(Aba.last_a(ps));
        let (tiles, middle) =
          List.fold_right(
            Aba.aba_triples(ps),
            ~init=([last], []),
            ~f=((p, child, q), (tiles, middle)) => {
              let term = kid(between(p, q), child);
              ([separator(p), ...tiles], [term, ...middle]);
            },
          );
        let a = kid(left, l);
        join(~top, sort, Bin(a, Aba.mk(tiles, middle), b));
      | Post(l, ([i], [])) when deferred(i) =>
        let (id, runs) = List.hd_exn(posts^);
        posts := List.tl_exn(posts^);
        let p = piece(i);
        let operand = kid(fst(Piece.nib_sorts(p)), l);
        secondary_map := Id.Map.set(secondary_map^, ~key=id, ~data=runs);
        join(~top, sort, Post(operand, ([(id, (head(p), []))], [])));
      | Op(_)
      | Pre(_)
      | Post(_)
      | Bin(_) =>
        let leaf = take();
        switch (sort, leaf) {
        | (Mod, Mod(m)) =>
          if (!top) {
            map := TermMap.set_all(module_body_ids(m), leaf, map^);
          };
          leaf;
        | (Exp, Exp(_)) => leaf
        /* An incompatible cut needs the ordinary parser. */
        | _ => raise(Recompose)
        };
      };
    };
    let term = kid(~top=true, Mod, skel);
    switch (rest^, ends^, posts^) {
    | ([], [], []) => (term, map^)
    | _ => raise(Recompose)
    };
  };

  /* an item's adopted ids whose rep is one of its top pieces, with their
     own TermData; its maps without what the level
     supplies (its separators' terms and its top pieces' TermData), and
     those separators */
  let localize =
      (
        ~member: bool,
        ~operands,
        ps: Segment.t,
        m: TermMap.t,
        td: TermData.t,
        adopted,
      ) => {
    let tops =
      List.fold_left(
        ~f=
          (s, p) =>
            if (Piece.is_secondary(p)) {
              s;
            } else {
              let id = Piece.id(p);
              /* Wrapping just the middle of a let can put its "=" in
                 a child of the remaining "let ... in" with the same ID.
                 The ordinary parse records the child last. Replaying
                 the level would overwrite it. Let that parse stand. */
              switch (TermData.root_piece(id, td)) {
              | Some(own) when !phys_equal(own, p) => raise(Recompose)
              | Some(_)
              | None => Id.Set.add(s, id)
              };
            },
        ~init=Id.Set.empty,
        ps,
      );
    let top_adopted =
      List.filter_map(
        ~f=
          id =>
            switch (Id.Map.find(m, id)) {
            | Some(term) =>
              let rep = Language.Any.rep_id(term);
              Id.Set.mem(tops, rep)
                ? Some((id, rep, Id.Map.find(td, id))) : None;
            | None => None
            },
        adopted,
      );
    if (member) {
      /* An apparent gap already read inside a definition belongs
         to that operand, not to the enclosing join. */
      let seps =
        ItemSpans.separators(ps) |> List.filter(~f=id => !Id.Map.mem(m, id));
      /* Like the separators, an absorbed root can change owner when
         another item arrives, without a change in this item. */
      let m =
        List.fold(operands, ~init=m, ~f=(m, child) =>
          Option.value_map(Any.is_mod(child), ~default=m, ~f=body =>
            List.fold(module_body_ids(body), ~init=m, ~f=Id.Map.remove)
          )
        );
      let td =
        Core.Set.Tree.fold(tops, ~init=td, ~f=(td, id) =>
          Id.Map.remove(td, id)
        );
      let td =
        List.fold_left(
          ~f=(td, (id, _, _)) => Id.Map.remove(td, id),
          ~init=td,
          top_adopted,
        );
      (m, td, top_adopted, seps);
    } else {
      (m, td, top_adopted, []);
    };
  };

  /* Compare a cached item's pieces against lv.pieces[lo..hi) without
     allocating a slice list. */
  let same_slice =
      (pieces: array(Piece.t), lo: int, hi: int, ps: Segment.t): bool => {
    let rec go = (i, ps) =>
      switch (ps) {
      | [] => i == hi
      | [p, ...tl] => i < hi && phys_equal(pieces[i], p) && go(i + 1, tl)
      };
    go(lo, ps);
  };

  let slice_pieces = (pieces: array(Piece.t), lo: int, hi: int): Segment.t => {
    let rec go = (i, acc) => i < lo ? acc : go(i - 1, [pieces[i], ...acc]);
    go(hi - 1, []);
  };

  /* A written cut may fall within a left operand. For example, in
     [1; x = 2] the left of [=] is [1; x]. Grafting the next item into
     [1; _] would instead put the equality in that hole. A continuation
     must start a right subtree extending all the way to the end of the
     level. Walk those subtrees once and join across any other cuts.
     Passes contiguous index ranges (lo, hi) so unchanged items need not
     be sliced into lists. */
  let map_items = (~skel: Skel.t, ~f, lv: ItemSpans.level) => {
    let n = Array.length(lv.spans);
    if (n == 0) {
      switch (lv.seg) {
      | [] => []
      | [p, ..._] => [f(0, (Piece.id(p), (0, Array.length(lv.pieces))))]
      };
    } else if (!Sort.equal(lv.sort, Exp)) {
      let rec loop = (k, acc) =>
        if (k >= n) {
          List.rev(acc);
        } else {
          let sp = lv.spans[k];
          let entry = f(k, (sp.anchor, (sp.lo, sp.hi)));
          loop(k + 1, [entry, ...acc]);
        };
      loop(0, []);
    } else {
      let tail = ref(skel);
      let rec allows = stop =>
        switch (tail^) {
        | Pre(root, r)
        | Bin(_, root, r) =>
          let i = Aba.last_a(root);
          if (i >= stop) {
            false;
          } else {
            tail := r;
            if (i + 1 == stop) {
              let (_, right) = Option.value_exn(Piece.nibs(lv.pieces[i]));
              Sort.equal(right.sort, Exp);
            } else {
              allows(stop);
            };
          };
        | Post(_)
        | Op(_) => false
        };
      let rec loop = (k, acc) =>
        if (k >= n) {
          List.rev(acc);
        } else {
          let rec join = i =>
            i + 1 < n && !allows(lv.spans[i].hi) ? join(i + 1) : i;
          let last = join(k);
          let sp = lv.spans[k];
          let entry = f(k, (sp.anchor, (sp.lo, lv.spans[last].hi)));
          loop(last + 1, [entry, ...acc]);
        };
      loop(0, []);
    };
  };

  /* Each level matches by anchor and contributes only the bindings
     of changed or vanished parts to the program maps. Walk prev in lockstep
     while anchors line up (the common edit) and only hash the unmatched
     tail when an item is inserted, deleted, or reordered. */
  let changes = (~prev, ~map, ~discard, ~reuse, ~read) => {
    let cursor = ref(prev);
    let tbl = ref(None);
    let gone = ref([]);
    let come = ref([]);
    let entries =
      map((k, (key, ps)) => {
        let p =
          switch (tbl^) {
          | Some(prev_tbl) =>
            let found = Stdlib.Hashtbl.find_opt(prev_tbl, key);
            Stdlib.Hashtbl.remove(prev_tbl, key);
            found;
          | None =>
            switch (cursor^) {
            | [(pk, pe), ...tl] when Id.equal(pk, key) =>
              cursor := tl;
              Some(pe);
            | rest =>
              let prev_tbl = Stdlib.Hashtbl.create(List.length(rest) + 1);
              List.iter(rest, ~f=((pk, pe)) =>
                Stdlib.Hashtbl.replace(prev_tbl, pk, pe)
              );
              cursor := [];
              tbl := Some(prev_tbl);
              let found = Stdlib.Hashtbl.find_opt(prev_tbl, key);
              Stdlib.Hashtbl.remove(prev_tbl, key);
              found;
            }
          };
        switch (p) {
        | Some(e) when reuse(k, key, e, ps) => (key, e)
        | Some(_)
        | None =>
          let (e, d) = read(k, p, ps);
          gone := d.gone @ gone^;
          come := d.come @ come^;
          (key, e);
        };
      });
    let vanished =
      switch (tbl^) {
      | Some(prev_tbl) =>
        Stdlib.Hashtbl.fold((_, e, gone) => discard(e) @ gone, prev_tbl, [])
      | None =>
        List.fold_left(cursor^, ~init=[], ~f=(gone, (_, e)) =>
          discard(e) @ gone
        )
      };
    (
      entries,
      {
        gone: vanished @ gone^,
        come: come^,
      },
    );
  };

  /* The contents of a parenthesized row or rule pattern are a closed
     segment. Its own skeleton and secondary runs do not depend on the
     commas or rules around it. Leave their grouping, ranges, absorption
     and the order of projector visits to the ordinary enclosing read. */
  let read_children = (~masks, ~prev, collection: option(ItemSpans.interior)) => {
    let parts =
      switch (collection) {
      | Some({ content, _ }) when Id.Map.is_empty(masks) =>
        List.filter_map(content, ~f=(p: Piece.t) =>
          Option.map(ItemSpans.element(p), ~f=((t, kid)) =>
            (t.id, (p, t, kid))
          )
        )
      | Some(_)
      | None => []
      };
    let discard = (c: child) => [c.bindings];
    let previous =
      Option.value_map(prev, ~default=[], ~f=(p: entry_full) =>
        List.map(p.children, ~f=(c: child) => (Piece.id(c.piece), c))
      );
    let (entries, d) =
      changes(
        ~prev=previous,
        ~map=f => List.mapi(parts, ~f),
        ~discard,
        ~reuse=(_, _, c, (p, _, _)) => phys_equal(c.piece, p),
        ~read=
          (_, old, (piece, t: Tile.t, kid)) => {
            let sort = List.hd_exn(Tile.mold(t).in_);
            let value =
              fresh(
                ~masks,
                kid,
                () => {
                  let level = level_of(kid);
                  go_s(sort, skel_of(~sort, level), level);
                },
              );
            consolidate_adopted();
            let bindings = {
              f_map: map^,
              f_td: term_data^,
              f_proj: projectors^,
            };
            let hook = {
              source: kid,
              supplied: Parsed(value, projector_ids()),
            };
            (
              {
                piece,
                hook,
                bindings,
              },
              {
                gone: Option.value_map(old, ~default=[], ~f=discard),
                come: [bindings],
              },
            );
          },
      );
    (List.map(entries, ~f=snd), d);
  };

  /* A program and a definition body have the same two joins. The
     enclosing item owns only this frame. The items below it contribute
     their own bindings directly to the program union. */
  let join_level =
      (
        ~in_place=false,
        ~masks,
        ~skel,
        lv: ItemSpans.level,
        entries,
        terms,
        td,
      ) => {
    let (term, terms) =
      if (Sort.equal(lv.sort, Mod)) {
        let (members, below) = compose_members(~masks, ~skel, lv, entries);
        (
          members,
          Id.Map.merge_skewed(below, terms, ~combine=(~key as _, a, _) => a),
        );
      } else {
        let (term, terms) = compose_exp(entries, terms);
        (Exp(term): Any.t, terms);
      };
    if (in_place) {
      (
        /* A run's top pieces are also the enclosing level's top pieces.
           That frame gives them their ranges and projector order. */
        term,
        terms,
        td,
        [],
      );
    } else {
      let (td, plist) = record_top_frame(~skel, ~entries, td, lv);
      let td =
        refix(List.concat_map(~f=((_, e)) => e.f_adopted, entries), td);
      (term, terms, td, plist);
    };
  };

  let nested = (lv: ItemSpans.level, k) =>
    if (k >= Array.length(lv.spans)) {
      None;
    } else {
      switch (lv.spans[k].body) {
      | Some(brace) =>
        Option.map(~f=ml => (brace, ml, false), ItemSpans.members(lv, k))
      | None =>
        switch (ItemSpans.site_of(lv, k)) {
        | Some(Kid(_, t))
            when
              t.form == Compound(Let)
              && Sort.equal(List.last_exn(Tile.mold(t).in_), Exp) =>
          let kid = List.last_exn(t.children);
          List.exists(kid, ~f=Segment.is_in_tile)
            ? Some((t.id, ItemSpans.top(~root=Exp, kid), false)) : None;
        | Some(Run(h, lo, hi)) =>
          switch (lv.pieces[h]) {
          | Tile({ form: Compound(ModLet), id, _ }) =>
            let rec chain = i =>
              i < hi && (Segment.is_in_tile(lv.pieces[i]) || chain(i + 1));
            if (chain(lo)) {
              /* Include trailing whitespace owned by the last operand. */
              let sp = lv.spans[k];
              let stop = Option.value(sp.sep, ~default=sp.hi);
              let seg =
                Array.to_list(Array.sub(lv.pieces, ~pos=lo, ~len=stop - lo));
              /* The member and its right operand share a skeleton.
                 A missing operator binds differently at Mod and Exp,
                 so leave that run to the member parser. */
              let inner = ItemSpans.top(~root=Exp, seg);
              has_concave_grout(inner.pieces)
                ? None : Some((id, inner, true));
            } else {
              None;
            };
          /* Only a member let supplies an expression to the right. */
          | Tile(_)
          | Grout(_)
          | Projector(_)
          | Secondary(_) => None
          }
        | Some(Kid(_))
        | None => None
        }
      };
    };

  let rec parse_level =
          (
            ~skel: Skel.t,
            ~member: bool,
            ~masks,
            ~prev: list((Id.t, entry_full)),
            lv: ItemSpans.level,
          )
          : (list((Id.t, entry_full)), delta) => {
    /* Only the first operand after a cut gets its sort from the
       preceding separator. A change of first member can alter this. */
    let was_first = key =>
      switch (prev) {
      | [(k, _), ..._] => Id.equal(key, k)
      | [] => false
      };
    changes(
      ~prev,
      ~map=f => map_items(~skel, lv, ~f),
      ~discard=subtree,
      ~reuse=
        (k, key, e, (lo, hi)) =>
          (!member || Bool.equal(k == 0, was_first(key)))
          && same_slice(lv.pieces, lo, hi, e.f_pieces)
          && (
            Id.Map.is_empty(masks)
            || !
                 List.exists(Segment.ids(e.f_pieces), ~f=id =>
                   Id.Map.mem(masks, id)
                 )
          ),
      ~read=
        (k, p, (lo, hi)) =>
          parse_item_full(
            ~member,
            ~masks,
            ~prev=p,
            lv,
            k,
            slice_pieces(lv.pieces, lo, hi),
          ),
    );
  }

  /* Parse the shell around the nested level already read. */
  and parse_item_full =
      (
        ~member: bool,
        ~masks,
        ~prev: option(entry_full),
        lv: ItemSpans.level,
        k: int,
        ps: Segment.t,
      )
      : (entry_full, delta) => {
    let body = nested(lv, k);
    let (f_level, frame, changes, fresh_kids) =
      switch (body) {
      | None => (None, None, None, None)
      | Some((anchor, inner, in_place)) =>
        let sort = inner.sort;
        let old =
          Option.bind(prev, ~f=e =>
            Option.filter(e.f_level, ~f=b =>
              Sort.equal(b.sort, sort) && Id.equal(b.anchor, anchor)
            )
          );
        let skel =
          reskel(~sort, ~prev=Option.map(old, ~f=b => b.level), inner.seg);
        switch (
          parse_level(
            ~skel,
            ~member=Sort.equal(sort, Mod),
            ~masks,
            ~prev=Option.value_map(old, ~default=[], ~f=b => b.kids),
            inner,
          )
        ) {
        | exception (Recompose | Unparseable_item(_)) =>
          incr(fell_back);
          (None, None, None, None);
        | (kids, kd) =>
          let frame =
            switch (
              join_level(
                ~in_place,
                ~masks,
                ~skel,
                inner,
                kids,
                Id.Map.empty,
                Id.Map.empty,
              )
            ) {
            | (term, terms, td, plist) =>
              if (in_place) {
                let last = Piece.id(inner.pieces[snd(Skel.range(skel))]);
                Some((
                  Id.Map.empty,
                  Some((anchor, last, term)),
                  kids,
                  td,
                  terms,
                ));
              } else {
                let hook = {
                  source: inner.seg,
                  supplied: Parsed(term, plist),
                };
                Some((Id.Map.singleton(anchor, hook), None, [], td, terms));
              }
            | exception (Recompose | Unparseable_item(_)) =>
              incr(fell_back);
              None;
            };
          let joined = Option.is_some(frame);
          let changes =
            switch (prev, old) {
            | (Some(p), Some({ joined: true, _ })) when joined =>
              Some((p, kd))
            | (Some(_) | None, Some(_) | None) => None
            };
          /* When old is None, parse_level ran with ~prev=[] so kd.come
             already holds every descendant's bindings; reuse it instead
             of re-walking subtree(e) at every nesting depth (O(d^2)). */
          let fresh_kids =
            Option.is_none(old) && joined ? Some(kd.come) : None;
          (
            Some({
              anchor,
              sort,
              kids,
              level: (inner.seg, skel),
              joined,
            }),
            frame,
            changes,
            fresh_kids,
          );
        };
      };
    let (hooks, run, inline) =
      switch (frame) {
      | Some((hooks, run, inline, _, _)) => (hooks, run, inline)
      | None => (Id.Map.empty, None, [])
      };
    let (children, hooks, changes, collection) =
      switch (frame, body) {
      | (None, None) =>
        let collection = ItemSpans.collection(lv, k);
        let (children, d) = read_children(~masks, ~prev, collection);
        /* The commas and rules are absorbed by the enclosing term.
           Their TermData therefore names a different level. Keep the
           original skeleton from secondary collection beside this item. */
        let hooks =
          switch (collection) {
          | None => hooks
          | Some({ content, path }) =>
            let prev = Option.bind(prev, ~f=e => e.f_collection);
            switch (keep_skel(~prev, content)) {
            | None => hooks
            | Some(sk) =>
              let (_, tile) = List.last_exn(path);
              Id.Map.set(
                hooks,
                ~key=tile.id,
                ~data={
                  source: content,
                  supplied: Grouped(sk),
                },
              );
            };
          };
        let hooks =
          List.fold(children, ~init=hooks, ~f=(hooks, c: child) =>
            Id.Map.set(hooks, ~key=Piece.id(c.piece), ~data=c.hook)
          );
        let changes =
          Option.bind(prev, ~f=(p: entry_full) =>
            Option.is_none(p.f_level) ? Some((p, d)) : None
          );
        (children, hooks, changes, collection);
      | (Some(_), _)
      | (None, Some(_)) => ([], hooks, changes, None)
      };
    let (f_exp, f_operands, grouts, f_posts) =
      if (member) {
        let (items, grouts, posts) =
          parse_item_mod(~masks, ~hooks, ~run, ~after_sep=k > 0, ps);
        (Member, items, grouts, posts);
      } else {
        let (u, hole) =
          read_item(~masks, ~hooks, ps, (ps, skel) =>
            unsorted(Exp, skel, ps)
          );
        (expression(u, hole), [], Option.to_list(hole), []);
      };
    Option.iter(
      ~f=
        ((_, _, _, td, level_map)) => {
          term_data :=
            Id.Map.merge_skewed(td, term_data^, ~combine=(~key as _, f, _) =>
              f
            );
          /* The enclosing module adopts even the gaps nested below
             a written semicolon. As in a whole read, its entry wins. */
          map :=
            Id.Map.merge_skewed(
              level_map, map^, ~combine=(~key as _, _, shell) =>
              shell
            );
        },
      frame,
    );
    consolidate_adopted();
    let (m, td) = scrub(grouts, (map^, term_data^));
    let (f_map, f_td, f_adopted, f_seps) =
      localize(~member, ~operands=f_operands, ps, m, td, adopted_ids^);
    let e = {
      f_pieces: ps,
      f_exp,
      f_operands,
      bindings: {
        f_map,
        f_td,
        f_proj: projectors^,
      },
      children,
      f_plist:
        List.concat_map(inline, ~f=((_, e)) => e.f_plist) @ projector_log^,
      f_adopted:
        List.concat_map(inline, ~f=((_, e)) => e.f_adopted) @ f_adopted,
      f_seps,
      f_posts,
      f_level,
      f_collection:
        Option.bind(collection, ~f=({ content, _ }: ItemSpans.interior) =>
          Option.map(level_of(content).skel, ~f=sk => (content, sk))
        ),
    };
    let delta =
      switch (changes, fresh_kids) {
      | (Some((p, kd)), _) => {
          gone: [p.bindings, ...kd.gone],
          come: [e.bindings, ...kd.come],
        }
      /* When old was None and the nested level joined, children is [] and
         kd.come already holds every descendant's bindings. */
      | (None, Some(kd_come)) => {
          gone: Option.value_map(prev, ~default=[], ~f=subtree),
          come: [e.bindings, ...kd_come],
        }
      /* When a body starts or stops contributing separate entries,
         replace the old bindings as a unit, including unchanged kids. */
      | (None, None) => {
          gone: Option.value_map(prev, ~default=[], ~f=subtree),
          come: subtree(e),
        }
      };
    (e, delta);
  };

  let read_items = (~root, ~masks, ~previous, seg) => {
    let (prev, m_map0, m_td0, m_proj0, prev_skel) =
      switch (previous) {
      | Some(c: cache) when Sort.equal(c.root, root) => (
          c.entries,
          c.terms,
          c.term_data,
          c.projectors,
          Some((c.pieces, c.skel)),
        )
      | Some(_)
      | None => ([], Id.Map.empty, Id.Map.empty, Id.Map.empty, None)
      };
    /* Measure up to a member line, but parse only actual separators.
       Otherwise an unfinished member would get a different term from
       the whole parser. Completion supplies its own completed segment. */
    let lv = ItemSpans.top(~ends=Written, ~root, seg);
    let member = Sort.equal(root, Sort.Mod);
    let skel = reskel(~sort=root, ~prev=prev_skel, seg);
    let (entries, d) = parse_level(~skel, ~member, ~masks, ~prev, lv);
    /* Combine incoming bindings first so keys overwritten by `come`
       (e.g. a rebuilt enclosing frame) are not removed from `m` only to
       be re-inserted immediately. When one definition owns most of a map,
       keep the symmetric-diff tree-sharing fast path. */
    let add = (m, kvs) =>
      Id.Map.merge_skewed(m, kvs, ~combine=(~key as _, _, data) => data);
    let (come_map, come_td, come_proj) =
      List.fold_left(
        ~f=
          ((m_map, m_td, m_proj), e) => {
            terms_added := terms_added^ + Id.Map.length(e.f_map);
            (
              add(m_map, e.f_map),
              add(m_td, e.f_td),
              add(m_proj, e.f_proj),
            );
          },
        ~init=(Id.Map.empty, Id.Map.empty, Id.Map.empty),
        /* Entries precede their descendants in the delta. Install the
           frame last so grafted terms replace the stand-ins under a fun. */
        List.rev(d.come),
      );
    let drop_except = (m, keys, come) =>
      if (Id.Map.is_empty(keys) || Id.Map.is_empty(m)) {
        m;
      } else if (Id.Map.length(keys) * 2 > Id.Map.length(m)) {
        Id.Map.fold_symmetric_diff(
          m,
          keys,
          ~data_equal=(_, _) => true,
          ~init=Id.Map.empty,
          ~f=
            (rest, (key, diff)) =>
              switch (diff) {
              | `Left(data) => Id.Map.set(rest, ~key, ~data)
              | `Right(_)
              | `Unequal(_) => rest
              },
        );
      } else if (Id.Map.is_empty(come)) {
        Id.Map.fold(keys, ~init=m, ~f=(~key as id, ~data as _, m) =>
          Id.Map.remove(m, id)
        );
      } else if (Id.Map.length(keys) * 4 < Id.Map.length(come)) {
        Id.Map.fold(keys, ~init=m, ~f=(~key as id, ~data as _, m) =>
          Id.Map.mem(come, id) ? m : Id.Map.remove(m, id)
        );
      } else {
        Id.Map.fold_symmetric_diff(
          keys,
          come,
          ~data_equal=(_, _) => true,
          ~init=m,
          ~f=
            (m, (key, diff)) =>
              switch (diff) {
              | `Left(_) => Id.Map.remove(m, key)
              | `Right(_)
              | `Unequal(_) => m
              },
        );
      };
    let (m_map, m_td, m_proj) =
      List.fold_left(
        ~f=
          ((m_map, m_td, m_proj), e) =>
            (
              drop_except(m_map, e.f_map, come_map),
              drop_except(m_td, e.f_td, come_td),
              drop_except(m_proj, e.f_proj, come_proj),
            ),
        ~init=(m_map0, m_td0, m_proj0),
        d.gone,
      );
    let (m_map, m_td, m_proj) = (
      add(m_map, come_map),
      add(m_td, come_td),
      add(m_proj, come_proj),
    );
    let next = {
      root,
      entries,
      terms: m_map,
      term_data: m_td,
      projectors: m_proj,
      pieces: seg,
      skel,
    };
    (lv, next);
  };

  let join = (~masks, lv, next: cache): t => {
    let {
      entries,
      terms: m_map,
      term_data: m_td,
      projectors: m_proj,
      skel,
      _,
    } = next;
    let (value, terms, term_data, projector_list) =
      join_level(~masks, ~skel, lv, entries, m_map, m_td);
    let (term, terms) =
      switch (value) {
      | Exp(term) => (term, terms)
      | Mod(m) => (
          wrap_module(flatten_mod(m)),
          TermMap.set_all(m.annotation.ids, value, terms),
        )
      /* The document must be an expression or a list of members. */
      | _ => raise(Recompose)
      };
    let terms = TermMap.set_all(term.annotation.ids, Exp(term), terms);
    {
      term,
      terms,
      term_data,
      projectors: m_proj,
      projector_list,
    };
  };

  let go_incr = (~root, ~masks=Id.Map.empty, ~previous=?, seg) => {
    let fallback = () => {
      incr(fell_back);
      Sort.equal(root, Sort.Mod)
        ? go_mod_root_impl(~masks, seg) : go_impl(~masks, seg);
    };
    Fun.protect(
      ~finally=() => reset(),
      () =>
        switch (read_items(~root, ~masks, ~previous, seg)) {
        | exception (Recompose | Unparseable_item(_)) => (fallback(), None)
        | (lv, next) =>
          let parsed =
            switch (join(~masks, lv, next)) {
            | parsed => parsed
            | exception (Recompose | Unparseable_item(_)) => fallback()
            };
          /* A failed join says nothing about the individual definitions.
             Only unmasked syntax can be the basis of another edit. */
          (parsed, Id.Map.is_empty(masks) ? Some(next) : None);
        },
    );
  };
};

/* Syntax and semantics share one parse of a complete program. When
   completion supplies missing shards its masks are part of the key.
   Only an unmasked source can supply previous entries, and an item
   with a newly masked tile always gets read again. */
let program = {
  /* Compare the masks before the text. The source and its completion
     can share a long prefix but differ at the first missing shard. */
  let memo =
    ProgramMemo.incremental((prior, ((root, masks), seg)) =>
      Incr.go_incr(~root, ~masks, ~previous=?Option.bind(prior, ~f=snd), seg)
    );
  (~root, ~masks=Id.Map.empty, ~previous=?, seg) => {
    let previous = Option.map(previous, ~f=ps => ((root, Id.Map.empty), ps));
    fst(memo(~previous?, ((root, masks), seg)));
  };
};

let go = seg => program(~root=Exp, seg);

/* Only programs and member lists have items. Small editors (e.g. a
   derivation) use the ordinary parser at their own sort. */
let syntax_data = (~root: Sort.t, ~previous=?, seg) =>
  switch (root) {
  | Exp
  | Mod =>
    let p = program(~root, ~previous?, seg);
    (p.terms, p.term_data, p.projectors, p.projector_list);
  | Any
  | Pat
  | Typ
  | TPat
  | Rul
  | Sig
  | MPat
  | Label
  | Drv(_) =>
    Fun.protect(
      ~finally=() => reset(),
      () =>
        fresh(
          ~masks=Id.Map.empty,
          seg,
          () => {
            let level = level_of(seg);
            switch (skel_of(~sort=root, level)) {
            | exception (
                          Skel.Nonconvex_segment | Skel.Input_contains_secondary
                        ) => (
                TermMap.empty,
                Id.Map.empty,
                Id.Map.empty,
                [],
              )
            | skel =>
              ignore(go_s(root, skel, level));
              consolidate_adopted();
              (map^, term_data^, projectors^, projector_ids());
            };
          },
        ),
    )
  };

/* Keep the completion and its source together. Edits can overtake
   statics, so the live zipper may already hold a different program. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type completion_snapshot = {
  root: Language.Sort.t,
  source: Segment.t,
  completed: Segment.t,
};

let semantic_source = (z: Zipper.t): Segment.t =>
  z
  |> Zipper.clear_unparsed_buffer
  |> Zipper.unselect_and_zip(~erase_buffer=true);

/* the segment semantics sees, with its provenance masks: completed per
   item, so complete items keep their pieces */
let semantic_segment =
    (~root: Sort.t, seg: Segment.t)
    : (Segment.t, Id.Map.t(IdTagged.IdTag.incomplete_mask)) => {
  let result = CanonicalCompletion.for_editor(~root, seg);
  (
    result.completed_seg,
    CanonicalCompletion.masks_of_records(result.shard_records),
  );
};

/* The editor normally has a syntax parse under the raw source already.
   A worker has only the last revision, whose unchanged items are just
   as useful. program checks the pieces before reusing any parse. */
let from_source = (~root, ~previous=?, source) => {
  let root = Segment.root_sort(root);
  let (completed, masks) = semantic_segment(~root, source);
  let completed = Segment.ptr_eq(completed, source) ? source : completed;
  let previous = Option.value(previous, ~default=source);
  let parsed = program(~root, ~previous, ~masks, completed);
  (
    parsed,
    {
      source,
      root,
      completed,
    },
  );
};

/* A caret move or a selection keeps the source. Cache by segment as
   well as by zipper so a miss on the latter needn't reparse. */
let of_semantic_source =
  ProgramMemo.hinted(
    ~is_large=(_, (is_large, _)) => is_large,
    (previous, (seg, sort)) =>
      (is_large_seg(seg), from_source(~root=sort, ~previous?, seg)),
  );

let from_segment_for_sem = (source, ~root) =>
  snd(of_semantic_source(None, (source, Segment.root_sort(root))));

/* Keyed on the zipper and the sort. Memoizing the curried function on the
   zipper alone cached only its partial application, so every call reran
   completion and MakeTerm (Tutorial's stitch does, on every calculate). This
   outer memo only saves a repeat semantic_source on an equal zipper; the
   caret-move win comes from of_semantic_source.
   Semantic terms come from the canonical completion of the visible segment
   (caret-independent, provenance-recorded). A Mod root completes and reads as
   a member list, every other root at Exp. */
let from_zip_for_sem_with_completion = {
  let of_zipper =
    ProgramMemo.hinted(
      ~is_large=(_, (is_large, _)) => is_large,
      (previous, (z, sort)) =>
        of_semantic_source(previous, (semantic_source(z), sort)),
    );
  (~previous=?, z: Zipper.t, ~root: Sort.t) =>
    snd(of_zipper(previous, (z, Segment.root_sort(root))));
};

let from_zip_for_sem = (z, ~root) =>
  fst(from_zip_for_sem_with_completion(z, ~root));

open Poly;
/* MAKETERM

     This parses tile structure into term structure.
     The language syntax, as determined by Form.re, is an
     open, data-driven system, so adding a syntactic form
     there will not trigger a static error here; you must
     remember to add a case below for each new form added
     to the syntax.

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
  last_expression: option(Id.t),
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

let item_of_exp = (e: Exp.t): Mod.t =>
  IdTagged.derived(~salt="mod-exp", Exp.rep_id(e), ModExp(e): Mod.term);
let cross_sort_item = kid => item_of_exp(cross_sort_hole(Exp.hole, kid));

/* The items of each kid of a run, and in order the ids of what is between them:
   `;`s, or grout before an item that one is missing before. */
let concat_items = (~separator, ids, kids, ~items_of) => {
  let ids = ref(ids);
  List.concat_mapi(
    ~f=
      (i, kid) => {
        if (i > 0) {
          switch (ids^) {
          | [id, ...rest] =>
            separator(id);
            ids := rest;
          | [] => ()
          };
        };
        items_of(kid);
      },
    kids,
  );
};

/* Flatten a module term into a list of module items.
   Module sequences (from semicolons) are stored as MultiHole([Mod(m1), Mod(m2)])
   during parsing and need to be flattened into a proper list for Module(items).
   Non-Mod children (from broken parse states during editing) are wrapped as
   module items to isolate breakage — valid items keep their statics. */
let rec flatten_mod = (~separator, m: TermBase.Mod.t): list(TermBase.Mod.t) => {
  switch (m.term) {
  | MultiHole(kids) =>
    concat_items(~separator, m.annotation.ids, kids, ~items_of=kid =>
      switch (kid) {
      | Grammar.Mod(m) => flatten_mod(~separator, m)
      /* as as_mod_exp has it for an item between semicolons */
      | Exp({ term: EmptyHole, annotation }) => [
          {
            term: EmptyHole,
            annotation,
          },
        ]
      | Exp({ term: Invalid(s), annotation }) => [
          {
            term: Invalid(s),
            annotation,
          },
        ]
      | Exp(e) => [item_of_exp(e)]
      | (
          Pat(_) | Typ(_) | TPat(_) | Rul(_) | Drv(_) | Sig(_) | Hyp(_) |
          MPat(_) |
          Label(_) |
          Any(_)
        ) as other => [
          cross_sort_item(other),
        ]
      }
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
};

/* An expression beside a gap in a signature, or a bare labeled entry there, which
   is read as a signature's (operand_sort). */
let is_no_item = (kid: TermBase.Any.t): bool =>
  switch (kid) {
  | Exp(_)
  | Sig({ term: MultiHole([Label(_), Exp(_)]), _ }) => true
  | Sig(_)
  | Pat(_)
  | Typ(_)
  | TPat(_)
  | Rul(_)
  | Drv(_)
  | Mod(_)
  | Hyp(_)
  | MPat(_)
  | Label(_)
  | Any(_) => false
  };

/* Flatten a signature term into a list of signature items.
   Signature sequences (from semicolons) are stored as MultiHole([Sig(s1), Sig(s2)])
   during parsing and need to be flattened into a proper list for Sig(items).
   Non-Sig children are wrapped to isolate breakage, as flatten_mod wraps a
   module's. A hole made of an operator (its lexeme: see item_op) stays one
   item. */
let rec flatten_sig = (~separator, s: TermBase.Sig.t): list(TermBase.Sig.t) =>
  switch (s.term) {
  | MultiHole(_) when Option.is_some(s.annotation.lexeme) => [s]
  /* A gap between expressions in a signature is a hole in one item.
     There is no declaration to recover by splitting it (as in as_mod_exp). */
  | MultiHole([_, _, ..._] as kids) when List.for_all(kids, ~f=is_no_item) => [
      s,
    ]
  | MultiHole(kids) =>
    concat_items(~separator, s.annotation.ids, kids, ~items_of=kid =>
      switch (kid) {
      | (Grammar.Sig(s): TermBase.Any.t) => flatten_sig(~separator, s)
      | (
          Exp(_) | Pat(_) | Typ(_) | TPat(_) | Rul(_) | Drv(_) | Mod(_) | Hyp(_) |
          MPat(_) |
          Label(_) |
          Any(_)
        ) as other => [
          cross_sort_hole(Sig.hole, other),
        ]
      }
    )
  | SigLet(_)
  | SigType(_, _)
  | SigHole(_)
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
/* Shard provenance from canonical completion: tile id -> shard mask
 * (physically present indices + partially-typed prefixes). Empty
 * unless parsing a canonically completed segment. Read via get_incomplete. */
let shard_masks: ref(Id.Map.t(IdTagged.IdTag.incomplete_mask)) =
  ref(Id.Map.empty);

/* The subset of this term's tiles that were completed, with their
 * originally-present shards, for the annotation. */
let get_incomplete = (ids: list(Id.t)): IdTagged.IdTag.incomplete_tiles =>
  Id.Map.is_empty(shard_masks^)
    ? []
    : ids
      |> List.filter_map(~f=id =>
           Id.Map.find(shard_masks^, id) |> Option.map(~f=mask => (id, mask))
         );

/* The grout between two items of one line, where a `;` is missing. Written only
 * by item_body; read where a run of items is split (split_items). Between lines
 * a `;` is printed: there a hole in one item would read the same. */
let gaps: ref(Id.Set.t) = ref(Id.Set.empty);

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
          Typ(
            Grammar.typ({
              annotation,
              term: Parens(t),
            }),
          )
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
        | Hyp(_)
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
          Typ(
            Grammar.typ({
              annotation,
              term: Prod([]),
            }),
          )
        /* the other sorts have no unit of their own */
        | Exp(_)
        | TPat(_)
        | Rul(_)
        | Drv(_)
        | Mod(_)
        | Sig(_)
        | Hyp(_)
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

/* The parse or its indexes may hold a whole program,
   so only a few large ones are kept. Many small ones are asked for at once:
   the code blocks of a lesson at every draw, an exercise's cells at every key. */
let memo_by_size = (~hash=?, ~is_large, f) =>
  BoundedMemo.by_size(~hash?, ~small=64, ~large=8, ~is_large, f);

let is_large_seg = Segment.has_more_pieces(~than=1000);

/* An edit often changes the values written to an index but leaves
   the sequence of ids alone. Keep the position of the last write to
   each id. Reuse that order only for the very same sequence of ids.
   The values, including positions of old terms, are always current.
   The reference pass sets its entries one by one. */
module Index = {
  let positions =
    memo_by_size(
      ~is_large=(keys, _) => Array.length(keys) > 1000,
      keys => {
        let table = Hashtbl.create(~size=Array.length(keys), (module Id));
        /* Most recent write first. */
        Array.iteri(keys, ~f=(i, id) =>
          ignore(Hashtbl.find_or_add(table, id, ~default=() => i))
        );
        Id.Map.of_table(table);
      },
    );
  type state('a) =
    | Pending(list((Id.t, 'a)))
    | Ready(Id.Map.t('a));
  type t('a) = ref(state('a));
  let create = () => ref(Ready(Id.Map.empty));
  let clear = (~batch=false, t) =>
    t := batch ? Pending([]) : Ready(Id.Map.empty);
  let put = (t, key, data) =>
    t :=
      (
        switch (t^) {
        | Ready(map) => Ready(Id.Map.set(map, ~key, ~data))
        | Pending(xs) => Pending([(key, data), ...xs])
        }
      );
  let finish = t =>
    switch (t^) {
    | Ready(map) => map
    | Pending(xs) =>
      let writes = Array.of_list(xs);
      let indices = positions(Array.map(writes, ~f=fst));
      let map = Id.Map.map(indices, ~f=i => snd(writes[i]));
      t := Ready(map);
      map;
    };
};

let terms: Index.t(Any.t) = Index.create();

/* A read also populates the indexes below. Remember those writes in order.
   A nested read contributes one replay to its parent, so no parent copies
   the records of all its descendants. Never keep the surrounding maps. */
module Writes = {
  type t = list(unit => unit);
  let current: ref(option(t)) = ref(None);
  let remember = f =>
    switch (current^) {
    | Some(fs) => current := Some([f, ...fs])
    | None => ()
    };
  let put = f => {
    f();
    remember(f);
  };
  let recording = f => {
    let parent = current^;
    current := Some([]);
    let result = f();
    let fs = List.rev(Option.value_exn(current^));
    current := parent;
    let replay = () => List.iter(fs, ~f=run => run());
    remember(replay);
    (result, replay);
  };
};

let register = (ids, term) =>
  Writes.put(() => List.iter(ids, ~f=id => Index.put(terms, id, term)));

/* The segment a skeleton was made from. The skeleton names its pieces by
 * index, and List.nth for each of them would be quadratic, so they are in an
 * array too, one for all the terms of the segment. */
type level = Segment.SecondaryCollection.level;

/* The levels that collecting the secondary of this parse has read, so that the
 * parse need not make their arrays and skeletons again. Cleared at the end of a read. */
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

/* Segment.skel(~sort, level.seg). The collected skeleton is at sort Exp, and
 * only Mod and Sig read a segment differently: at a concave grout. */
let skel_of = (~sort: Sort.t, level: level): Skel.t => {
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
  switch (level.skel) {
  | Some(skel)
      when sort != Mod && sort != Sig || !has_concave_grout(level.pieces) => skel
  | Some(_)
  | None => Segment.skel(~sort, level.seg)
  };
};
/* The sort of the first piece at the root, as Segment.sort_of */
let sort_of = (skel: Skel.t, level: level): Sort.t =>
  fst(Piece.sort(level.pieces[Aba.first_a(Skel.root(skel))]));

let term_data: Index.t(TermData.data) = Index.create();
let record_term_data = (sort: Sort.t, level: level, skel: Skel.t): unit =>
  List.iter(
    Aba.get_as(Skel.root(skel)),
    ~f=i => {
      let p = level.pieces[i];
      let key = Piece.id(p);
      let data = TermData.mk(p, sort, skel, level.seg);
      Writes.put(() => Index.put(term_data, key, data));
    },
  );

/* Map to collect projector ids */
let projectors: ref(Id.Map.t(Piece.projector)) = ref(Id.Map.empty);
let projector_list: ref(list(Id.t)) = ref([]);

/* Map from tile IDs to their outer secondary (before, after) */
let secondary_map: ref(Segment.SecondaryCollection.secondary_map) =
  ref(Stdlib.Hashtbl.create(16));

/* Look up outer secondary for a term by its representative ID */
let get_secondary = (ids: list(Id.t)): IdTagged.IdTag.secondary_runs =>
  switch (ids) {
  | [id, ..._] =>
    Stdlib.Hashtbl.find_opt(secondary_map^, id)
    |> Option.value(~default=IdTagged.IdTag.empty_secondary)
  | [] => IdTagged.IdTag.empty_secondary
  };

/* Surface spelling of the token a *_term branch just parsed, when its
 * canonical print differs (int/float spellings, hole tokens), or the
 * operator a hole is made of (lone_op). Set by a branch after its kids
 * are built, and taken (and cleared) by the sort wrapper immediately
 * after — so the value can never leak across terms. */
let pending_lexeme: ref(option(string)) = ref(None);
let set_lexeme = (t: Token.t): unit => pending_lexeme := Some(t);
/* A projected name takes the visible tile's ids and spacing, but its
   spelling (including the kind of hole) comes from inside the fold. */
let projected_name = (name: IdTagged.t('a)): 'a => {
  Option.iter(name.annotation.lexeme, ~f=set_lexeme);
  name.term;
};

let take_lexeme = (): option(string) => {
  let l = pending_lexeme^;
  pending_lexeme := None;
  l;
};

/* Register the wrapped term under every id and build its annotation
 * from those same ids (present-shard masks, outer secondary, optional
 * surface lexeme). Callers take_lexeme() BEFORE calling, never inside:
 * exp's Drv-reparse branch relies on the top-of-exp take to discard a
 * lexeme set by a discarded unknown-op parse. */
let return_with_gaps = (wrap, ~lexeme=None, ~gaps, ids, ~mask_ids=ids, term) => {
  /* A term that absorbs a name takes over the text around it, also what
     comes before the parenthesis (IdTag.after_name). */
  let (secondary, after_name) =
    Option.value_or_thunk(gaps, ~default=() => (get_secondary(ids), []));
  let tm =
    IdTagged.mk(
      ~incomplete=get_incomplete(mask_ids),
      ~lexeme,
      ~after_name,
      ids,
      secondary,
      term,
    );
  register(ids, wrap(tm));
  tm;
};

/* Around an application, and between its name and the parenthesis */
type gaps = (IdTagged.IdTag.secondary_runs, list(Secondary.t));
let absorbed_gaps = (name: IdTagged.t('a), ap: unsorted): gaps => {
  let (before, after_name) = name.annotation.secondary;
  ((before, snd(get_secondary(ids(ap)))), after_name);
};

let return = (wrap, ~lexeme=None, ids, ~mask_ids=ids, term) =>
  return_with_gaps(wrap, ~lexeme, ~gaps=None, ids, ~mask_ids, term);

/* The items [flatten] splits a body into, and the ids of the `;`s between them.
 * One that is missing is masked like any delimiter that is, so that it is not
 * printed (ExpToSegment.strip_synthesized_shards). */
let split_items = (flatten, body) => {
  let ids = ref([]);
  let items = flatten(~separator=id => ids := [id, ...ids^], body);
  List.iter(ids^, ~f=id =>
    if (Id.Set.mem(gaps^, id)) {
      Writes.put(() =>
        shard_masks :=
          Id.Map.set(
            shard_masks^,
            ~key=id,
            ~data={
              IdTagged.IdTag.present: [],
              prefixes: [],
            },
          )
      );
    }
  );
  (items, List.rev(ids^));
};

/* The items of a signature's body. A stray form was in a hole with its ids
 * (guest), as an item; flatten_sig puts it into one with an id of its
 * own, so the ids are the form's again. */
let split_sig = (body: Sig.t) => {
  let (items, ids) = split_items(flatten_sig, body);
  List.iter(items, ~f=item =>
    switch (item.term) {
    | MultiHole(kids) =>
      List.iter(kids, ~f=kid => register(Any.ids(kid), kid))
    | SigLet(_)
    | SigType(_, _)
    | SigHole(_)
    | SigModule(_)
    | EmptyHole
    | Invalid(_) => ()
    }
  );
  (items, ids);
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
let adopt = ids => Writes.put(() => adopted_ids := ids @ adopted_ids^);

/* A tuple owns its entries' `=` tiles, as it owns its commas */
let own_eq_tiles = (entries: list(TupleEntry.t('v)), tuple: Any.t): unit => {
  let eq_ids = TupleEntry.eq_ids(entries);
  register(eq_ids, tuple);
  adopt(eq_ids);
};

/* Strip a projector from a segment and log it in the map */
let log_projector = (pr: Base.projector): unit => {
  projectors := Id.Map.set(projectors^, ~key=pr.id, ~data=pr);
  projector_list := [pr.id, ...projector_list^];
};

/* A constructor's payload whose `)` is still to be typed carries the parens'
   mask, so that the application prints without one: a variant has no place for
   it. */
let closed_later =
    (payload: Typ.t, incomplete: IdTagged.IdTag.incomplete_tiles): Typ.t =>
  Grammar.typ({
    ...Grammar.written(payload),
    annotation: {
      ...Grammar.written(payload).annotation,
      incomplete: Grammar.written(payload).annotation.incomplete @ incomplete,
    },
  });

let rec parse_sum_term = (t: Typ.t): ConstructorMap.variant(Typ.t) => {
  /* Ignore only projected names. A parenthesized head is not a name. */
  let rec token = h =>
    switch (Typ.written_term(h)) {
    | Projector(_, inner) => token(inner)
    | term => Typ.name_token(term)
    };
  /* Check the head before changing any payload tiles in the term map. */
  let applied = (head: Typ.t, incomplete, payload) =>
    switch (token(head)) {
    | None => ConstructorMap.BadEntry(t)
    | Some(ctr) =>
      ConstructorMap.Variant(
        TyVar.written(ctr),
        {
          ids:
            Grammar.written(head).annotation.ids
            @ Grammar.written(t).annotation.ids,
          before_argument: snd(Grammar.written(head).annotation.secondary),
          secondary: (
            fst(Grammar.written(head).annotation.secondary),
            snd(Grammar.written(t).annotation.secondary),
          ),
        },
        Some(closed_later(payload(), incomplete)),
      )
    };
  switch (Grammar.written(t)) {
  | { term: Projector(_, inner), annotation: { ids, secondary, _ } } =>
    switch (parse_sum_term(inner)) {
    | Variant(name, ann, payload) =>
      Variant(
        name,
        {
          ...ann,
          ids: ids @ ann.ids,
          secondary,
        },
        payload,
      )
    | BadEntry(_) => BadEntry(t)
    }
  | { term: TypParamAp(head, u), _ } =>
    applied(
      head,
      Grammar.written(t).annotation.incomplete,
      () => {
        /* `Cons(a, b)` in a sum-type position is a *constructor variant* with
           a tuple payload, not a type-level multi-argument application. The
           outer parser produces `TypParamAp(Cons, TypTuple([a, b]))` because the
           comma-list looked like a multi-arg apply syntactically; here we
           unwrap the TypTuple back to a `Prod` so the payload is a regular
           tuple type, with its labeled entries. A payload defers nothing, so
           a `_` in it is an invalid type again. */
        let rec undefer_slot = (slot: Typ.t): Typ.t =>
          switch (Typ.written_term(slot)) {
          | Deferral =>
            let slot: Typ.t =
              Typ.with_term(slot, Unknown(Hole(Invalid(Token.wild))));
            register(Typ.ids(slot), Typ(slot));
            slot;
          | Projector(pr, inner) =>
            let inner = undefer_slot(inner);
            let slot: Typ.t = Typ.with_term(slot, Projector(pr, inner));
            register(Typ.ids(slot), Typ(slot));
            slot;
          /* Only a deferral (possibly folded) is reverted in a constructor payload. */
          | _ => slot
          };
        let u = TypDeferral.map_slots(u, ~f=undefer_slot);
        let payload: Typ.t =
          switch (TypDeferral.group(u)) {
          | Some(ts) =>
            let entries = List.map(~f=Typ.entry_of_arg, ts);
            let payload: Typ.t =
              Grammar.typ({
                term: Prod(entries),
                annotation: Grammar.written(u).annotation,
              });
            register(Typ.ids(payload), Typ(payload));
            own_eq_tiles(entries, Typ(payload));
            payload;
          | None => u
          };
        payload;
      },
    )
  /* A stranded argument is a hole with its opening token. In
     `A === (Int)` the parens belong to the right operand instead. */
  | {
      term: Unknown(Hole(MultiHole([Typ(head), Typ(arg)]))),
      annotation: { ids: [_], _ },
    } =>
    switch (Grammar.written(arg)) {
    | { term: Parens(u), annotation: parens }
        when IdTagged.IdTag.is_hole_parens(parens) =>
      applied(head, parens.incomplete, () => u)
    | _ => BadEntry(t)
    }
  | {
      term:
        Var(_) | Atom(_) | DrvQuoteTy(_) | Sum(_) | TypeMember(_) | Unknown(_) |
        Deferral |
        Label(_) |
        Rec(_) |
        Poly(_) |
        TypAbs(_) |
        TypTuple(_) |
        Parens(_) |
        List(_) |
        Path(_) |
        ProdProjection(_) |
        ProdExtension(_) |
        Arrow(_) |
        Prod(_) |
        Sig(_),
      _,
    } =>
    switch (Typ.name_token(Typ.written_term(t))) {
    | Some(ctr) =>
      Variant(
        TyVar.written(ctr),
        ConstructorMap.mk_variant_ann(
          ~ids=Grammar.written(t).annotation.ids,
          ~secondary=Grammar.written(t).annotation.secondary,
          (),
        ),
        None,
      )
    | None => BadEntry(t)
    }
  };
};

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

/* This can ask for positions before all the writes are in.
   Finish the prefix here and append later writes directly. */
let is_comma_tpat_list = (tp: TPat.t): bool =>
  switch (TermData.root_piece(IdTagged.rep_id(tp), Index.finish(term_data))) {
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
  | Nonrec(_)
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
  let data = (before, inside @ after);
  Writes.put(() => Stdlib.Hashtbl.replace(secondary_map^, minus_id, data));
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
  adopt(ids);
  ids;
};

/* The operator a form is, when it is one single-token tile around its
   operands, or several of one operator between them (`x, y, z`). A hole made
   of such a form records the operator as its lexeme, whatever the operands'
   sorts, so the hole prints the operator back (`x === y`, `? === rec`, a
   stranded `:: x`): in an expression, a pattern, a type or a type pattern, and
   in a derivation or among module or signature items (item_op). The
   elaborator reads the lexeme as a stuck application, so
   juxtaposition must not carry one: grout, whose pseudo-token is " ", has none
   (see op_lexeme). */
let lone_op: unsorted => option(Token.t) =
  fun
  | Pre(([(_, (F(f), []))], []), _) => op_lexeme(f)
  /* tiles in one run are of one form (Skel.is_chainable) */
  | Bin(_, ([(_, (F(f), [])), ..._], _), _) => op_lexeme(f)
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
     their `|` and `=>` back. The whitespace is the hole's (see guest_or_kids). */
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

let is_hole_label = (t: string) =>
  String.equal(t, " ")
  || Token.is_explicit_hole(t)
  || Token.is_implicit_hole_marker(t)
  || Token.is_concave_hole_marker(t)
  || Token.is_llm_hole(t);

/* A token with no derivation form (e.g. a float) is all the text
   of its hole. A missing operand has no token. */
let drv_hole = tm =>
  switch (tm) {
  | Op(([(_, (F(f), []))], [])) =>
    switch (op_lexeme(f)) {
    | None => DrvGrammar.EmptyHole
    | Some(token) =>
      set_lexeme(token);
      is_hole_label(token) ? EmptyHole : Invalid(token);
    }
  | Op(_)
  | Pre(_)
  | Post(_)
  | Bin(_) => Any.drv_hole(hole_kids(tm))
  };

/* The operator a hole among a signature's items is made of. Such a hole stays
   one item, so that its print writes the operator back; any other is a run of
   items with junk between them, which flatten_sig splits so that the items
   still bind. The `;` between items is not one: splitting writes it back. */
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

/* Whether a form belongs to `guest` and not to `host`. A single keyword
   (`let` or `module` in a signature) needs its form just as several delimiters
   do: unlike an operator, it cannot print as the lexeme of a hole.
   Forms with a mold at both (parens, lists) are read where they stand. */
let is_head_of = (~guest: Sort.t, ~host: Sort.t, h: head): bool =>
  switch (h) {
  | F(Compound(family) as f) =>
    let candidates = Form.defs_of(family);
    /* The delimiters can also belong to another form. In a module
       header, (M) is a misplaced expression even though F(M) fits. */
    let has_mold = sort =>
      List.exists(candidates, ~f=(d: Form.def) => d.mold.out == sort);
    /* An operator of expressions only, such as `!`, is one among the items of
       a signature too: they are split, and it would lose its operand. One that
       other syntax shares (a comma, the plus of a sum) stays in the hole. */
    let is_operator =
      Sort.equal(guest, Exp)
      && Sort.equal(host, Sig)
      && List.exists(candidates, ~f=({ mold: m, _ }: Form.def) =>
           m.out == guest && (Mold.is_prefix_op(m) || Mold.is_infix_op(m))
         )
      && List.for_all(candidates, ~f=({ mold: m, _ }: Form.def) =>
           Mold.is_prefix_op(m) || m.out == Exp || Sort.is_drv(m.out)
         );
    (is_operator || Option.for_all(op_lexeme(f), ~f=Token.is_keyword))
    && has_mold(guest)
    && !has_mold(host);
  | F(Tok(_) | TokInfix(_))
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

/* Whether a form of `guest` stands where `host` goes: an `if` in a type, or a
   module's `let a = 1` inside the parenthesis that completion opens for the
   `)` of `{ let a = 1 ) }`. No case for `host` matches it, and a hole of its
   kids alone would lose its delimiters. */
let is_guest = (~guest: Sort.t, ~host: Sort.t, tm: unsorted): bool =>
  switch (root_heads(tm)) {
  | [] => false
  | heads => List.for_all(heads, ~f=is_head_of(~guest, ~host))
  };

/* Only the outer hole owns the whitespace when it shares the form's ids. */
let hosted = (~keep_whitespace, t: IdTagged.t('a)): IdTagged.t('a) =>
  keep_whitespace
    ? t
    : {
      ...t,
      annotation: {
        ...t.annotation,
        secondary: IdTagged.IdTag.empty_secondary,
      },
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
  | Hyp(_)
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
  | Hyp(_)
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
  | Hyp(_)
  | MPat(_)
  | Label(_)
  | Any(_) => Grammar.typ(cross_sort_hole(Typ.hole, kid))
  };

/* What the comma case made a labeled entry is a singleton tuple again where
   the commas make no tuple: an element of a list literal, as in [l=32, 1],
   or an argument of a type application, as in T(a=Int, b) */
let standalone_entry =
    (
      ~tuple: (list(TupleEntry.t('a)), IdTagged.IdTag.t) => 'a,
      ~any: 'a => Any.t,
      entry: TupleEntry.t('a),
    )
    : 'a =>
  switch (entry) {
  | Unlabeled(v) => v
  | Labeled(eq, l, v) =>
    let singleton =
      tuple([Labeled(IdTagged.IdTag.mk_internal(eq.ids), l, v)], eq);
    register(eq.ids, any(singleton));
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
        ~tuple=
          (entries, annotation): Typ.t =>
            Grammar.typ({
              term: Prod(entries),
              annotation,
            }),
        ~any=ty => Typ(ty),
      );
    let args: Typ.t =
      Grammar.typ({
        term: TypTuple(List.map(~f=arg_of_entry, entries)),
        annotation: Grammar.written(arg).annotation,
      });
    register(Typ.ids(args), Typ(args));
    args;
  | None => arg
  };

/* The argument of `T(…)`, with each slot written `_` deferred. A `_` is read
   before what it stands in, as the invalid type it is anywhere else. */
let typ_param_args = (arg: Typ.t): Typ.t => {
  let rec defer_slot = (slot: Typ.t): Typ.t =>
    switch (Typ.written_term(slot)) {
    | Unknown(Hole(Invalid(t))) when Token.is_wild(t) =>
      let slot: Typ.t = Typ.with_term(slot, Deferral);
      register(Typ.ids(slot), Typ(slot));
      slot;
    | Projector(pr, inner) =>
      let inner = defer_slot(inner);
      let slot: Typ.t = Typ.with_term(slot, Projector(pr, inner));
      register(Typ.ids(slot), Typ(slot));
      slot;
    /* Only a `_` by itself (possibly folded) is deferred: see TypDeferral.is_deferral. */
    | _ => slot
    };
  typ_args(arg) |> TypDeferral.map_slots(~f=defer_slot);
};

/* Skel already gives grout the precedence of a missing semicolon. Keep
   those boundaries between lines, reading each line at the enclosing sort
   just as for written semicolons. Only regroup a definition on one line. */
let item_body = (sort: Sort.t, skel: Skel.t, level: level) =>
  switch (skel) {
  | Bin(first, (ops, middle), last)
      when
        (sort == Mod || sort == Sig)
        && List.for_all(ops, ~f=i => Piece.is_grout(level.pieces[i])) =>
    let (line_ends, on_one_line) =
      List.partition_tf(ops, ~f=Segment.is_item_gap(level.pieces));
    let between_lines = !List.is_empty(line_ends);
    List.iter(
      on_one_line,
      ~f=i => {
        let id = Piece.id(level.pieces[i]);
        Writes.put(() => gaps := Id.Set.add(gaps^, id));
      },
    );
    /* Keep each gap paired with its right operand. On one line a
       same-sort operand can continue the definition, but another
       declaration, a stray hole or an invalid token still ends it. */
    let join = (left, rest) =>
      switch (rest) {
      | [] => left
      | _ =>
        let (gaps, parts) = List.unzip(rest);
        let (inner, right) = ListUtil.split_last(parts);
        Skel.Bin(left, Aba.mk(gaps, inner), right);
      };
    let group = (part: Skel.t, rest) =>
      switch (part) {
      | _ when between_lines =>
        let (line, rest) =
          List.split_while(rest, ~f=((gap, _)) =>
            !Segment.is_item_gap(level.pieces, gap)
          );
        (join(part, line), rest);
      | _ when sort == Sig => (part, rest)
      | Pre(header, body)
          when
            Sort.equal(
              fst(Piece.sort(level.pieces[Aba.first_a(header)])),
              Mod,
            ) =>
        let (_, sort) = Piece.nib_sorts(level.pieces[Aba.first_a(header)]);
        let (inside, rest) =
          List.split_while(rest, ~f=((_, next)) =>
            switch (level.pieces[Aba.first_a(Skel.root(next))]) {
            | Tile({ form: Tok(t), _ }) when is_hole_label(t) => false
            | piece => Sort.equal(fst(Piece.sort(piece)), sort)
            }
          );
        /* Module precedence found the boundary. Reparse just the body
           at its own precedence, keeping indices into the original level. */
        let body =
          switch (List.last(inside)) {
          | None => body
          | Some((_, last)) =>
            let (lo, _) = Skel.range(body);
            let (_, hi) = Skel.range(last);
            List.range(lo, hi + 1)
            |> List.filter_map(~f=i => {
                 let p = level.pieces[i];
                 Piece.is_secondary(p) ? None : Some((i, p));
               })
            |> Skel.mk(~sort);
          };
        (Skel.Pre(header, body), rest);
      | Op(_)
      | Pre(_)
      | Post(_)
      | Bin(_) => (part, rest)
      };
    let rec items = (acc, rest) =>
      switch (rest) {
      | [] => List.rev(acc)
      | [(gap, part), ...tail] =>
        let (item, rest) = group(part, tail);
        items([(gap, item), ...acc], rest);
      };
    let (head, rest) = group(first, List.zip_exn(ops, middle @ [last]));
    (join(head, items([], rest)), between_lines);
  | _ => (skel, false)
  };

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

/* The sort that remolding gives a `?` put in the place of each missing operand
   of a level. Only that knows it: a type after a `:` ends at the first token
   that is no type's (`1 : a === ` and `1 : 2 === `). */
let sorts_of_holes = (sort: Sort.t, seg: Segment.t): Id.Map.t(Sort.t) => {
  let (form, hole_sort) = Form.classify_label(sort, [Token.explicit_hole]);
  let written = (p: Piece.t): Piece.t =>
    switch (p) {
    | Grout({ shape: Convex, id, _ }) =>
      Tile({
        id,
        form,
        sort: hole_sort,
        shards: [0],
        children: [],
      })
    | Grout({ shape: Concave, _ })
    | Tile(_)
    | Secondary(_)
    | Projector(_) => p
    };
  Segment.remold(List.map(~f=written, seg), sort)
  |> List.fold_left(~init=Id.Map.empty, ~f=(sorts, p: Piece.t) =>
       switch (p) {
       | Tile(t) when Tile.is_explicit_hole(t) =>
         Id.Map.set(sorts, ~key=t.id, ~data=t.sort)
       | Tile(_)
       | Grout(_)
       | Secondary(_)
       | Projector(_) => sorts
       }
     );
};

/* The skeleton already identifies a complete operand. When it
   consists of a single tile, everything inside it belongs to that
   tile. Its sort, argument context, whitespace and completion masks
   can come from elsewhere. Keep its position in this level outside
   the saved writes: a row can move while its contents stay put. */
type reading('a) = {
  inside: [
    | `Argument
    | `Parens
    | `Other
  ],
  sort: Sort.t,
  keep_secondary: bool,
  secondary: IdTagged.IdTag.secondary_runs,
  masks: IdTagged.IdTag.incomplete_tiles,
  value: 'a,
  replay: unit => unit,
};
let operands: PhysMemo.t(Tile.t, ref(option(reading(Any.t)))) =
  PhysMemo.create();
let child_reads: PhysMemo.t(Tile.t, ref(option(reading(list(Any.t))))) =
  PhysMemo.create();
let reusing = ref(false);
/* A tile with no outer whitespace can have comments inside it. Never
   replay its saved children across the two kinds of read. */
let keeping_secondary = ref(true);

/* Walking the caret through a row can take it apart and put it back
   together without changing the source. On a new object consult the
   preceding read's index. Use the id only to find a candidate and
   compare the entire tile, including all its descendants' ids.
   Keep the last successful incremental parse with syntax to
   reuse. A blank editor contributes no tile or projector. */
let previous = ref((TermData.empty, Stdlib.Hashtbl.create(1)));
/* Reading a result or another cell can intervene between two keystrokes.
   The levels of the displayed source live as long as its term index.
   At each use the reader still checks the pieces, sort and whitespace. */
let by_index: PhysMemo.t(TermData.t, Segment.SecondaryCollection.levels) =
  PhysMemo.create();
/* A changed leaf invalidates each enclosing tile. Compare that path
   once in this read, even when we next ask about each child in turn.
   Only the very same pair can use the result, even for shared ids. */
let compared = Stdlib.Hashtbl.create(16);
let rec same_tile = (a: Tile.t, b: Tile.t) =>
  phys_equal(a, b)
  || Id.equal(a.id, b.id)
  && (
    switch (Stdlib.Hashtbl.find_opt(compared, a.id)) {
    | Some((x, y, equal)) when phys_equal(x, a) && phys_equal(y, b) => equal
    | _ =>
      let equal =
        Tile.same_header(a, b)
        && List.equal(List.equal(same_piece), a.children, b.children);
      Stdlib.Hashtbl.replace(compared, a.id, (a, b, equal));
      equal;
    }
  )
and same_piece = (a: Piece.t, b: Piece.t) =>
  phys_equal(a, b)
  || (
    switch (a, b) {
    | (Tile(a), Tile(b)) => same_tile(a, b)
    | _ => Poly.equal(a, b)
    }
  );

let saved = (memo, t) =>
  PhysMemo.find_or_add(memo, t, ~compute=() => ref(None));

let cached = (~inside, memo, sort, t: Tile.t, read) => {
  let slot =
    PhysMemo.find_or_add(memo, t, ~compute=() =>
      switch (TermData.root_tile(t.id, fst(previous^))) {
      | Some(old) when !phys_equal(t, old) && same_tile(t, old) =>
        ref((saved(memo, old))^)
      | _ => ref(None)
      }
    );
  let secondary = get_secondary([t.id]);
  let masks =
    Id.Map.is_empty(shard_masks^)
      ? [] : get_incomplete(Segment.IDs.all_piece(Piece.Tile(t)));
  switch (slot^) {
  | Some(old)
      when
        keeping_secondary^ == old.keep_secondary
        && inside == old.inside
        && Sort.equal(sort, old.sort)
        && IdTagged.IdTag.equal_secondary_runs(secondary, old.secondary)
        && IdTagged.IdTag.equal_incomplete_tiles(masks, old.masks) =>
    Writes.put(old.replay);
    old.value;
  | _ =>
    let (value, replay) = Writes.recording(read);
    slot :=
      Some({
        sort,
        inside,
        keep_secondary: keeping_secondary^,
        secondary,
        masks,
        value,
        replay,
      });
    value;
  };
};

/* A saved read already includes its children's whitespace. Collect
   a level only on entering it, once per segment, even on a cold read. */
let enter = seg =>
  if (reusing^) {
    if (! keeping_secondary^) {
      Segment.SecondaryCollection.read(
        ~previous=snd(previous^),
        levels^,
        seg,
      );
    } else {
      Segment.SecondaryCollection.one_level(
        ~previous=snd(previous^),
        ~levels=levels^,
        seg,
        secondary_map^,
      );
    };
  } else {
    level_of(seg);
  };

/* Only these bare variable names turn an application into another form.
   A parenthesized variable, like any other head, is an ordinary callee. */
let drv_special_call: Drv.Exp.term => option(Drv.Exp.t => Drv.Exp.term) =
  fun
  | Var("L") => Some(r => InjL(r))
  | Var("R") => Some(r => InjR(r))
  | Var("roll") => Some(r => Roll(r))
  | Var("unroll") => Some(r => Unroll(r))
  | _ => None;

/* [holes]: sorts_of_holes of the level */
/* A prefix owns the rest of its segment. Read operands on the
   trampoline, reserving nested calls for child segments. */
open Trampoline.Syntax;
let rec go_s =
        (
          ~holes: Lazy.t(Id.Map.t(Sort.t)),
          ~inside=`Other,
          s: Sort.t,
          skel: Skel.t,
          level: level,
        )
        : Trampoline.t(Any.t) => {
  let read = record => read_s(~holes, ~inside, ~record, s, skel, level);
  switch (s, skel) {
  | (Exp | Pat | Typ | TPat | MPat | Rul | Mod | Sig, Op(([i], [])))
      when reusing^ =>
    switch (level.pieces[i]) {
    | Tile(t) =>
      record_term_data(s, level, skel);
      Trampoline.return(
        cached(~inside, operands, s, t, () => Trampoline.run(read(false))),
      );
    | _ => read(true)
    }
  | _ => read(true)
  };
}
and read_s =
    (~holes, ~inside, ~record, s: Sort.t, skel, level): Trampoline.t(Any.t) => {
  let read = (~inside=`Other, sort, make: unsorted => Any.t) => {
    let.trampoline node =
      unsorted(~holes, ~inside, ~record, sort, skel, level);
    Trampoline.return(make(node));
  };
  switch (s) {
  | Drv(Jdmt | Ctx | Prop | Exp) =>
    read(Drv(Exp), x => Drv(Exp(drv_exp(x))))
  | Drv(Pat) => read(Drv(Pat), x => Drv(Pat(drv_pat(x))))
  | Drv(Typ) => read(Drv(Typ), x => Drv(Typ(drv_typ(x))))
  | Drv(TPat) => read(Drv(TPat), x => Drv(TPat(drv_tpat(x))))
  | Pat => read(Pat, x => Pat(pat(x)))
  | TPat => read(TPat, x => TPat(tpat(x)))
  | Typ =>
    read(~inside, Typ, x => Typ(typ(~in_argument=inside == `Argument, x)))
  | Exp => read(Exp, x => Exp(exp(x)))
  | Rul => read(Rul, x => Rul(rul(x)))
  | Mod => read(Mod, x => Mod(mod_(x)))
  | Sig => read(Sig, x => Sig(sig_(x)))
  | MPat => read(MPat, x => MPat(mpat(x)))
  | Label =>
    /* Parse at the root tile's own sort, which is Label only for a real
       label: `x + y` left of a lone `=` stays an Exp and is not shown as
       misplaced. An unresolved root defaults to Exp, as below. */
    let root =
      switch (level.pieces[Aba.first_a(Skel.root(skel))]) {
      | Projector({ syntax, _ }) =>
        /* Only a single token can be a label. Keep a compound guest
           inside its projector, which groups it when printed. */
        let rec guest_sort = syntax =>
          switch (Piece.unparenthesize(syntax)) {
          | [Projector({ syntax, _ })] => guest_sort(syntax)
          | [Tile({ form: Tok(_), _ })]
          | [Grout(_)] => Sort.Label
          | _ => Sort.Exp
          };
        guest_sort(syntax);
      | _ =>
        switch (sort_of(skel, level)) {
        | Any => Sort.Exp
        | sort => sort
        }
      };
    read(root, x => Label(label(root, x)));
  | Hyp => read(Hyp, x => Hyp(hyp(x)))
  | Any =>
    switch (
      sort_of(skel, level),
      level.pieces[Aba.first_a(Skel.root(skel))],
    ) {
    /* Beside an operator of no sort (`===`) a missing operand is read as the
       `?` is that prints for it. */
    | (Any, Grout({ shape: Convex, id, _ })) =>
      switch (Id.Map.find(Lazy.force(holes), id)) {
      | Some(sort) when sort != Any => go_s(~holes, sort, skel, level)
      | Some(_)
      | None => read(Exp, x => Exp(exp(x)))
      }
    | (Any, _) => read(Exp, x => Exp(exp(x)))
    | (sort, _) => go_s(~holes, sort, skel, level)
    }
  };
}
and drv_exp = unsorted => {
  let (term, inner_ids, gaps) = drv_exp_term(unsorted);
  let ids = ids(unsorted) @ inner_ids;
  return_with_gaps(
    e => Drv(Exp(e)),
    ~lexeme=take_lexeme(),
    ~gaps,
    ids,
    term,
  );
}
and drv_exp_term: unsorted => (Drv.Exp.term, list(Id.t), option(gaps)) = {
  let ret = (tm: Drv.Exp.term) => (tm, [], None);
  let absorbed = (tm: Drv.Exp.term, inner_ids) => (tm, inner_ids, None);
  let hole: unsorted => DrvTermBase.exp_term = unsorted =>
    Hole(drv_hole(unsorted));
  fun
  | Op(([(_, (ProjWrap, [Drv(Exp(body))]))], [])) => ret(body.term)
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
      | _ when Token.is_int(t) =>
        let n = Bigint.of_string(t);
        if (!String.equal(t, Bigint.to_string(n))) {
          set_lexeme(t);
        };
        ret(NumLit(n));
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
      | Tuple(es) => absorbed(Ctx(es), IdTagged.ids(body))
      | Pair(e1, e2) => absorbed(Ctx([e1, e2]), IdTagged.ids(body))
      | _ => ret(Ctx([body]))
      }
    | (F(Compound(Parens)), [Drv(Exp(body))]) =>
      switch (body.term) {
      /* A standard Drv pair is parenthesised, so here we collapse
         [Parens(Tuple(e1, e2))] into [Pair(e1, e2)]. */
      | Tuple([e1, e2]) => absorbed(Pair(e1, e2), IdTagged.ids(body))
      | _ => ret(Parens(body))
      }
    | (F(Compound(Case)), [Drv(Exp(body))]) =>
      switch (body.term) {
      | Case(_) as term => absorbed(term, IdTagged.ids(body))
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
      /* Keep the absorbed `fst`/`snd` token's surrounding secondary; the
         left operand already carries everything before it and before `.`. */
      switch (r.term) {
      | Var("fst") => (
          PrjL(l),
          IdTagged.ids(r),
          Some((r.annotation.secondary, [])),
        )
      | Var("snd") => (
          PrjR(l),
          IdTagged.ids(r),
          Some((r.annotation.secondary, [])),
        )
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
  | Post(Drv(Exp(l)), ([(_id, t)], [])) as tm => {
      let ap = r => {
        let head_ap = (term: Drv.Exp.term) => (
          term,
          IdTagged.ids(l),
          Some(absorbed_gaps(l, tm)),
        );
        switch (drv_special_call(l.term)) {
        | Some(make) => head_ap(make(r))
        | None => ret(Ap(l, r))
        };
      };
      switch (t) {
      | (F(Compound(Ap)), [Drv(Exp(r))]) => ap(r)
      | (F(f), []) when is_empty_tuple_form(f) =>
        ap(IdTagged.mk_internal([Id.nullary_ap_flag], Triv: Drv.Exp.term))
      | _ => ret(hole(tm))
      };
    }
  | _ as tm => ret(hole(tm));
}
and drv_pat = unsorted => {
  let (term, inner_ids, gaps) = drv_pat_term(unsorted);
  let ids = ids(unsorted) @ inner_ids;
  return_with_gaps(
    p => Drv(Pat(p)),
    ~lexeme=take_lexeme(),
    ~gaps,
    ids,
    term,
  );
}
and drv_pat_term: unsorted => (Drv.Pat.term, list(Id.t), option(gaps)) = {
  let ret = (tm: Drv.Pat.term) => (tm, [], None);
  let hole: unsorted => DrvTermBase.pat_term = unsorted =>
    Hole(drv_hole(unsorted));
  fun
  | Op(([(_, (ProjWrap, [Drv(Pat(body))]))], [])) => ret(body.term)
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
    switch (body) {
    /* As in an expression: the parentheses are the pair's own, which prints
       with them. Its one id is the comma's; a pair that has parentheses of its
       own has theirs, too, and these are around it. */
    | { term: Pair(l, r), annotation: { ids: [_], _ } } => (
        Pair(l, r),
        IdTagged.ids(body),
        None,
      )
    | _ => ret(Parens(body))
    }
  | Post(Drv(Pat(l)), ([(_id, (F(Compound(Ap)), [Drv(Pat(r))]))], [])) as tm => {
      let head_ap = (term: Drv.Pat.term) => (
        term,
        IdTagged.ids(l),
        Some(absorbed_gaps(l, tm)),
      );
      switch (l.term) {
      | Var("L") => head_ap(InjL(r))
      | Var("R") => head_ap(InjR(r))
      | _ => ret(hole(tm))
      };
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
  return(ty => Drv(Typ(ty)), ~lexeme=take_lexeme(), ids, term);
}
and drv_typ_term: unsorted => (Drv.Typ.term, list(Id.t)) = {
  let ret = (tm: Drv.Typ.term) => (tm, []);
  let hole: unsorted => DrvTermBase.typ_term = unsorted =>
    Hole(drv_hole(unsorted));
  fun
  | Op(([(_, (ProjWrap, [Drv(Typ(body))]))], [])) => ret(body.term)
  | Op(([(_id, (F(Tok(t)), []))], [])) as tm =>
    switch (t) {
    | "Num" => ret(Num)
    | "Bool" => ret(Bool)
    | "1" =>
      set_lexeme(t);
      ret(Unit);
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
  return(tpat => Drv(TPat(tpat)), ~lexeme=take_lexeme(), ids, term);
}
and drv_tpat_term: unsorted => (Drv.TPat.term, list(Id.t)) = {
  let ret = (tm: Drv.TPat.term) => (tm, []);
  let hole: unsorted => DrvTermBase.tpat_term = unsorted =>
    Hole(drv_hole(unsorted));
  fun
  | Op(([(_, (ProjWrap, [Drv(TPat(body))]))], [])) => ret(body.term)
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

/* A form that stands where `host` goes (see is_guest), as a term of its own
   sort. The hole around it is built from the same root tiles and has the same
   ids, and `return` would record the whitespace around these on both, to be
   printed twice: it is the hole's, unless the hole gets other ids. */
and guest = (~keep_whitespace=false, ~host: Sort.t, tm): option(Any.t) =>
  /* `@<…>` fits more than one sort. In `case 0 | x@<a> | _ => 1 => 2 end`
     the stray rule expects an expression on the left, but `x@<a>` was
     molded as a pattern. Keep the application in its own sort. A hole
     holding just the head and argument would drop the delimiters. */
  switch (tm) {
  | Post(l, ([(_, (F(Compound(ApExpTyp)), [arg]))], [])) =>
    switch (l, arg) {
    | (Exp(_), Typ(_)) => Some(Exp(hosted(~keep_whitespace, exp(tm))))
    | (Typ(_), Typ(_)) =>
      Some(
        Typ(
          Grammar.typ(hosted(~keep_whitespace, Grammar.written(typ(tm)))),
        ),
      )
    | (Pat(_), TPat(_)) => Some(Pat(hosted(~keep_whitespace, pat(tm))))
    | (MPat(_), TPat(_)) => Some(MPat(hosted(~keep_whitespace, mpat(tm))))
    | _ => None
    }
  | _ when is_guest(~guest=Exp, ~host, tm) =>
    Some(Exp(hosted(~keep_whitespace, exp(tm))))
  | _ when is_guest(~guest=Typ, ~host, tm) =>
    Some(
      Typ(
        Grammar.typ(hosted(~keep_whitespace, Grammar.written(typ(tm)))),
      ),
    )
  | _ when is_guest(~guest=Mod, ~host, tm) =>
    Some(Mod(hosted(~keep_whitespace, mod_(tm))))
  | _ when is_guest(~guest=Sig, ~host, tm) =>
    Some(Sig(hosted(~keep_whitespace, sig_(tm))))
  | _ => None
  }
/* What a hole holds for a form that no case for `host` reads */
and guest_or_kids = (~host: Sort.t, tm: unsorted): list(Any.t) =>
  switch (guest(~host, tm)) {
  | Some(form) => [form]
  | None => hole_kids(tm)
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
    let exp = drv_exp(unsorted);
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
  let hole = tm => Exp.hole(guest_or_kids(~host=Sort.Exp, tm));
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
        /* ModBody absorption: inner Mod's semicolon IDs become part of Module.
           With flat Skel (ModSeq is chainable), body.annotation.ids contains
           ALL semicolon IDs when body is MultiHole. These are absorbed so the
           Module expression gets IDs = [curly_brace_id] @ [all_semicolon_ids].
           IMPORTANT: Only absorb for MultiHole (multiple items with semicolons).
           Single items have ModLet/ModType IDs that would conflict with expansion. */
        switch (body) {
        | { term: EmptyHole, _ } => ret(Module([body]))
        | { term: MultiHole(_), _ } =>
          let (items, ids) = split_items(flatten_mod, body);
          adopt(ids);
          /* An item that was a piece of the hole until now, a stray `?`
             or token, is still there as the expression it was. */
          List.iter(items, ~f=item =>
            register(IdTagged.ids(item), Mod(item))
          );
          (Module(items), ids);
        | _ => ret(Module([body]))
        }
      | (F(Compound(ModBody)), [Exp(body)]) => ret(Parens(body))
      | (F(Compound(ModBody)), [Sig(body)]) =>
        /* A signature's braces where an expression goes (`1 : w { x } + 2`):
           each item is one of the module, as a hole; see the cross-sort parens
           case, and the module's above for the ids of the `;`s. */
        let (items, ids) = split_sig(body);
        adopt(ids);
        (Module(List.map(items, ~f=s => cross_sort_item(Sig(s)))), ids);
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
          adopt(ids);
          let element =
            standalone_entry(
              ~tuple=
                (es, annotation): Exp.t =>
                  {
                    term: Tuple(es),
                    annotation,
                  },
              ~any=e => Exp(e),
            );
          (ListLit((List.map(~f=element, es), Typ.unsettled)), ids);
        /* Only a tuple's commas separate elements, so a body of any other
           form is the one element */
        | term => ret(ListLit(([term], Typ.unsettled)))
        };
      | (F(Compound(Test)), [Exp(test)]) => ret(Test(test))
      | (F(Compound(HintedTest)), [Exp(hint), Exp(test)]) =>
        ret(HintedTest(test, hint))
      | (F(Compound(Case)), [Rul({ term, annotation: { ids, _ } })]) =>
        /* Match absorption: inner Rules' |/=> IDs become part of Match.
           ID order: [case_end_id] @ rule_ids (outer first, then adopted).
           IMPORTANT: Must align with ExpToSegment.exp_to_pretty Match case,
           which expects List.hd = case/end, List.tl = rules. */
        switch (term) {
        | Rules(scrut, rules) =>
          adopt(ids);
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
        | (F(Compound(Let)), [Pat(pat), Exp(def)]) => Let(pat, def, r)
        | (F(Compound(ModuleExp)), [MPat(mp), Exp(def)]) =>
          ModuleExp(mp, def, r)
        | (F(Compound(Theorem)), [Hyp(name), Exp(thm)]) =>
          Theorem(name, thm, r)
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
        | (F(Compound(Use)), [Typ(ty)]) => Use(ty, r)
        | (F(Compound(TypeAlias)), [TPat(tpat), Typ(def)]) =>
          TyAlias(tpat, def, r)
        | (F(Compound(If)), [Exp(cond), Exp(conseq)]) =>
          If(cond, conseq, r)
        | _ => hole(tm)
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
        /* The underscore already owns its whitespace. Its segment may
           have been read in a previous parse, outside this scratch map. */
        let use_deferral = (arg: Exp.t): Exp.t => {
          ...arg,
          term: Deferral(InAp),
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
  let hole = tm => Pat.hole(guest_or_kids(~host=Sort.Pat, tm));
  fun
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
          adopt(ids);
          let element =
            standalone_entry(
              ~tuple=
                (ps, annotation): Pat.t =>
                  {
                    term: Tuple(ps),
                    annotation,
                  },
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
              annotation: IdTagged.IdTag.mk_internal([Id.nullary_ap_flag]),
              term: Tuple([]),
            },
          )
        | (F(Compound(Ap)), [Pat(arg)]) => Ap(l, arg)
        | (F(Compound(ApExpTyp)), [TPat(tp)]) =>
          TypeParams(l, binder_of_tpat(tp))
        | _ => hole(tm)
        },
      )
    | _ => ret(hole(tm))
    }
  | Bin(Exp(l), ([(_id, (F(Compound(Dot)), []))], []), Label(r)) =>
    ret(Qualified(l, r))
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
      /* Preserve the visible operand's ids and spacing for adopt_literal,
         but check the spelling inside the fold, including a prior minus. */
      let rec literal = (p: Pat.t): Pat.t =>
        switch (p.term) {
        | Projector(_, inner) => literal(inner)
        | _ => p
        };
      let inner = literal(r);
      let r: Pat.t = {
        ...inner,
        annotation: {
          ...r.annotation,
          lexeme: inner.annotation.lexeme,
        },
      };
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
      | Qualified(_)
      | Cons(_)
      | Var(_)
      | Tuple(_)
      | LabelLit(_)
      | Parens(_)
      | Projector(_)
      | TypeParams(_)
      | Ap(_)
      | Asc(_) => ret(hole(tm))
      };
    | _ => ret(hole(tm))
    }
  | (Pre(_) | Post(_) | Bin(_)) as tm => ret(hole(tm));
}
and typ = (~in_argument=false, unsorted) => {
  /* A literal argument is the complete operand of a call. Reading
     literals as types everywhere would change the holes around a
     misplaced expression, for instance `Int -> 2.5 = ?`. */
  let (term, inner_ids): (Typ.term, list(Id.t)) =
    switch (unsorted) {
    | Op(([(_, (F(Tok(t)), []))], []))
        when
          in_argument
          && (
            Token.is_bool(t)
            || Token.is_int(t)
            || Token.is_float(t)
            || Token.is_string(t)
          ) =>
      switch (fst(exp_term(unsorted))) {
      | Atom(a) => (Path(Literal(a)), [])
      | _ => typ_term(unsorted)
      }
    | _ => typ_term(unsorted)
    };
  let lexeme = take_lexeme();
  let ids = ids(unsorted) @ inner_ids;
  /* The delimiters of a constructor application belong to the sum.
     Its entry has ids but no place to keep masks. Putting them on the
     payload instead would lose the missing `)` of `+ A((Int)` when
     removing the inner grouping. */
  let mask_ids =
    switch (term) {
    | Sum(entries) when !Id.Map.is_empty(shard_masks^) =>
      List.fold(entries, ~init=ids, ~f=(ids, entry) =>
        switch (entry) {
        | Variant(_, ann, _) => ann.ids @ ids
        | BadEntry(_) => ids
        }
      )
    | _ => ids
    };
  let t =
    Grammar.typ(
      return(ty => Typ(Grammar.typ(ty)), ~lexeme, ids, ~mask_ids, term),
    );
  switch (term) {
  | Prod(entries) => own_eq_tiles(entries, Typ(t))
  | _ => ()
  };
  t;
}
and typ_term: unsorted => (Typ.term, list(Id.t)) = {
  let ret = (term: Typ.term) => (term, []);
  let hole = tm => Typ.hole(guest_or_kids(~host=Sort.Typ, tm));
  fun
  | Op(tiles) as tm =>
    switch (tiles) {
    | ([(_id, (F(Compound(ModBody)), [Sig(body)]))], []) =>
      switch (body.term) {
      | MultiHole(_) =>
        let (items, ids) = split_sig(body);
        adopt(ids);
        (Sig(Open(items)), ids);
      | SigLet(_)
      | SigType(_)
      | SigHole(_)
      | SigModule(_)
      | Invalid(_)
      | EmptyHole => ret(Sig(Open([body])))
      }
    | ([(_id, (F(Compound(ModBody)), [Mod(body)]))], []) =>
      /* A module's braces where a type goes (`type t = Int ; rec {`): each item
         is one of the signature, as a hole, as exp_term has it for a
         signature's braces where an expression goes. */
      let (items, ids) = split_items(flatten_mod, body);
      adopt(ids);
      (
        Sig(
          Open(List.map(items, ~f=m => cross_sort_hole(Sig.hole, Mod(m)))),
        ),
        ids,
      );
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
        | (_, (F(Tok(t)), [])) when Token.is_typ_var(t) =>
          Var(TyVar.of_written(t))
        | (_, (F(Tok(t)), [])) when Token.is_quoted_label(t) =>
          set_lexeme(t);
          Label(Token.strip_quotes(~quote=Token.label_delim, t));
        | (_, (F(Compound(Parens)), [kid])) =>
          /* Cross-sort kids: see the exp case */
          Parens(typ_kid(kid))
        | (_, (ProjWrap, [Typ(body)])) => Typ.written_term(body)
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
    | ([(_, (F(Compound(ApExpTyp)), [Typ(arg)]))], []) =>
      switch (l) {
      | Typ(p) => ret(Path(Instantiate(p, typ_args(arg))))
      | _ => ret(hole(tm))
      }
    /* `T(a)` / `T(a, b)`: type-level application. In a sum,
       `parse_sum_term` reads a constructor-headed application back as
       a variant with a payload. One whose `)` is still to be typed is the
       application that it will be, as in an expression. */
    | ([(_id, (F(Compound(Parens | Ap)), [Typ(arg)]))], [])
        when Option.is_some(Any.is_typ(l)) =>
      switch (l) {
      | Typ(t) => ret(TypParamAp(t, typ_param_args(arg)))
      /* The guard admits only a type as the callee, so anything else is not a
         type application. */
      | _ => ret(hole(tm))
      }
    | ([(id, (F(Compound(Parens | Ap)), [kid]))], []) =>
      /* An application of or to a stranded term. Keep the parens tile as a
         juxtaposed kid so it reprints (hole() would drop it, and `A(y)` would
         print as `A y`). */
      let t = typ_kid(l);
      let arg = typ_kid(kid);
      ret(
        Unknown(
          Hole(
            MultiHole([
              Typ(t),
              Typ(
                Grammar.typ({
                  annotation: hole_parens_annotation(id),
                  term: Parens(arg),
                }),
              ),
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
  | Pre(([(_, (F(Compound(SumSingle)), []))], []), Typ(t)) =>
    /* Only a bare sum can absorb the prefix. In `+ + A` the inner sum
       already has its plus, so it is a bad entry. `+ Void` names a constructor. */
    switch (Typ.written_term(t)) {
    | Sum([_, ..._] as entries) when !Equality.has_leading_plus(t) =>
      /* Regrouting puts an empty operand before each extra prefix.
         A written hole, in contrast, remains a real entry. */
      let gap_before = (entry: ConstructorMap.variant(Typ.t)) =>
        switch (entry) {
        | BadEntry(gap) =>
          switch (Grammar.written(gap)) {
          | {
              term: Unknown(Hole(EmptyHole)),
              annotation:
                { lexeme: Some(" "), secondary: (before, after), _ },
            } =>
            Some((before @ after, []))
          | _ => None
          }
        | Variant(_) => None
        };
      let rec prefixes = (ids, entries, outer) =>
        switch (ids, entries) {
        | ([id, ...rest], [gap, ...tail]) =>
          switch (gap_before(gap)) {
          | Some(blank) => prefixes(rest, tail, [(id, blank), ...outer])
          | None => (ids, entries, outer)
          }
        | _ => (ids, entries, outer)
        };
      switch (prefixes(Typ.ids(t), entries, [])) {
      | (ids, entries, []) =>
        adopt(ids);
        (Sum(entries), ids);
      | (ids, entries, [(id, secondary), ...outer]) =>
        /* The innermost sum retains the argument masks and infix ids.
           Each outer plus owns just its own tile and adjacent blanks. */
        let ids = [id, ...ids];
        let inner =
          Grammar.typ({
            annotation: {
              ...Grammar.written(t).annotation,
              ids,
              secondary,
            },
            term: Sum(entries),
          });
        register(ids, Typ(inner));
        let nested =
          List.fold(outer, ~init=inner, ~f=(child, (id, secondary)) =>
            Grammar.typ(
              return_with_gaps(
                ty => Typ(Grammar.typ(ty)),
                ~gaps=Some((secondary, [])),
                [id],
                Sum([BadEntry(child)]),
              ),
            )
          );
        ret(Sum([BadEntry(nested)]));
      };
    | _ => ret(Sum([parse_sum_term(t)]))
    }
  | Bin(Label(l), ([(id, (F(Compound(TupleLabeled)), []))], []), Typ(r)) =>
    /* as in exp_term */
    ret(Prod([Labeled(IdTagged.IdTag.mk_internal([id]), l, r)]))
  | Bin(Typ(p), ([(_, (F(Compound(TypeAsc)), []))], []), Typ(t)) =>
    ret(Path(Narrow(p, t)))
  | Bin(Typ(l), ([(_id, (F(Compound(Dot)), []))], []), Label(r)) =>
    ret(Path(Select(l, TypeStep, r)))
  | Bin(Typ(l), ([(_id, (F(Compound(DoubleDot)), []))], []), Label(r)) =>
    ret(ProdProjection(l, r))
  | Bin(Typ(l), tiles, Typ(r)) as tm =>
    switch (is_typ_bsum(tiles)) {
    | Some(between_kids) =>
      ret(Sum(List.map(~f=parse_sum_term, [l] @ between_kids @ [r])))
    | None =>
      switch (is_tuple_typ(tiles)) {
      | Some(between_kids) =>
        let tuple_children =
          [l] @ between_kids @ [r] |> List.map(~f=Typ.entry_of_arg);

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
      /* A single parameter can hold a let or a test. Only the
         comma list that params_of_tpat flattened loses its own node. */
      is_comma_tpat_list(params) ? IdTagged.ids(params) : []
    /* Without a parameter list there are no `,` ids to carry over. */
    | _ => []
    };
  let ids = ids(unsorted) @ extra_ids;
  return(ty => TPat(ty), ~lexeme, ids, term);
}
and tpat_term: unsorted => TPat.term = {
  let ret = (term: TPat.term) => term;
  let hole = tm => TPat.hole(guest_or_kids(~host=Sort.TPat, tm));
  let params_of_tpat = (tp: TPat.t): option(list(TPat.t)) =>
    switch (tp.term) {
    | MultiHole(things) when is_comma_tpat_list(tp) =>
      things |> List.map(~f=Any.is_tpat) |> Option.all
    /* Anything but a comma list is exactly one parameter. */
    | _ => Some([tp])
    };
  fun
  | Op(tiles) as tm =>
    switch (tiles) {
    | ([(_id, tile)], []) =>
      ret(
        switch (tile) {
        | (F(Tok(t)), []) when Token.is_tpat_var(t) =>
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
  | Pre(([(_id, (F(Compound(Nonrec)), []))], []), TPat(head)) =>
    ret(Nonrec(head))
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
  let ids = ids(unsorted);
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
       bind. One holding only expressions (`x === y`) is one item, its
       expression a MultiHole that keeps the operator and its error. */
    | MultiHole(_) =>
      let holds_item =
        List.exists(kids_of_unsorted(tm), ~f=kid =>
          Option.is_some(Any.is_mod(kid))
        );
      switch (tm) {
      | Bin(_)
      | Pre(_)
      | Post(_) => holds_item ? hole(tm) : ModExp(e)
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
  /* An item's own form is left over only without its operands. As an
     expression it would come back as a guest. */
  let leftover = (tm: unsorted): TermBase.Mod.term =>
    is_guest(~guest=Mod, ~host=Exp, tm) ? hole(tm) : as_mod_exp(tm);
  fun
  | Op(([(_, (ProjWrap, [Mod(body)]))], [])) => ret(body.term)
  | Pre(_) as tm =>
    switch (module_definition(tm)) {
    | Some(item) => item
    | None => leftover(tm)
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
  | (Bin(_) | Post(_)) as tm => leftover(tm);
}
and sig_ = unsorted => {
  let term = sig_term(unsorted);
  let lexeme = take_lexeme();
  let ids = ids(unsorted);
  return(s => Sig(s), ~lexeme, ids, term);
}
and sig_term: unsorted => TermBase.Sig.term = {
  let ret = (term: TermBase.Sig.term) => term;
  /* As guest_or_kids and hole_kids do. split_sig gives the hole of a guest
     (the second `let` of `{ let x; w let y }`, an expression's) ids of its
     own. */
  let hole = (tm: unsorted) =>
    switch (guest(~keep_whitespace=true, ~host=Sort.Sig, tm)) {
    | Some(form) => Sig.hole([form])
    | None =>
      Option.iter(~f=set_lexeme, item_op(tm));
      Sig.hole(kids_of_unsorted(tm));
    };
  fun
  | Op(([(_, (ProjWrap, [Sig(body)]))], [])) => ret(body.term)
  /* A unit or an empty call after a declaration is an expression, before and
     after the print writes a `;` between the two. */
  | (
      Op(([(_, (F(f), []))], [])) |
      Post(Exp(_), ([(_, (F(f), []))], []))
    ) as tm
      when is_empty_tuple_form(f) =>
    ret(MultiHole([Exp(exp(tm))]))
  | Op(tiles) as tm =>
    switch (tiles) {
    | ([(_id, tile)], []) =>
      switch (tile) {
      | (F(Tok(t)), []) when is_hole_label(t) =>
        set_lexeme(t);
        ret(hole(tm));
      | (F(Tok(t)), []) => ret(Invalid(t))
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
    ret(SigType(tp, Some(ty)))
  /* SigTypeAbstract: type T - an abstract type member */
  | Pre(([(_id, (F(Compound(SigTypeAbstract)), []))], []), TPat(tp)) =>
    ret(SigType(tp, None))
  /* SigModule: module m : S - the module name pattern is the body */
  | Pre(([(_id, (F(Compound(SigModule)), []))], []), MPat(mp)) =>
    ret(SigModule(mp))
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
  let hole = tm => MPat.hole(guest_or_kids(~host=Sort.MPat, tm));
  fun
  | Op(([(_, (ProjWrap, [MPat(body)]))], [])) =>
    ret(projected_name(body))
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
  | Post(MPat(mp), ([(_, (F(Compound(ApExpTyp)), [TPat(tp)]))], [])) =>
    ret(TypeParams(mp, binder_of_tpat(tp)))
  | Post(MPat(mp), ([(_, (F(Compound(Ap)), [Pat(p)]))], [])) =>
    ret(Arguments(mp, p))
  | Post(MPat(mp), ([(_, (F(f), []))], [])) when is_empty_tuple_form(f) =>
    ret(
      Arguments(
        mp,
        IdTagged.mk_internal([Id.nullary_ap_flag], Tuple([]): Pat.term),
      ),
    )
  | Bin(MPat(mp), tiles, Typ(ty)) as tm =>
    switch (tiles) {
    | ([(_id, (F(Compound(TypeAsc)), []))], []) => ret(Asc(mp, ty))
    | _ => ret(hole(tm))
    }
  | (Pre(_) | Post(_) | Bin(_)) as tm => ret(hole(tm));
}
and hyp = unsorted => {
  /* Only a bare name binds. A misplaced pattern keeps its delimiters,
     including a pair of parens around an otherwise valid name. */
  let (term, name_ids): (Hyp.term, list(Id.t)) =
    switch (unsorted) {
    | Op(([(_, (ProjWrap, [Hyp(h)]))], [])) => (
        projected_name(h),
        ids(unsorted),
      )
    | Op(([(_, (F(Tok(t)), []))], [])) when Token.is_var(t) => (
        Var(t),
        ids(unsorted),
      )
    | Op(([(_, (F(Tok(t)), []))], [])) when is_hole_label(t) =>
      set_lexeme(t);
      (EmptyHole, ids(unsorted));
    | (Op(_) | Pre(_) | Post(_) | Bin(_)) as tm =>
      let p = pat(tm);
      let term: Hyp.term =
        switch (p.term) {
        | Invalid(t) => Invalid(t)
        /* Every other pattern is a single guest of the hole. */
        | _ => MultiHole([Pat(hosted(~keep_whitespace=false, p))])
        };
      (term, IdTagged.ids(p));
    };
  let lexeme = take_lexeme();
  return(h => Hyp(h), ~lexeme, name_ids, term);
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
    | Hyp => Some(Hyp(hyp(unsorted)))
    | MPat => Some(MPat(mpat(unsorted)))
    | Drv(Jdmt | Ctx | Prop | Exp) => Some(Drv(Exp(drv_exp(unsorted))))
    | Drv(Pat) => Some(Drv(Pat(drv_pat(unsorted))))
    | Drv(Typ) => Some(Drv(Typ(drv_typ(unsorted))))
    | Drv(TPat) => Some(Drv(TPat(drv_tpat(unsorted))))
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
    | ([(_, (ProjWrap, [Label(l)]))], []) => ret(projected_name(l))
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

and unsorted =
    (
      ~holes,
      ~record,
      ~inside=`Other,
      sort: Sort.t,
      skel: Skel.t,
      level: level,
    )
    : Trampoline.t(unsorted) => {
  /* Remove projectors. We do this here as opposed to removing
   * them in an external call to save a whole-syntax pass. */
  let tile_kids = (p: Piece.t): list(Any.t) =>
    switch (p) {
    | Secondary(_)
    | Grout(_) => []
    | Projector({ id, kind, model, syntax, _ } as pr) =>
      Writes.put(() => log_projector(pr));
      let seg = Piece.unparenthesize(syntax);
      let sort =
        switch (sort, seg) {
        | _ when inside == `Argument => sort
        | (Label | Hyp | MPat, _)
        | (_, [Projector(_)]) => sort
        | _ => fst(Piece.sort(syntax))
        };
      /* Derivation terms have no projector node. Keep the grouping
         parentheses around a compound operand in its place. */
      let seg =
        switch (sort, seg) {
        /* A module binder needs pattern arguments and a type after
           the colon even when its folded syntax was molded as an expression. */
        | (MPat, _) => Segment.remold_deep(seg, MPat)
        | (Drv(Exp | Jdmt | Ctx | Prop | Typ | Pat), [_, _, ..._]) => [
            syntax,
          ]
        | _ => seg
        };
      let level = enter(seg);
      let holes = lazy(sorts_of_holes(sort, seg));
      let inner =
        Trampoline.run(
          go_s(~holes, ~inside, sort, skel_of(~sort=Exp, level), level),
        );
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
          Typ(
            Grammar.typ({
              term: Projector(projector_data, t),
              annotation,
            }),
          )
        /* These sorts have no Projector term */
        | TPat(_)
        | Rul(_)
        | Drv(_)
        | Mod(_)
        | Sig(_)
        | Hyp(_)
        | MPat(_)
        | Label(_)
        | Any(_) => inner
        };
      [wrapped];
    | Tile({ shards, children, _ } as t) =>
      let inside =
        switch (t.form, skel) {
        | (Compound(Ap | Parens), Post(_)) => `Argument
        | (Compound(Parens), _) when inside == `Argument => `Argument
        | (Compound(Parens), _) => `Parens
        | _ => `Other
        };
      let read = () =>
        Aba.aba_triples(Aba.mk(shards, children))
        |> List.map(~f=((l, kid, r)) => {
             let s =
               l + 1 == r ? List.nth_exn(Tile.mold(t).in_, l) : Sort.Any;
             let level = enter(kid);
             let holes = lazy(sorts_of_holes(s == Any ? Exp : s, kid));
             /* A grouping pair cannot by itself turn a literal into
                a call argument. The unfinished postfix can still be
                molded as Parens. */
             Trampoline.run(
               go_s(~holes, ~inside, s, skel_of(~sort=s, level), level),
             );
           });
      /* The same pair can group a type or delimit a call argument. */
      reusing^ && record && !List.is_empty(children)
        ? cached(~inside, child_reads, t.sort, t, read) : read();
    };

  let (skel, between_lines) = item_body(sort, skel, level);
  let root: Aba.t(Piece.t, Skel.t) =
    Skel.root(skel) |> Aba.map_a(i => level.pieces[i]);

  let operand_sort = (s: Sort.t, operand: Skel.t): Sort.t =>
    switch (Aba.first_a(root), s) {
    | (Grout(_), _) when between_lines => sort
    /* The left of a signature view in a call, `F((M : S))`, is a path. */
    | (Tile({ form: Compound(TypeAsc), _ }), _)
        when inside != `Other && sort == Typ =>
      Typ
    /* A bare labeled entry beside a signature gap belongs to the signature,
       just as after a semicolon. As a singleton tuple it would gain parens
       and turn the preceding piece into a call. */
    | (Grout(_), _) when sort == Sig =>
      switch (level.pieces[Aba.first_a(Skel.root(operand))]) {
      | Tile(t) when Tile.is_tuple_label_eq(t) => Sort.Sig
      | _ => s
      }
    /* A stray operator can borrow ordinary Hazel nibs (division in
       [1/x]). Any.drv_hole keeps only derivation terms, so read each
       operand at its own derivation sort or that of the surrounding
       quotation. A derivation nib already gives the intended sort. */
    | (_, _) when Sort.is_drv(sort) && !Sort.is_drv(s) =>
      switch (sort_of(operand, level)) {
      | Drv(_) as own => own
      | _ => sort
      }
    /* In a derivation, an operator that stands in for the rest of a delimiter
       (the `-` of `->`) makes no term, only parts. A part without a form at its
       sort, as the `1` of `fun x - 1 -> x`, is the expression that it was molded
       as (Segment.remold_stray): read as a pattern, nothing would be left. */
    | (Tile(t), Drv(_))
        when
          Form.is_infix_delimiter_prefix_mold(Tile.mold(t))
          && Sort.equal(sort_of(operand, level), Drv(Exp)) =>
      Drv(Exp)
    /* A comma in a type borrows expression nibs. Read a pair of
       parentheses at the same sort as the child its mold encloses. */
    | (_, Drv(_)) when Sort.is_drv(sort) =>
      switch (level.pieces[Aba.first_a(Skel.root(operand))]) {
      | Tile({ form: Compound(Parens), sort: Drv(_) as own, _ }) => own
      | _ => s
      }
    | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) => s
    };

  /* Commas and labels keep the enclosing call's argument position. */
  let operand_inside =
    switch (Aba.first_a(root)) {
    | Tile({ form: Compound(Comma | TupleLabeled), _ })
        when inside == `Argument => `Argument
    | _ => `Other
    };
  // maintaining this alternating ordered structure
  // for handling incomplete forms later
  let tiles =
    root
    |> Aba.map_abas(((p_l, kid, p_r)) => {
         let (_, s_l) = Piece.nib_sorts(p_l);
         let (s_r, _) = Piece.nib_sorts(p_r);
         let s = s_l == s_r ? s_l : Sort.Any;
         Trampoline.run(
           go_s(
             ~holes,
             ~inside=operand_inside,
             operand_sort(s, kid),
             kid,
             level,
           ),
         );
       })
    |> Aba.map_a(p
         // TODO throw proper exception
         => (Piece.id(p), (head(p), tile_kids(p))));

  /* Capture term ranges. After the parse of what is inside the projectors:
     the fold that a result shows for a function has the id of the hidden
     `fun` (ExpToSegment.fold_fun_if), and the piece on screen is the one to
     look up. */
  if (record) {
    record_term_data(sort, level, skel);
  };

  let (l_sort, r_sort) = {
    let p_l = Aba.first_a(root);
    let p_r = Aba.last_a(root);
    // TODO throw proper exceptions
    let (l, _) = Option.value_exn(Piece.nibs(p_l));
    let (_, r) = Option.value_exn(Piece.nibs(p_r));
    (l.sort, r.sort);
  };
  let operand = (~inside=`Other, sort, child) =>
    Trampoline.Next(() => go_s(~holes, ~inside, sort, child, level));
  switch (skel) {
  | Op(_) => Trampoline.return(Op(tiles))
  | Pre(_, r) =>
    let.trampoline right = operand(operand_sort(r_sort, r), r);
    Trampoline.return(Pre(tiles, right));
  | Post(l, _) =>
    let.trampoline left = operand(operand_sort(l_sort, l), l);
    Trampoline.return(Post(left, tiles));
  | Bin(l, _, r) =>
    /* Preserve the evaluation order of the constructor arguments. */
    let.trampoline right =
      operand(~inside=operand_inside, operand_sort(r_sort, r), r);
    let.trampoline left =
      operand(~inside=operand_inside, operand_sort(l_sort, l), l);
    Trampoline.return(Bin(left, tiles, right));
  };
};

let unsorted_at = (sort, skel, level: level) =>
  Trampoline.run(
    unsorted(
      ~holes=lazy(sorts_of_holes(sort, level.seg)),
      ~record=true,
      sort,
      skel,
      level,
    ),
  );

let unsorted = (sort, skel, seg) => unsorted_at(sort, skel, level_of(seg));

/* Consolidate term_data for adopted IDs (see adopted_ids comment above).
 * Updates each adopted ID's term_data entry to match the rep_id's entry,
 * giving adopted IDs the correct skeleton/segment of the outer term.
 *
 * IMPORTANT: We preserve the original root_piece and sort for each adopted ID.
 * root_piece: identifies the actual tile, needed by Arms.tiles_data for decoration.
 * sort: the tile's own sort context (e.g. Mod for semicolons inside Module body),
 * needed by Code.re's sort-consistency check.
 * Only skel and base_seg should be updated to match the outer term. */
let consolidate_adopted = (terms, positions: TermData.t) =>
  List.fold(adopted_ids^, ~init=positions, ~f=(data, id) =>
    switch (Id.Map.find(terms, id)) {
    | None => data
    | Some(term) =>
      let rep = Language.Any.rep_id(term);
      switch (Id.Map.find(data, rep)) {
      | None => data
      | Some(outer) =>
        Id.Map.update(
          data,
          id,
          ~f=
            fun
            | Some(own) => {
                ...outer,
                root_piece: own.root_piece,
                sort: own.sort,
              }
            | None => outer,
        )
      };
    }
  );

/* Every parse leaves these empty, even if it raises: the next must not see
 * them, and they would keep the parsed syntax alive. */
let reset = (~batch=false, ~masks=Id.Map.empty, ()) => {
  Index.clear(~batch, terms);
  Index.clear(~batch, term_data);
  projectors := Id.Map.empty;
  projector_list := [];
  adopted_ids := [];
  levels := Stdlib.Hashtbl.create(1);
  secondary_map := Stdlib.Hashtbl.create(16);
  shard_masks := masks;
  gaps := Id.Set.empty;
  pending_lexeme := None;
  Writes.current := None;
  Stdlib.Hashtbl.reset(compared);
  reusing := false;
};

/* A program's last expression is a property of its parse. The editor
   can rebuild syntax for a move without following the bindings again.
   A module is itself a value, so its last binding stays inside it. */
let rec last_expression = e =>
  switch (Exp.value_rest(e)) {
  | Some(rest) => last_expression(rest)
  | None => Exp.rep_id(e)
  };

/* Unmemoized parse. ~masks carries shard provenance from canonical
 * completion (tile id -> originally-present shard indices); it cannot be
 * folded into a segment-keyed memo because the same completed segment can
 * arise from different visible segments with different masks. */
let with_segment =
    (
      ~reuse,
      ~keep_secondary=true,
      ~masks: Id.Map.t(IdTagged.IdTag.incomplete_mask)=Id.Map.empty,
      seg,
      parse_level,
    ) => {
  reset(~batch=reuse, ~masks, ());
  reusing := reuse;
  keeping_secondary := keep_secondary;
  Fun.protect(
    ~finally=() => reset(),
    () => {
      if (!reuse && keep_secondary) {
        secondary_map :=
          Segment.SecondaryCollection.collect(~levels=levels^, seg);
      };
      parse_level(enter(seg));
    },
  );
};

[@for_tests]
let parse_at = (sort: Sort.t, seg: Segment.t): (Language.Any.t, TermMap.t) =>
  with_segment(
    ~reuse=false,
    seg,
    level => {
      let holes = lazy(sorts_of_holes(sort, seg));
      let any =
        Trampoline.run(go_s(~holes, sort, skel_of(~sort, level), level));
      (any, Index.finish(terms));
    },
  );

let parse = (~reuse, ~keep_secondary, ~masks=?, seg) =>
  with_segment(
    ~reuse,
    ~keep_secondary,
    ~masks?,
    seg,
    level => {
      let term = exp(unsorted_at(Exp, skel_of(~sort=Exp, level), level));
      let terms = Index.finish(terms);
      let term_data = consolidate_adopted(terms, Index.finish(term_data));
      if (reuse && !List.for_all(seg, ~f=Segment.skip_secondary_and_grout)) {
        previous := (term_data, levels^);
        ignore(
          PhysMemo.find_or_add(by_index, term_data, ~compute=() => levels^),
        );
      };
      {
        term,
        last_expression:
          List.is_empty(seg) ? None : Some(last_expression(term)),
        term_data,
        terms,
        projectors: projectors^,
        projector_list: projector_list^,
      };
    },
  );

/* The reference pass collects every level up front and never
   consults or updates the saved operands. */
[@for_tests]
let go_impl = (~keep_secondary=true, ~masks=?, seg) =>
  parse(~reuse=false, ~keep_secondary, ~masks?, seg);
/* Exact printing needs layout. Syntax and statics share a read that
   keeps the original pieces in term_data and sends no layout to evaluation. */
let unmasked =
  memo_by_size(
    ~is_large=((_, seg), _) => is_large_seg(seg),
    ((keep_secondary, seg)) => parse(~reuse=true, ~keep_secondary, seg),
  );
let go = seg => unmasked((true, seg));
let for_syntax = seg => unmasked((false, seg));

let after = (index, seg) => {
  if (!phys_equal(index, fst(previous^)) && !Id.Map.is_empty(index)) {
    let saved =
      PhysMemo.find_or_add(by_index, index, ~compute=() =>
        Stdlib.Hashtbl.create(1)
      );
    previous := (index, saved);
  };
  for_syntax(seg);
};

let for_projection =
  /* Returns Nul() unless segment represents a well-structured term in isolation.
   * This means that the term is complete, modulo non-empty holes and sort errors.
   * Specifically, it ensures there are no incomplete tiles in the segment, and
   * that no contained sub-segment is non-convex. However, there can still be convex
   * holes, singleton multiholes representing sort errors, non-singleton multiholes
   * representing missing infix operators, and invalid tokens.
   * The small tier is larger than go's: a key is one projector's syntax, and
   * drawing a page asks for every projector on it; large folded blocks stay
   * bounded in the large tier so editing does not retain 512 of them. */
  BoundedMemo.by_size(
    ~small=512,
    ~large=16,
    ~is_large=(seg, _) => Segment.has_more_pieces(~than=200, seg),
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
              /* A bare non-empty tuple is no term in isolation, as its commas
               * or `=` belong to the brackets around it; `()` is complete on its
               * own. That is so of no other form, whatever it is: hence the
               * second arm of each match on a term below. */
              switch (sort) {
              | Drv(_) =>
                switch (drv_exp(unsorted)) {
                | { term: Tuple([_, ..._]), _ } => None
                | e => Some(Grammar.Drv(Exp(e)))
                }
              | Exp =>
                switch (exp(unsorted)) {
                | { term: Tuple([_, ..._]), _ } => None
                | e => Some(Grammar.Exp(e))
                }
              | Pat =>
                switch (pat(unsorted)) {
                | { term: Tuple([_, ..._]), _ } => None
                | p => Some(Pat(p))
                }
              | Typ =>
                let t = typ(unsorted);
                switch (Typ.written_term(t)) {
                | Prod([_, ..._]) => None
                /* Only a nonempty product needs to be split into entries. */
                | _ => Some(Typ(t))
                };
              | TPat => Some(TPat(tpat(unsorted)))
              /* Rul case below prevents returning pseudo-terms
               * consisting of case scrutinee + rule(s) */
              | Rul => None
              | Mod => Some(Mod(mod_(unsorted)))
              | Sig => Some(Sig(sig_(unsorted)))
              | MPat => Some(MPat(mpat(unsorted)))
              | Hyp => Some(Hyp(hyp(unsorted)))
              | Label => Some(Label(label(sort, unsorted)))
              /* Default unresolved sort to Exp, matching go_s above.
               * Reject bare non-empty Tuple for the same reason as the Exp
               * branch: at top level it isn't well-structured in
               * isolation. */
              | Any =>
                switch (exp(unsorted)) {
                | { term: Tuple([_, ..._]), _ } => None
                | e => Some(Grammar.Exp(e))
                }
              };
            },
          );
        };
      },
  );

/* Retain the exact completion that supplied semantic hole IDs. A separate
   completion run may mint different grout IDs, even for the same source. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type completion_snapshot = {
  source: Segment.t,
  completed: Segment.t,
};

let semantic_source = (z: Zipper.t): Segment.t =>
  z |> Zipper.clear_buffer |> Zipper.unselect_and_zip;

/* The semantic term depends on the caret-free source alone, so it is
   memoized on that segment: a caret move or a selection changes the zipper
   but not its source, and reuses the parse. (Tutorial mode restitches its
   program on every calculate, caret moves included.) A hit returns the
   earlier result as is, so ids minted during completion (grout) are stable
   across caret moves rather than fresh on each call.
   With the result comes whether the source is large, for the table of
   zippers below: a caret move misses there, and is not to walk the source. */
let of_semantic_source =
  memo_by_size(
    ~is_large=(_, (is_large, _)) => is_large,
    (seg: Segment.t) => {
      let result = CanonicalCompletion.for_make_term(seg);
      let masks = CanonicalCompletion.masks_of_records(result.shard_records);
      /* complete_segment_deep rebuilds tiles even when nothing changed. Keeping
         the original seg when structurally equal preserves physical sharing
         with the zipper so memo lookups compare in O(spine) on caret moves
         instead of deep-comparing every tile, and avoids retaining a copy. */
      let completed =
        List.is_empty(result.insertions)
        && Id.Map.is_empty(masks)
        && Poly.equal(result.completed_seg, seg)
          ? seg : result.completed_seg;
      /* When completion found no missing shards, reuse the syntax parse rather than
         building and retaining a second copy of the same whole-program parse. */
      let parsed =
        Id.Map.is_empty(masks)
          ? for_syntax(completed)
          : parse(~reuse=true, ~keep_secondary=false, ~masks, completed);
      (
        is_large_seg(seg),
        (
          (
            parsed,
            {
              source: seg,
              completed,
            },
          ),
          masks,
        ),
      );
    },
  );

let from_segment_for_sem = seg => snd(of_semantic_source(seg));

/* Give each neighbor its own hash budget so both ids are reached.
   The left neighbor takes a walk along the list, but distinguishes edits
   near its end. Select All can leave only the selection, and an empty
   level only its parent. */
let zipper_hash = (z: Zipper.t) => {
  let (left, right) = Siblings.neighbors(z.relatives.siblings);
  let parent = Ancestors.parent(z.relatives.ancestors);
  Stdlib.Hashtbl.(
    hash((
      z.caret,
      hash(left),
      hash(right),
      Option.map(List.hd(z.selection.content), ~f=Piece.id),
      Option.map(parent, ~f=a => a.id),
    ))
  );
};

/* Keyed on the zipper. Memoizing the curried function on the zipper alone
   cached only its partial application, so every call reran completion and
   MakeTerm (Tutorial's stitch does, on every calculate). This outer memo
   only saves a repeat semantic_source on an equal zipper; the caret-move
   win comes from of_semantic_source.
   Semantic terms come from the canonical completion of the visible segment
   (caret-independent, provenance-recorded), always at Exp, so ~root goes
   unused. */
let from_zip_for_sem_with_completion = {
  let of_zipper =
    memo_by_size(
      ~hash=zipper_hash,
      ~is_large=(_, (is_large, _)) => is_large,
      z => of_semantic_source(semantic_source(z)),
    );
  (z: Zipper.t, ~root as _: Sort.t) => fst(snd(of_zipper(z)));
};

let from_zip_for_sem = (z, ~root) =>
  fst(from_zip_for_sem_with_completion(z, ~root));

open Util;
open Poly;

/* W2a worker-resident program state (plans/w2-worker-residency.md).
 *
 * SEGMENTS are the synced truth — main is authoritative and ships
 * them; the term and per-item statics DERIVE here. Every sync is
 * self-describing: either the full segment, or per-item replacements
 * plus the complete (item id, fingerprint) roster. The receiver
 * verifies the roster against its stored fingerprints and answers
 * RosterMismatch on any difference, which the sender repairs with a
 * full sync — so a lost, duplicated, or reordered message can only
 * yield a stale generation, never a divergent one.
 *
 * Fingerprints are computed by the SENDER for the items it ships
 * (O(changed item)); the receiver only stores and compares ints
 * (O(#items) per sync). Item identity = the slice's first piece id,
 * matching MakeTerm.Incr's memo keying.
 *
 * NOTE: term derivation reuses MakeTerm.Incr, whose memos are
 * module-level single slots — one resident program per bundle. The
 * worker holds only the current slide (multi-slide residency evicts
 * to this same shape; see plan §4.8), and the main-thread bundle's
 * slots belong to the master editor. */

type item = {
  i_id: Id.t, /* first piece id of the slice */
  i_seg: Segment.t,
  i_print: int /* sender-computed content fingerprint */
};

type t = {
  generation: int,
  root: Sort.t,
  items: list(item),
  /* probe ids are an ANALYSIS input (witness stamping) and a dynamics
     input (sample targets): main ships its current set on every sync */
  probe_ids: Id.Map.t(unit),
  statics: DefStatics.t,
};

type sync_error =
  | RosterMismatch
  | UnknownItem(Id.t);

let item_id = (seg: Segment.t): option(Id.t) =>
  switch (seg) {
  | [] => None
  | [p, ..._] => Some(Piece.id(p))
  };

/* content fingerprint: the slice's text AND its piece ids, since the
 * summary ships ids (retyping a deleted token prints the same but has
 * new ids). One string: Hashtbl.hash reads all of a string but only
 * the first few elements of a list. */
let fingerprint = (seg: Segment.t): int =>
  Stdlib.Hashtbl.hash(
    String.concat(
      ~sep="\n",
      [
        Printer.of_segment(~holes="?", seg),
        ...List.map(~f=Id.to_string(~upper=false), Segment.ids(seg)),
      ],
    ),
  );

let items_of_segment = (~root: Sort.t, seg: Segment.t): list(item) =>
  MakeTerm.Incr.slices(~root, seg)
  |> List.filter_map(~f=slice =>
       switch (item_id(slice)) {
       | None => None
       | Some(id) =>
         Some({
           i_id: id,
           i_seg: slice,
           i_print: fingerprint(slice),
         })
       }
     );

let segment_of_items = (items: list(item)): Segment.t =>
  List.concat_map(~f=it => it.i_seg, items);

let derive =
    (~settings, ~root, ~probe_ids, ~prev: option(DefStatics.t), items) => {
  let seg = segment_of_items(items);
  let whole = MakeTerm.Incr.term_of_root(~root, seg);
  DefStatics.calc(~settings, ~probe_ids, ~prev?, whole);
};

let probe_map = (probe_ids: list(Id.t)): Id.Map.t(unit) =>
  List.fold(probe_ids, ~init=Id.Map.empty, ~f=(m, id) =>
    Id.Map.add(id, (), m)
  );

let sync_full =
    (
      ~settings,
      ~generation: int,
      ~root: Sort.t,
      ~probe_ids: list(Id.t)=[],
      seg: Segment.t,
      prev,
    )
    : t => {
  let items = items_of_segment(~root, seg);
  let probe_ids = probe_map(probe_ids);
  let prev_statics =
    switch (prev) {
    | Some(p) when p.root == root => Some(p.statics)
    | _ => None
    };
  {
    generation,
    root,
    items,
    probe_ids,
    statics: derive(~settings, ~root, ~probe_ids, ~prev=prev_statics, items),
  };
};

/* Per-item sync: [changed] replaces slices by id; [roster] is the
 * sender's complete post-change (id, fingerprint) list, in item
 * order, and must match the receiver's post-change state exactly.
 * Item INSERTIONS/DELETIONS change the roster shape and are shipped
 * as full syncs by the sender (an edit that changes the item count
 * is restructure-class; see plan §4.9). */
let sync_items =
    (
      ~settings,
      ~generation: int,
      ~probe_ids: list(Id.t)=[],
      ~changed: list((Id.t, Segment.t, int)),
      ~roster: list((Id.t, int)),
      prev: t,
    )
    : result(t, sync_error) => {
  let probe_ids = probe_map(probe_ids);
  let missing =
    changed
    |> List.find(~f=((id, _, _)) =>
         !List.exists(~f=it => Id.equal(it.i_id, id), prev.items)
       );
  switch (missing) {
  | Some((id, _, _)) => Error(UnknownItem(id))
  | None =>
    let items =
      prev.items
      |> List.map(~f=it =>
           switch (
             List.find(~f=((id, _, _)) => Id.equal(id, it.i_id), changed)
           ) {
           | Some((_, seg, print)) =>
             /* the replacement slice may lead with a fresh piece:
                re-key to ITS first piece id */
             switch (item_id(seg)) {
             | Some(new_id) => {
                 i_id: new_id,
                 i_seg: seg,
                 i_print: print,
               }
             | None => it
             }
           | None => it
           }
         );
    let ours = List.map(~f=it => (it.i_id, it.i_print), items);
    if (List.length(ours) == List.length(roster)
        && List.for_all2_exn(
             ~f=((a, ha), (b, hb)) => Id.equal(a, b) && ha == hb,
             ours,
             roster,
           )) {
      Ok({
        generation,
        root: prev.root,
        items,
        probe_ids,
        statics:
          derive(
            ~settings,
            ~root=prev.root,
            ~probe_ids,
            ~prev=Some(prev.statics),
            items,
          ),
      });
    } else {
      Error(RosterMismatch);
    };
  };
};

/* The cross-boundary statics summary. Error/warning ids split by
 * anchor: PIECE-anchored ids (present in the segment) compare and
 * ship exactly — they are the ones decorations can target. Ids on
 * nodes SYNTHESIZED during analysis (statics-time lowering mints
 * fresh ids, e.g. module expansion; they are unmeasurable and
 * derivation-local) compare by COUNT only — upgraded to message-
 * content comparison when the W2b payload ships rendered messages.
 * Both sides classify against their own segment's piece ids, which
 * are identical because pieces are what crosses the boundary. */
module Summary = {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type item_summary = {
    s_id: Id.t,
    s_errors: list(Id.t),
    s_warnings: list(Id.t),
    s_synth_errors: int,
    s_synth_warnings: int,
  };

  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = {
    s_generation: int,
    s_items: list(item_summary),
  };

  let sorted = ids => List.dedup_and_sort(~compare=Id.compare, ids);

  let of_def_statics =
      (~generation: int, ~piece_ids: Id.Set.t, ds: DefStatics.t): t => {
    let split = ids => {
      let (anchored, synth) =
        List.partition_tf(~f=id => Id.Set.mem(id, piece_ids), ids);
      (sorted(anchored), List.length(synth));
    };
    {
      s_generation: generation,
      s_items:
        ds.items
        |> List.map(~f=(it: DefStatics.item) => {
             let (errs, synth_errs) = split(it.d_error_ids);
             let (warns, synth_warns) = split(it.d_warning_ids);
             {
               s_id: it.d_id,
               s_errors: errs,
               s_warnings: warns,
               s_synth_errors: synth_errs,
               s_synth_warnings: synth_warns,
             };
           }),
    };
  };

  let equal = (a: t, b: t): bool => a.s_items == b.s_items; /* generations compare separately */
};

let piece_ids = (seg: Segment.t): Id.Set.t =>
  Id.Set.of_list(Segment.ids(seg));

let summarize = (t: t): Summary.t =>
  Summary.of_def_statics(
    ~generation=t.generation,
    ~piece_ids=piece_ids(segment_of_items(t.items)),
    t.statics,
  );

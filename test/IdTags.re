/* Metadata for chosen nodes of an ordinary term, keyed by each node's rep
   id. A test builds a term with the usual grammar constructors, wraps the
   nodes it expects something of in [tag], and compares the collected map
   against one computed from the real term with [entries]. */
open Haz3lcore;
open Language;

type ann('t) = Annotated.t('t, IdTagged.IdTag.t);

/* A record so that [tag] stays polymorphic in the sort it wraps. */
type tagger('m) = {tag: 't. ('m, ann('t)) => ann('t)};

let collect = (build: tagger('m) => 'r): ('r, Id.Map.t('m)) => {
  let tags = ref(Id.Map.empty);
  let tag = (meta, node) => {
    let id = IdTagged.rep_id(node);
    if (Id.Map.mem(id, tags^)) {
      Alcotest.fail("A node is tagged twice: " ++ Id.show(id));
    };
    tags := Id.Map.add(id, meta, tags^);
    node;
  };
  let built = build({tag: tag});
  (built, tags^);
};

/* The rep id of every node, in an order that is the same for any two
   structurally equal terms. */
let rep_ids = (exp: Exp.t): list(Id.t) => {
  let ids = ref([]);
  let _: Exp.t =
    Grammar.map_exp_annotation(
      (ann: IdTagged.IdTag.t) => {
        ids := [List.hd_exn(ann.ids), ...ids^];
        ann;
      },
      exp,
    );
  List.rev(ids^);
};

/* Moves tags from the nodes of [from] to the corresponding nodes of [onto],
   which must have the same structure. */
let rekey = (~from: Exp.t, ~onto: Exp.t, tags: Id.Map.t('m)): Id.Map.t('m) =>
  switch (List.zip(rep_ids(from), rep_ids(onto))) {
  | Unequal_lengths => Alcotest.fail("Retagging terms of different shapes")
  | Ok(pairs) =>
    let corresponding = Id.Map.of_list(pairs);
    Id.Map.fold(
      (id, meta, acc) =>
        Id.Map.add(Id.Map.find(id, corresponding), meta, acc),
      tags,
      Id.Map.empty,
    );
  };

/* A tagged node, identified by its position in [rep_ids] and its printed
   syntax. */
type entry('m) = {
  position: int,
  node: string,
  meta: 'm,
};

let print_node = (info_map: Statics.Map.t, id: Id.t): string =>
  switch (Option.bind(Statics.Map.lookup(id, info_map), ~f=Info.any_of)) {
  | Some(any) =>
    any
    |> ExpToSegment.any_to_segment(
         ~settings=ExpToSegment.Settings.editable(~inline=true),
       )
    |> EditingPrelude.print_seg
  | None => "<no info>"
  };

let entries =
    (info_map: Statics.Map.t, exp: Exp.t, tags: Id.Map.t('m))
    : list(entry('m)) =>
  List.filter_mapi(rep_ids(exp), ~f=(position, id) =>
    Option.map(Id.Map.find_opt(id, tags), ~f=meta =>
      {
        position,
        node: print_node(info_map, id),
        meta,
      }
    )
  );

let testable_entry =
    (~show: 'm => string, ~equal: ('m, 'm) => bool)
    : Alcotest.testable(entry('m)) =>
  Alcotest.testable(
    Fmt.of_to_string(({position, node, meta}) =>
      Printf.sprintf("#%d %s: %s", position, node, show(meta))
    ),
    (a, b) =>
    a.position == b.position && equal(a.meta, b.meta)
  );

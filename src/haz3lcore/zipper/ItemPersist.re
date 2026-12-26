open Util;

/* A roster in source order points to immutable definitions. A tile id
   can survive an edit, so use it only to find a candidate for sharing.
   Each changed body, including its backup text, gets a fresh key. */
type store = {
  get: string => option(string),
  set: (string, string) => unit,
  remove: string => unit,
};

[@deriving sexp]
type t = {
  roster: list(string),
  context: string,
};

let item_key = id => "item:" ++ id;
let keys = t => List.map(t.roster, ~f=item_key);

type saved = {
  slices: list((string, Segment.t)),
  manuals: Refractors.RefractorList.t,
};

/* MarkerParse prints the same holes and projectors as PersistentZipper.
   Adjacent fragments of unfinished syntax need not form a skeleton on
   which to put probe markers. The zipper always retains the probes. */
let encode = (manuals, slice) => {
  let backup =
    try(MarkerParse.seg_to_text(~refractors=manuals, slice)) {
    | Invalid_argument(_) => MarkerParse.seg_to_text(slice)
    };
  Sexplib.Sexp.to_string(Segment.sexp_of_t(slice)) ++ "\n" ++ backup;
};

let save = (~store, ~prev, z: Zipper.t) => {
  let manuals = z.refractors.manuals;
  let previous =
    Option.value(
      prev,
      ~default={
        slices: [],
        manuals: [],
      },
    );
  let by_id = Hashtbl.create((module Id.Key));
  List.iter(previous.slices, ~f=((_, seg) as s) =>
    Hashtbl.add_multi(by_id, ~key=Piece.id(List.hd_exn(seg)), ~data=s)
  );
  let same_pins =
    phys_equal(previous.manuals, manuals)
    || Poly.equal(previous.manuals, manuals);
  /* The text printer unfolds projectors, so a pin on a piece inside a
     fold contributes to this backup too. Only look inside pieces when
     manual probes have changed. */
  let same_backup = slice => {
    let ids = Segment.IDs.all(slice);
    let pins =
      List.filter(~f=((id, _)) => List.mem(ids, id, ~equal=Id.equal));
    Poly.equal(pins(previous.manuals), pins(manuals));
  };
  let reusable = (slice, (_, old)) =>
    Segment.ptr_eq(old, slice) && (same_pins || same_backup(slice));
  let save_item = slice => {
    let candidates =
      Hashtbl.find_multi(by_id, Piece.id(List.hd_exn(slice)));
    switch (List.find(candidates, ~f=reusable(slice))) {
    | Some(saved) => saved
    | None =>
      let id = Id.to_string(Id.mk());
      store.set(item_key(id), encode(manuals, slice));
      (id, slice);
    };
  };
  let slices =
    Zipper.Snapshot.segment(z) |> Segment.top_items |> List.map(~f=save_item);
  let roster = List.map(slices, ~f=fst);
  let keep = Hash_set.of_list((module String), roster);
  List.iter(previous.slices, ~f=((id, _)) =>
    if (!Hash_set.mem(keep, id)) {
      store.remove(item_key(id));
    }
  );
  (
    {
      roster,
      context:
        Zipper.Snapshot.(sexp_of_context(context(z)))
        |> Sexplib.Sexp.to_string,
    },
    {
      slices,
      manuals,
    },
  );
};

/* The sexp is one line. Keep the text independent of both decoders.
   If either fails parse the entire backup once, with fresh, coherent ids. */
let load = (~store, ~root, { roster, context: encoded }) =>
  try({
    let items =
      List.map(
        roster,
        ~f=id => {
          let raw = Option.value_exn(store.get(item_key(id)));
          (id, Option.value_exn(String.lsplit2(raw, ~on='\n')));
        },
      );
    Some(
      try({
        let slices =
          List.map(items, ~f=((id, (raw, _))) =>
            (id, Segment.t_of_sexp(Sexplib.Sexp.of_string(raw)))
          );
        let z =
          Zipper.Snapshot.(
            restore(
              context_of_sexp(Sexplib.Sexp.of_string(encoded)),
              List.concat_map(slices, ~f=snd),
            )
          );
        (
          z,
          Some({
            slices,
            manuals: z.refractors.manuals,
          }),
        );
      }) {
      | _ =>
        let text =
          String.concat(List.map(items, ~f=item => snd(snd(item)))) ++ "\n";
        (PersistentZipper.from_backup_text(~root, text), None);
      },
    );
  }) {
  | _ => None
  };

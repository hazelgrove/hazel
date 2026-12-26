/* Run with the paths of expression slides as arguments. Work on the
   surface tree so spelling, projector triggers and comments survive.
   Only the continuation of a binding or sequence is at item level. */
open Haz3lcore;
open Language;
/* Collect the item boundaries and original result ids in one pass.
   Only tiles on the outer surface will actually be rewritten. */
let rec collect = ((ids, values), e: Exp.t) =>
  switch (e.term) {
  | Let(_, _, body)
  | ModuleExp(_, _, body)
  | Theorem(_, _, body)
  | TyAlias(_, _, body)
  | Use(_, body)
  | Filter(_, body) =>
    collect((Id.Set.add(ids, Exp.rep_id(e)), values), body)
  | Seq(a, b) => collect(collect((ids, values), a), b)
  | EmptyHole
  | Test(_)
  | HintedTest(_) => (ids, values)
  | _ => (ids, [Exp.rep_id(e), ...values])
  };
let convert = (golden, path) => {
  let original = In_channel.read_all(path);
  let z = PersistentZipper.from_backup_text(original, ~root=Exp);
  let seg = Zipper.unselect_and_zip(z);
  let exp = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
  let (ids, results) = collect((Id.Set.empty, []), exp);
  let expected =
    Test_ScratchProgram.snapshot(
      Test_ScratchProgram.observe(exp, List.rev(results)),
    );
  Out_channel.write_all(
    Filename.concat(golden, Filename.basename(path) ++ ".sexp"),
    ~data=expected ++ "\n",
  );
  let items =
    List.concat_map(seg, ~f=(p: Piece.t) =>
      switch (p) {
      | Tile(t) when Id.Set.mem(ids, t.id) && Tile.ends_with_in(t) =>
        let (args, def) =
          List.split_n(t.children, List.length(t.children) - 1);
        let label = List.drop_last_exn(Tile.label(t));
        let (form, sort) = Form.classify_label(Mod, label);
        let item: Piece.t =
          Tile({
            ...t,
            form,
            sort,
            shards: List.drop_last_exn(t.shards),
            children: args,
          });
        let def = List.hd_exn(def);
        let def =
          switch (List.last(def)) {
          | Some(p) when Piece.is_space(p) => List.drop_last_exn(def)
          | _ => def
          };
        [item] @ def @ [Piece.mk_tile((Compound(CellJoin), Mod), [])];
      | _ => [p]
      }
    );
  let render = MarkerParse.seg_to_text(~refractors=z.refractors.manuals);
  if (!
        String.equal(
          render(seg),
          Util.StringUtil.strip_final_newline(original),
        )) {
    failwith("Source did not round trip: " ++ path);
  };
  let converted =
    render(items)
    |> String.split(~on='\n')
    |> List.map(~f=line => {
         let trimmed = String.rstrip(line);
         String.is_suffix(trimmed, ~suffix=";") ? trimmed : line;
       })
    |> String.concat(~sep="\n")
    |> (
      text => text ++ (String.is_suffix(original, ~suffix="\n") ? "\n" : "")
    );
  Out_channel.write_all(path, ~data=converted);
  print_endline(
    Printf.sprintf("%s %d", path, List.length(Id.Set.to_list(ids))),
  );
};
let args = Stdlib.Sys.argv |> Array.to_list |> List.tl_exn;
List.iter(List.tl_exn(args), ~f=convert(List.hd_exn(args)));

(* Inspect resolved names after @check. In particular, an unqualified Arrow
   may construct a type, a view, or a class for the cursor inspector. *)
open Typedtree

(* Share the list of private modules with Dune. *)
let parts =
  let open Sexplib.Sexp in
  let private_modules = function
    | List (Atom "private_modules" :: names) ->
        Some (List.map (fun n -> "Language__" ^ to_string n) names)
    | _ -> None
  in
  load_sexps "src/language/dune"
  |> List.find_map (function
    | List (Atom "library" :: fields) -> List.find_map private_modules fields
    | _ -> None)
  |> Option.get

let report kind loc =
  let p = loc.Location.loc_start in
  Printf.printf "%s %s %d\n" p.pos_fname kind p.pos_lnum

let constructor kind (c : Data_types.constructor_description) loc =
  match Types.get_desc c.cstr_res with
  | Tconstr (path, _, _)
    when Path.last path = "typ_term"
         && List.mem
              (Filename.basename c.cstr_loc.loc_start.pos_fname)
              [ "Grammar.re"; "Grammar.rei" ] ->
      report kind loc
  | _ -> ()

(* Grammar factories take an optional annotation. The result distinguishes
   Typ.var from Exp.var even through module aliases. Typ.labeled builds an
   entry of a product rather than a complete type. *)
let type_builder (desc : Types.value_description) =
  let rec builds_type ty =
    match Types.get_desc ty with
    | Tarrow (_, _, result, _) -> builds_type result
    | Tconstr (path, [ _; elem ], _) when Path.last path = "tuple_entry" ->
        builds_type elem
    | Tconstr (path, _, _) -> Path.last path = "typ_t"
    (* Other compiler type descriptions cannot name a grammar result. *)
    | _ -> false
  in
  match Types.get_desc desc.val_type with
  | Tarrow (Optional "ann", _, result, _) ->
      List.mem
        (Filename.basename desc.val_loc.loc_start.pos_fname)
        [ "Grammar.rei"; "IdTagged.rei" ]
      && builds_type result
  (* Other functions include annotation maps that also return typ_t. *)
  | _ -> false

let base = Tast_iterator.default_iterator

let expr self e =
  (match e.exp_desc with
  | Texp_ident (path, _, desc) -> (
      match Path.last path with
      | "written_term" | "unwrap_written" -> report "read" e.exp_loc
      | "written_arrow" | "written_sig" | "written_void" | "written_tuple"
      | "written_any_module" | "written_unknown" | "var_of" | "is_syn_switch"
      | "tuple_elements"
        when Filename.basename desc.val_loc.loc_start.pos_fname = "Typ.rei" ->
          report "read" e.exp_loc
      | ("written" | "map_written")
        when Filename.basename desc.val_loc.loc_start.pos_fname = "Grammar.rei"
        ->
          report "read" e.exp_loc
      | _ when type_builder desc -> report "build" e.exp_loc
      | _ -> ())
  | Texp_construct (_, c, _) -> constructor "build" c e.exp_loc
  | _ -> ());
  base.expr self e

let pat : type k. _ -> k general_pattern -> unit =
 fun self p ->
  (match p.pat_desc with
  | Tpat_construct (_, c, _, _) -> constructor "match" c p.pat_loc
  | _ -> ());
  base.pat self p

let scan file =
  let iter = { base with expr; pat } in
  let cmt = Cmt_format.read_cmt file in
  (* Dune generates Language itself as aliases to all the modules. *)
  let imports_part (name, _) = List.mem name parts && name <> cmt.cmt_modname in
  (if cmt.cmt_modname <> "Language" && List.exists imports_part cmt.cmt_imports
   then
     let source = Option.get cmt.cmt_sourcefile in
     let original =
       Filename.remove_extension (Filename.remove_extension source)
     in
     Printf.printf "%s private 0\n" original);
  match cmt.cmt_annots with
  | Implementation s -> iter.structure iter s
  | Interface s -> iter.signature iter s
  | _ -> ()

let () = In_channel.input_lines stdin |> List.iter scan

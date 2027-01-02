(* Writes the bisect_ppx exclusions file, naming every serializer that
   [@@deriving sexp] / [@@deriving yojson] may generate in the [.re] and [.ml]
   files given as arguments, so that coverage measures handwritten code.
   Arguments with other extensions are skipped without being opened.

   Exclusions match top-level binding names, and a handwritten [t_of_sexp] has
   the same name as a derived one. So each file gets its own list of exact
   names, built from the types it declares, minus the names it binds itself.
   A name that is both derived and handwritten in one file stays instrumented.

   [@@deriving show] needs no entry (bisect_ppx already skips its output), and
   equal/compare are deliberately left in: their hand-written versions count.

   Names are found by regexp, over text whose comments and literals have been
   blanked out first (see [Source_text.code_of]). *)

(* A type declaration, in Reason or OCaml syntax. [and] also matches value
   bindings; those only add names that nothing is derived under. *)
let type_decl =
  Str.regexp
    "\\b\\(type\\|and\\)[ \t\n\
     ]+\\(\\(nonrec\\|rec\\)[ \t\n\
     ]+\\)?\\(\\('[a-z_]+\\|([^()=]*)\\)[ \t\n\
     ]+\\)?\\([a-z_][A-Za-z0-9_']*\\)"

(* A name the file binds with [let] or [and]. *)
let value_binding =
  Str.regexp
    "\\b\\(let\\|and\\)[ \t\n\
     ]+\\(rec[ \t\n\
     ]+\\)?(?[ \t\n\
     ]*\\([a-z_][A-Za-z0-9_']*\\)"

(* What follows a name that is not a handwritten definition: a comma (a tuple
   pattern, which bisect_ppx never matches by name), or the rest of a
   re-export such as [let sexp_of_t = sexp_of_t;]. *)
let not_a_definition name =
  Str.regexp ("[ \t\n]*\\(,\\|=[ \t\n]*" ^ Str.quote name ^ "[ \t\n]*;\\)")

let matches regexp group text =
  let rec from pos acc =
    match Str.search_forward regexp text pos with
    | exception Not_found -> acc
    | _ ->
        let found = (Str.matched_group group text, Str.match_end ()) in
        from (snd found) (found :: acc)
  in
  from 0 []

let handwritten_names text =
  matches value_binding 3 text
  |> List.filter_map (fun (name, stop) ->
      if Str.string_match (not_a_definition name) text stop then None
      else Some name)

let derived_names ty =
  [
    "sexp_of_" ^ ty;
    ty ^ "_of_sexp";
    "__" ^ ty ^ "_of_sexp__";
    "yojson_of_" ^ ty;
    ty ^ "_of_yojson";
  ]

let exclude path =
  let text =
    In_channel.with_open_bin path In_channel.input_all
    |> Source_text.code_of ~reason:(Filename.check_suffix path ".re")
  in
  match Str.search_forward (Str.regexp_string "deriving") text 0 with
  | exception Not_found -> ()
  | _ -> (
      let handwritten = handwritten_names text in
      let names =
        matches type_decl 6 text
        |> List.concat_map (fun (ty, _) -> derived_names ty)
        |> List.filter (fun name -> not (List.mem name handwritten))
        |> List.sort_uniq String.compare
      in
      (* [file "path"] with no list would exclude the whole file. *)
      match names with
      | [] -> ()
      | _ :: _ ->
          Printf.printf "file \"%s\" [\n" path;
          List.iter (Printf.printf "  name \"%s\";\n") names;
          print_string "]\n")

let () =
  Array.to_list Sys.argv |> List.tl
  |> List.filter (fun path ->
      Filename.check_suffix path ".re" || Filename.check_suffix path ".ml")
  |> List.map (String.split_on_char '/')
  |> List.sort (List.compare String.compare)
  |> List.iter (fun segments -> exclude (String.concat "/" segments))

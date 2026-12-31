(* check_docs [ROOT] checks local Markdown links and the names in the
   architecture overview. Run from the repository root or a cram fixture. *)

module Names = Set.Make (String)
module Map = Map.Make (String)

let overview = "docs/overview.md"
let starts prefix = String.starts_with ~prefix
let ends suffix = String.ends_with ~suffix

let tree () =
  let files = ref Names.empty and dirs = ref (Names.singleton "") in
  let rec visit dir =
    Sys.readdir (if dir = "" then "." else dir)
    |> Array.iter (fun name ->
        let path = if dir = "" then name else dir ^ "/" ^ name in
        if (Unix.lstat path).st_kind <> Unix.S_DIR then
          files := Names.add path !files
        else if
          name <> "node_modules" && not (starts "." name || starts "_" name)
        then (
          dirs := Names.add path !dirs;
          visit path))
  in
  visit "";
  (!files, !dirs)

let read file = In_channel.with_open_bin file In_channel.input_all

(* Dune names and generated filenames are the only source metadata we need.
   Modules themselves come from filenames, including interface-only modules. *)
type index = {
  libraries : Names.t;
  wrappers : string Map.t;
  generated : Names.t;
}

let dune_file file index =
  let open Sexplib.Sexp in
  let dir = Filename.dirname file in
  let generated = ref index.generated in
  let target name = generated := Names.add (dir ^ "/" ^ name) !generated in
  let rec outputs = function
    | List [ Atom ("copy" | "copy#"); _; Atom name ] -> target name
    | List (Atom ("target" | "targets") :: names) ->
        List.iter (function Atom name -> target name | List _ -> ()) names
    | List xs -> List.iter outputs xs
    | Atom _ -> ()
  in
  let stanza index = function
    | List (Atom "rule" :: fields) ->
        List.iter outputs fields;
        index
    | List (Atom (("library" | "executable" | "executables") as kind) :: fields)
      ->
        let wrapped =
          kind = "library"
          && not (List.mem (List [ Atom "wrapped"; Atom "false" ]) fields)
        in
        let add index = function
          | List [ Atom "name"; Atom name ] when wrapped ->
              {
                index with
                libraries = Names.add name index.libraries;
                wrappers =
                  Map.add (String.capitalize_ascii name) dir index.wrappers;
              }
          | List (Atom ("name" | "names") :: names) ->
              let libraries =
                List.fold_left
                  (fun set -> function
                    | Atom name -> Names.add name set | List _ -> set)
                  index.libraries names
              in
              { index with libraries }
          | _ -> index
        in
        List.fold_left add index fields
    | _ -> index
  in
  let index = List.fold_left stanza index (of_string_many (read file)) in
  { index with generated = !generated }

let source_index files =
  let dunes =
    Names.filter
      (fun f -> starts "src/" f && Filename.basename f = "dune")
      files
  in
  Names.fold dune_file dunes
    { libraries = Names.empty; wrappers = Map.empty; generated = Names.empty }

let module_extension = function
  | ".re" | ".rei" | ".ml" | ".mli" | ".mll" | ".mly" -> true
  | _ -> false

let module_files files =
  let add file modules =
    if module_extension (Filename.extension file) then
      let name =
        file |> Filename.basename |> Filename.remove_extension
        |> String.capitalize_ascii
      in
      Map.add_to_list name file modules
    else modules
  in
  Names.fold add files Map.empty

let module_name = Str.regexp "[A-Z][A-Za-z0-9_.*]*$"

let file_name name =
  match Filename.extension name with
  | "" -> false
  | ".js" | ".css" | ".html" | ".md" | ".json" | ".svg" | ".png" -> true
  | ext -> module_extension ext || not (Str.string_match module_name name 0)

(* A wrapped path names a file within that library. Further components
   belong to the file and are deliberately left unchecked. *)
let module_exists index modules name =
  match String.split_on_char '.' name with
  | [ m ] when ends "*" m ->
      let prefix = Filename.chop_suffix m "*" in
      Map.exists (fun key _ -> starts prefix key) modules
  | wrapper :: m :: _
    when Map.mem wrapper index.wrappers && Str.string_match module_name m 0 ->
      let dir = Map.find wrapper index.wrappers in
      Option.value ~default:[] (Map.find_opt m modules)
      |> List.exists (starts (dir ^ "/"))
  | m :: _ -> Map.mem m modules || Map.mem m index.wrappers
  | [] -> false

let check_names files dirs error =
  let index = source_index files in
  let sources =
    Names.union index.generated (Names.filter (starts "src/") files)
  in
  let modules = module_files sources in
  let exists paths name =
    Names.mem name paths
    || Names.exists (fun p -> starts "src/" p && ends ("/" ^ name) p) paths
  in
  fun ~library name ->
    let missing kind =
      error ("`" ^ name ^ "`") (Printf.sprintf "unknown %s `%s`" kind name)
    in
    (* Only the Library column distinguishes a bare Dune name from a value. *)
    if library then (
      if not (Names.mem name index.libraries) then missing "library")
    else if ends "/" name then (
      if not (exists dirs (Filename.chop_suffix name "/")) then
        missing "directory")
    else if String.contains name '/' then (
      if not (exists dirs name || exists sources name || Names.mem name files)
      then missing "path")
    else if file_name name then (
      if not (exists sources name || Names.mem name files) then missing "file")
    else if
      Str.string_match module_name name 0
      && not (module_exists index modules name)
    then missing "module"

(* Omd strips Markdown formatting. Keep the visible text for heading slugs. *)
let rec inline ~link ~code ~text = function
  | Omd.Concat (_, xs) -> List.iter (inline ~link ~code ~text) xs
  | Emph (_, x) | Strong (_, x) -> inline ~link ~code ~text x
  | Link (_, l) | Image (_, l) ->
      link l.destination;
      inline ~link ~code ~text l.label
  | Code (_, s) ->
      code s;
      text s
  | Text (_, s) -> text s
  | Soft_break _ | Hard_break _ -> text " "
  | Html _ -> ()

let slug text =
  let buf = Buffer.create (String.length text) in
  let add () _ = function
    | `Malformed _ -> ()
    | `Uchar u -> (
        match Uchar.to_int u with
        | 32 | 45 -> Buffer.add_char buf '-'
        | _ -> (
            match Uucp.Gc.general_category u with
            | `Ll | `Lu | `Lt | `Lm | `Lo | `Mn | `Mc | `Nd | `Nl | `Pc -> (
                match Uucp.Case.Map.to_lower u with
                | `Self -> Buffer.add_utf_8_uchar buf u
                | `Uchars us -> List.iter (Buffer.add_utf_8_uchar buf) us)
            | _ -> ()))
  in
  Uutf.String.fold_utf_8 add () text;
  Buffer.contents buf

let heading headings content =
  let buf = Buffer.create 64 in
  inline ~link:ignore ~code:ignore ~text:(Buffer.add_string buf) content;
  let base = slug (String.trim (Buffer.contents buf)) in
  (* A literal Repeat-1 can occupy the next suffix. *)
  let rec unique n =
    let slug = if n = 0 then base else Printf.sprintf "%s-%d" base n in
    if Names.mem slug headings then unique (n + 1) else slug
  in
  Names.add (unique 0) headings

let anchors doc =
  Omd.headers doc
  |> List.fold_left (fun set (_, _, title) -> heading set title) Names.empty

let visit ~link ~code doc =
  let cell library = inline ~link ~code:(code ~library) ~text:ignore in
  let normal = cell false in
  let rec block = function
    | Omd.Heading (_, _, x) | Paragraph (_, x) -> normal x
    | Blockquote (_, xs) -> List.iter block xs
    | List (_, _, _, xs) -> List.iter (List.iter block) xs
    | Definition_list (_, defs) ->
        List.iter
          (fun { Omd.term; defs } ->
            normal term;
            List.iter normal defs)
          defs
    | Table (_, headers, rows) ->
        List.iter (fun (x, _) -> normal x) headers;
        List.iter
          (List.iteri (fun i x ->
               let library =
                 match List.nth_opt headers i with
                 | Some (Omd.Text (_, "Library"), _) -> true
                 | _ -> false
               in
               cell library x))
          rows
    | Thematic_break _ | Code_block _ | Html_block _ -> ()
  in
  List.iter block doc

let resolve file path =
  let path =
    if path = "" then file
    else if starts "/" path then path
    else Filename.concat (Filename.dirname file) path
  in
  let rec walk acc = function
    | [] -> Some (String.concat "/" (List.rev acc))
    | ("" | ".") :: rest -> walk acc rest
    | ".." :: rest -> ( match acc with [] -> None | _ :: acc -> walk acc rest)
    | part :: rest -> walk (part :: acc) rest
  in
  walk [] (String.split_on_char '/' path)

let check_link files dirs headings file error raw =
  let uri = Uri.of_string raw in
  if Uri.scheme uri = None && Uri.host uri = None then
    match resolve file (Uri.pct_decode (Uri.path uri)) with
    | Some target when Names.mem target dirs -> ()
    | Some target when Names.mem target files -> (
        match Uri.fragment uri with
        | Some id
          when id <> "" && ends ".md" target
               && not (Names.mem id (headings target)) ->
            error raw ("broken anchor " ^ raw ^ " in " ^ target)
        | _ -> ())
    | _ -> error raw ("broken link " ^ raw)

let markdown file =
  let base = Filename.basename file |> String.lowercase_ascii in
  file = "CONTRIBUTING.md" || base = "readme"
  || (ends ".md" base && (starts "docs/" file || starts "readme" base))

(* Omd has no source positions. Locate the spelling for diagnostics only. *)
let location source needle =
  try
    let offset = Str.search_forward (Str.regexp_string needle) source 0 in
    let line = ref 1 in
    for i = 0 to offset - 1 do
      if source.[i] = '\n' then incr line
    done;
    ":" ^ string_of_int !line
  with Not_found -> ""

let check () =
  let files, dirs = tree () in
  let failed = ref false in
  let cache = Hashtbl.create 32 in
  let document file =
    match Hashtbl.find_opt cache file with
    | Some doc -> doc
    | None ->
        let source = read file in
        let doc = Omd.of_string source in
        let entry = (source, doc, lazy (anchors doc)) in
        Hashtbl.add cache file entry;
        entry
  in
  let headings file =
    let _, _, ids = document file in
    Lazy.force ids
  in
  let check_file file =
    let source, doc, _ = document file in
    let error needle msg =
      failed := true;
      Printf.eprintf "%s%s: %s\n" file (location source needle) msg
    in
    let code =
      if file = overview then check_names files dirs error
      else fun ~library:_ _ -> ()
    in
    visit ~link:(check_link files dirs headings file error) ~code doc
  in
  Names.iter check_file (Names.filter markdown files);
  if not (Names.mem overview files) then (
    failed := true;
    prerr_endline "Missing docs/overview.md");
  if !failed then (
    prerr_endline
      "Update the links or names to match the tree and rerun dune exec \
       scripts/check_docs.exe.";
    exit 1)

let () =
  (match Array.to_list Sys.argv with
  | [ _ ] -> ()
  | [ _; root ] -> Sys.chdir root
  | _ ->
      prerr_endline "usage: check_docs [ROOT]";
      exit 2);
  check ()

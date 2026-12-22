module Modules = Map.Make (String)

let error fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline message;
      exit 1)
    fmt

(* Dune preprocesses foo.re to foo.re.pp.ml, and foo.ml to foo.pp.ml. *)
let source_path path =
  let stem = Filename.chop_suffix path ".pp.ml" in
  if Filename.check_suffix stem ".re" then stem else stem ^ ".ml"

(* Each line is "path.pp.ml: ModuleA ModuleB ...". Interface dependencies are
   needed for compilation but do not pull implementations into the runner. *)
let add_module modules line =
  let colon = String.rindex line ':' in
  let file = String.sub line 0 colon in
  if Filename.check_suffix file ".mli" then modules
  else
    let path = source_path file in
    let name =
      path |> Filename.basename |> Filename.remove_extension
      |> String.capitalize_ascii
    in
    match Modules.find_opt name modules with
    | Some (other, _) ->
        error "Duplicate test module %s: %s and %s" name other path
    | None ->
        let refs =
          String.sub line (colon + 1) (String.length line - colon - 1)
        in
        Modules.add name
          (path, String.split_on_char ' ' (String.trim refs))
          modules

(* Removing a module before following its edges also handles cycles.
   References outside test/ are absent from the map. *)
let rec visit remaining name =
  match Modules.find_opt name remaining with
  | None -> remaining
  | Some (_, refs) -> List.fold_left visit (Modules.remove name remaining) refs

let () =
  let modules = In_channel.fold_lines add_module Modules.empty stdin in
  if not (Modules.mem "Haz3ltest" modules) then
    error "Missing test runner haz3ltest.re";
  let unlinked = visit modules "Haz3ltest" in
  if not (Modules.is_empty unlinked) then (
    prerr_endline
      "Test modules unreachable from haz3ltest.re (compiled but never run):";
    Modules.iter (fun _ (path, _) -> Printf.eprintf "  %s\n" path) unlinked;
    error
      "Reference each from haz3ltest.re or a reachable suite (e.g. \
       Test_Foo.tests), or delete it.")

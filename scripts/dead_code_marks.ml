(* Give find_dead_code.py the name and source line of each marked binding.
   Use refmt's parser so comments, quoted programs and neighbouring attributes
   cannot create or move a mark. Reason puts attributes on an "and" binding
   on the pattern, and attributes before "let" on the binding itself. *)
open Ppxlib

(* Check the parsed string, including escapes and quoted literals. *)
let pr_reference = Str.regexp_case_fold {|#[0-9]\|/pulls?/[0-9]|}

let kind attr =
  match (attr.attr_name.txt, attr.attr_payload) with
  | "for_tests", PStr [] -> "for_tests"
  | ( "keep",
      PStr
        [
          {
            pstr_desc =
              Pstr_eval
                ( { pexp_desc = Pexp_constant (Pconst_string (reason, _, _)); _ },
                  [] );
            _;
          };
        ] )
    when String.trim reason <> "" -> (
      try
        ignore (Str.search_forward pr_reference reason 0);
        "pr_keep"
      with Not_found -> "keep")
  (* The visitor calls [kind] only for keep and for_tests. Reject every
     payload shape except the two accepted above. *)
  | "keep", _ -> "bad_keep"
  | _ -> "bad_for_tests"

let scan file =
  let owners = Hashtbl.create 16 in
  let register name classify attrs =
    List.iter
      (fun a -> Hashtbl.replace owners a.attr_loc (name, classify))
      attrs
  in
  let visitor =
    object
      inherit Ast_traverse.iter as super

      method! value_binding binding =
        let rec bind attrs pat =
          let attrs = pat.ppat_attributes @ attrs in
          match pat.ppat_desc with
          | Ppat_constraint (p, _) -> bind attrs p
          | Ppat_var name -> register name kind attrs
          (* We check named let bindings only. Leave marks on other patterns
             unregistered so [attribute] reports them as misplaced. *)
          | _ -> ()
        in
        bind binding.pvb_attributes binding.pvb_pat;
        super#value_binding binding

      method! value_description decl =
        register decl.pval_name (fun _ -> "misplaced") decl.pval_attributes;
        super#value_description decl

      method! attribute attr =
        match attr.attr_name.txt with
        | "keep" | "for_tests" ->
            let line, name, mark =
              match Hashtbl.find_opt owners attr.attr_loc with
              | Some (name, classify) ->
                  (name.loc.loc_start.pos_lnum, name.txt, classify attr)
              | None ->
                  ( attr.attr_loc.loc_start.pos_lnum,
                    attr.attr_name.txt,
                    "misplaced" )
            in
            Printf.printf "%s\t%d\t%s\t%s\n" file line name mark
        | _ -> super#attribute attr
    end
  in
  let module Parser = Reason.Reason_toolchain in
  In_channel.with_open_bin file (fun ch ->
      let buf = Lexing.from_channel ch in
      Location.init buf file;
      match Filename.extension file with
      | ".re" -> visitor#structure (Parser.RE.implementation buf)
      | ".rei" -> visitor#signature (Parser.RE.interface buf)
      | ".ml" -> visitor#structure (Parser.ML.implementation buf)
      | _ -> visitor#signature (Parser.ML.interface buf))

let () = Array.iteri (fun i file -> if i > 0 then scan file) Sys.argv

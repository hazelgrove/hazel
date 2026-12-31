(* After extension expansion even a whole exercise embedded with [%blob]
   is a string literal. Encode the data modules as a unit so new fields
   (including backup copies) cannot silently bypass this. This only stops
   accidental discovery by text search. Grading needs the originals locally. *)
open Ppxlib
open Ast_builder.Default

let encode =
  object
    inherit Ast_traverse.map as super

    method! expression e =
      let loc = e.pexp_loc in
      match e.pexp_desc with
      | Pexp_constant (Pconst_string (s, _, _)) ->
          let rev =
            pexp_ident ~loc { txt = Longident.parse "Core.String.rev"; loc }
          in
          pexp_apply ~loc rev [ (Nolabel, estring ~loc (Base.String.rev s)) ]
      (* Ppxlib owns this AST. Every other expression must be traversed
         so that any string literals nested inside it are encoded too. *)
      | _ -> super#expression e
  end

let impl ctxt items =
  let file = Expansion_context.Base.input_name ctxt in
  if
    Base.String.is_substring file ~substring:"exercises/"
    && Filename.check_suffix file ".ml"
    && not (Filename.check_suffix file ".re.ml")
    || Base.String.is_prefix (Filename.basename file)
         ~prefix:"ExerciseSettings_base."
  then encode#structure items
  else items

let () = Driver.V2.register_transformation "ppx_exercise_text" ~impl

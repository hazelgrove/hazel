(* See the dune file: fuse [fun a -> fun b -> e] into [fun a b -> e], as the
   OCaml parser would have produced for [fun a b -> e]. Only a function whose
   body is directly another function, with no type constraint on the outer
   function and no attributes on the inner one, is fused, so the result is
   exactly what OCaml syntax gives for the same function. *)
open Ppxlib

(* The parameters, return constraint and body of [e] if it is a function.
   Every constructor is listed so that a ppxlib upgrade adding another
   function-like expression is a compile error here rather than a function
   silently left unfused. *)
let function_parts e =
  match e.pexp_desc with
  | Pexp_function (params, constraint_, body) -> Some (params, constraint_, body)
  | Pexp_ident _ | Pexp_constant _ | Pexp_let _ | Pexp_apply _ | Pexp_match _
  | Pexp_try _ | Pexp_tuple _ | Pexp_construct _ | Pexp_variant _
  | Pexp_record _ | Pexp_field _ | Pexp_setfield _ | Pexp_array _
  | Pexp_ifthenelse _ | Pexp_sequence _ | Pexp_while _ | Pexp_for _
  | Pexp_constraint _ | Pexp_coerce _ | Pexp_send _ | Pexp_new _
  | Pexp_setinstvar _ | Pexp_override _ | Pexp_letmodule _ | Pexp_letexception _
  | Pexp_assert _ | Pexp_lazy _ | Pexp_poly _ | Pexp_object _ | Pexp_newtype _
  | Pexp_pack _ | Pexp_open _ | Pexp_letop _ | Pexp_extension _
  | Pexp_unreachable ->
      None

let fuse =
  object
    inherit Ast_traverse.map as super

    method! expression e =
      let e = super#expression e in
      match function_parts e with
      | Some
          ( (_ :: _ as params),
            None,
            Pfunction_body ({ pexp_attributes = []; _ } as inner) ) -> (
          match function_parts inner with
          | Some (inner_params, constraint_, body) ->
              {
                e with
                pexp_desc =
                  Pexp_function (params @ inner_params, constraint_, body);
              }
          | None -> e)
      | Some ([], _, _)
      | Some (_, Some _, _)
      | Some (_, _, Pfunction_cases _)
      | Some (_, _, Pfunction_body { pexp_attributes = _ :: _; _ })
      | None ->
          e
  end

let () = Driver.register_transformation "ppx_fuse_fun" ~impl:fuse#structure

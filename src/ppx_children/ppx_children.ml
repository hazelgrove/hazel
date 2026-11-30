(* Derivers for a recursive group of syntax types: [@@deriving children],
   described here, and [@@deriving map] and [@@deriving make], described
   with their code below.

   The group's type declarations split into two kinds:

   - nodes, marked [@children.node]: the boundaries of a traversal (in
     Grammar, the annotated sorts exp_t, pat_t, ... and any_t);
   - everything else, traversed through: the term types and their helpers.

   For each type T that is not a node alias (a node that is a variant, like
   any_t, still gets them) the deriver generates

     map_children_T  : 'a children_map -> 'a T -> 'a T
     fold_children_T : ('a, 'acc) children_fold -> 'a T -> 'acc -> 'acc

   which visit exactly the nodes directly under a value of T, in declaration
   order, by calling the record field named after the node's type. Neither
   function recurses into a node: deep traversals are built on top of them.

   Every type in the group begins with the first type's parameters. A type
   that is not a node may declare more after them, like tuple_entry('a, 'e);
   its functions then take one function per extra parameter, after the
   record:

     map_children_T  : 'a children_map -> ('e -> 'e) -> ('a, 'e) T -> ...
     fold_children_T : ('a, 'acc) children_fold -> ('e -> 'acc -> 'acc) -> ...

   An external type constructor whose arguments mention the group or a type
   parameter is an error unless it says what to do:

   - [@children.opaque]: never look inside;
   - [@children.container (map_f, fold_f)]: a one-parameter container, where
     map_f : ('x => 'x, c('x)) => c('x)
     fold_f : (('x, 'acc) => 'acc, c('x), 'acc) => 'acc.

   That error is the point: a new constructor or container can't silently
   become a leaf.

   Why these are in-repo rather than ppx_deriving.map or visitors: types in
   Grammar's group share constructor names (Invalid, EmptyHole, MultiHole,
   Var, ...). OCaml resolves an unannotated constructor to the last type
   that defines it, so a generated [function Invalid ... -> ...] for
   exp_term is typed as the wrong type and the group fails to compile. Both
   of those ppxs emit unannotated matches. Every function here is bound with
   an explicit polymorphic type, which gives each match an expected type and
   lets the compiler pick the right constructor.

   Long term, making the constructors unique, or defining each sort's term
   type in its own module, would remove the problem at the source; the
   off-the-shelf derivers would then work. *)

open Ppxlib
module B = Ast_builder.Default

let opaque =
  Attribute.declare "children.opaque" Attribute.Context.core_type
    Ast_pattern.(pstr nil)
    ()

let container =
  Attribute.declare "children.container" Attribute.Context.core_type
    Ast_pattern.(single_expr_payload (pexp_tuple (__ ^:: __ ^:: nil)))
    (fun map_f fold_f -> (map_f, fold_f))

let node =
  Attribute.declare "children.node" Attribute.Context.type_declaration
    Ast_pattern.(pstr nil)
    ()

let map_record = "children_map"
let fold_record = "children_fold"
let acc_var = "children_acc"
let map_fn name = "map_children_" ^ name
let fold_fn name = "fold_children_" ^ name

(* [extras] maps each member to the parameters it declares after the group's
   shared ones (see the top of this file); [in_scope] is the extra parameters
   of the declaration being generated. *)
type group = {
  members : string list;
  nodes : string list;
  extras : (string * string list) list;
  in_scope : string list;
}

let is_member g name = List.mem name g.members
let is_node g name = List.mem name g.nodes
let extras_of g name = try List.assoc name g.extras with Not_found -> []
let map_param v = "__map_" ^ v
let fold_param v = "__fold_" ^ v

(* The arguments a member reference passes for the member's extra
   parameters. *)
let extra_args g name args =
  let n = List.length (extras_of g name) in
  let len = List.length args in
  List.filteri (fun i _ -> i >= len - n) args

(* Does [te] mention the group or a type parameter anywhere? *)
let rec mentions g te =
  match te.ptyp_desc with
  | Ptyp_var _ -> true
  | Ptyp_constr ({ txt = Lident name; _ }, _) when is_member g name -> true
  | Ptyp_constr (_, args) | Ptyp_tuple args -> List.exists (mentions g) args
  | _ -> false

(* Whether a value of type [te] can contain a node. *)
let rec has_children g te =
  let loc = te.ptyp_loc in
  match (Attribute.get opaque te, Attribute.get container te) with
  | Some (), _ -> false
  | None, Some _ -> true
  | None, None -> (
      match te.ptyp_desc with
      | Ptyp_var v -> List.mem v g.in_scope
      | Ptyp_tuple tes -> List.exists (has_children g) tes
      | Ptyp_constr ({ txt = Lident name; _ }, _) when is_member g name -> true
      | Ptyp_constr ({ txt = Lident ("list" | "option"); _ }, [ t ]) ->
          has_children g t
      | Ptyp_constr (_, args) when List.exists (mentions g) args ->
          Location.raise_errorf ~loc
            "ppx_children: say whether to traverse this type, with \
             [@children.opaque] or [@children.container (map_f, fold_f)]"
      | _ -> false)

let evar ~loc name = B.evar ~loc name
let field ~loc record name = B.pexp_field ~loc record { txt = Lident name; loc }

let fresh_vars ~loc prefix tes =
  List.mapi (fun i _ -> Printf.sprintf "%s%d" prefix i) tes
  |> List.map (fun v -> (v, B.pvar ~loc v, evar ~loc v))

let container_arg ~loc te =
  match te.ptyp_desc with
  | Ptyp_constr (_, [ arg ]) -> arg
  | _ ->
      Location.raise_errorf ~loc
        "ppx_children: [@children.container] needs a one-parameter type"

(* A function [te -> te] that maps every node under a [te]. *)
let rec map_expr g te =
  let loc = te.ptyp_loc in
  match Attribute.get container te with
  | Some (map_f, _) ->
      [%expr fun __x -> [%e map_f] [%e map_expr g (container_arg ~loc te)] __x]
  | None -> (
      match te.ptyp_desc with
      | Ptyp_constr ({ txt = Lident name; _ }, _) when is_node g name ->
          field ~loc [%expr __m] name
      | Ptyp_var v when List.mem v g.in_scope -> evar ~loc (map_param v)
      | Ptyp_constr ({ txt = Lident name; _ }, args) when is_member g name ->
          B.eapply ~loc
            (evar ~loc (map_fn name))
            ([%expr __m]
            :: List.map
                 (fun te ->
                   if has_children g te then map_expr g te
                   else [%expr fun __y -> __y])
                 (extra_args g name args))
      | Ptyp_constr ({ txt = Lident "list"; _ }, [ t ]) ->
          [%expr Stdlib.List.map [%e map_expr g t]]
      | Ptyp_constr ({ txt = Lident "option"; _ }, [ t ]) ->
          [%expr Stdlib.Option.map [%e map_expr g t]]
      | Ptyp_tuple tes ->
          let vars = fresh_vars ~loc "__t" tes in
          let body =
            B.pexp_tuple ~loc
              (List.map2 (fun te (_, _, e) -> map_arg g te e) tes vars)
          in
          B.pexp_fun ~loc Nolabel None
            (B.ppat_tuple ~loc (List.map (fun (_, p, _) -> p) vars))
            body
      | _ -> Location.raise_errorf ~loc "ppx_children: unsupported type")

and map_arg g te e =
  if has_children g te then B.eapply ~loc:e.pexp_loc (map_expr g te) [ e ]
  else e

(* A function [te -> 'acc -> 'acc] that folds over every node under a [te]. *)
let rec fold_expr g te =
  let loc = te.ptyp_loc in
  match Attribute.get container te with
  | Some (_, fold_f) ->
      [%expr
        fun __x __acc ->
          [%e fold_f] [%e fold_expr g (container_arg ~loc te)] __x __acc]
  | None -> (
      match te.ptyp_desc with
      | Ptyp_constr ({ txt = Lident name; _ }, _) when is_node g name ->
          field ~loc [%expr __f] name
      | Ptyp_var v when List.mem v g.in_scope -> evar ~loc (fold_param v)
      | Ptyp_constr ({ txt = Lident name; _ }, args) when is_member g name ->
          B.eapply ~loc
            (evar ~loc (fold_fn name))
            ([%expr __f]
            :: List.map
                 (fun te ->
                   if has_children g te then fold_expr g te
                   else [%expr fun _ __acc -> __acc])
                 (extra_args g name args))
      | Ptyp_constr ({ txt = Lident "list"; _ }, [ t ]) ->
          [%expr
            fun __xs __acc ->
              Stdlib.List.fold_left
                (fun __acc __x -> [%e fold_expr g t] __x __acc)
                __acc __xs]
      | Ptyp_constr ({ txt = Lident "option"; _ }, [ t ]) ->
          [%expr
            fun __o __acc ->
              match __o with
              | None -> __acc
              | Some __x -> [%e fold_expr g t] __x __acc]
      | Ptyp_tuple tes ->
          let vars = fresh_vars ~loc "__t" tes in
          [%expr
            fun [%p B.ppat_tuple ~loc (List.map (fun (_, p, _) -> p) vars)]
                __acc ->
              [%e
                fold_args g
                  (List.combine tes (List.map (fun (_, _, e) -> e) vars))]]
      | _ -> Location.raise_errorf ~loc "ppx_children: unsupported type")

(* Thread [__acc] through the arguments that have children, left to right. *)
and fold_args g args =
  List.fold_left
    (fun acc (te, e) ->
      if has_children g te then
        let loc = e.pexp_loc in
        B.eapply ~loc (fold_expr g te) [ e; acc ]
      else acc)
    (let loc = Location.none in
     [%expr __acc])
    args

(* Patterns binding only the arguments that have children. *)
let arg_patterns ~loc g tes =
  List.mapi
    (fun i te ->
      if has_children g te then
        let v = Printf.sprintf "__a%d" i in
        (B.pvar ~loc v, Some (evar ~loc v))
      else (B.ppat_any ~loc, None))
    tes

let construct_pattern ~loc name pats =
  let lid = { txt = Lident name; loc } in
  match pats with
  | [] -> B.ppat_construct ~loc lid None
  | [ p ] -> B.ppat_construct ~loc lid (Some p)
  | ps -> B.ppat_construct ~loc lid (Some (B.ppat_tuple ~loc ps))

let constructor_args ~loc cd =
  match cd.pcd_args with
  | Pcstr_tuple tes -> tes
  | Pcstr_record _ ->
      Location.raise_errorf ~loc "ppx_children: inline records are unsupported"

let map_body g td =
  let loc = td.ptype_loc in
  match (td.ptype_kind, td.ptype_manifest) with
  | Ptype_variant cds, _ ->
      let case cd =
        let loc = cd.pcd_loc in
        let tes = constructor_args ~loc cd in
        if not (List.exists (has_children g) tes) then
          B.case
            ~lhs:
              (construct_pattern ~loc cd.pcd_name.txt
                 (List.map (fun _ -> B.ppat_any ~loc) tes))
            ~guard:None ~rhs:[%expr __x]
        else
          let vars = fresh_vars ~loc "__a" tes in
          let lid = { txt = Lident cd.pcd_name.txt; loc } in
          let args = List.map2 (fun te (_, _, e) -> map_arg g te e) tes vars in
          B.case
            ~lhs:
              (construct_pattern ~loc cd.pcd_name.txt
                 (List.map (fun (_, p, _) -> p) vars))
            ~guard:None
            ~rhs:
              (B.pexp_construct ~loc lid
                 (match args with
                 | [ a ] -> Some a
                 | args -> Some (B.pexp_tuple ~loc args)))
      in
      B.pexp_match ~loc [%expr __x] (List.map case cds)
  | Ptype_record lds, _ ->
      B.pexp_record ~loc
        (List.map
           (fun ld ->
             let lid = { txt = Lident ld.pld_name.txt; loc } in
             (lid, map_arg g ld.pld_type (B.pexp_field ~loc [%expr __x] lid)))
           lds)
        None
  | Ptype_abstract, Some te -> map_arg g te [%expr __x]
  | _ -> Location.raise_errorf ~loc "ppx_children: unsupported declaration"

let fold_body g td =
  let loc = td.ptype_loc in
  match (td.ptype_kind, td.ptype_manifest) with
  | Ptype_variant cds, _ ->
      let case cd =
        let loc = cd.pcd_loc in
        let tes = constructor_args ~loc cd in
        let pats = arg_patterns ~loc g tes in
        let args =
          List.filter_map
            (fun (te, (_, e)) -> Option.map (fun e -> (te, e)) e)
            (List.combine tes pats)
        in
        B.case
          ~lhs:(construct_pattern ~loc cd.pcd_name.txt (List.map fst pats))
          ~guard:None ~rhs:(fold_args g args)
      in
      B.pexp_match ~loc [%expr __x] (List.map case cds)
  | Ptype_record lds, _ ->
      fold_args g
        (List.map
           (fun ld ->
             ( ld.pld_type,
               B.pexp_field ~loc [%expr __x]
                 { txt = Lident ld.pld_name.txt; loc } ))
           lds)
  | Ptype_abstract, Some te -> fold_args g [ (te, [%expr __x]) ]
  | _ -> Location.raise_errorf ~loc "ppx_children: unsupported declaration"

let params_of td =
  List.map
    (fun (te, _) ->
      match te.ptyp_desc with
      | Ptyp_var v -> v
      | _ ->
          Location.raise_errorf ~loc:te.ptyp_loc
            "ppx_children: type parameters must be variables")
    td.ptype_params

(* The parameters [td] declares after the group's shared ones. *)
let extra_params ~shared td =
  let rec drop shared own =
    match (shared, own) with
    | [], own -> own
    | s :: shared, o :: own when s = o -> drop shared own
    | _ ->
        Location.raise_errorf ~loc:td.ptype_loc
          "ppx_children: every type in the group must begin with the first \
           type's parameters"
  in
  drop shared (params_of td)

let generate ~ctxt (_rec_flag, tds) =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  let params = params_of (List.hd tds) in
  let g =
    {
      members = List.map (fun td -> td.ptype_name.txt) tds;
      nodes =
        List.filter_map
          (fun td ->
            Option.map (fun () -> td.ptype_name.txt) (Attribute.get node td))
          tds;
      extras =
        List.map
          (fun td -> (td.ptype_name.txt, extra_params ~shared:params td))
          tds;
      in_scope = [];
    }
  in
  List.iter
    (fun td ->
      if is_node g td.ptype_name.txt && extras_of g td.ptype_name.txt <> [] then
        Location.raise_errorf ~loc:td.ptype_loc
          "ppx_children: a node takes only the group's shared parameters")
    tds;
  let pvars = List.map (B.ptyp_var ~loc) params in
  let acc = B.ptyp_var ~loc acc_var in
  let ty name =
    B.ptyp_constr ~loc { txt = Lident name; loc }
      (pvars @ List.map (B.ptyp_var ~loc) (extras_of g name))
  in
  let node_tds = List.filter (fun td -> is_node g td.ptype_name.txt) tds in
  let walked =
    List.filter
      (fun td ->
        match td.ptype_kind with
        | Ptype_abstract -> not (is_node g td.ptype_name.txt)
        | Ptype_variant _ | Ptype_record _ | Ptype_open -> true)
      tds
  in
  let record name field_ty extra_params =
    B.pstr_type ~loc Recursive
      [
        B.type_declaration ~loc ~name:{ txt = name; loc }
          ~params:
            (List.map
               (fun v -> (v, (NoVariance, NoInjectivity)))
               (pvars @ extra_params))
          ~cstrs:[] ~private_:Public ~manifest:None
          ~kind:
            (Ptype_record
               (List.map
                  (fun td ->
                    let n = td.ptype_name.txt in
                    B.label_declaration ~loc ~name:{ txt = n; loc }
                      ~mutable_:Immutable
                      ~type_:(field_ty (ty n)))
                  node_tds));
      ]
  in
  let map_ty = B.ptyp_constr ~loc { txt = Lident map_record; loc } pvars in
  let fold_ty =
    B.ptyp_constr ~loc { txt = Lident fold_record; loc } (pvars @ [ acc ])
  in
  let binding name poly_vars fn_ty body =
    B.value_binding ~loc
      ~pat:
        (B.ppat_constraint ~loc (B.pvar ~loc name)
           (B.ptyp_poly ~loc
              (List.map (fun v -> { txt = v; loc }) poly_vars)
              fn_ty))
      ~expr:body
  in
  (* [fn_ty] wrapped in one function argument per extra parameter. *)
  let with_extras extras arg_ty arg_name fn_ty body =
    List.fold_right
      (fun v (ty, body) ->
        ( [%type: [%t arg_ty (B.ptyp_var ~loc v)] -> [%t ty]],
          B.pexp_fun ~loc Nolabel None (B.pvar ~loc (arg_name v)) body ))
      extras (fn_ty, body)
  in
  let map_binding td =
    let n = td.ptype_name.txt in
    let extras = extras_of g n in
    let g = { g with in_scope = extras } in
    let fn_ty, body =
      with_extras extras
        (fun t -> [%type: [%t t] -> [%t t]])
        map_param [%type: [%t ty n] -> [%t ty n]]
        [%expr fun __x -> [%e map_body g td]]
    in
    binding (map_fn n) (params @ extras) [%type: [%t map_ty] -> [%t fn_ty]]
      [%expr fun __m -> [%e body]]
  in
  let fold_binding td =
    let n = td.ptype_name.txt in
    let extras = extras_of g n in
    let g = { g with in_scope = extras } in
    let fn_ty, body =
      with_extras extras
        (fun t -> [%type: [%t t] -> [%t acc] -> [%t acc]])
        fold_param [%type: [%t ty n] -> [%t acc] -> [%t acc]]
        [%expr fun __x __acc -> [%e fold_body g td]]
    in
    binding (fold_fn n)
      (params @ extras @ [ acc_var ])
      [%type: [%t fold_ty] -> [%t fn_ty]]
      [%expr fun __f -> [%e body]]
  in
  [
    record map_record (fun t -> [%type: [%t t] -> [%t t]]) [];
    record fold_record
      (fun t -> [%type: [%t t] -> [%t acc] -> [%t acc]])
      [ acc ];
    [%stri [@@@ocaml.warning "-26-27-39"]];
    B.pstr_value ~loc Recursive (List.map map_binding walked);
    B.pstr_value ~loc Recursive (List.map fold_binding walked);
  ]
  |> fun items ->
  [ B.pstr_include ~loc (B.include_infos ~loc (B.pmod_structure ~loc items)) ]

(* [@@deriving map] for a recursive group: for each type T with parameters
   'a1 ... 'an, generates

     map_T : ('a1 -> 'b1) -> ... -> ('an -> 'bn) -> ('a1, ...) T -> ('b1, ...) T

   It has ppx_deriving.map's interface (an external M.t maps with M.map, M.foo
   with M.map_foo; a type without parameters is left alone), but its
   functions are annotated; see the top of this file for why. *)

let mapper_of v = "__f_" ^ v
let out_var v = v ^ "__out"
let map_name n = if n = "t" then "map" else "map_" ^ n

let map_name_of_lid ~loc lid =
  match lid with
  | Lident n -> Lident (map_name n)
  | Ldot (m, n) -> Ldot (m, map_name n)
  | Lapply _ -> Location.raise_errorf ~loc "ppx_children: unsupported type"

let rec mentions_var te =
  match te.ptyp_desc with
  | Ptyp_var _ -> true
  | Ptyp_constr (_, args) | Ptyp_tuple args -> List.exists mentions_var args
  | _ -> false

(* A function [te -> te'] where te' is te with every parameter renamed to its
   output variable, or None when te mentions no parameter. *)
let rec retype_expr te =
  let loc = te.ptyp_loc in
  if not (mentions_var te) then None
  else
    Some
      (match te.ptyp_desc with
      | Ptyp_var v -> evar ~loc (mapper_of v)
      | Ptyp_constr ({ txt = Lident "list"; _ }, [ t ]) ->
          [%expr Stdlib.List.map [%e retype_fn t]]
      | Ptyp_constr ({ txt = Lident "option"; _ }, [ t ]) ->
          [%expr Stdlib.Option.map [%e retype_fn t]]
      | Ptyp_constr ({ txt = lid; _ }, args) ->
          B.eapply ~loc
            (B.pexp_ident ~loc { txt = map_name_of_lid ~loc lid; loc })
            (List.map retype_fn args)
      | Ptyp_tuple tes ->
          let vars = fresh_vars ~loc "__t" tes in
          B.pexp_fun ~loc Nolabel None
            (B.ppat_tuple ~loc (List.map (fun (_, p, _) -> p) vars))
            (B.pexp_tuple ~loc
               (List.map2 (fun te (_, _, e) -> retype_arg te e) tes vars))
      | _ -> Location.raise_errorf ~loc "ppx_children: unsupported type")

and retype_fn te =
  let loc = te.ptyp_loc in
  match retype_expr te with Some f -> f | None -> [%expr fun __x -> __x]

and retype_arg te e =
  match retype_expr te with
  | Some f -> B.eapply ~loc:e.pexp_loc f [ e ]
  | None -> e

let retype_body td =
  let loc = td.ptype_loc in
  match (td.ptype_kind, td.ptype_manifest) with
  | Ptype_variant cds, _ ->
      let case cd =
        let loc = cd.pcd_loc in
        let tes = constructor_args ~loc cd in
        let vars = fresh_vars ~loc "__a" tes in
        let args = List.map2 (fun te (_, _, e) -> retype_arg te e) tes vars in
        B.case
          ~lhs:
            (construct_pattern ~loc cd.pcd_name.txt
               (List.map (fun (_, p, _) -> p) vars))
          ~guard:None
          ~rhs:
            (B.pexp_construct ~loc
               { txt = Lident cd.pcd_name.txt; loc }
               (match args with
               | [] -> None
               | [ a ] -> Some a
               | args -> Some (B.pexp_tuple ~loc args)))
      in
      B.pexp_match ~loc [%expr __x] (List.map case cds)
  | Ptype_record lds, _ ->
      B.pexp_record ~loc
        (List.map
           (fun ld ->
             let lid = { txt = Lident ld.pld_name.txt; loc } in
             (lid, retype_arg ld.pld_type (B.pexp_field ~loc [%expr __x] lid)))
           lds)
        None
  | Ptype_abstract, Some te -> retype_arg te [%expr __x]
  | _ -> Location.raise_errorf ~loc "ppx_children: unsupported declaration"

let generate_map ~ctxt (_rec_flag, tds) =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  let binding td =
    let n = td.ptype_name.txt in
    let params = params_of td in
    let ty vars =
      B.ptyp_constr ~loc { txt = Lident n; loc }
        (List.map (B.ptyp_var ~loc) vars)
    in
    let outs = List.map out_var params in
    let fn_ty =
      List.fold_right2
        (fun a b acc ->
          [%type:
            ([%t B.ptyp_var ~loc a] -> [%t B.ptyp_var ~loc b]) -> [%t acc]])
        params outs [%type: [%t ty params] -> [%t ty outs]]
    in
    let body =
      List.fold_right
        (fun v acc ->
          B.pexp_fun ~loc Nolabel None (B.pvar ~loc (mapper_of v)) acc)
        params
        [%expr fun __x -> [%e retype_body td]]
    in
    B.value_binding ~loc
      ~pat:
        (B.ppat_constraint ~loc
           (B.pvar ~loc (map_name n))
           (B.ptyp_poly ~loc
              (List.map (fun v -> { txt = v; loc }) (params @ outs))
              fn_ty))
      ~expr:body
  in
  [
    B.pstr_include ~loc
      (B.include_infos ~loc
         (B.pmod_structure ~loc
            [
              [%stri [@@@ocaml.warning "-26-27-39"]];
              B.pstr_value ~loc Recursive (List.map binding tds);
            ]));
  ]

let () =
  Deriving.add "map"
    ~str_type_decl:(Deriving.Generator.V2.make_noarg generate_map)
  |> Deriving.ignore

let () =
  Deriving.add "children"
    ~str_type_decl:(Deriving.Generator.V2.make_noarg generate)
  |> Deriving.ignore

(* [@@deriving make]: smart constructors for the annotated sorts. For each
   type N in the group marked [@make "M"], whose definition is
   [Annotated.t(T('a), 'a)] for a variant T in the group, it generates a
   module M with one function per constructor C of T,

     c : (~ann: A.t=?, args...) => N(A.t)

   named C in snake case (with a trailing _ when that is a keyword), taking
   [()] when C has no arguments. They are generated inside

     module Constructors = (A: {type t; let default: unit => t}) => ...

   so a missing ~ann is A.default(). As with the other derivers here, every
   constructor is annotated with its type, so constructor names shared
   between sorts resolve to the right one. *)

let make_module =
  Attribute.declare "make" Attribute.Context.type_declaration
    Ast_pattern.(single_expr_payload (estring __))
    (fun name -> name)

let keywords =
  [
    "and";
    "as";
    "assert";
    "begin";
    "class";
    "constraint";
    "do";
    "done";
    "downto";
    "else";
    "end";
    "exception";
    "external";
    "false";
    "for";
    "fun";
    "function";
    "functor";
    "if";
    "in";
    "include";
    "inherit";
    "initializer";
    "lazy";
    "let";
    "match";
    "method";
    "module";
    "mutable";
    "new";
    "nonrec";
    "object";
    "of";
    "open";
    "or";
    "private";
    "rec";
    "sig";
    "struct";
    "then";
    "to";
    "true";
    "try";
    "type";
    "val";
    "virtual";
    "when";
    "while";
    "with";
    "switch";
  ]

let snake_case name =
  let is_upper c = Char.uppercase_ascii c = c && Char.lowercase_ascii c <> c in
  let n = String.length name in
  let b = Buffer.create (n + 4) in
  String.iteri
    (fun i c ->
      if
        i > 0 && is_upper c
        && ((not (is_upper name.[i - 1]))
           || (i + 1 < n && not (is_upper name.[i + 1])))
      then Buffer.add_char b '_';
      Buffer.add_char b (Char.lowercase_ascii c))
    name;
  let s = Buffer.contents b in
  if List.mem s keywords then s ^ "_" else s

(* The variant T in [Annotated.t(T('a), 'a)]. *)
let annotated_term ~loc td =
  match td.ptype_manifest with
  | Some
      {
        ptyp_desc =
          Ptyp_constr
            ( { txt = Ldot (Lident "Annotated", "t"); _ },
              [
                { ptyp_desc = Ptyp_constr ({ txt = Lident term; _ }, _); _ }; _;
              ] );
        _;
      } ->
      term
  | _ ->
      Location.raise_errorf ~loc
        "ppx_children: [@make] needs a type defined as Annotated.t(T('a), 'a)"

let generate_make ~ctxt (_rec_flag, tds) =
  let loc = Expansion_context.Deriver.derived_item_loc ctxt in
  let annotated name =
    B.ptyp_constr ~loc { txt = Lident name; loc }
      [ B.ptyp_constr ~loc { txt = Ldot (Lident "A", "t"); loc } [] ]
  in
  let sort td =
    Option.map
      (fun module_name ->
        let node = td.ptype_name.txt in
        let term = annotated_term ~loc:td.ptype_loc td in
        let cds =
          match List.find_opt (fun td -> td.ptype_name.txt = term) tds with
          | Some { ptype_kind = Ptype_variant cds; _ } -> cds
          | _ ->
              Location.raise_errorf ~loc:td.ptype_loc
                "ppx_children: [@make] needs %s to be a variant in the group"
                term
        in
        let constructor cd =
          let loc = cd.pcd_loc in
          let tes = constructor_args ~loc cd in
          let vars = fresh_vars ~loc "__a" tes in
          let term_expr =
            B.pexp_constraint ~loc
              (B.pexp_construct ~loc
                 { txt = Lident cd.pcd_name.txt; loc }
                 (match vars with
                 | [] -> None
                 | [ (_, _, e) ] -> Some e
                 | vars ->
                     Some
                       (B.pexp_tuple ~loc (List.map (fun (_, _, e) -> e) vars))))
              (annotated term)
          in
          let body =
            B.pexp_constraint ~loc
              [%expr
                {
                  Annotated.term = [%e term_expr];
                  annotation =
                    (match ann with Some a -> a | None -> A.default ());
                }]
              (annotated node)
          in
          let params =
            match vars with
            | [] -> [ B.punit ~loc ]
            | vars -> List.map (fun (_, p, _) -> p) vars
          in
          let fn =
            List.fold_right
              (fun p acc -> B.pexp_fun ~loc Nolabel None p acc)
              params body
          in
          [%stri
            let [%p B.pvar ~loc (snake_case cd.pcd_name.txt)] =
             fun ?ann -> [%e fn]]
        in
        B.pstr_module ~loc
          (B.module_binding ~loc
             ~name:{ txt = Some module_name; loc }
             ~expr:(B.pmod_structure ~loc (List.map constructor cds))))
      (Attribute.get make_module td)
  in
  match List.filter_map sort tds with
  | [] -> []
  | modules ->
      [
        [%stri
          module Constructors (A : sig
            type t

            val default : unit -> t
          end) =
            [%m
            B.pmod_structure ~loc modules]];
      ]

let () =
  Deriving.add "make"
    ~str_type_decl:(Deriving.Generator.V2.make_noarg generate_make)
  |> Deriving.ignore

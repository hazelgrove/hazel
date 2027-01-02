open Haz3lcore;
open Example;
open ExplainThisForm;

let option_ex = {
  sub_id: TypAbsTyp1,
  term:
    mk_example(
      "type Opt =\n abs a ->\n + Nothing + Just(a) in \n let x : Opt(Int) = Just(1) in x",
    ),
  message: "`Opt` is a type function: `Opt(Int)` is the type `+ Nothing + Just(Int)`. The alias could equally be written `type Opt(a) = + Nothing + Just(a)`.",
};

let curried_ex = {
  sub_id: TypAbsTyp2,
  term:
    mk_example(
      "type Res =\n abs e -> abs o ->\n + Err(e) + Ok(o) in \n type StrRes = Res(String) in \n let r : StrRes(Int) = Ok(1) in r",
    ),
  message: "Nested type functions take their arguments one at a time, so `Res(String)` is itself a type function, which `StrRes(Int)` applies to `Int`.",
};

/* `abs a -> t`, `abs a, b -> t`: a type-level function. Not a
   proper type (its kind is an arrow), so it is used by applying it to
   type arguments, `T(Int)`, never as the type of a value. */
let typabs_typ =
    (~binders: list((string, Id.t)), ~tbody_id: Id.t, ~kind: string): form => {
  let tpat_ids = List.map(~f=snd, binders);
  let n = List.length(tpat_ids);
  let (binder_seg, binder_pieces) = tpat_list("a", n);
  let typ_body = typ("ty");
  {
    id: TypAbsTyp,
    syntactic_form: [
      mk_typabs([[space()] @ binder_seg @ [space()]]),
      space(),
      typ_body,
    ],
    colorings:
      zip_colorings(binder_pieces, tpat_ids)
      @ [(Piece.id(typ_body), tbody_id)],
    expandable_id: None,
    explanation:
      Printf.sprintf(
        "A type function (kind `%s`) mapping %s to [*body*](%s). Apply it to %s to get the result; unlike `poly`, it is not the type of a value.",
        kind,
        named_links(binders),
        Id.to_string(tbody_id),
        n == 1 ? "a type argument" : Printf.sprintf("%d type arguments", n),
      ),
    examples: [option_ex, curried_ex],
  };
};

let typabs =
    (~binders: list((string, Id.t)), ~tbody_id: Id.t, ~kind: string): group =>
  singleton(typabs_typ(~binders, ~tbody_id, ~kind));

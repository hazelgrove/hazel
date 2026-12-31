open Haz3lcore;
open Example;
open ExplainThisForm;

let option_ex = {
  sub_id: TypParamAp1,
  term: mk_example("let x : Option(Int) =\n Some(5) in x"),
  message: "`Option` is a parameterized type; `Option(Int)` is the type `+ None + Some(Int)`.",
};

let either_ex = {
  sub_id: TypParamAp2,
  term: mk_example("let x : Either(Int, Bool) =\n R(true) in x"),
  message: "`Either` takes two type arguments at once; `Either(Int, Bool)` is the type `+ L(Int) + R(Bool)`.",
};

/* `T(X)`, `T(X1, X2)`: applying a type function (typically a
   parameterized alias) to type arguments. */
let typ_param_ap = (~callee_id: Id.t, ~arg_ids: list(Id.t)): form => {
  let n = List.length(arg_ids);
  let callee = typ("T");
  let (args_seg, arg_pieces) = typ_list("X", n);
  {
    id: TypParamApTyp,
    syntactic_form: [callee, mk_ap_typ([args_seg])],
    colorings:
      [(Piece.id(callee), callee_id)] @ zip_colorings(arg_pieces, arg_ids),
    expandable_id: None,
    explanation:
      Printf.sprintf(
        "Applies the [*type function*](%s) to %s%s.",
        Id.to_string(callee_id),
        n == 1 ? "the " : "",
        links("type argument", arg_ids),
      ),
    examples: n == 1 ? [option_ex] : [either_ex],
  };
};

let typ_param_aps = (~callee_id: Id.t, ~arg_ids: list(Id.t)): group =>
  singleton(typ_param_ap(~callee_id, ~arg_ids));

let deferred_ex = {
  sub_id: DeferredTypParamAp,
  term:
    mk_example(
      "type Result(err, ok) =\n + Error(err) + Ok(ok) in \n type StringResult =\n Result(String, _) in \n let r : StringResult(Int) =\n Ok(1) in r",
    ),
  message: "`Result(String, _)` supplies `String` and defers the second argument, so `StringResult` is a type function and `StringResult(Int)` is `Result(String, Int)`.",
};

/* `T(X, _)`, `T(_, X, _)`: a type application with deferred argument
   slots, itself a type function of those slots. [slots] pairs each
   argument's id with whether it is deferred. */
let deferred_typ_param_ap =
    (~callee_id: Id.t, ~slots: list((Id.t, bool)), ~kind: string): form => {
  let n_slots = List.length(slots);
  let (supplied, deferred) = List.partition_tf(slots, ~f=((_, d)) => !d);
  let n_supplied = List.length(supplied);
  let n_deferred = List.length(deferred);
  /* Placeholders: `_` for a deferred slot, `X` (or `X1`, `X2`, … for
     several) for a supplied one. */
  let (_, rev_pieces) =
    List.fold(slots, ~init=(1, []), ~f=((next, pieces), (id, is_deferred)) =>
      if (is_deferred) {
        (next, [(typ("_"), id), ...pieces]);
      } else {
        let name = n_supplied == 1 ? "X" : Printf.sprintf("X%d", next);
        (next + 1, [(typ(name), id), ...pieces]);
      }
    );
  let pieces = List.rev(rev_pieces);
  let args_seg =
    pieces
    |> List.mapi(~f=(i, (p, _)) =>
         i == 0 ? [p] : [comma_typ(), space(), p]
       )
    |> List.concat;
  let callee = typ("T");
  /* Each argument is named by its position: `type argument 2`. */
  let position_links = (subset: list((Id.t, bool))) =>
    named_links(
      List.map(subset, ~f=((id, _)) =>
        switch (
          List.findi(slots, ~f=(_, (slot_id, _)) => Id.equal(slot_id, id))
        ) {
        | Some((i, _)) when n_slots > 1 => (
            Printf.sprintf("type argument %d", i + 1),
            id,
          )
        | Some(_)
        | None => ("type argument", id)
        }
      ),
    );
  let the = n_slots == 1 ? "the " : "";
  {
    id: DeferredTypParamApTyp,
    syntactic_form: [callee, mk_ap_typ([args_seg])],
    colorings:
      [(Piece.id(callee), callee_id)]
      @ List.map(pieces, ~f=((p, id)) => (Piece.id(p), id)),
    expandable_id: None,
    explanation:
      Printf.sprintf(
        "%s The result is a type function (kind `%s`) of the deferred %s.",
        n_supplied == 0
          ? Printf.sprintf(
              "Defers %s%s of the [*type function*](%s).",
              the,
              position_links(deferred),
              Id.to_string(callee_id),
            )
          : Printf.sprintf(
              "Applies the [*type function*](%s) to %s, deferring %s.",
              Id.to_string(callee_id),
              position_links(supplied),
              position_links(deferred),
            ),
        kind,
        n_deferred == 1 ? "argument" : "arguments",
      ),
    examples: [deferred_ex],
  };
};

let deferred_typ_param_aps =
    (~callee_id: Id.t, ~slots: list((Id.t, bool)), ~kind: string): group =>
  singleton(deferred_typ_param_ap(~callee_id, ~slots, ~kind));

/* `_` in an argument slot of a type application. */
let deferral_typ: form = {
  id: DeferralTyp,
  syntactic_form: [typ("_")],
  colorings: [],
  expandable_id: None,
  explanation: "Defers this type argument: the application is a type function that takes it later.",
  examples: [deferred_ex],
};

let deferral_typs: group = singleton(deferral_typ);

/* The comma-separated argument list `X1, X2` of `T(X1, X2)`. */
let typ_args = (~arg_ids: list(Id.t)): form => {
  let n = List.length(arg_ids);
  let (args_seg, arg_pieces) = typ_list("X", n);
  {
    id: TypArgsTyp,
    syntactic_form: args_seg,
    colorings: zip_colorings(arg_pieces, arg_ids),
    expandable_id: None,
    explanation:
      Printf.sprintf(
        "Supplies %s together as %d type arguments.",
        links("argument", arg_ids),
        n,
      ),
    examples: [either_ex],
  };
};

let typ_argss = (~arg_ids: list(Id.t)): group =>
  singleton(typ_args(~arg_ids));

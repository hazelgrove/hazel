open Util;
open Language;

/* Codec for converting between Yojson and Hazel expressions of the
   built-in JSON ADT type defined in BuiltinsADT
   (Assoc | Bool | Float | Int | List | String | Null) */
module JsonADT = {
  module Fresh = Language.IdTagged.FreshGrammar;

  /* Both keys and values use Hazel's newline spelling. Quote backslashes
     first so a literal backslash followed by n survives a round trip. */
  let encode =
    Staged.unstage(
      String.Escaping.escape_gen_exn(
        ~escapeworthy_map=[('\n', 'n')],
        ~escape_char='\\',
      ),
    );
  let decode = s => {
    let len = String.length(s);
    let buf = Stdlib.Buffer.create(len);
    let rec copy = i =>
      if (i < len) {
        if (Char.equal(s.[i], '\\')
            && i
            + 1 < len
            && (Char.equal(s.[i + 1], '\\') || Char.equal(s.[i + 1], 'n'))) {
          Stdlib.Buffer.add_char(
            buf,
            Char.equal(s.[i + 1], 'n') ? '\n' : '\\',
          );
          copy(i + 2);
        } else {
          Stdlib.Buffer.add_char(buf, s.[i]);
          copy(i + 1);
        };
      };
    copy(0);
    Stdlib.Buffer.contents(buf);
  };

  /* A handler can return these values or match on them. Give each
     constructor its applied type, just as elaboration would. */
  let ctr = {
    let annotation = BuiltinsUtil.constructor_type(BuiltinsADT.JSON.t);
    name => Fresh.Exp.constructor(name, Some(annotation(name)));
  };

  let ap_ctr = (name: string, arg: Language.Exp.t): Language.Exp.t =>
    Fresh.Exp.ap(Forward, ctr(name), arg);

  /* Convert Yojson to a Hazel expression of the JSON ADT type */
  let rec convert =
          (~encode, json: Yojson.Safe.t): result(Language.Exp.t, string) =>
    switch (json) {
    | `Null => Ok(ctr("Null"))
    | `Bool(b) => Ok(ap_ctr("Bool", Fresh.Exp.bool(b)))
    | `Int(i) => Ok(ap_ctr("Int", Fresh.Exp.big_int(Bigint.of_int(i))))
    | `Float(f) => Ok(ap_ctr("Float", Fresh.Exp.float(f)))
    | `String(s) => Ok(ap_ctr("String", Fresh.Exp.string(encode(s))))
    | `List(elements) =>
      elements
      |> List.map(~f=convert(~encode))
      |> Result.all
      |> Result.map(~f=exps =>
           ap_ctr(
             "List",
             Fresh.Exp.list_lit(~ty=Fresh.Typ.unknown(Internal), exps),
           )
         )
    | `Assoc(pairs) =>
      pairs
      |> List.map(~f=((key, value)) =>
           convert(~encode, value)
           |> Result.map(~f=v_exp =>
                Fresh.Exp.tuple([Fresh.Exp.string(encode(key)), v_exp])
              )
         )
      |> Result.all
      |> Result.map(~f=pair_exps =>
           ap_ctr(
             "Assoc",
             Fresh.Exp.list_lit(~ty=Fresh.Typ.unknown(Internal), pair_exps),
           )
         )
    | `Intlit(_) => Error("Intlit not supported in JsonADT")
    | `Tuple(_) => Error("Tuple not supported in JsonADT")
    | `Variant(_) => Error("Variant not supported in JsonADT")
    };

  /* For source literals, quote escapes. Runtime strings such as a
     KeyboardEvent.key have already been read and need no quoting. */
  let yojson_to_exp = convert(~encode);
  let yojson_to_value = convert(~encode=Fn.id);
  let data = DHExp.strip_value_layers(~casts=false);

  let cls_name = (exp: Language.Exp.t): string =>
    Exp.show_cls(Exp.cls_of_term(Exp.term_of(exp)));

  /* Convert a Hazel expression of the JSON ADT type back to Yojson */
  let rec exp_to_yojson =
          (exp: Language.Exp.t): result(Yojson.Safe.t, string) => {
    let exp = data(exp);
    switch (Exp.term_of(exp)) {
    | Constructor("Null", _) => Ok(`Null)
    | Ap(_, fn_exp, arg) =>
      let fn_exp = data(fn_exp);
      let arg = data(arg);
      switch (Exp.term_of(fn_exp)) {
      | Constructor("Bool", _) =>
        switch (Exp.term_of(arg)) {
        | Atom(Bool(b)) => Ok(`Bool(b))
        | _ => Error("JsonADT: Bool expects a boolean literal")
        }
      | Constructor("Int", _) =>
        switch (Exp.term_of(arg)) {
        | Atom(Int(i)) =>
          switch (Bigint.to_int(i)) {
          | Some(n) => Ok(`Int(n))
          | None => Error("JsonADT: integer too large")
          }
        | UnOp(
            Int(Minus) | Float(Minus) | SInt(Minus) | Nat(Minus),
            neg_arg,
          ) =>
          let neg_arg = data(neg_arg);
          switch (Exp.term_of(neg_arg)) {
          | Atom(Int(i)) =>
            switch (Bigint.to_int(i)) {
            | Some(n) => Ok(`Int(- n))
            | None => Error("JsonADT: integer too large")
            }
          | _ => Error("JsonADT: Int expects an integer literal")
          };
        | _ => Error("JsonADT: Int expects an integer literal")
        }
      | Constructor("Float", _) =>
        switch (Exp.term_of(arg)) {
        | Atom(Float(f)) => Ok(`Float(f))
        /* Negated, as Int reads it: before evaluation, -2.5 is a minus
           applied to 2.5. */
        | UnOp(Int(Minus) | Float(Minus), neg_arg) =>
          let neg_arg = data(neg_arg);
          switch (Exp.term_of(neg_arg)) {
          | Atom(Float(f)) => Ok(`Float(-. f))
          /* Only a float literal is one: every other form of term, including
             any added later, is refused by name. */
          | _ =>
            Error(
              "JsonADT: Float expects float literal, got: "
              ++ cls_name(neg_arg),
            )
          };
        /* Only a float literal or its negation can supply this payload. */
        | _ =>
          Error(
            "JsonADT: Float expects float literal, got: " ++ cls_name(arg),
          )
        }
      | Constructor("String", _) =>
        switch (Exp.term_of(arg)) {
        | Atom(String(s)) => Ok(`String(decode(s)))
        | _ => Error("JsonADT: String expects a string literal")
        }
      | Constructor("List", _) =>
        switch (Exp.term_of(arg)) {
        | ListLit((elements, _)) =>
          elements
          |> List.map(~f=exp_to_yojson)
          |> Result.all
          |> Result.map(~f=json_elems => `List(json_elems))
        | _ => Error("JsonADT: List expects a list literal")
        }
      | Constructor("Assoc", _) =>
        switch (Exp.term_of(arg)) {
        | ListLit((elements, _)) =>
          elements
          |> List.map(~f=convert_assoc_pair)
          |> Result.all
          |> Result.map(~f=pairs => `Assoc(pairs))
        | _ => Error("JsonADT: Assoc expects a list literal")
        }
      | _ =>
        Error("JsonADT: unrecognized JSON constructor: " ++ cls_name(fn_exp))
      };
    | _ => Error("JsonADT: unrecognized JSON expression: " ++ cls_name(exp))
    };
  }
  and convert_assoc_pair =
      (pair_exp: Language.Exp.t): result((string, Yojson.Safe.t), string) => {
    let pair_exp = data(pair_exp);
    switch (Exp.term_of(pair_exp)) {
    | Tuple([Unlabeled(key_exp), Unlabeled(val_exp)]) =>
      let key_exp = data(key_exp);
      switch (Exp.term_of(key_exp)) {
      /* Unescaped as a String value is, so one literal is one string. */
      | Atom(String(k)) =>
        switch (exp_to_yojson(val_exp)) {
        | Ok(v) => Ok((decode(k), v))
        | Error(_) as e => e
        }
      | _ => Error("JsonADT: Assoc key must be a string literal")
      };
    | _ => Error("JsonADT: Assoc expects (String, JSON) pairs")
    };
  };
};

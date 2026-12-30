/* A livelit with the members a definition can change spliced in. */
let def =
    (
      ~name="dbl",
      ~types="type Model = Int; type Action = Int; type Expansion = Int;",
      ~init="let init = Pure(1);",
      ~update="let update = fun m -> fun a -> Pure(m + a);",
      ~view="let view = fun m -> Pure(Text(\"n\"));",
      ~expand="let expand = fun m -> m * 2",
      body,
    ) =>
  "let ^"
  ++ name
  ++ " = { "
  ++ types
  ++ " "
  ++ init
  ++ " "
  ++ update
  ++ " "
  ++ view
  ++ " "
  ++ expand
  ++ " } in "
  ++ body;

type edit = {
  src: string,
  name: string,
  old_literal: int,
  new_literal: int,
  before: string,
  after: string,
  has_stable: bool,
};

/* Only expand has a literal in the hundreds. The two ranges guarantee
   that changing it leaves every model and the unrelated definition alone.
   Calculate both answers from the draw, independently of evaluation. */
let edits = (st): edit => {
  let name = QCheck.Gen.oneof_list(["dbl", "scale", "advance"], st);
  let old_literal = QCheck.Gen.int_range(100, 199, st);
  let new_literal = QCheck.Gen.int_range(200, 299, st);
  let multiply = QCheck.Gen.bool(st);
  let op = multiply ? "*" : "+";
  let expand =
    Printf.sprintf("let expand = fun m -> m %s %d", op, old_literal);
  let value = (model, n) => multiply ? model * n : model + n;
  let use = model => Printf.sprintf("^%s(%d)", name, model);
  let model = QCheck.Gen.int_range(2, 20, st);
  let call = use(model);
  let (src, answer, has_stable) =
    switch (
      QCheck.Gen.oneof_list([`Root, `Twice, `Downstream, `Shadowed], st)
    ) {
    | `Root => (def(~name, ~expand, call), value(model), false)
    | `Twice =>
      let other = model + 1;
      (
        def(~name, ~expand, call ++ " + " ++ use(other)),
        (n => value(model, n) + value(other, n)),
        false,
      );
    | `Shadowed =>
      /* Both uses read the same spelling and model. Only the first reads
         the edited definition. The inner expansion doubles a model <= 20,
         so a radix above 40 separates the answers. Keep it outside both
         literal ranges so editing expand cannot also rewrite the body. */
      let radix = 1000;
      let inner =
        def(~name, Printf.sprintf("outside * %d + %s", radix, call));
      let body = "let outside = " ++ call ++ " in " ++ inner;
      (
        def(~name, ~expand, body),
        (n => value(model, n) * radix + model * 2),
        false,
      );
    | `Downstream =>
      let body =
        "let used = " ++ call ++ " in let next = used + 1 in next + stable";
      (
        "let stable = 47 + 1 in " ++ def(~name, ~expand, body),
        (n => value(model, n) + 1 + (47 + 1)),
        true,
      );
    };
  {
    src,
    name,
    old_literal,
    new_literal,
    before: Int.to_string(answer(old_literal)),
    after: Int.to_string(answer(new_literal)),
    has_stable,
  };
};

let among = programs =>
  QCheck.Gen.(
    oneof_weighted([(19, programs), (1, map(edit => edit.src, edits))])
  );

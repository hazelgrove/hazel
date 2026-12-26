/* `abs a, b -> body`, a type function, one (name, id) per binder; [kind]
   is its kind as written for the explanation. */
let typabs:
  (
    ~binders: list((string, Haz3lcore.Id.t)),
    ~tbody_id: Haz3lcore.Id.t,
    ~kind: string
  ) =>
  ExplainThisForm.group;

[@deriving (show({with_path: false}), sexp, yojson)]
type t =
  | Written(Info.t)
  | Internal(InternalTyping.info);

let written: t => option(Info.t) =
  fun
  | Written(info) => Some(info)
  | Internal(_) => None;

type info = t;

module Map = {
  type t =
    | Statics(Statics.Map.t)
    | Internal(InternalTyping.t);

  let empty = Statics(Id.Map.empty);

  let lookup = (id: Id.t, m: t): option(info) =>
    switch (m) {
    | Statics(m) =>
      Statics.Map.lookup(id, m) |> Option.map(~f=(i): info => Written(i))
    | Internal(m) =>
      Id.Map.find_opt(id, m) |> Option.map(~f=(i): info => Internal(i))
    };

  let same = (m1: t, m2: t): bool =>
    switch (m1, m2) {
    | (Statics(m1), Statics(m2)) => phys_equal(m1, m2)
    | (Internal(m1), Internal(m2)) => phys_equal(m1, m2)
    | (Statics(_), Internal(_))
    | (Internal(_), Statics(_)) => false
    };
};

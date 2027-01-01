let offset = "\x9d\x4b\xe7\x31\x58\xc3\x0f\xa5\x6e\x92\x1d\xf7\x83\x2a\xb9\x47";

let of_id = (id: Id.t): Id.t =>
  Uuidm.to_binary_string(id)
  |> String.mapi(~f=(i, c) =>
       Stdlib.Char.chr((Char.to_int(c) + Char.to_int(offset.[i])) land 255)
     )
  |> Uuidm.of_binary_string
  |> Option.value_exn;

let sourced = (id: Id.t, term: 'a): IdTagged.t('a) =>
  IdTagged.mk_internal([of_id(id)], term);

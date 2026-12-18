let of_id = (id: Id.t): Id.t => Id.derive(~salt="type source", id);

let sourced = (id: Id.t, term: 'a): IdTagged.t('a) =>
  IdTagged.mk_internal([of_id(id)], term);

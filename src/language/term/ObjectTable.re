type t('k, 'a) = Util.IdentityTable.t('k, 'a);
let create = Util.IdentityTable.create;
let find = Util.IdentityTable.find_opt;
let set = Util.IdentityTable.replace;
let find_or_add = (table, key, compute) =>
  Util.IdentityTable.find_or_add(table, key, ~compute);

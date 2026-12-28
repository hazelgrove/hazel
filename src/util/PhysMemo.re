type t('key, 'result) = IdentityTable.t('key, 'result);
let create = IdentityTable.create;
let clear = IdentityTable.clear;
let find_or_add = IdentityTable.find_or_add;

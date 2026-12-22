/* a one-entry memo: the last key and its value. [get] returns the value
   while [same(last key, key)] holds, else computes and keeps a new one */
type t('k, 'v);
let mk: unit => t('k, 'v);
let get: (~same: ('k, 'k) => bool=?, t('k, 'v), 'k, unit => 'v) => 'v;

let extra = [
  match(regexp("^[a-z][A-Za-z0-9_']*$")),
  match(regexp(".*\\)::$")),
  match(regexp("free")),
];
let predicates = [
  is_comment, is_bool, is_undefined, is_wild, is_keyword, is_typ_keyword,
  is_potential_operand, is_potential_operator, begins_with_potential_operator,
  match(int_regexp), float_shape, is_livelit, unicode_match(var_regexp), unicode_match(unqualified_var_regexp),
  is_ctr, is_base_typ, is_int, is_float, is_var, is_unqualified_var,
] @ extra;

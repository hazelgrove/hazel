let builtin_printer_settings: ExpToSegment.Settings.t;
let builtin_typ: Language.BuiltinsUtil.builtin => Language.Typ.t;
let typ_to_string: Language.Typ.t => string;
let builtin_signature_line: Language.BuiltinsUtil.builtin => string;
let compare_builtin:
  (Language.BuiltinsUtil.builtin, Language.BuiltinsUtil.builtin) => int;
let builtin_value_signatures: unit => string;

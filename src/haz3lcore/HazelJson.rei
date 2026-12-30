module JsonADT: {
  module Fresh = Language.IdTagged.FreshGrammar;
  let ctr: string => Language.Exp.t;
  let ap_ctr: (string, Language.Exp.t) => Language.Exp.t;
  let yojson_to_exp: Yojson.Safe.t => Core.result(Language.Exp.t, string);
  let yojson_to_value: Yojson.Safe.t => Core.result(Language.Exp.t, string);
  let cls_name: Language.Exp.t => string;
  let exp_to_yojson: Language.Exp.t => Core.result(Yojson.Safe.t, string);
  let convert_assoc_pair:
    Language.Exp.t => Core.result((string, Yojson.Safe.t), string);
};

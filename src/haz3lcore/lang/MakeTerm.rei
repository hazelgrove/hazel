[@deriving (show({with_path: false}), sexp, yojson)]
type head =
  | F(Form.t)
  | ProjWrap
  | Sec;
let head: Piece.t => head;
let is_empty_tuple_form: Form.t => bool;
[@deriving (show({with_path: false}), sexp, yojson)]
type tile = (Language.Id.t, (head, list(Language.Any.t)));
[@deriving (show({with_path: false}), sexp, yojson)]
type tiles = Util.Aba.t(tile, Language.Any.t);
[@deriving (show({with_path: false}), sexp, yojson)]
type unsorted =
  | Op(tiles)
  | Pre(tiles, Language.Any.t)
  | Post(Language.Any.t, tiles)
  | Bin(Language.Any.t, tiles, Language.Any.t);
type t = {
  term: Language.Exp.t,
  terms: TermMap.t,
  term_data: TermData.t,
  projectors: Language.Id.Map.t(Piece.projector),
  projector_list: list(Language.Id.t),
};
let is_nary:
  (Language.Any.t => option('sort), Form.t => bool, tiles) =>
  option(list('sort));
let is_comma_form: Form.t => bool;
let is_plus_form: Form.t => bool;
let is_semi_form: Form.t => bool;
let is_tuple_exp: tiles => option(list(Language.TermBase.Exp.t));
let is_tuple_pat: tiles => option(list(Language.TermBase.Pat.t));
let is_tuple_typ: tiles => option(list(Language.TermBase.Typ.t));
let is_tuple_drv_exp: tiles => option(list(Language.DrvTermBase.Exp.t));
let is_typ_bsum: tiles => option(list(Language.TermBase.Typ.t));
let is_mod_seq: tiles => option(list(Language.TermBase.Mod.t));
let is_sig_seq: tiles => option(list(Language.TermBase.Sig.t));
let flatten_mod: Language.TermBase.Mod.t => list(Language.TermBase.Mod.t);
let flatten_sig: Language.TermBase.Sig.t => list(Language.TermBase.Sig.t);
let is_rules: tiles => option(Util.Aba.t(Language.Pat.t, Language.Exp.t));
let is_drv_rules:
  tiles => option(Util.Aba.t(Language.Drv.Pat.t, Language.Drv.Exp.t));
let ids_of_tiles: tiles => list(Language.Id.t);
let ids: unsorted => list(Language.Id.t);
let kids_of_tile: tile => list(Language.Any.t);
let kids_of_tiles: tiles => list(Language.Any.t);
let kids_of_unsorted: unsorted => list(Language.Any.t);
let map: ref(TermMap.t);
let term_data: ref(TermData.t);
let record_term_data: (Language.Sort.t, Segment.t, Skel.t) => unit;
let projectors: ref(Language.Id.Map.t(Piece.projector));
let projector_list: ref(list(Language.Id.t));
let secondary_map: ref(Segment.SecondaryCollection.secondary_map);
let get_secondary:
  list(Language.Id.t) => Language.IdTagged.IdTag.secondary_runs;
let shard_masks:
  ref(Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask));
let get_incomplete:
  list(Language.Id.t) => Language.IdTagged.IdTag.incomplete_tiles;
let pending_lexeme: ref(option(string));
let set_lexeme: Language.Token.t => unit;
let take_lexeme: unit => option(string);
let return:
  (
    Language.IdTagged.t('a) => Language.Any.t,
    ~lexeme: option(string)=?,
    list(Id.t),
    'a
  ) =>
  Language.IdTagged.t('a);
let adopted_ids: ref(list(Language.Id.t));
let log_projector: Base.projector => unit;
let to_variant_secondary:
  Language.IdTagged.IdTag.secondary_runs =>
  Language.ConstructorMap.secondary_runs;
let parse_sum_term:
  Language.Typ.t => Language.ConstructorMap.variant(Language.Typ.t);
let op_lexeme: Form.t => option(Language.Token.t);
let is_hole_label: string => bool;
let is_exp_only_head: (~host: Language.Sort.t, head) => bool;
let root_heads: unsorted => list(head);
let all_exp_only: (~host: Language.Sort.t, unsorted) => bool;
let is_ctr_headed: Language.Any.t => bool;
let is_exp_kid: Language.Any.t => bool;
let is_pat_kid: Language.Any.t => bool;
let go_s: (Language.Sort.t, Skel.t, Segment.t) => Language.Any.t;
let drv_exp: unsorted => Language.DrvGrammar.exp_t(Language.IdTagged.IdTag.t);
let drv_exp_term: unsorted => (Language.Drv.Exp.term, list(Language.Id.t));
let drv_pat: unsorted => Language.DrvGrammar.pat_t(Language.IdTagged.IdTag.t);
let drv_pat_term: unsorted => (Language.Drv.Pat.term, list(Language.Id.t));
let drv_typ: unsorted => Language.DrvGrammar.typ_t(Language.IdTagged.IdTag.t);
let drv_typ_term: unsorted => (Language.Drv.Typ.term, list(Language.Id.t));
let drv_tpat:
  unsorted => Language.DrvGrammar.tpat_t(Language.IdTagged.IdTag.t);
let drv_tpat_term: unsorted => (Language.Drv.TPat.term, list(Language.Id.t));
let exp: unsorted => Language.Grammar.exp_t(Language.IdTagged.IdTag.t);
let exp_term: unsorted => (Language.Exp.term, list(Language.Id.t));
let pat: unsorted => Language.Grammar.pat_t(Language.IdTagged.IdTag.t);
let pat_term: unsorted => (Language.Pat.term, list(Language.Id.t));
let typ: unsorted => Language.Grammar.typ_t(Language.IdTagged.IdTag.t);
let typ_term: unsorted => (Language.Typ.term, list(Language.Id.t));
let tpat: unsorted => Language.Grammar.tpat_t(Language.IdTagged.IdTag.t);
let tpat_term: unsorted => Language.TPat.term;
let mod_: unsorted => Language.Grammar.mod_t(Language.IdTagged.IdTag.t);
let mod_term: unsorted => Language.TermBase.Mod.term;
let sig_: unsorted => Language.Grammar.sig_t(Language.IdTagged.IdTag.t);
let sig_term: unsorted => Language.TermBase.Sig.term;
let mpat: unsorted => Language.Grammar.mpat_t(Language.IdTagged.IdTag.t);
let mpat_term: unsorted => Language.TermBase.MPat.term;
let rul: unsorted => Language.Rul.t;
let unsorted: (Language.Sort.t, Skel.t, Segment.t) => unsorted;
let consolidate_adopted: unit => unit;
let go_impl:
  (
    ~masks: Language.Id.Map.t(Language.IdTagged.IdTag.incomplete_mask)=?,
    Segment.t
  ) =>
  t;
let go: Core.Memo.fn(Segment.t, t);
let for_projection:
  Core.Memo.fn(
    Segment.t,
    option(Language.Grammar.any_t(Language.IdTagged.IdTag.t)),
  );
[@deriving (show({with_path: false}), sexp, yojson)]
type completion_snapshot = {
  source: Segment.t,
  completed: Segment.t,
};
let semantic_source: Zipper.t => Segment.t;
let of_semantic_source: Core.Memo.fn(Segment.t, (t, completion_snapshot));
let from_zip_for_sem_with_completion:
  (Zipper.t, ~root: Language.Sort.t) => (t, completion_snapshot);
let from_zip_for_sem: (Zipper.t, ~root: Language.Sort.t) => t;

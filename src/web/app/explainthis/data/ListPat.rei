let listlit_pat_form: list(Haz3lcore.Piece.t);
let listlit_pat: (~n: int) => ExplainThisForm.form;
let listnil_pat: ExplainThisForm.form;
let pat_hd: Haz3lcore.Piece.t;
let cons_base_pat_coloring_ids:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let cons_base_pat_id: ExplainThisForm.form_id;
let cons_base_pat_form: list(Haz3lcore.Piece.t);
let cons_base_pat_explanation:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) => string;
let cons_base_pat:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let pat_fst: Haz3lcore.Piece.t;
let pat_snd: Haz3lcore.Piece.t;
let pat_tl: Haz3lcore.Piece.t;
let cons2_pat_coloring_ids:
  (~fst_id: Haz3lcore.Id.t, ~snd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let cons2_pat_id: ExplainThisForm.form_id;
let cons2_pat_c: Haz3lcore.Piece.t;
let cons2_pat_form: list(Haz3lcore.Piece.t);
let cons2_pat:
  (~fst_id: Haz3lcore.Id.t, ~snd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) =>
  ExplainThisForm.form;
let listlit: (~n: int) => ExplainThisForm.group;
let listnil: ExplainThisForm.group;
let cons:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let cons2:
  (
    ~fst_id: Haz3lcore.Id.t,
    ~snd_id: Haz3lcore.Id.t,
    ~tl_id: Haz3lcore.Id.t,
    ~hd_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;

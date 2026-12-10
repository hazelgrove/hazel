let cons_base_pat_coloring_ids:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let cons_base_pat_explanation:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) => string;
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

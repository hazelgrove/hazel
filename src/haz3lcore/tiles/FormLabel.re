include Language.FormLabel;

/* Between two consecutive present shards, the keywords their child owes. */
let between = (label: t, l, r) =>
  r <= l + 1 ? [] : List.filteri(label, ~f=(i, _) => l < i && i < r);

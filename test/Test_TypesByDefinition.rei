let tests: (string, list(Alcotest.test_case(unit)));
let walk_counter: unit => (Language.Statics.cache => unit, unit => int);
let check_editor:
  (
    ~settings: Language.CoreSettings.t,
    ~root: Haz3lcore.Sort.t,
    ~previous: Haz3lcore.CachedStatics.t,
    Haz3lcore.Zipper.t,
    Haz3lcore.CachedStatics.t
  ) =>
  unit;

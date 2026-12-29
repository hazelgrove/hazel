/* Visit the strongly connected components reached from the given key in
   dependency order. [edges] calls back once per edge. [finish] must make
   [known] true for every key in the component. */
let visit:
  (
    ~known: 'a => bool,
    ~edges: ('a, 'a => unit) => unit,
    ~finish: (~recursive: bool, list('a)) => unit,
    'a
  ) =>
  unit;

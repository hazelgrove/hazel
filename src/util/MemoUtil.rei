/* Two-tier LRU memoizer for caches that see both small snippets (lesson
   blocks, exercise cells, probe samples) and large whole programs.
   [is_large] is asked of a new entry's key and value on a miss, never on a hit. */
let by_size:
  (
    ~small_bound: int=?,
    ~large_bound: int=?,
    ~is_large: ('a, 'b) => bool,
    'a => 'b,
    'a
  ) =>
  'b;

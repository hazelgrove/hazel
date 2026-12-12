/* Shared size bounds for LRU memos (Core.Memo.general). jsoo has no weak
   refs, so every cached entry keeps its key and value alive.

   [program]: memos keyed by a whole editor program (MakeTerm.go,
   Measured.of_program_segment, Statics.mk_program). They share one bound so
   they keep or lose the same programs together. It holds the editors of a
   multi-cell exercise plus a few recent states without keeping superseded
   program versions alive indefinitely.

   [small]: the separate caches of small, high-churn callers (probe sample
   values, projector snippets, sample typing). A probe-heavy screen shows
   dozens of these at once, so they get a larger bound of their own and
   cannot evict whole-program entries. */
let program = 16;
let small = 256;

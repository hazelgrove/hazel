/* Count visits in the walks themselves. Like Segment.tiles_remolded,
   this is cumulative. A synchronous read takes the difference from its
   starting value, even across int wraparound. No editor owns the count. */
let total = ref(0);
let add = n => total := total^ + n;

let cut_checks = ref(0);
let check_cut = () => {
  incr(cut_checks);
  add(1);
};

/* Run exactly the same key with no previous reading to consult.
   Nested checks restore their caller's mode even on a refused key. */
let reuse = ref(true);
let incremental = () => reuse^;
[@for_tests]
let from_scratch = f => {
  let saved = reuse^;
  reuse := false;
  Fun.protect(f, ~finally=() => reuse := saved);
};

/* Extent, root and decoration often ask about one piece in turn. */
let by_id = read => {
  let previous = Util.PhysMemo.create();
  (id, map) =>
    if (reuse^) {
      let slot =
        Util.PhysMemo.find_or_add(previous, map, ~compute=() => ref(None));
      switch (slot^) {
      | Some((last, result)) when Util.Id.equal(last, id) => result
      | _ =>
        let result = read(id, map);
        slot := Some((id, result));
        result;
      };
    } else {
      read(id, map);
    };
};

/* Tarjan, starting at just the vertex being asked for. The vertices
   from [first] to the top of the stack form a component when none can
   reach an earlier one still on it. Completed components are remembered
   by the caller, alongside their meanings. */
let visit = (~known, ~edges, ~finish, start) => {
  let seen = Hashtbl.Poly.create();
  let stack = ref([]);
  let rec pop = (first, acc) =>
    switch (stack^) {
    | [(i, key), ...rest] =>
      stack := rest;
      let acc = [key, ...acc];
      i == first ? acc : pop(first, acc);
    | [] => failwith("Components.visit: missing component")
    };
  let rec go = key =>
    if (known(key)) {
      Int.max_value;
    } else {
      switch (Hashtbl.find(seen, key)) {
      | Some(index) => index
      | None =>
        let first = Hashtbl.length(seen);
        Hashtbl.set(seen, ~key, ~data=first);
        stack := [(first, key), ...stack^];
        let low = ref(first);
        let self = ref(false);
        edges(key, next =>
          if (Poly.equal(next, key)) {
            self := true;
          } else {
            let other = go(next);
            low := min(low^, other);
          }
        );
        if (low^ == first) {
          let component = pop(first, []);
          finish(~recursive=self^ || List.length(component) > 1, component);
        };
        low^;
      };
    };
  ignore(go(start));
};

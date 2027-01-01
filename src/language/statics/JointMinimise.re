/* Brute force joint minimiser over the terms of a joint slice, against every pinned probe. */

open Poly;
open Util;

let up_to_spelling = JointProbe.up_to_spelling;
let precision_geq = JointProbe.precision_geq;
let specialised = JointProbe.specialised;
let supplies = JointProbe.supplies;
let conflicts = JointProbe.conflicts;
let agrees = JointProbe.agrees;
let failing = JointProbe.failing;
let satisfied = JointProbe.satisfied;

let present = (r: SliceMap.t, omitted: Id.Set.t): Id.Set.t =>
  SliceMap.present_ids(SliceReconstruct.reconstruct(omitted, r.term))
  |> Id.Set.filter(~f=Id.Map.mem(r.map));

type outcome = {
  omitted: Id.Set.t,
  present: Id.Set.t,
  minimal: list(Id.Set.t),
  exhaustive: bool,
  checks: int,
};

let enclosing = (r: SliceMap.t, probes: list(JointLive.probe)): Id.Set.t =>
  List.concat_map(probes, ~f=(p: JointLive.probe) =>
    switch (Id.Map.find(r.map, p.id)) {
    | Some(info) =>
      SliceMap.hosts_of(r.map, info)
      |> List.filter(~f=a => !Id.equal(a, p.id))
    | None => []
    }
  )
  |> Id.Set.of_list;

type descent = {
  omitted: Id.Set.t,
  checks: int,
  interrupted: option(Id.Set.t),
};

let descend =
    (
      ~stop=() => false,
      ~keep=Id.Set.empty,
      ~tried=Id.Set.empty,
      r: SliceMap.t,
      probes: list(JointLive.probe),
      from: Id.Set.t,
    )
    : descent => {
  let e = r.term;
  let checks = ref(0);
  let skipped = Id.Set.union(keep, enclosing(r, probes));
  let rec pass = (omitted, present, tried, ids) =>
    switch (ids) {
    | [] => again(omitted, tried)
    | [id, ...rest]
        when
          Id.Set.mem(skipped, id)
          || Id.Set.mem(tried, id)
          || !Id.Set.mem(present, id) =>
      pass(omitted, present, tried, rest)
    | _ when stop() => {
        omitted,
        checks: checks^,
        interrupted: Some(tried),
      }
    | [id, ...rest] =>
      Int.incr(checks);
      let o = Id.Set.add(omitted, id);
      satisfied(r, probes, o)
        ? pass(
            o,
            SliceMap.present_ids(SliceReconstruct.reconstruct(o, e)),
            Id.Set.empty,
            rest,
          )
        : pass(omitted, present, Id.Set.add(tried, id), rest);
    }
  and again = (omitted, tried) => {
    let order =
      SliceMap.present_order(SliceReconstruct.reconstruct(omitted, e))
      |> List.filter(~f=Id.Map.mem(r.map));
    let done_ =
      List.for_all(order, ~f=id =>
        Id.Set.mem(skipped, id) || Id.Set.mem(tried, id)
      );
    done_
      ? {
        omitted,
        checks: checks^,
        interrupted: None,
      }
      : pass(omitted, Id.Set.of_list(order), tried, order);
  };
  again(from, tried);
};

let greedy = (~stop=?, ~keep=?, r, probes, from): (Id.Set.t, int) => {
  let d = descend(~stop?, ~keep?, r, probes, from);
  (d.omitted, d.checks);
};

let smallest = (sets: list((Id.Set.t, Id.Set.t))) =>
  List.fold(sets, ~init=None, ~f=(best, (o, m)) =>
    switch (best) {
    | Some((_, b))
        when
          (Id.Set.length(b), Id.Set.to_list(b))
          <= (Id.Set.length(m), Id.Set.to_list(m)) => best
    | _ => Some((o, m))
    }
  );

let minimise =
    (
      ~budget=2000,
      ~stop=() => false,
      ~keep=Id.Set.empty,
      r: SliceMap.t,
      probes: list(JointLive.probe),
      from: Id.Set.t,
    )
    : option(outcome) =>
  if (!satisfied(r, probes, from)) {
    None;
  } else {
    let seen = Stdlib.Hashtbl.create(256);
    let found = ref([]);
    let left = ref(budget);
    let checks = ref(0);
    let cut = ref(false);
    let candidate = id => !Id.Set.mem(keep, id);
    let valid = o => {
      Int.incr(checks);
      satisfied(r, probes, o);
    };
    let rec go = omitted =>
      if (left^ > 0
          && ! cut^
          && !(
               stop()
               && {
                 cut := true;
                 true;
               }
             )) {
        let here = present(r, omitted);
        let k = Id.Set.to_list(here);
        if (!Stdlib.Hashtbl.mem(seen, k)) {
          Stdlib.Hashtbl.add(seen, k, ());
          left := left^ - 1;
          let terms = List.filter(k, ~f=candidate);
          let smaller =
            List.map(terms, ~f=id => Id.Set.add(omitted, id))
            |> List.filter(~f=valid);
          switch (smaller) {
          | [] => found := [(omitted, here), ...found^]
          | _ => List.iter(smaller, ~f=go)
          };
        };
      };
    go(from);
    let all = found^;
    let minimal =
      List.filter(all, ~f=((_, m)) =>
        !
          List.exists(all, ~f=((_, m')) =>
            Id.Set.is_subset(m', ~of_=m) && !Id.Set.equal(m', m)
          )
      );
    switch (smallest(minimal)) {
    | None =>
      let (o, c) = greedy(~stop, ~keep, r, probes, from);
      Some({
        omitted: o,
        present: present(r, o),
        minimal: [],
        exhaustive: false,
        checks: checks^ + c,
      });
    | Some((o, m)) =>
      Some({
        omitted: o,
        present: m,
        minimal: List.map(minimal, ~f=snd),
        exhaustive: left^ > 0 && ! cut^,
        checks: checks^,
      })
    };
  };

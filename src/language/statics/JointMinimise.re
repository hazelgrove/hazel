/* Brute force joint minimiser over the terms of a joint slice, against every pinned probe. */

open Util;

let supplies = JointProbe.supplies;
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

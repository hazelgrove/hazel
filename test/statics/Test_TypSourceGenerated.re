/* Type sources on random programs, where Test_TypSource has short ones. */
open Base;
open Poly;
open Language;
open Test_TypSource;
module P = Slicing_Harness;

let recheck = (e: Exp.t): Statics.Map.t =>
  SliceMap.trace(Builtins.ctx_init(Some(Int)), e).map;

let described = (p: P.prog, source: Id.t): string =>
  switch (Id.Map.find(p.sm.map, source)) {
  | Some(InfoExp({ user_term, _ })) =>
    Test_Slicing_Prelude.show_exp_src(user_term)
  | Some(InfoTyp({ user_term, _ })) => Typ.pretty_print(user_term)
  | Some(info) => Cls.show(Info.cls_of(info))
  | None => "?"
  };

let encloses = (p: P.prog, outer: Id.t, inner: Id.t): bool =>
  Id.equal(outer, inner)
  || (
    switch (Id.Map.find(p.sm.map, inner)) {
    | Some(info) =>
      List.mem(Info.ancestors_of(info), outer, ~equal=Id.equal)
    | None => false
    }
  );

let is_constructor = (p: P.prog, source: Id.t): bool =>
  switch (Id.Map.find(p.sm.map, source)) {
  | Some(info) =>
    List.mem(
      ["Constructor", "Sum constructor", "Constructor application"],
      Cls.show(Info.cls_of(info)),
      ~equal=String.equal,
    )
  | None => false
  };

let instantiates_own_recursion = (p: P.prog, source: Id.t): bool => {
  let enclosing =
    switch (Id.Map.find(p.sm.map, source)) {
    | Some(info) =>
      Info.ancestors_of(info) |> List.filter_map(~f=Id.Map.find(p.sm.map))
    | None => []
    };
  List.exists(
    enclosing,
    ~f=
      fun
      | Info.InfoExp({
          user_term: { term: TypAp({ term: Var(x), _ }, _), _ },
          _,
        }) =>
        List.exists(
          enclosing,
          ~f=
            fun
            | Info.InfoExp({ user_term: { term: Let(pat, _, _), _ }, _ }) =>
              List.exists(Pat.bindings(pat), ~f=(b: Binding.t) =>
                String.equal(b.name, x)
              )
            | _ => false,
        )
      | _ => false,
  );
};

let gains_a_label = (p: P.prog, id: Id.t): bool => {
  let map = p.sm.map;
  let rec given = (id, hosts) =>
    SliceMap.given_label(map, id)
    || (
      switch (hosts) {
      | [host, ...hosts] when SliceMap.gives_value(map, ~host, id) =>
        given(host, hosts)
      | _ => false
      }
    );
  !List.is_empty(SliceMap.branch_leaves(map, id))
  && Id.Map.find(map, id)
  |> Option.exists(~f=info => given(id, SliceMap.hosts_of(map, info)));
};

let head = (map, id, ty) =>
  switch (Id.Map.find(map, id)) {
  | Some(info) => head_tag(Typ.weak_head_normalize(Info.ctx_of(info), ty))
  | None => head_tag(ty)
  };

let sampled = (p: P.prog) => {
  let positions =
    P.in_source_order(p, exp_positions(p.sm.map), ~id=((id, _, _)) => id)
    |> List.filter(~f=((_, _, node)) =>
         part_tag(node) != "unknown" && sources_of(p.sm.map, node) != []
       );
  let (root, rest) =
    List.partition_tf(positions, ~f=((id, path, _)) =>
      Id.equal(id, p.root) && List.is_empty(path)
    );
  root
  @ (p.unit_test ? rest : P.sampled(~count=p => 3 * P.questions(p), p, rest));
};

let report = (p, map', (id, path, node), removed) =>
  Stdlib.Printf.sprintf(
    "SOURCES of %s at %s/[%s]: %s\n  removing %s\n  gives %s",
    Typ.pretty_print(node),
    described(p, id),
    String.concat(~sep=",", List.map(path, ~f=Int.to_string)),
    String.concat(
      ~sep=" | ",
      List.map(sources_of(p.sm.map, node), ~f=described(p)),
    ),
    String.concat(~sep=" | ", List.map(removed, ~f=described(p))),
    Option.bind(ty_at(map', id), ~f=ty => node_at(ty, path))
    |> Option.value_map(~default="nothing", ~f=Typ.pretty_print),
  );

let every_source_removed = (t, p: P.prog) =>
  List.iter(
    sampled(p),
    ~f=((id, path, node) as position) => {
      let sources = sources_of(p.sm.map, node);
      if (!List.exists(sources, ~f=source => encloses(p, source, id))) {
        let map' = recheck(holed(sources, p.e));
        let gone =
          switch (ty_at(map', id)) {
          | None => true
          | Some(_) when recovers_free_constructor(map') => true
          | Some(ty') =>
            switch (node_at(ty', path)) {
            | None => true
            | Some(node') =>
              part_tag(node') != part_tag(node)
              || List.exists(sources_of(map', node'), ~f=source =>
                   !List.mem(sources, source, ~equal=Id.equal)
                 )
            }
          };
        P.expect(t, ~theorem=true, p, gone, () =>
          report(p, map', position, sources)
        );
      };
    },
  );

let same_way_in = (ty: Typ.t, ty': Typ.t, path): bool =>
  List.for_all(List.range(0, List.length(path)), ~f=n =>
    switch (
      node_at(ty, List.take(path, n)),
      node_at(ty', List.take(path, n)),
    ) {
    | (Some(a), Some(b)) => head_tag(a) == head_tag(b)
    | _ => false
    }
  );

let each_source_alone = (t, p: P.prog) =>
  List.iter(
    sampled(p),
    ~f=((id, path, node) as position) => {
      let sources = sources_of(p.sm.map, node);
      List.iter(
        sources,
        ~f=kept => {
          let others =
            List.filter(sources, ~f=x =>
              !Id.equal(x, kept) && !binds_a_type(p.sm.map, x)
            );
          if (others != []
              && !gains_a_label(p, id)
              && !SliceMap.takes_label(p.sm.map, kept)
              && !instantiates_own_recursion(p, kept)
              && !List.exists(others, ~f=is_constructor(p))
              && !
                   List.exists(others, ~f=other =>
                     encloses(p, other, kept) || encloses(p, other, id)
                   )) {
            let map' = recheck(holed(others, p.e));
            let whole = Option.both(ty_at(p.sm.map, id), ty_at(map', id));
            let found =
              Option.filter(whole, ~f=((ty, ty')) =>
                same_way_in(ty, ty', path)
              )
              |> Option.bind(~f=((_, ty')) => node_at(ty', path));
            switch (found) {
            | None => ()
            | Some(node') =>
              P.expect(
                t,
                ~theorem=true,
                p,
                head_tag(node) == head_tag(node')
                || head(p.sm.map, id, node) == head(map', id, node'),
                () =>
                report(p, map', position, others)
              )
            };
          };
        },
      );
    },
  );

let tests = (
  "TypSource.Generated",
  [P.property(~random=100, "each source suffices alone", each_source_alone)]
  @ P.in_parts(10, part =>
      P.property(
        ~random=200,
        ~part,
        "removing every source removes the part",
        every_source_removed,
      )
    ),
);

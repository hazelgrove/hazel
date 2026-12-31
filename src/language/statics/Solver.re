open Util;
/* A site can take several type arguments. Count binders from zero, across
   groups, in declaration order. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type place =
  | Written
  | Expression
  | Element
  | Argument(int);

[@deriving (show({ with_path: false }), sexp, yojson)]
type reason =
  | Disagreement
  | Cycle
  | Escape;

[@deriving (show({ with_path: false }), sexp, yojson)]
type answer = {
  site: Id.t,
  place,
  /* A shared Infer variable here denotes an unconstrained implicit part.
     The elaborator uses [runtime] to erase it. */
  ty: Typ.t,
  sources: list(Typ.source),
  conflict: option(reason),
  choices: list(Typ.t),
};

type root = {
  site: Id.t,
  place,
  ctx: Ctx.t,
  instances: bool,
};

type comparison = {
  at: Id.t,
  ctx: Ctx.t,
  left: Typ.t,
  right: Typ.t,
};

let reference = (id, path) => Typ.temp(Unknown(Infer(id, path)));
let variable = id => reference(id, []);
let gradual = Typ.temp(Unknown(Internal));

/* Change references, including those in the arguments of remembered names.
   As in Typ.subst a shared part of a type stays shared. */
let replace = (f, ty) => {
  let visits = TypWalk.visits_keeping(~after=0);
  let rec go = ty =>
    !Typ.is_open(ty)
      ? ty
      : TypWalk.visit(visits, ty, () =>
          switch (Typ.written_term(ty)) {
          | Unknown(Infer(id, path)) => f(id, path)
          /* This is a substitution on syntax. No other node is a reference. */
          | _ => TypWalk.map_parts(go, Typ.map_names(~f=go, ty))
          }
        );
  go(ty);
};
let runtime = ty => replace((_, _) => gradual, ty);

/* One comparison can discover a link, or give a type to one end.
   Retain syntax sites even when several demands have equal types. */
type demand = {
  at: Id.t,
  ctx: Ctx.t,
  ty: Typ.t,
};
type resolved = {
  possible: list(Typ.t),
  sources: list(Typ.source),
  problem: option(reason),
};
type state =
  | Pending
  | Visiting
  | Done(resolved);
type cell = {
  key: (Id.t, list(Grammar.type_part)),
  mutable parent: option(cell),
  mutable size: int,
  mutable demands: list(demand),
  mutable state,
};

let rec find = c =>
  switch (c.parent) {
  | None => c
  | Some(p) =>
    let root = find(p);
    c.parent = Some(root);
    root;
  };

/* A request for a projection also demands the outer shape. The sibling
   references do not make a demand until a rule actually uses them. */
let shape = (id, path, part: Grammar.type_part) => {
  let child = p => reference(id, path @ [p]);
  switch (part) {
  | DomainPart
  | CodomainPart =>
    Some(Typ.temp(Arrow(child(DomainPart), child(CodomainPart))))
  | Element => Some(Typ.temp(List(child(Element))))
  | Entry(_, n) =>
    Some(
      Typ.temp(
        Prod(List.init(n, ~f=i => Grammar.Unlabeled(child(Entry(i, n))))),
      ),
    )
  /* A label does not say which other fields there are. An owner is
     supplied by a constructor comparison, never by its argument alone. */
  | Field(_)
  | Argument(_)
  | Other => None
  };
};

let compare_demands = (queue, a: demand, b: demand) =>
  if (Typ.is_open(a.ty) || Typ.is_open(b.ty)) {
    Queue.enqueue(
      queue,
      {
        at: b.at,
        ctx: b.ctx,
        left: a.ty,
        right: b.ty,
      },
    );
  };

let give = (queue, c, d: demand) => {
  let c = find(c);
  if (!
        List.exists(c.demands, ~f=old =>
          Id.equal(old.at, d.at) && Typ.fast_equal(old.ty, d.ty)
        )) {
    List.iter(c.demands, ~f=compare_demands(queue, d));
    c.demands = [d, ...c.demands];
  };
};

let link = (queue, x, y) => {
  let (x, y) = (find(x), find(y));
  if (!phys_equal(x, y)) {
    let (small, big) = x.size < y.size ? (x, y) : (y, x);
    small.parent = Some(big);
    big.size = big.size + small.size;
    List.iter(small.demands, ~f=d => give(queue, big, d));
  };
};

/* OPEN Q. The two calls of a common type function also supply evidence
   through a parameter its body does not use (#3804). */
let family_arguments = (ctx, left, right, ~record) =>
  switch (Typ.calls(ctx, left)) {
  | [call, ..._] =>
    let (owner, args) = Typ.head_and_args(call);
    switch (Typ.called_by_family(ctx, ~owner, right)) {
    | Some(other) =>
      let slots = List.concat_map(~f=TypDeferral.slots);
      ignore(List.iter2(slots(args), slots(other), ~f=record));
    | None => ()
    };
  | [] => ()
  };

let collect = (roots, facts) => {
  let queue = Queue.of_list(facts);
  let table = Hashtbl.Poly.create();
  let cell = (id, path) =>
    Hashtbl.find_or_add(table, (id, path), ~default=() =>
      {
        key: (id, path),
        parent: None,
        size: 1,
        demands: [],
        state: Pending,
      }
    );
  let projected = (id, path, ctx, at) => {
    let rec go = (prefix, parts) =>
      switch (parts) {
      | [] => cell(id, prefix)
      | [part, ...rest] =>
        Option.iter(shape(id, prefix, part), ~f=ty =>
          give(
            queue,
            cell(id, prefix),
            {
              ctx,
              at,
              ty,
            },
          )
        );
        go(prefix @ [part], rest);
      };
    go([], path);
  };
  let visit = ({ at, ctx, left, right }: comparison) => {
    let on_hole = (id, path, ty) =>
      if (Id.Map.mem(roots, id)) {
        let here = projected(id, path, ctx, at);
        switch (Typ.view(ctx, ty)) {
        | Unknown(Infer(other, parts)) when Id.Map.mem(roots, other) =>
          link(queue, here, projected(other, parts, ctx, at))
        | Unknown(p) when !Typ.is_dynamic(p) => ()
        /* All concrete heads, including visible names for abstract types. */
        | _ =>
          give(
            queue,
            here,
            {
              ctx,
              at,
              ty,
            },
          )
        };
      };
    Compare.evidence(ctx, left, right, ~on_hole);
    family_arguments(ctx, left, right, ~record=(a, b) =>
      Compare.evidence(ctx, a, b, ~on_hole)
    );
  };
  while (!Queue.is_empty(queue)) {
    visit(Queue.dequeue_exn(queue));
  };
  (id, path) => find(cell(id, path));
};

/* Keep the refinements of maximal compatible subsets. A candidate that
   says less might still fit an incoming demand that a refinement rejects,
   so retain it until every demand has been considered. */
let alternatives = (ctx, tys) => {
  let add = (set, ty) =>
    List.exists(set, ~f=Typ.equal_up_to_aliases(ctx, ty))
      ? set : [ty, ...set];
  let choices =
    List.fold(tys, ~init=[], ~f=(acc, ty) =>
      List.fold(acc, ~init=add(acc, ty), ~f=(next, t) =>
        switch (Typ.meet(ctx, t, ty)) {
        | None => next
        | Some(both) => add(next, both)
        }
      )
    );
  let maximal = t =>
    !
      List.exists(choices, ~f=u =>
        !phys_equal(t, u) && Typ.is_more_precise(ctx, u, t)
      );
  List.filter(choices, ~f=maximal)
  |> List.sort(~compare=(a, b) =>
       String.compare(Typ.pretty_print(a), Typ.pretty_print(b))
     );
};

/* Leaving the scope is the same operation used by a let body. A hidden
   path that would retain a local module is not an insertable type. */
let export = (inner, outer, ty) => {
  let in_scope = t =>
    List.is_empty(TypWalk.hidden_in(t))
    && List.for_all(Typ.free_vars(t), ~f=Typ.is_bound(outer));
  if (in_scope(ty)) {
    Some(ty);
  } else {
    let t = Typ.leave_scope(~inner, ~outer, ()).typ(ty);
    Option.some_if(in_scope(t), t);
  };
};

let combine = (ctx, types) =>
  switch (types) {
  | [] => []
  | [ty, ...rest] =>
    switch (
      List.fold(rest, ~init=Some(ty), ~f=(acc, t) =>
        Option.bind(acc, ~f=Typ.meet(ctx, t))
      )
    ) {
    | Some(met) => [met]
    | None => alternatives(ctx, types)
    }
  };

/* The most specific common instance pattern. Equal vectors of differences
   give one variable, e.g. Int -> Int and Bool -> Bool give a -> a. */
let common = (site, ctx, types) => {
  let differences = ref([]);
  let vary = ts =>
    switch (
      List.Assoc.find(
        differences^,
        ts,
        ~equal=List.equal(Typ.equal_up_to_aliases(ctx)),
      )
    ) {
    | Some(v) => v
    | None =>
      let v =
        variable(
          Id.derive(
            site,
            ~salt="difference-" ++ Int.to_string(List.length(differences^)),
          ),
        );
      differences := [(ts, v), ...differences^];
      v;
    };
  let rec go = ts => {
    let first = List.hd_exn(ts);
    let all = f => Option.all(List.map(ts, ~f));
    let args = (owner, t) =>
      Typ.called_by_family(ctx, ~owner, t)
      |> Option.map(~f=List.concat_map(~f=TypDeferral.slots));
    switch (combine(ctx, ts)) {
    | [t] => t
    | []
    | [_, _, ..._] =>
      let family =
        Typ.find_family(ctx, first, ~f=owner =>
          Option.map(all(args(owner)), ~f=rows => (owner, rows))
        );
      switch (family) {
      | Some((owner, [[_, ..._], ..._] as rows)) =>
        let args = List.map(List.transpose_exn(rows), ~f=go);
        Typ.temp(TypParamAp(owner, Typ.argument_group(args)));
      | Some(_)
      | None =>
        switch (
          all(MatchedTyp.arrow(ctx)),
          all(MatchedTyp.list_strict(ctx)),
        ) {
        | (Some(arrows), _) =>
          let (xs, ys) = List.unzip(arrows);
          Typ.temp(Arrow(go(xs), go(ys)));
        | (None, Some(elements)) => Typ.temp(List(go(elements)))
        | (None, None) => vary(ts)
        }
      };
    };
  };
  let t = go(types);
  Typ.is_unknown(ctx, t) ? None : Some(t);
};

let solve = (roots, facts) => {
  let get = collect(roots, facts);
  let rec resolve = (ctx, c) =>
    switch (c.state) {
    | Done(answer) => answer
    | Visiting => {
        possible: [],
        sources: [],
        problem: Some(Cycle),
      }
    | Pending =>
      c.state = Visiting;
      let sources = ref([]);
      let problem = ref(None);
      let expand = (d: demand) => {
        let missing = ref(false);
        let alternatives = ref([]);
        let ty =
          replace(
            (id, path) => {
              let child = get(id, path);
              let result = resolve(ctx, child);
              sources := result.sources @ sources^;
              Option.iter(result.problem, ~f=p => problem := Some(p));
              switch (result.possible) {
              | [] =>
                missing := true;
                gradual;
              | [t] => t
              | [_, _, ..._] as options =>
                if (!List.Assoc.mem(alternatives^, child, ~equal=phys_equal)) {
                  alternatives := [(child, options), ...alternatives^];
                };
                reference(id, path);
              };
            },
            d.ty,
          );
        let options =
          List.fold(alternatives^, ~init=[ty], ~f=(ts, (child, options)) =>
            List.concat_map(ts, ~f=t =>
              List.map(options, ~f=option =>
                replace(
                  (id, path) =>
                    phys_equal(get(id, path), child)
                      ? option : reference(id, path),
                  t,
                )
              )
            )
          );
        missing^
          ? []
          : List.filter_map(options, ~f=t =>
              switch (export(d.ctx, ctx, t)) {
              | Some(ty) =>
                sources :=
                  [
                    Typ.{
                      id: d.at,
                      ty,
                    },
                    ...sources^,
                  ];
                Some(ty);
              | None =>
                problem := Some(Escape);
                None;
              }
            );
      };
      let possible =
        switch (c.demands) {
        | [] => [reference(fst(c.key), snd(c.key))]
        | [_, ..._] as ds => combine(ctx, List.concat_map(ds, ~f=expand))
        };
      let problem =
        switch (problem^, possible) {
        | (None, [_, _, ..._]) => Some(Disagreement)
        | (p, _) => p
        };
      let result = {
        possible,
        sources: sources^,
        problem,
      };
      c.state = Done(result);
      result;
    };
  Id.Map.mapi(
    roots,
    ~f=(~key as id, ~data as root) => {
      let { ctx, site, place, instances } = root;
      let { possible, sources, problem } = resolve(ctx, get(id, []));
      let solved =
        switch (problem, possible) {
        | (None, [t]) => Some(t)
        | (Some(Disagreement), [_, _, ..._]) when instances =>
          common(site, ctx, possible)
        | (Some(_), _)
        | (None, _) => None
        };
      switch (solved) {
      | Some(ty) => {
          site,
          place,
          ty,
          sources,
          conflict: None,
          choices: [],
        }
      | None => {
          site,
          place,
          ty: gradual,
          sources,
          conflict: problem,
          choices: possible,
        }
      };
    },
  );
};

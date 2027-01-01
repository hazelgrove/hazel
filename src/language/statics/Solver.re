open Util;
/* A site can take several type arguments. Count binders from zero, across
   groups, in declaration order. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type place =
  | Parameter
  | Written
  | Expression
  | Element
  | Argument(int);

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type reason =
  | Disagreement
  | Cycle
  | Escape
  | ComparisonLimit;

[@deriving (show({ with_path: false }), sexp, yojson)]
type answer = {
  site: Id.t,
  place,
  /* A shared Infer variable here denotes an unconstrained implicit part.
     The elaborator uses [runtime] to erase it. */
  ty: Typ.t,
  sources: lazy_t(list(Typ.source)),
  conflict: option(reason),
  /* Independent conflicts can have exponentially many combinations.
     They belong to a query at this site, never to checking the program. */
  choices: lazy_t(list(Typ.t)),
};

type root = {
  site: Id.t,
  place,
  ctx: Ctx.t,
  instances: bool,
};

type comparison = {
  /* The left side was supplied by the application rule. */
  for_call: bool,
  at: Id.t,
  ctx: Ctx.t,
  left: Typ.t,
  right: Typ.t,
};

let reference = (id, path) => Typ.temp(Unknown(Infer(id, path)));
let variable = id => reference(id, []);
let gradual = Typ.temp(Unknown(Internal));

let fill = (ctx, answers: Id.Map.t(answer), ty) =>
  Typ.replace_open(
    (id, path) =>
      switch (Id.Map.find(answers, id)) {
      | None => reference(id, path)
      | Some(answer) =>
        /* Open parts of a closed unit can no longer receive demands.
           An enclosing unit still owns any of its captured references. */
        let exported =
          Typ.replace_open(
            (id, path) =>
              Id.Map.mem(answers, id) ? gradual : reference(id, path),
            answer.ty,
          );
        List.fold(path, ~init=exported, ~f=(ty, part) =>
          switch (part) {
          | DomainPart => fst(MatchedTyp.arrow_tolerant(ctx, ty))
          | CodomainPart => snd(MatchedTyp.arrow_tolerant(ctx, ty))
          | Element => MatchedTyp.list_tolerant(ctx, ty)
          | Entry(_)
          | Field(_) =>
            switch (Typ.view(ctx, ty)) {
            | Prod(entries) =>
              List.zip_exn(TupleEntry.paths(entries), entries)
              |> List.Assoc.find(_, part, ~equal=Poly.equal)
              |> Option.value_map(~default=gradual, ~f=TupleEntry.value)
            /* No field can be projected from an unsolved or failed parent. */
            | _ => gradual
            }
          | Argument(owner, i) =>
            Typ.called_by_family(ctx, ~owner=Typ.temp(Var(owner)), ty)
            |> Option.bind(~f=groups =>
                 List.nth(List.concat_map(groups, ~f=TypDeferral.slots), i)
               )
            |> Option.value(~default=gradual)
          /* No projection can be recovered from this type alone. */
          | Other => gradual
          }
        );
      },
    ty,
  );
let runtime = ty => Typ.replace_open((_, _) => gradual, ty);

let hidden = (a: answer) => !List.is_empty(TypWalk.hidden_in(a.ty));
let argument = (a: answer) => hidden(a) ? gradual : runtime(a.ty);

/* One comparison can discover a link, or give a type to one end.
   Retain syntax sites even when several demands have equal types. */
type projections = Id.Map.t(list(list(Grammar.type_part)));
let visited = (paths, id, path) =>
  Option.exists(
    Id.Map.find(paths, id),
    ~f=List.mem(~equal=Poly.equal, _, path),
  );

type demand = {
  for_call: bool,
  through: projections,
  at: Id.t,
  ctx: Ctx.t,
  ty: Typ.t,
};
type resolved = {
  ty: Typ.t,
  possible: lazy_t(list(Typ.t)),
  sources: lazy_t(list(Typ.source)),
  problem: option(reason),
};
type state =
  | Pending
  | Visiting
  | Done(Ctx.t, resolved);
/* A bucket contains representatives with the same comparison key.
   The final equality checks the positions of inference references.
   Ordinary consistency treats them just like other unknowns. */
type group = {
  mutable all: list(demand),
  mutable representatives: list(demand),
  forms: Hashtbl.Poly.t((bool, list(Definition.key)), list(list(Typ.t))),
};
type index =
  Hashtbl.Poly.t(
    option(list(int)),
    Hashtbl.Poly.t(list(option(LabeledTuple.label)), group),
  );
type cell = {
  key: (Id.t, list(Grammar.type_part)),
  mutable parent: option(cell),
  mutable selects: bool,
  mutable size: int,
  mutable demands: list(demand),
  mutable index: option(index),
  mutable seen: Id.Map.t(list(demand)),
  mutable limits: Id.Map.t(Typ.t),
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

let has_labels = (ctx, ty) =>
  switch (Typ.view(ctx, ty)) {
  | Prod(es) => TupleEntry.has_labels(es)
  /* Only a product supplies labels. */
  | _ => false
  };

/* An unlabeled literal can take a neighbor's labels before its field
   types are settled. Reuse the matcher's order and the same judgment
   on labels as Compare.entries. Never overwrite a conflicting label. */
let at_literal = (ctx, expected, ty) =>
  switch (Typ.view(ctx, ty)) {
  | Prod(es) =>
    let claim = TupleEntry.claim_at(Literal(es));
    switch (MatchedTyp.prod_strict(ctx, es, claim, expected)) {
    | (items, Some(fields)) =>
      switch (
        TupleEntry.line_up_all(
          List.map(items, ~f=claim),
          List.map(fields, ~f=Typ.label_claim),
        )
      ) {
      | Fit(slots)
      | MayFit(slots) =>
        let values =
          List.map2_exn(slots, items, ~f=(slot, item) =>
            TupleEntry.with_slot(slot, TupleEntry.value(item))
          );
        Typ.temp(Prod(values));
      | Misfit => ty
      }
    | (_, None) => ty
    };
  /* No other form is a tuple. */
  | _ => ty
  };

/* A pair of uses may come from sibling scopes. Move their types into
   a common scope before taking any views. A path which cannot leave
   its module remains hidden, so export will still report the escape. */
let in_context = (ctx, d: demand) =>
  phys_equal(ctx, d.ctx)
    ? d
    : {
      ...d,
      ctx,
      ty:
        List.for_all(Typ.free_vars(d.ty), ~f=Typ.is_bound(ctx))
          ? d.ty : Typ.leave_scope(~inner=d.ctx, ~outer=ctx, ()).typ(d.ty),
    };

let compare_demands = (literals, queue, a: demand, b: demand) => {
  let a = in_context(b.ctx, a);
  let match_literal = (d: demand, other: demand) =>
    Id.Set.mem(literals, d.at)
    && (
      !Id.Set.mem(literals, other.at)
      || !has_labels(b.ctx, d.ty)
      && has_labels(b.ctx, other.ty)
    )
      ? {
        ...d,
        ty: at_literal(b.ctx, other.ty, d.ty),
      }
      : d;
  Queue.enqueue(queue, (match_literal(a, b), match_literal(b, a)));
};

let slot = variable(Id.invalid);
let closed_part = Typ.temp(Prod([]));

/* These comparisons have independent questions for corresponding
   children. Descend only when those children are here in the syntax.
   An alias, projection or recursive call needs its own comparison. */
let independent = (ctx, ty) =>
  switch (Typ.view(ctx, ty)) {
  | (Prod(_) | List(_) | Arrow(_)) as head
      when phys_equal(ty, MatchedTyp.head(ctx, ty)) =>
    Some(head)
  /* Other heads can bind names or depend on a sibling. */
  | _ => None
  };

/* A name like Ti = Int gives the shape of Int. Keep applied family
   heads as well. Their arguments can contribute evidence of their
   own, even when the body does not use them (OPEN Q below). */
let skeleton = (d: demand) => {
  let applied =
    List.filter(Typ.calls(d.ctx, d.ty), ~f=call =>
      !List.is_empty(snd(Typ.head_and_args(call)))
    );
  /* Closed siblings supply evidence but cannot change which open
     parts two demands link. Keep the labels and every open position,
     including positions under lists and on either side of an arrow. */
  let visits = TypWalk.visits();
  let rec form = ty =>
    if (!Typ.is_open(ty)) {
      Typ.has_unknown(ty) ? ty : closed_part;
    } else {
      TypWalk.visit(visits, ty, () =>
        switch (independent(d.ctx, ty)) {
        | Some(_) => TypWalk.map_parts(form, ty)
        | None => ty
        }
      );
    };
  let shape = form(Typ.normalize(d.ctx, d.ty));
  List.map([shape, ...applied], ~f=Typ.replace_open((_, _) => slot));
};

/* Compare.entries rejects different fixed labels before looking at
   any field. This also works below the same sequence of positions if
   all other fields are closed on both sides. Literals can move. */
let fixed_labels = (literals, d: demand) => {
  let unrestricted = (None, []);
  let rec at = (path, ty) => {
    let ty = Typ.strip_wrappers(ty);
    switch (independent(d.ctx, ty)) {
    | Some(Prod(es))
        when
          List.exists(es, ~f=e =>
            Option.is_some(TupleEntry.known_label_name(e))
          )
          && !List.exists(es, ~f=Typ.is_open_entry) => (
        Some(path),
        List.map(es, ~f=TupleEntry.known_label_name),
      )
    | Some(_) =>
      switch (
        List.filter_mapi(TypWalk.parts(ty), ~f=(i, t) =>
          Option.some_if(Typ.is_open(t), (i, t))
        )
      ) {
      | [(i, field)] => at([i, ...path], field)
      /* Other positions might also carry useful evidence. */
      | _ => unrestricted
      }
    | None => unrestricted
    };
  };
  Id.Set.mem(literals, d.at) ? unrestricted : at([], d.ty);
};

let group = (index, (path, key)) => {
  let labels =
    Hashtbl.find_or_add(index, path, ~default=() => Hashtbl.Poly.create());
  Hashtbl.find_or_add(labels, key, ~default=() =>
    {
      all: [],
      representatives: [],
      forms: Hashtbl.Poly.create(~size=1, ()),
    }
  );
};

let first_shape = (literals, index, d: demand) => {
  let forms = skeleton(d);
  let scope = Definition.scope(d.ctx);
  let keys =
    List.map(forms, ~f=ty =>
      Question.key(scope, Definition.of_typ(scope, ty))
    );
  let key = (Id.Set.mem(literals, d.at), keys);
  let bucket = Hashtbl.find_multi(index, key);
  if (List.exists(bucket, ~f=List.equal(Typ.equal, forms))) {
    false;
  } else {
    Hashtbl.add_multi(index, ~key, ~data=forms);
    true;
  };
};

/* Teach one representative of every open shape. Even an equal
   demand has a new source. A new shape in turn learns from every
   earlier demand. Subsequent occurrences get that evidence through
   the link to their representative. */
let compare_open = (literals, compare, c, d: demand, ~is_open) => {
  let index =
    switch (c.index) {
    | Some(h) => h
    | None =>
      let h = Hashtbl.Poly.create();
      /* Before the first open demand all earlier ones were closed. */
      List.iter(
        c.demands,
        ~f=prior => {
          let g = group(h, fixed_labels(literals, prior));
          g.all = [prior, ...g.all];
        },
      );
      c.index = Some(h);
      h;
    };
  let (path, _) as key = fixed_labels(literals, d);
  let g = group(index, key);
  let fresh = is_open && first_shape(literals, g.forms, d);
  let offer = other => {
    let partners = fresh ? other.all : other.representatives;
    List.iter(partners, ~f=b => is_open ? compare(d, b) : compare(b, d));
  };
  Hashtbl.iteri(index, ~f=(~key as other, ~data as labels) =>
    Poly.equal(path, other) ? offer(g) : Hashtbl.iter(labels, ~f=offer)
  );
  if (fresh) {
    g.representatives = [d, ...g.representatives];
  };
  g.all = [d, ...g.all];
};

let give = ((literals, compare), c, d: demand) => {
  let c = find(c);
  let seen = Id.Map.find(c.seen, d.at) |> Option.value(~default=[]);
  /* Two facts from one expression can mention different references
     or ask about the same arrow at different stages of a call. */
  if (!
        List.exists(seen, ~f=(prior: demand) =>
          Bool.equal(prior.for_call, d.for_call) && Typ.equal(d.ty, prior.ty)
        )) {
    c.seen = Id.Map.set(c.seen, ~key=d.at, ~data=[d, ...seen]);
    /* Closed demands never teach each other anything. */
    let is_open = Typ.is_open(d.ty);
    if (is_open || Option.is_some(c.index)) {
      compare_open(literals, compare, c, d, ~is_open);
    };
    c.demands = [d, ...c.demands];
  };
};

let link = (compare, x, y) => {
  let (x, y) = (find(x), find(y));
  if (!phys_equal(x, y)) {
    let (small, big) = x.size < y.size ? (x, y) : (y, x);
    small.parent = Some(big);
    Id.Map.iteri(small.limits, ~f=(~key, ~data) =>
      big.limits = Id.Map.set(big.limits, ~key, ~data)
    );
    big.size = big.size + small.size;
    big.selects = big.selects || small.selects;
    List.iter(small.demands, ~f=d => give(compare, big, d));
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

let collect = (literals, selected, roots, facts) => {
  let queue = Queue.create();
  let compare = (literals, compare_demands(literals, queue));
  let table = Hashtbl.Poly.create();
  let cell = (id, path) =>
    Hashtbl.find_or_add(table, (id, path), ~default=() =>
      {
        key: (id, path),
        parent: None,
        selects: visited(selected, id, path),
        size: 1,
        demands: [],
        index: None,
        seen: Id.Map.empty,
        limits: Id.Map.empty,
        state: Pending,
      }
    );
  /* A projection requires its skeleton only once. The evidence at every
     use is still recorded on the child and on the call, with its site.
     In particular the domain and codomain use one arrow. */
  let shapes = Hashtbl.Poly.create();
  let projected = (id, path, ctx, at) => {
    let rec go = (prefix, parts) =>
      switch (parts) {
      | [] => cell(id, prefix)
      | [part, ...rest] =>
        let key =
          switch ((part: Grammar.type_part)) {
          | CodomainPart
          | DomainPart => Grammar.DomainPart
          | Entry(_, n) => Entry(0, n)
          | Element
          | Field(_)
          | Argument(_)
          | Other => part
          };
        if (!Hashtbl.mem(shapes, (id, prefix, key))) {
          Hashtbl.set(shapes, ~key=(id, prefix, key), ~data=());
          Option.iter(shape(id, prefix, part), ~f=ty =>
            give(
              compare,
              cell(id, prefix),
              {
                through: Id.Map.empty,
                ctx,
                at,
                for_call: Poly.equal(key, Grammar.DomainPart),
                ty,
              },
            )
          );
        };
        go(prefix @ [part], rest);
      };
    go([], path);
  };
  /* Two partial types can each supply a different part of the answer.
     A derived comparison must keep both sources until it reaches a hole. */
  let visit = (a: demand, b: demand) => {
    let on_hole = (~from_left, id, path, ty) =>
      if (Id.Map.mem(roots, id)) {
        let source = from_left ? a : b;
        let here = projected(id, path, source.ctx, source.at);
        switch (Typ.view(source.ctx, ty)) {
        | Unknown(Infer(other, parts)) when Id.Map.mem(roots, other) =>
          let opposite = from_left ? b : a;
          link(
            compare,
            here,
            projected(other, parts, opposite.ctx, opposite.at),
          );
        | Unknown(p) when !Typ.is_dynamic(p) => ()
        /* All concrete heads, including visible names for abstract types. */
        | _ =>
          /* Descend only along simple paths. Crossing this part again
             would grow the same demand indefinitely for T(a)=[T([a])].
             The enclosing demands are already on their cells. resolve
             detects the cycle there and retains other alternatives. */
          if (!visited(source.through, id, path)) {
            give(
              compare,
              here,
              {
                ...source,
                through:
                  Id.Map.add_multi(source.through, ~key=id, ~data=path),
                ty,
              },
            );
          }
        };
      };
    let on_limit = (~from_left, id, path) =>
      if (Id.Map.mem(roots, id)) {
        let source = from_left ? a : b;
        let here = find(projected(id, path, source.ctx, source.at));
        here.limits =
          Id.Map.set(here.limits, ~key=source.at, ~data=source.ty);
      };
    let record = (x, y) => Typ.evidence(b.ctx, x, y, ~on_limit, ~on_hole);
    record(a.ty, b.ty);
    family_arguments(b.ctx, a.ty, b.ty, ~record);
  };
  List.iter(facts, ~f=({ for_call, at, ctx, left, right }: comparison) =>
    visit(
      {
        through: Id.Map.empty,
        at,
        ctx,
        for_call,
        ty: left,
      },
      {
        through: Id.Map.empty,
        at,
        ctx,
        for_call: false,
        ty: right,
      },
    )
  );
  while (!Queue.is_empty(queue)) {
    let (a, b) = Queue.dequeue_exn(queue);
    visit(a, b);
  };
  (id, path) => find(cell(id, path));
};

/* Pick a representative of equal spellings in the same order
   every time, before eliminating duplicates. */
let ordered = ts =>
  List.sort(ts, ~compare=(a, b) =>
    String.compare(Typ.pretty_print(a), Typ.pretty_print(b))
  );

/* Keep the refinements of maximal compatible subsets. A candidate that
   says less might still fit an incoming demand that a refinement rejects,
   so retain it until every demand has been considered. */
let alternatives = (ctx, tys) => {
  let add = (set, ty) =>
    List.exists(set, ~f=Typ.equal_up_to_aliases(ctx, ty))
      ? set : [ty, ...set];
  let choices =
    List.fold(ordered(tys), ~init=[], ~f=(acc, ty) =>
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
  ordered(List.filter(choices, ~f=maximal));
};

/* A branch vector survives the join. A local name that would
   escape the unit in any other way still fails the scope check. */
let export = (at_binder, inner, outer, ty) => {
  let in_scope = t =>
    !Typ.needs_owner(t)
    && List.for_all(TypWalk.hidden_in(t), ~f=(it: Grammar.hidden(_)) =>
         Thing.is_vector(it.thing)
       )
    && List.for_all(Typ.free_vars(t), ~f=Typ.is_bound(outer));
  if (in_scope(ty)) {
    Some(ty);
  } else {
    let t = Typ.leave_scope(~inner, ~outer, ()).typ(ty);
    let t = in_scope(t) ? t : at_binder(outer, t);
    Option.some_if(in_scope(t), t);
  };
};

let combine = (ctx, types) =>
  switch (types) {
  | [] => []
  | [_, ..._] =>
    switch (Typ.meet_all(~empty=gradual, ctx, types)) {
    | Some(met) => [met]
    | None => alternatives(ctx, types)
    }
  };

/* Align fields, constructors and members by the ordinary comparison.
   First meet just their heads, with a hole for each child. Give each
   child a column and compare each instance with that template. */
let common_parts = (site, ctx, ts, ~column) => {
  open OptUtil.Syntax;
  let shape = ty =>
    switch (Typ.view(ctx, ty)) {
    | List(_)
    | Arrow(_)
    | Prod(_)
    | Sum(_)
    | Sig(_) =>
      Some(
        TypWalk.map_parts(_ => gradual, MatchedTyp.head(ctx, ty))
        |> Typ.nameless,
      )
    /* Rigid heads have no independent slots. Under a binder the body
       would instead require a comparison in an extended context. */
    | Atom(_)
    | Label(_)
    | DrvQuoteTy(_)
    | Unknown(_)
    | Variable(_)
    | Hidden(_)
    | Poly(_)
    | TypAbs(_) => None
    };
  let* shapes = Option.all(List.map(ts, ~f=shape));
  let* head = Typ.meet_all(~empty=gradual, ctx, shapes);
  let next = ref(0);
  let slot = _ => {
    incr(next);
    variable(Id.derive(site, ~salt="column-" ++ Int.to_string(next^)));
  };
  let template = TypWalk.map_parts(slot, head);
  let row = ty => {
    let entries = ref(Id.Map.empty);
    let stopped = ref(false);
    Typ.evidence(
      ctx,
      template,
      ty,
      ~on_limit=(~from_left as _, _, _) => stopped := true,
      ~on_hole=
        (~from_left, id, _, ty) =>
          if (!from_left) {
            entries := Id.Map.set(entries^, ~key=id, ~data=ty);
          },
    );
    Option.some_if(! stopped^, entries^);
  };
  let+ rows = Option.all(List.map(ts, ~f=row));
  /* An open sum or signature can lack a constructor or member that
     another instance supplies. Its column has no demand at this use. */
  Typ.replace_open(
    (id, _) =>
      column(
        List.map(rows, ~f=r =>
          Option.value(Id.Map.find(r, id), ~default=gradual)
        ),
      ),
    template,
  );
};

/* Rename previously collected bodies together, so a binder in the
   next instance cannot capture a variable of any earlier one. */
let common_poly = (ctx, ts, ~under) => {
  open OptUtil.Syntax;
  let poly = t =>
    switch (Typ.view(ctx, t)) {
    | Poly(p, body) => Some((p, body))
    /* Only a polymorphic value binds types at its head. */
    | _ => None
    };
  let* pairs = Option.all(List.map(ts, ~f=poly));
  switch (pairs) {
  | [] => None
  | [(p, body), ...rest] =>
    let+ (p, bodies) =
      List.fold(
        rest,
        ~init=Some((p, [body])),
        ~f=(acc, (q, body)) => {
          let* (p, bodies) = acc;
          let+ (p, prior, body) =
            Typ.shared_binders(ctx, p, Typ.argument_group(bodies), q, body);
          (p, [body, ...TypDeferral.slots(prior)]);
        },
      );
    Typ.temp(Poly(p, under(Typ.bind_apart(ctx, p), List.rev(bodies))));
  };
};

/* The most specific common instance pattern. Equal vectors of differences
   give one variable, e.g. Int -> Int and Bool -> Bool give a -> a. */
let common = (site, ctx, types) => {
  let differences = ref([]);
  let vary = (ctx, positions, ts) =>
    switch (
      List.Assoc.find(
        differences^, (ctx, positions, ts), ~equal=((c, a, xs), (d, b, ys)) =>
        phys_equal(c, d)
        && List.equal(Int.equal, a, b)
        && List.equal(Typ.equal_up_to_aliases(ctx), xs, ys)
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
      differences := [((ctx, positions, ts), v), ...differences^];
      v;
    };
  let rec go = (seen, positions, ctx, ts) => {
    let args = (owner, t) =>
      Typ.called_by_family(ctx, ~owner, t)
      |> Option.map(~f=List.concat_map(~f=TypDeferral.slots));
    switch (Typ.meet_all(~empty=gradual, ctx, ts)) {
    | Some(t) => t
    | None =>
      /* An unconstrained use does not rule out a common head. Keep
         the positions of the others so two columns of a tuple only
         share a variable when they vary at the same uses. A failed
         meet has at least two heads that disagree. */
      let (positions, ts) =
        List.zip_exn(positions, ts)
        |> List.filter(~f=((_, ty)) => !Typ.is_unknown(ctx, ty))
        |> List.unzip;
      let first = List.hd_exn(ts);
      let all = f => Option.all(List.map(ts, ~f));
      let calls =
        List.filter_map(List.zip_exn(positions, ts), ~f=((pos, t)) =>
          Option.map(Typ.recursive_site(ctx, t), ~f=id => (pos, id))
        );
      let under = go([calls, ...seen], positions);
      let recur = under(ctx);
      let family =
        Typ.find_family(
          ctx,
          first,
          ~f=owner => {
            open OptUtil.Syntax;
            let* rows = all(args(owner));
            let* columns = List.transpose(rows);
            Option.some_if(!List.is_empty(columns), (owner, columns));
          },
        );
      switch (family) {
      | Some((owner, columns)) =>
        let args = List.map(columns, ~f=recur);
        Typ.temp(TypParamAp(owner, Typ.argument_group(args)));
      /* A shared family decomposes into its written arguments. When
         different recursive definitions come back in the same uses,
         abstract the back edge instead of unfolding their bodies again. */
      | None
          when
            !List.is_empty(calls) && List.mem(seen, calls, ~equal=Poly.equal) =>
        vary(ctx, positions, ts)
      | None =>
        switch (common_parts(site, ctx, ts, ~column=recur)) {
        | Some(t) => t
        /* Two seals of the same missing module can expose different
           members. They still have the common signature { ? }. The
           full signatures remain on the individual uses. */
        | None when List.for_all(ts, ~f=Typ.is_module(ctx)) => Typ.any_module
        | None =>
          switch (common_poly(ctx, ts, ~under)) {
          | Some(t) => t
          | None => vary(ctx, positions, ts)
          }
        }
      };
    };
  };
  let t = go([], List.range(0, List.length(types)), ctx, types);
  Typ.is_unknown(ctx, t) ? None : Some(t);
};

/* The final meet uses the same arrangement as the comparisons of
   the open parts. Another field being open cannot hide a known label. */
let align_literals = (~joining=?, ctx, ~literal, ~typ, entries) =>
  if (List.exists(entries, ~f=literal)) {
    let others =
      List.filter_map(entries, ~f=e => Option.some_if(!literal(e), typ(e)));
    switch (Typ.meet_all(~joining?, ~empty=gradual, ctx, others)) {
    | Some(expected) when has_labels(ctx, expected) =>
      Some(
        List.map(entries, ~f=e =>
          literal(e) ? at_literal(ctx, expected, typ(e)) : typ(e)
        ),
      )
    | Some(_)
    | None => None
    };
  } else {
    None;
  };

/* A typed value sets the order. Otherwise the written labels must
   agree and only an entirely unlabeled literal can take them. */
let from_neighbors = (ctx, literals, ds: list(demand)) =>
  if (Id.Set.is_empty(literals)) {
    ds;
  } else {
    let written = (d: demand) => Id.Set.mem(literals, d.at);
    let fixed =
      List.exists(ds, ~f=d => !written(d) && has_labels(ctx, d.ty));
    let literal = d => written(d) && (fixed || !has_labels(ctx, d.ty));
    switch (align_literals(ctx, ~literal, ~typ=(d: demand) => d.ty, ds)) {
    | None => ds
    | Some(types) =>
      List.map2_exn(ds, types, ~f=(d, ty) =>
        {
          ...d,
          ty,
        }
      )
    };
  };

/* An open tuple selected by name cannot commit to the absence
   of labels just because a literal was written positionally. */
let open_labels = (ctx, literals, ds: list(demand)) => {
  let entries =
    List.filter_map(ds, ~f=d =>
      switch (Typ.view(ctx, d.ty)) {
      | Prod(es)
          when
            Id.Set.mem(literals, d.at)
            && TupleEntry.may_add_labels(Literal(es)) =>
        Some(es)
      /* A single fixed source settles whether the fields carry labels. */
      | _ => None
      }
    );
  switch (
    List.map2(ds, entries, ~f=(d, es) =>
      {
        ...d,
        ty:
          Typ.temp(
            Prod(
              List.map(es, ~f=e =>
                TupleEntry.labeled_with(EmptyHole, TupleEntry.value(e))
              ),
            ),
          ),
      }
    )
  ) {
  | Ok(opened) => opened
  | Unequal_lengths => ds
  };
};

/* A call of a polymorphic result needs an instance of its own. Once
   the head is known, replay checks that call. Only its synthetic arrow
   and the projections introduced by shape belong to that next instance.
   A written arrow and an actual argument still count here. */
let at_head = (ctx, ds: list(demand)) => {
  let poly = (d: demand) =>
    switch (Typ.view(ctx, d.ty)) {
    | Poly(_) => true
    /* Only a poly can supply a later type application. */
    | _ => false
    };
  List.exists(ds, ~f=poly)
    ? List.filter(ds, ~f=(d: demand) => !d.for_call) : ds;
};

/* Give the same reason whatever order the comparisons arrived in. */
let reason = (a, b) =>
  switch (a, b) {
  | (Some(Cycle), _)
  | (_, Some(Cycle)) => Some(Cycle)
  | (Some(Escape), _)
  | (_, Some(Escape)) => Some(Escape)
  | (Some(ComparisonLimit), _)
  | (_, Some(ComparisonLimit)) => Some(ComparisonLimit)
  | (Some(Disagreement), _)
  | (_, Some(Disagreement)) => Some(Disagreement)
  | (None, None) => None
  };
let solved = (ty, sources): resolved => {
  ty,
  sources,
  possible: lazy([ty]),
  problem: None,
};
let failed = (why, possible, sources): resolved => {
  ty: gradual,
  sources,
  possible,
  problem: Some(why),
};

/* Combine the obligations now. Enumerate maximal alternatives and the
   sources behind shared parts only if an explanation is requested. */
let settle = (~instances=None, ctx, results: list(resolved)) => {
  let sources = lazy(List.concat_map(results, ~f=r => Lazy.force(r.sources)));
  let choices =
    lazy(
      List.concat_map(results, ~f=r => Lazy.force(r.possible))
      |> combine(ctx)
    );
  let problem =
    List.fold(results, ~init=None, ~f=(p, r) => reason(p, r.problem));
  switch (problem) {
  | Some(why) => failed(why, choices, sources)
  | None =>
    let types = List.map(results, ~f=r => r.ty);
    switch (Typ.meet_all(~empty=gradual, ctx, types)) {
    | Some(ty) => solved(ty, sources)
    | None =>
      switch (Option.bind(instances, ~f=site => common(site, ctx, types))) {
      | Some(ty) => solved(ty, sources)
      | None => failed(Disagreement, choices, sources)
      }
    };
  };
};

/* A repeated child takes one choice throughout a compound demand.
   Different demands can disagree without splitting up a single one. */
let combinations = (get, ty, children) =>
  List.fold(children, ~init=[ty], ~f=(ts, (child, result: resolved)) =>
    List.concat_map(ts, ~f=t =>
      List.map(Lazy.force(result.possible), ~f=option =>
        Typ.replace_open(
          (id, path) =>
            phys_equal(get(id, path), child) ? option : reference(id, path),
          t,
        )
      )
    )
  );

/* [X|Y] can complete [X|·], [W|Y] cannot. Of the places in
   that vector only a binder at this hole can supply a spelling.
   Equal paths are one solution, even in several tuple positions. */
let rec spellings = (ctx, thing: Thing.t) =>
  switch (thing) {
  | One(name) =>
    Option.is_some(Ctx.lookup_var_named(ctx, name))
      ? [Typ.temp(Var(name))] : []
  | Some_hidden => []
  | Vector(_, entries) =>
    List.concat_map(List.filter_opt(entries), ~f=spellings(ctx))
  };
/* A vector can appear in more than one member. Follow the
   enclosing joins once per distinct identity. */
let requirements = (continued, thing) => {
  let seen = ref(Ctx.TyVarMap.empty);
  let rec visit = (acc, item) => {
    let name = Thing.name(item);
    if (Ctx.TyVarMap.mem(seen^, name)) {
      acc;
    } else {
      seen := Ctx.TyVarMap.set(seen^, ~key=name, ~data=());
      switch (Ctx.TyVarMap.find(continued, name)) {
      | Some(more) => List.fold(more, ~init=acc, ~f=visit)
      | None => [item, ...acc]
      };
    };
  };
  visit([], thing);
};

let owners = (joined, continued, ctx, it: Grammar.hidden(_)) => {
  let needed = requirements(continued, it.thing);
  List.concat_map(
    needed,
    ~f=key => {
      let places =
        switch (key) {
        | Vector(branching, _) =>
          Option.value_map(
            Id.Map.find(joined, branching),
            ~default=[],
            ~f=Known.paths,
          )
        | One(_)
        | Some_hidden => []
        };
      List.concat_map(places, ~f=TypWalk.hidden_in)
      |> List.concat_map(~f=(owner: Grammar.hidden(_)) =>
           switch (owner.thing) {
           | Vector(_)
               when
                 List.for_all(needed, ~f=req =>
                   Option.exists(
                     Thing.union(req, owner.thing),
                     ~f=Thing.equal(owner.thing),
                   )
                 ) =>
             spellings(ctx, owner.thing)
           | Vector(_)
           | One(_)
           | Some_hidden => []
           }
         );
    },
  )
  |> List.fold(~init=[], ~f=(acc, p) =>
       List.exists(acc, ~f=q =>
         switch (Compare.paths(ctx, p, q)) {
         | Yes(by_a_hole) => !Lazy.force(by_a_hole)
         | No
         | Stopped => false
         }
       )
         ? acc : [p, ...acc]
     );
};

/* One choice per distinct hidden owner. Delay the product, as
   for conflicts in different children of a demand. */
let at_branch = (joined, continued, ctx, ty, sources) => {
  let parts =
    List.map(TypWalk.hidden_in(ty), ~f=it =>
      (it.name, owners(joined, continued, ctx, it))
    );
  let replace = (ty, name, value) =>
    Typ.at_places(x => Option.some_if(TyVar.equal(x, name), value), ty);
  if (List.exists(parts, ~f=p => List.is_empty(snd(p)))) {
    solved(ty, sources);
  } else if (List.exists(parts, ~f=p => List.length(snd(p)) > 1)) {
    let choices =
      lazy(
        List.fold(parts, ~init=[ty], ~f=(ts, (name, paths)) =>
          List.concat_map(ts, ~f=t => List.map(paths, ~f=replace(t, name)))
        )
        |> ordered
      );
    failed(Disagreement, choices, sources);
  } else {
    solved(
      List.fold(parts, ~init=ty, ~f=(t, (name, ps)) =>
        replace(t, name, List.hd_exn(ps))
      ),
      sources,
    );
  };
};

let expand = (export, get, resolve, ctx, d: demand) => {
  let children = ref([]);
  let sources = ref([]);
  let problem = ref(None);
  let ty =
    Typ.replace_open(
      (id, path) => {
        let child = get(id, path);
        let result: resolved = resolve(ctx, child);
        sources := [result.sources, ...sources^];
        switch (result.problem) {
        | None => result.ty
        | Some(_) =>
          problem := reason(problem^, result.problem);
          if (!List.Assoc.mem(children^, child, ~equal=phys_equal)) {
            children := [(child, result), ...children^];
          };
          reference(id, path);
        };
      },
      d.ty,
    );
  let here = export(d.ctx, ctx, ty);
  let sources =
    lazy([
      Typ.{
        id: d.at,
        ty: Option.value(here, ~default=d.ty),
      },
      ...List.concat_map(sources^, ~f=Lazy.force),
    ]);
  switch (problem^, here) {
  | (None, Some(t)) => solved(t, sources)
  | (None, None) => failed(Escape, lazy([]), sources)
  | (Some(why), _) =>
    let choices =
      lazy(
        combinations(get, ty, children^)
        |> List.filter_map(~f=export(d.ctx, ctx))
      );
    failed(why, choices, sources);
  };
};

let solve =
    (
      ~at_binder=(_, ty) => ty,
      ~literals=Id.Set.empty,
      ~joined=Id.Map.empty,
      ~continued=Ctx.TyVarMap.empty,
      ~selected=Id.Map.empty,
      roots,
      facts,
    ) => {
  let get = collect(literals, selected, roots, facts);
  let cycle = failed(Cycle, lazy([]), lazy([]));
  let demands = (resolve, ctx, c) => {
    let result =
      switch (c.demands) {
      | [] => solved(reference(fst(c.key), snd(c.key)), lazy([]))
      | [_, ..._] as ds =>
        let ds =
          from_neighbors(
            ctx,
            literals,
            at_head(ctx, List.map(ds, ~f=in_context(ctx))),
          );
        let ds = c.selects ? open_labels(ctx, literals, ds) : ds;
        settle(
          ctx,
          List.map(ds, ~f=expand(export(at_binder), get, resolve, ctx)),
        );
      };
    Id.Map.is_empty(c.limits)
      ? result
      : failed(
          ComparisonLimit,
          lazy([]),
          lazy(
            Id.Map.fold(
              c.limits,
              ~init=Lazy.force(result.sources),
              ~f=(~key as id, ~data as ty, acc) =>
              [
                Typ.{
                  id,
                  ty,
                },
                ...acc,
              ]
            )
          ),
        );
  };
  let rec resolve = (ctx, c) =>
    switch (c.state) {
    | Done(scope, result) when phys_equal(ctx, scope) => result
    | Visiting => cycle
    | Done(_)
    | Pending =>
      c.state = Visiting;
      let result = demands(resolve, ctx, c);
      c.state = Done(ctx, result);
      result;
    };
  /* A cycle has the same error from every entry, but cutting the
     first back edge can hide the other side's alternatives. On query
     follow simple paths from the requested root, reusing every answer
     that does not depend on the cut. */
  let rec explain = (path, ctx, c) =>
    switch (c.state) {
    | Done(scope, result)
        when
          phys_equal(ctx, scope) && !Poly.equal(result.problem, Some(Cycle)) => result
    | Done(_)
    | Visiting
    | Pending =>
      let (id, parts) = c.key;
      visited(path, id, parts)
        ? cycle
        : demands(
            explain(Id.Map.add_multi(path, ~key=id, ~data=parts)),
            ctx,
            c,
          );
    };
  let answer = (ctx, id) => {
    let root = get(id, []);
    let result = resolve(ctx, root);
    switch (result.problem) {
    | Some(Cycle) =>
      let details = lazy(explain(Id.Map.empty, ctx, root));
      let from_root = field => lazy(Lazy.force(field(Lazy.force(details))));
      failed(Cycle, from_root(r => r.possible), from_root(r => r.sources));
    | Some(ComparisonLimit | Escape | Disagreement)
    | None => result
    };
  };
  /* Each use of a missing definition has its own type. Generalize
     across completed instances, keeping each call's results with its
     arguments. A conflict inside one instance remains a conflict. */
  let uses =
    Id.Map.fold(
      roots, ~init=Id.Map.empty, ~f=(~key as id, ~data as root: root, acc) =>
      root.instances && !Id.equal(root.site, id)
        ? Id.Map.add_multi(acc, ~key=root.site, ~data=id) : acc
    );
  Id.Map.mapi(
    roots,
    ~f=(~key as id, ~data as root) => {
      let { ctx, site, place, _ }: root = root;
      let result =
        switch (Id.Map.find(uses, id)) {
        | None => answer(ctx, id)
        | Some(ids) =>
          settle(~instances=Some(site), ctx, List.map(ids, ~f=answer(ctx)))
        };
      let result =
        switch (result.problem) {
        | None => at_branch(joined, continued, ctx, result.ty, result.sources)
        | Some(_) => result
        };
      {
        site,
        place,
        ty: result.ty,
        sources: result.sources,
        conflict: result.problem,
        choices:
          switch (result.problem) {
          | None => lazy([])
          /* A vector is a solution, never an insertion choice. */
          | Some(_) =>
            lazy(
              List.filter(Lazy.force(result.possible), ~f=t =>
                List.is_empty(TypWalk.hidden_in(t))
              )
            )
          },
      };
    },
  );
};

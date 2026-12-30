open Definition;

/* The number of each text that says what something is made of, and of a type
   that goes on as a recursive definition does, the code of that and its
   parameters by their places among the type's.

   VALID in every context, for good: a text has the numbers of the parts, and no
   name in it. */
let numbers = Hashtbl.create((module String));
let unrolled = Hashtbl.create((module Int));

let number = text =>
  Hashtbl.find_or_add(numbers, text, ~default=() =>
    Hashtbl.length(numbers) + 1
  );

/* What was just found of a part. */
let known = found =>
  switch (found) {
  | Some(it) => it
  | None => Part.impossible("a part that was gone through is not known")
  };

/* What the binder of a head binds, in the parts right under it. */
let bound = (-1);
let is_bound =
  fun
  | An_unknown(Around(up, _) | Self_around(up)) => up == bound
  | An_unknown(Self_outside(_) | New(_))
  | A_name(_) => false;

let opened = (s, part: Part.t, env, ~by: int => unknown, ~self: unknown) => {
  switch (part.around) {
  | [Params(n), ..._] =>
    let args = Array.init(n, ~f=i => Unknown_type(by(i)));
    value(s, part, [Args(args), ...env]);
  | [Members(signature), ..._] =>
    let typ = lazy(Some(value(s, Lazy.force(signature), env)));
    value(s, part, [Self(at_root(The(self), typ)), ...env]);
  /* It has no name of those around it (Part.of_typ). */
  | [] => value(s, part, [])
  };
};

let place = (what, vars) =>
  switch (List.findi(vars, ~f=(_, x) => equal_needed(what, x))) {
  | Some((i, _)) => i
  | None => Part.impossible("a variable that was not counted")
  };
let places = (xs, ~among) => List.map(xs, ~f=x => place(x, among));

let variable = what => {
  id: 0,
  vars: [what],
};

let union = (xs, ys) =>
  List.fold(ys, ~init=xs, ~f=(xs, y) =>
    List.mem(xs, y, ~equal=equal_needed) ? xs : xs @ [y]
  );

/* What [text] says, made of [keys]. */
let made_of = (text, keys: list(key)): key => {
  let all = List.fold(keys, ~init=[], ~f=(vars, k) => union(vars, k.vars));
  let vars = List.filter(all, ~f=x => !is_bound(x));
  let at = x =>
    switch (x) {
    | An_unknown(Around(_, i)) when is_bound(x) => "b" ++ Int.to_string(i)
    | An_unknown(Self_around(_)) when is_bound(x) => "s"
    | _ => Int.to_string(place(x, vars))
    };
  let of_key = ({ id, vars }) =>
    Int.to_string(id)
    ++ "("
    ++ String.concat(~sep=",", List.map(vars, ~f=at))
    ++ ")";
  let id = number(String.concat([text, ...List.map(keys, ~f=of_key)]));
  switch (Hashtbl.find(unrolled, id)) {
  | Some((code, order)) => {
      id: code,
      vars: List.map(order, ~f=List.nth_exn(vars)),
    }
  | None => {
      id,
      vars,
    }
  };
};

type argument =
  | Type(value)
  | Module(path);
let argument = (env, what): argument =>
  switch (what) {
  | An_unknown(Around(up, i)) =>
    switch (List.nth(env, up)) {
    | Some(Args(args)) => Type(args[i])
    | Some(Self(_))
    | None => Part.impossible("a parameter without its binder")
    }
  | An_unknown(Self_around(up)) =>
    switch (List.nth(env, up)) {
    | Some(Self(p)) => Module(p)
    | Some(Args(_))
    | None => Part.impossible("a module without its signature")
    }
  | An_unknown((New(_) | Self_outside(_)) as x) => Type(Unknown_type(x))
  | A_name(x) => Type(Made(Variable(Named(x))))
  };

/* What is found of the parts by [written], which goes over the calls in each. */
let rec key = (s, v: value): key =>
  switch (v) {
  | Unknown_type(x) => variable(An_unknown(x))
  | Made(Variable(Named(x))) => variable(A_name(x))
  | Made(head) => key_of_head(s, head)
  | Closure({ key: Some((round, key)), _ })
      when round == search.round || round == for_good => key
  | Closure(c) =>
    let { code, params, is, _ } = written(s, c.part);
    let key =
      switch (is) {
      | Some(what) => key_of_argument(s, argument(c.env, what))
      | None =>
        let keys =
          List.map(params, ~f=({ what, _ }) =>
            key_of_argument(s, argument(c.env, what))
          );
        let vars =
          List.filter_map(keys, ~f=k => k.id == 0 ? List.hd(k.vars) : None);
        /* At variables it is what is written there. */
        List.length(vars) == List.length(keys)
        && !List.contains_dup(vars, ~compare=Poly.compare)
          ? {
            id: code,
            vars,
          }
          : made_of("@" ++ Int.to_string(code), keys);
      };
    c.key = Some((search.settling ? search.round : for_good, key));
    key;
  }
and key_of_argument = (s, x: argument) =>
  switch (x) {
  | Type(v) => key(s, v)
  | Module({ root: The(x), steps: [], _ }) => variable(An_unknown(x))
  | Module({ path_key: Some((round, key)), _ })
      when round == search.round || round == for_good => key
  | Module(p) =>
    let key = key_of_parts(s, parts_of_path(p));
    p.path_key = Some((search.settling ? search.round : for_good, key));
    key;
  }
and key_of_head = (s, head) => key_of_parts(s, parts_of(s, head))
and key_of_parts = (s, (text, parts)) =>
  made_of(
    text,
    List.map(
      parts,
      ~f=
        fun
        | Value(v)
        | In_a_path(v) => key(s, v)
        | An_argument(p) => key_of_argument(s, Module(p))
        | Variable_of({ what, _ }) => variable(what)
        | Under(part, env)
        | In_a_hole(part, env) =>
          key(
            s,
            opened(
              s,
              part,
              env,
              ~by=i => Around(bound, i),
              ~self=Self_around(bound),
            ),
          ),
    ),
  )
/* The calls that a type is made of, but for what is not needed. */
and calls = (s, v: value): list(closure) => {
  let seen = ref([]);
  let seen_paths = ref([]);
  let rec of_value = v =>
    switch (v) {
    | Unknown_type(_) => ()
    | Made(head) => of_parts(snd(parts_of(s, head)))
    | Closure(c) =>
      if (!List.mem(seen^, c, ~equal=phys_equal)) {
        seen := [c, ...seen^];
        List.iter(needs_of_part(s, c.part), ~f=({ what, _ }) =>
          switch (argument(c.env, what)) {
          | Type(v) => of_value(v)
          | Module(p) => of_path(p)
          }
        );
      }
    }
  and of_parts = parts =>
    List.iter(
      parts,
      ~f=
        fun
        | Value(v)
        | In_a_path(v) => of_value(v)
        | An_argument(p) => of_path(p)
        | Variable_of(_) => ()
        | Under(part, env)
        | In_a_hole(part, env) =>
          of_value(
            opened(
              s,
              part,
              env,
              ~by=i => Around(bound, i),
              ~self=Self_around(bound),
            ),
          ),
    )
  and of_path = p =>
    if (!List.mem(seen_paths^, p, ~equal=phys_equal)) {
      seen_paths := [p, ...seen_paths^];
      of_parts(snd(parts_of_path(p)));
    };
  of_value(v);
  List.rev(seen^);
}
and needs_of_part = (s, part: Part.t) =>
  switch (facts(s, part).needs) {
  | Some(needs) => needs
  | None =>
    ignore(needs(s, symbolic(s, part)): list(need));
    known(facts(s, part).needs);
  }
/* RULE. Definitions that are written alike, and name only such definitions, are
   one. What they are called says nothing, nor do parameters that are not needed,
   and the others are told by the order in which they come.

   Definitions that lead to each other are taken together, after all that they
   lead to besides (Tarjan). */
and written = (s, part: Part.t): written =>
  switch (facts(s, part).written) {
  | Some(it) => it
  | None =>
    let count = ref(0);
    let numbers = Hashtbl.create((module Int));
    let waiting = ref([]);
    let rec visit = (part: Part.t): int => {
      incr(count);
      let own = count^;
      Hashtbl.set(numbers, ~key=part.id, ~data=own);
      waiting := [part, ...waiting^];
      let head = head_of(s, symbolic(s, part));
      let next = calls(s, Made(head));
      let lowest =
        List.fold(next, ~init=own, ~f=(lowest, { part: p, _ }) =>
          Option.is_some(facts(s, p).written)
            ? lowest
            : min(
                lowest,
                switch (Hashtbl.find(numbers, p.id)) {
                | Some(n) => n
                | None => visit(p)
                },
              )
        );
      if (lowest == own) {
        let (group, others) =
          List.split_while(waiting^, ~f=p => !phys_equal(p, part));
        waiting := List.tl_exn(others);
        let is_cycle =
          !List.is_empty(group)
          || List.exists(next, ~f=c => phys_equal(c.part, part));
        is_cycle ? settle(s, [part, ...group]) : settle_one(s, part, head);
      };
      lowest;
    };
    ignore(visit(part): int);
    known(facts(s, part).written);
  }
/* The needs in the order of [vars]. */
and in_order = (s, part, vars) => {
  let needs = needs_of_part(s, part);
  List.filter_map(vars, ~f=x =>
    List.find(needs, ~f=({ what, _ }) => equal_needed(what, x))
  );
}
and settle_one = (s, part, head) => {
  let { id, vars } = key_of_head(s, head);
  facts(s, part).written =
    Some({
      code: id,
      params: in_order(s, part, vars),
      is:
        switch (head) {
        | Variable(Unknown_var(x)) => Some(An_unknown(x))
        | Variable(Named(x)) => Some(A_name(x))
        /* It is a type of its own. */
        | _ => None
        },
      grows: lazy(false),
    });
}
/* Definitions that lead to each other. First the order of their parameters: in
   rounds, each of which adds those that come up with the orders found so far.
   Then the codes: from one for all, in rounds, each of which tells apart what it
   can by the codes found so far, until none tells more. Both look at what is
   written only, so definitions written alike go through the same rounds.

   They can still differ below what the last round has seen. So the code is that
   of the round with what it made of each code before: if all these are the same,
   the same follows under each, for good. */
and settle = (s, group: list(Part.t)) => {
  let heads =
    List.map(group, ~f=part => (part, head_of(s, symbolic(s, part))));
  let set = (part: Part.t, code, vars) =>
    facts(s, part).written =
      Some({
        code,
        params: in_order(s, part, vars),
        is: None,
        grows: lazy(grows(s, heads)),
      });
  let so_far = (part: Part.t) => {
    let { code, params, _ } = known(facts(s, part).written);
    (code, List.map(params, ~f=({ what, _ }) => what));
  };
  let round = () => {
    search.round = search.round + 1;
    List.map(heads, ~f=((part, head)) => (part, key_of_head(s, head)));
  };
  let rec find_orders = () => {
    let more =
      List.map(
        round(),
        ~f=((part, { vars, _ })) => {
          let (_, before) = so_far(part);
          let after = union(before, vars);
          (part, after, List.length(after) > List.length(before));
        },
      );
    List.iter(more, ~f=((part, vars, _)) => set(part, 0, vars));
    if (List.exists(more, ~f=((_, _, is_more)) => is_more)) {
      find_orders();
    };
  };
  let rec find_codes = classes => {
    let next =
      List.map(
        round(),
        ~f=((part, { id, vars })) => {
          let (before, order) = so_far(part);
          let text =
            places(order, ~among=vars)
            |> List.map(~f=Int.to_string)
            |> String.concat(~sep=",");
          (
            part,
            before,
            number("/" ++ Int.to_string(id) ++ "/" ++ text),
            order,
          );
        },
      );
    List.iter(next, ~f=((part, _, code, order)) => set(part, code, order));
    let pairs =
      List.dedup_and_sort(
        List.map(next, ~f=((_, before, code, _)) => (before, code)),
        ~compare=Poly.compare,
      );
    List.length(pairs) == classes ? pairs : find_codes(List.length(pairs));
  };
  let go = () => {
    search.settling = true;
    List.iter(group, ~f=part => set(part, 0, []));
    find_orders();
    let rounds =
      find_codes(1)
      |> List.map(~f=((before, code)) =>
           Printf.sprintf("%d>%d", before, code)
         )
      |> String.concat(~sep=",");
    List.iter(
      group,
      ~f=part => {
        let (code, order) = so_far(part);
        set(part, number(Printf.sprintf("%d in %s", code, rounds)), order);
      },
    );
    /* What has the head of one of them is that one. */
    let keys = round();
    List.iter(
      keys,
      ~f=((part, { id, vars })) => {
        let (code, order) = so_far(part);
        Hashtbl.set(
          unrolled,
          ~key=id,
          ~data=(code, places(order, ~among=vars)),
        );
      },
    );
  };
  let after = () => {
    search.round = search.round + 1;
    search.settling = false;
  };
  switch (go()) {
  | () => after()
  /* What was found so far is no answer. */
  | exception e =>
    List.iter(group, ~f=part => facts(s, part).written = None);
    after();
    raise(e);
  };
}
/* RULE. A definition grows if a needed parameter comes back to itself with
   something around it, as `F(a)` calls `F([a])`, or a module as a member of
   itself. If none does, one question leads to finitely many. */
and grows = (s, heads: list((Part.t, head))): bool => {
  let is_in_group = (part: Part.t) =>
    List.exists(heads, ~f=((p, _)) => phys_equal(p, part));
  let steps =
    List.concat_map(heads, ~f=((from, head)) =>
      List.filter(calls(s, Made(head)), ~f=c => is_in_group(c.part))
      |> List.concat_map(~f=c =>
           List.concat_map(
             written(s, c.part).params,
             ~f=({ what, _ }) => {
               let { id, vars } = key_of_argument(s, argument(c.env, what));
               List.map(vars, ~f=x =>
                 ((from.id, x), (c.part.id, what), id != 0)
               );
             },
           )
         )
    );
  let same = ((p, x), (q, y)) => p == q && equal_needed(x, y);
  let reaches = (from, to_) => {
    let seen = ref([]);
    let rec go = x =>
      same(x, to_)
      || !List.mem(seen^, x, ~equal=same)
      && {
        seen := [x, ...seen^];
        List.exists(steps, ~f=((a, b, _)) => same(a, x) && go(b));
      };
    go(from);
  };
  List.exists(steps, ~f=((a, b, adds)) => adds && reaches(b, a));
};

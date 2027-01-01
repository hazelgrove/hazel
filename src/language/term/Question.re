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
  | A_name(_)
  | A_hole(_)
  | Of_nobody => false;

let opened = (s, part: Part.t, env, ~by: int => unknown, ~self: unknown) => {
  switch (part.around) {
  | [Params(xs), ..._] =>
    let args = Array.init(List.length(xs), ~f=i => Unknown_type(by(i)));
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
  | A_hole(id, path) => Type(Made(Unknown(Infer(id, path))))
  | Of_nobody => Part.impossible("a parameter that is nobody's")
  };

/* [all] in groups that lead to each other, a group after those that it leads to. Each
   is gone through once (Tarjan). */
let groups = (all: list(int), ~next: int => list(int)): list(list(int)) => {
  let numbers = Hashtbl.create((module Int));
  let waiting = Stack.create();
  let is_waiting = Hash_set.create((module Int));
  let found = ref([]);
  let rec visit = at => {
    let own = Hashtbl.length(numbers);
    Hashtbl.set(numbers, ~key=at, ~data=own);
    Stack.push(waiting, at);
    Hash_set.add(is_waiting, at);
    let after = next(at);
    let lowest =
      List.fold(after, ~init=own, ~f=(lowest, x) =>
        switch (Hashtbl.find(numbers, x)) {
        | None => min(lowest, visit(x))
        | Some(n) => Hash_set.mem(is_waiting, x) ? min(lowest, n) : lowest
        }
      );
    if (lowest == own) {
      let rec group = () => {
        let x = Stack.pop_exn(waiting);
        Hash_set.remove(is_waiting, x);
        x == at ? [x] : [x, ...group()];
      };
      found := [group(), ...found^];
    };
    lowest;
  };
  List.iter(all, ~f=at =>
    if (!Hashtbl.mem(numbers, at)) {
      ignore(visit(at): int);
    }
  );
  List.rev(found^);
};

/* What is found of the parts by [written], which goes over the calls in each. */
let rec key = (s, v: value): key =>
  switch (v) {
  | Unknown_type(x) => variable(An_unknown(x))
  | Made(Variable(Named(x))) => variable(A_name(x))
  | Made(Unknown(Infer(id, path))) => variable(A_hole(id, path))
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
and key_of_head = (s, head) =>
  key_of_parts(s, parts_of(~casts=s.casts, head))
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
and calls = (s, v: value): list(closure) => calls_in(s, [Type(v)])
and calls_in = (s, args: list(argument)): list(closure) => {
  let seen = ref([]);
  let seen_paths = ref([]);
  let rec of_value = v =>
    switch (v) {
    | Unknown_type(_) => ()
    | Made(head) => of_parts(snd(parts_of(~casts=s.casts, head)))
    | Closure(c) =>
      if (!List.mem(seen^, c, ~equal=phys_equal)) {
        seen := [c, ...seen^];
        List.iter(needed_by(s, c), ~f=of_argument);
      }
    }
  and of_argument = arg =>
    switch (arg) {
    | Type(v) => of_value(v)
    | Module(p) => of_path(p)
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
  List.iter(args, ~f=of_argument);
  List.rev(seen^);
}
/* What stands for what [c] needs. A head is known by this and by the part that is
   written so, however many calls lead to it. */
and needed_by = (s, c: closure): list(argument) =>
  List.map(needs_of_part(s, c.part), ~f=({ what, _ }) =>
    argument(c.env, what)
  )
/* The parts that the calls in a head are of. */
and parts_called = (s, { head, at, _ }: seen): list(Part.t) => {
  let parts = List.map(~f=(c: closure) => c.part);
  switch (at) {
  | Closure(c) =>
    let facts = facts(s, c.part);
    let in_part =
      switch (facts.parts_called) {
      | Some(found) => found
      | None =>
        let head = head_of(s, symbolic(s, c.part));
        let found = parts(calls(s, Made(head)));
        facts.parts_called = Some(found);
        found;
      };
    in_part @ parts(calls_in(s, needed_by(s, c)));
  | Unknown_type(_)
  | Made(_) => parts(calls(s, Made(head)))
  };
}
/* What may be given to it. That a signature around has nobody to be is none. */
and needs_of_part = (s, part: Part.t) => {
  let needs =
    switch (facts(s, part).needs) {
    | Some(needs) => needs
    | None =>
      ignore(needs(s, symbolic(s, part)): list(need));
      known(facts(s, part).needs);
    };
  List.filter(needs, ~f=({ what, _ }) => !equal_needed(what, Of_nobody));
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
      let seen = look(s, symbolic(s, part));
      let next = parts_called(s, seen);
      let lowest =
        List.fold(next, ~init=own, ~f=(lowest, p: Part.t) =>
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
          !List.is_empty(group) || List.mem(next, part, ~equal=phys_equal);
        is_cycle
          ? settle(s, [part, ...group]) : settle_one(s, part, seen.head);
      };
      lowest;
    };
    ignore(visit(part): int);
    known(facts(s, part).written);
  }
/* RULE. A definition comes back to itself if its [body] is met again in what is
   written out below it: on the way to the head of a part, or in the function or an
   argument of a call on that way, needed or not. What an entry is taken of, or what is extended, is
   written out only with a call that stays, which is one that comes back itself. So these are found
   from none, in rounds, until one adds none.

   The parts are those of the text, so this does not depend on arguments: what a
   parameter stands for is an argument of a call that was met. */
and comes_back = (s, body: Part.t): bool =>
  switch (facts(s, body).circle) {
  | Some(circle) => !Hash_set.is_empty(circle)
  | None =>
    /* The parts that are written out below each. */
    let below = Hashtbl.create((module Int));
    /* Of these it is told once more is known. */
    let waiting = ref([]);
    /* The circle that each is on, of those found now and of those that are known. From
       a known one it goes no further: what leads there comes back over it only if it
       is on the circle of that one, though it can be new in this scope. */
    let found = Hashtbl.create((module Int));
    let known = Hashtbl.create((module Int));
    let rec visit = (part: Part.t) =>
      switch (facts(s, part).circle) {
      | Some(circle) => Hashtbl.set(known, ~key=part.id, ~data=circle)
      | None when Hashtbl.mem(below, part.id) => ()
      | None =>
        Hashtbl.set(below, ~key=part.id, ~data=(part, []));
        let seen = look(s, symbolic(s, part));
        /* The parts in a head are led to by the part that is written so. */
        let (on_the_way, in_head) =
          switch (seen.at) {
          | Closure({ part: p, _ } as head) when !phys_equal(p, part) => (
              seen.calls @ [head],
              [],
            )
          | Closure(_)
          | Unknown_type(_)
          | Made(_) => (seen.calls, parts_in(seen.head))
          };
        let on_the_way =
          List.filter_map(on_the_way, ~f=({ part: p, _ }) =>
            phys_equal(p, part) ? None : Some(p)
          );
        waiting := [(part, seen), ...waiting^];
        lead(part, on_the_way @ arguments(s, seen) @ in_head);
      }
    and lead = (part: Part.t, parts) => {
      let (_, before) = Hashtbl.find_exn(below, part.id);
      Hashtbl.set(
        below,
        ~key=part.id,
        ~data=(part, List.map(parts, ~f=(p: Part.t) => p.id) @ before),
      );
      List.iter(parts, ~f=visit);
    };
    let circle_of = id =>
      switch (Hashtbl.find(known, id)) {
      | Some(_) as circle => circle
      | None => Hashtbl.find(found, id)
      };
    let is_staying = (part: Part.t) =>
      switch (facts(s, part).circle) {
      | Some(circle) => !Hash_set.is_empty(circle)
      | None =>
        circle_of(part.id)
        |> Option.exists(~f=circle => !Hash_set.is_empty(circle))
      };
    let next = at =>
      Hashtbl.find(below, at) |> Option.value_map(~default=[], ~f=snd);
    let circle_with = (at, group) => {
      let after = List.concat_map(group, ~f=next);
      let of_next =
        List.find_map(after, ~f=id =>
          circle_of(id) |> Option.filter(~f=Hash_set.mem(_, at))
        );
      switch (of_next, group) {
      | (Some(circle), _) => circle
      | (None, [_]) when !List.mem(after, at, ~equal=Int.equal) =>
        Hash_set.create((module Int))
      | (None, _) => Hash_set.of_list((module Int), group)
      };
    };
    let rec settle = () => {
      Hashtbl.clear(found);
      groups(Hashtbl.keys(below), ~next)
      |> List.iter(~f=group =>
           switch (group) {
           | [] => ()
           | [at, ..._] =>
             let circle = circle_with(at, group);
             List.iter(group, ~f=id =>
               Hashtbl.set(found, ~key=id, ~data=circle)
             );
           }
         );
      let (ready, rest) =
        List.partition_tf(waiting^, ~f=((_, seen)) =>
          Option.is_some(first_staying(~is_staying, s, seen))
        );
      waiting := rest;
      List.iter(ready, ~f=((part, { calls, _ })) =>
        lead(part, List.concat_map(calls, ~f=c => Part.operands(c.part)))
      );
      if (!List.is_empty(ready)) {
        settle();
      };
    };
    visit(body);
    settle();
    Hashtbl.iter(below, ~f=((part, _)) =>
      facts(s, part).circle = circle_of(part.id)
    );
    is_staying(body);
  }
/* The functions that are applied on the way to a head, and all arguments that were
   given on it, also to what an entry is taken of: they can be in the head. */
and arguments = (s, seen: seen): list(Part.t) =>
  List.concat_map(on_the_way(s, seen), ~f=({ part, _ } as c) =>
    switch (part.form) {
    | Apply(fn, args) =>
      List.mem(seen.calls, c, ~equal=phys_equal) ? [fn, ...args] : args
    /* Nothing else has arguments. */
    | _ => []
    }
  )
/* Typ.normalize retains the types of signature holes even when static
   comparison ignores them. A call can return through just such a type. */
and parts_in = (head): list(Part.t) =>
  List.concat_map(
    snd(parts_of(~casts=true, head)),
    ~f=
      fun
      | Value(Closure({ part, _ }))
      | In_a_path(Closure({ part, _ }))
      | Under(part, _)
      | In_a_hole(part, _) => [part]
      | Value(Made(head))
      | In_a_path(Made(head)) => parts_in(head)
      | Value(Unknown_type(_))
      | In_a_path(Unknown_type(_))
      /* The path of an abstract type stays as it is. */
      | An_argument(_)
      | Variable_of(_) => [],
  )
/* The first call on the way to a head that comes back to itself. What a call is
   reduced to next is the body of its definition. An application comes back if its
   function does: the body of any other is gone through, as `F(T)` is for
   `type T = F(T)`. So does an extension if what it extends does, or if
   it is met again itself, as in `type T = (T ... (b=Int), x=Int)`.

   These are the least set, so what is asked for its own answer adds none to it: `T`
   does not come back in `type T = T ... (a=Int)`, which has no head.

   [asked]: the applications and extensions that were asked, each once in a search,
   whatever its arguments are. For the answer does not depend on them: the way to the
   head of what is applied or extended goes over no parameter of a definition around it.
   Such a one has no known entries and takes no types: that is an error, and `?`. */
and first_staying =
    (
      ~asked=Hash_set.create((module Int)),
      ~is_staying,
      s,
      { calls, at, _ }: seen,
    )
    : option(closure) => {
  let stays = ({ part, env, _ }: closure, next) => {
    let does = p =>
      look(s, value(s, p, env))
      |> first_staying(~asked, ~is_staying, s)
      |> Option.is_some;
    let is_new = () => {
      let is_new = !Hash_set.mem(asked, part.id);
      Hash_set.add(asked, part.id);
      is_new;
    };
    switch (part.form) {
    | Apply(fn, _) => is_new() && does(fn)
    | Extend(a, b) => is_staying(part) || is_new() && (does(a) || does(b))
    | Rec(_)
    | Again(_)
    | Project(_)
    | Member(_)
    | Own(_) => Option.exists(next, ~f=is_staying)
    /* They stand for another type and are no call, or are a head. */
    | Name(_)
    | Param(_)
    | Type_of(_)
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Label(_)
    | Outside(_)
    | List(_)
    | Arrow(_)
    | Prod(_)
    | Sum(_)
    | Abs(_)
    | Poly(_)
    | Sig(_) => false
    };
  };
  let rec first = (calls: list(closure)) =>
    switch (calls) {
    | [] => None
    | [c, ...rest] =>
      let next =
        switch (rest, at) {
        | ([next, ..._], _)
        | ([], Closure(next)) => Some(next.part)
        | ([], Unknown_type(_) | Made(_)) => None
        };
      stays(c, next) ? Some(c) : first(rest);
    };
  first(calls);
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
        | Unknown(Infer(id, path)) => Some(A_hole(id, path))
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
  /* Zero denotes a single variable. A recursive call can already carry
     several variables while their order is being found. Keep its code
     distinct from zero and from the positive numbers of settled texts. */
  let provisional = (-1);
  let heads =
    List.map(group, ~f=part => (part, look(s, symbolic(s, part))));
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
    let found = Hashtbl.Poly.create();
    let key_of_seen = ({ head, at, _ }: seen) =>
      switch (at) {
      | Closure(c) =>
        let args = List.map(needed_by(s, c), ~f=key_of_argument(s));
        Hashtbl.find_or_add(found, (c.part.id, args), ~default=() =>
          key_of_head(s, head)
        );
      | Unknown_type(_)
      | Made(_) => key_of_head(s, head)
      };
    List.map(heads, ~f=((part, seen)) => (part, key_of_seen(seen)));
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
    List.iter(more, ~f=((part, vars, _)) => set(part, provisional, vars));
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
    List.iter(group, ~f=part => set(part, provisional, []));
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
and grows = (s, heads: list((Part.t, seen))): bool => {
  let is_in_group = (part: Part.t) =>
    List.exists(heads, ~f=((p, _)) => phys_equal(p, part));
  let steps =
    List.concat_map(heads, ~f=((from, { head, _ }: seen)) =>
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

let recursive_call = s => first_staying(~is_staying=comes_back(s), s);

/* The first call P(Int) need not itself be on the cycle: it can lead
   to P([a]) in the body. Follow the same edges as [written], once per
   part of the text, however many arguments it is called at. */
let grows = (s, v) => {
  let seen = Hash_set.create((module Int));
  let rec visit = (part: Part.t) =>
    if (Hash_set.mem(seen, part.id)) {
      false;
    } else {
      Hash_set.add(seen, part.id);
      Lazy.force(written(s, part).grows)
      || List.exists(parts_called(s, look(s, symbolic(s, part))), ~f=visit);
    };
  List.exists(calls(s, v), ~f=c => visit(c.part));
};

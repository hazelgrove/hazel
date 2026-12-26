/* A probe shows a term in the inline printer's syntax. Try it whole first,
   stopping the walk before an arbitrarily large value gets to the printer.
   Otherwise print the form with holes, then fill them in reading order.
   Every trial is printed in its actual context, including the siblings
   already chosen. A cut can change both spacing and grouping. */
open Util;
open Language;
open Grammar;

let flat_ellipses = "…";
let columns = Unicode.Width.columns_of_string;
let ellipsis_cost = columns(flat_ellipses);

/* Whether the first characters of a decimal show its size: a point is among
   them, and not only zeros. */
let shows_size = (head: string): bool =>
  String.contains(head, '.')
  && String.exists(head, ~f=c => Char.between(c, ~low='1', ~high='9'));

/* The text of a number, cut to `width` columns. Digits are cut off its end
   (`0.333…`) unless that hides its size: when no point is left, so that any
   number of digits could follow, or nothing but zeros. Then it is a mantissa
   and a power of ten (`1.234…e19`), with an ellipsis if digits are missing,
   and with no room for that a bare ellipsis. */
let shorten_number = (~width: int, text: string): string => {
  let is_nonzero = c => Char.between(c, ~low='1', ~high='9');
  let cut = String.prefix(text, width - ellipsis_cost);
  if (String.length(text) <= width) {
    text;
  } else if (shows_size(cut)) {
    cut ++ flat_ellipses;
  } else {
    let (sign, unsigned) =
      switch (String.chop_prefix(text, ~prefix="-")) {
      | Some(unsigned) => ("-", unsigned)
      | None => ("", text)
      };
    let (whole, fraction) =
      String.lsplit2(unsigned, ~on='.')
      |> Option.value(~default=(unsigned, ""));
    let digits = whole ++ fraction;
    switch (String.lfindi(digits, ~f=(_, c) => is_nonzero(c))) {
    /* zero, an infinity or nan */
    | None => flat_ellipses
    | Some(first) =>
      let digits =
        String.drop_prefix(digits, first)
        |> String.rstrip(~drop=Char.equal('0'));
      let power = "e" ++ string_of_int(String.length(whole) - 1 - first);
      let mantissa = n =>
        sign
        ++ String.prefix(digits, 1)
        ++ (n > 1 ? "." ++ String.sub(digits, ~pos=1, ~len=n - 1) : "");
      let count = String.length(digits);
      let exact = mantissa(count) ++ power;
      if (String.length(exact) <= width) {
        exact;
      } else {
        /* The columns left for a mantissa: one digit takes one, and `n` of
           them take `n + 1`, for the point. */
        let room =
          width - ellipsis_cost - String.length(power) - String.length(sign);
        room >= 1 && count >= 2
          ? mantissa(min(count - 1, max(1, room - 1)))
            ++ flat_ellipses
            ++ power
          : flat_ellipses;
      };
    };
  };
};

/* Leave the ellipsis on a grapheme boundary. Even if just a label's quotes
   didn't fit, leave out at least the last character. */
let prefix = (width, s) => {
  let clusters = Unicode.to_list(s);
  let rec take = (left, xs, acc) =>
    switch (xs) {
    | []
    | [_] => String.concat(List.rev([flat_ellipses, ...acc]))
    | [x, ...xs] =>
      let rest = left - Unicode.Width.columns_of_cluster(x);
      rest < 0 ? take(0, [], acc) : take(rest, xs, [x, ...acc]);
    };
  take(width - ellipsis_cost, clusters, []);
};

/* Keep the token's sort. An Invalid would colour a perfectly good number
   red. For a cut field name the recorded spelling tells label_to_seg to
   leave the backticks off. */
let exp = (s): Any.t => Exp(Exp.fresh(Var(s)));
let pat = (s): Any.t => Pat(IdTagged.fresh(Var(s): Pat.term));
let typ = (s): Any.t => Typ(Typ.fresh(Var(TyVar.of_written(s))));
let label = (s): Any.t => {
  let annotation = IdTagged.IdTag.fresh();
  Label({
    term: Label(s),
    annotation: {
      ...annotation,
      lexeme: Some(s),
    },
  });
};

let hole = (x: Any.t): Any.t =>
  switch (x) {
  | Exp(_) => exp(flat_ellipses)
  | Pat(_) => pat(flat_ellipses)
  /* A type variable can be the name in a sum. TermBase maps that name
     as a variable, and replacing it by another form loses its argument. */
  | Typ({ term: Var(_), _ }) => typ(flat_ellipses)
  | Typ(_) => Typ(Typ.fresh(Unknown(Internal)))
  | TPat(_) => TPat(IdTagged.fresh(EmptyHole: TPat.term))
  | Label(_) => label(flat_ellipses)
  /* As the item that stands for the rest of them: see [sequence]. */
  | Mod(_) => Mod(IdTagged.fresh(Invalid(flat_ellipses): Mod.term))
  | Sig(_) => Sig(IdTagged.fresh(Invalid(flat_ellipses): Sig.term))
  | MPat(_) => MPat(IdTagged.fresh(EmptyHole: MPat.term))
  | Rul(_) => Rul(IdTagged.fresh(Invalid(flat_ellipses): Rul.term))
  | Drv(_)
  | Any(_) => x
  };

let as_exp = x => Option.value_exn(Any.is_exp(x));
let as_pat = x => Option.value_exn(Any.is_pat(x));
let as_typ = x => Option.value_exn(Any.is_typ(x));

/* The continuation from TermBase already knows how to rebuild each form.
   Enter the root once and stop at each immediate child. */
let layer = (root, f: Any.t => Any.t) => {
  let first = ref(true);
  let visit = (wrap, unwrap, descend, x) =>
    if (first^) {
      first := false;
      descend(x);
    } else {
      unwrap(f(wrap(x): Any.t));
    };
  Any.map_term(
    ~f_exp=visit(x => Exp(x), as_exp),
    ~f_pat=visit(x => Pat(x), as_pat),
    ~f_typ=visit(x => Typ(x), as_typ),
    ~f_tpat=visit(x => TPat(x), x => Option.value_exn(Any.is_tpat(x))),
    ~f_mod=visit(x => Mod(x), x => Option.value_exn(Any.is_mod(x))),
    ~f_sig=visit(x => Sig(x), x => Option.value_exn(Any.is_sig(x))),
    ~f_mpat=
      visit(
        x => MPat(x),
        fun
        | MPat(x) => x
        | Exp(_)
        | Pat(_)
        | Typ(_)
        | TPat(_)
        | Rul(_)
        | Drv(_)
        | Mod(_)
        | Sig(_)
        | Label(_)
        | Any(_) => assert(false),
      ),
    ~f_rul=
      visit(
        x => Rul(x),
        fun
        | Rul(x) => x
        | Exp(_)
        | Pat(_)
        | Typ(_)
        | TPat(_)
        | Drv(_)
        | Mod(_)
        | Sig(_)
        | MPat(_)
        | Label(_)
        | Any(_) => assert(false),
      ),
    ~f_label=
      visit(
        x => Label(x),
        fun
        | Label(x) => x
        | Exp(_)
        | Pat(_)
        | Typ(_)
        | TPat(_)
        | Rul(_)
        | Drv(_)
        | Mod(_)
        | Sig(_)
        | MPat(_)
        | Any(_) => assert(false),
      ),
    root,
  );
};

/* Values have no source syntax for closures and errors. Keep their usual
   probe names. Projectors and casts don't appear in samples. */
let rec value = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | Projector(_, x)
  | Asc(x, _)
  | Closure(_, x) => value(x)
  | Fun(_, _, _, name) =>
    Exp.fresh(Var("<" ++ Option.value(name, ~default="function") ++ ">"))
  | BuiltinFun(name) => Exp.fresh(Var("<" ++ name ++ ">"))
  | DynamicErrorHole(_, error) =>
    Exp.fresh(Invalid("<" ++ InvalidOperationError.show(error) ++ ">"))
  | DrvQuote(_) => Exp.fresh(Var("<drv term>"))
  /* These types are evaluation metadata. They can be much larger than the
     value, and are never printed. */
  | ListLit((xs, _)) => {
      ...e,
      term: ListLit((xs, Typ.unsettled)),
    }
  | Cons(a, b, _) => {
      ...e,
      term: Cons(a, b, Typ.unsettled),
    }
  | ListConcat(a, b, _) => {
      ...e,
      term: ListConcat(a, b, Typ.unsettled),
    }
  | Constructor(c, _) => {
      ...e,
      term: Constructor(c, None),
    }
  /* Preserve syntax by default. The projector printer already knows how
     to render every source form. Only runtime wrappers need removal. */
  | _ => e
  };

let rec pattern = (p: Pat.t) =>
  switch (p.term) {
  | Asc(p, _) => pattern(p)
  /* Only an ascription wraps a pattern in an invisible type. */
  | _ => p
  };

/* A cheap guard, not a width estimate. A visible node has at least one
   token, except for groups and entries sharing one with their parent.
   Abort rather than mapping the tail of a huge list or expanding a DAG. */
exception Large;
let guard = limit => {
  let left = ref(4 * limit + 8);
  () => {
    decr(left);
    if (left^ < 0) {
      raise(Large);
    };
  };
};
let whole = (~cleanup, limit, node) => {
  let check = guard(limit);
  let step = (k, x) => {
    check();
    k(x);
  };
  /* Probe cleanup applies to values. In particular a signature's
     ascribed patterns belong to the type and must keep their types,
     also where the type is part of a value. */
  let cleaning = ref(cleanup);
  let step_typ = (k, x) => {
    let outside = cleaning^;
    cleaning := false;
    let x = step(k, x);
    cleaning := outside;
    x;
  };
  try({
    let prepared =
      Any.map_term(
        ~f_exp=(k, x) => step(k, cleaning^ ? value(x) : x),
        ~f_pat=(k, x) => step(k, cleaning^ ? pattern(x) : x),
        ~f_typ=step_typ,
        ~f_tpat=step,
        ~f_mod=step,
        ~f_mpat=step,
        ~f_sig=step,
        ~f_rul=step,
        ~f_label=
          (k, x) =>
            step(
              k,
              {
                ...x,
                annotation: {
                  ...x.annotation,
                  lexeme: None,
                },
              },
            ),
        node,
      );
    Some(cleanup ? prepared : node);
  }) {
  | Large => None
  };
};

/* List cells don't carry their length. Count the spine once, never visiting
   the elements. Remember the answer only while that spine is live. */
let length = () => {
  let memo = PhysMemo.create();
  xs => PhysMemo.find_or_add(memo, xs, ~compute=() => List.length(xs));
};
let list_length = length();
let tuple_length = length();

/* A sequence can replace its tail with a single child. Lists and tuples of
   values keep the number omitted. Types and patterns use an unnumbered
   ellipsis. Restrict the ids too: the printer pads a sequence's comma ids. */
let count_note = n => flat_ellipses ++ "+" ++ string_of_int(n);
type sequence = {
  count: int,
  build: (int, bool) => Any.t,
  even: bool,
  least: int,
  numbered: bool,
};
let sequence = (limit, node: Any.t): option(sequence) => {
  let make = (~even=false, ~least=0, ~count=?, xs, put, last) => {
    let numbered = Option.is_some(count);
    let count =
      Option.value_or_thunk(count, ~default=() =>
        List.length(List.take(xs, limit + 1))
      );
    let build = (n, numbered) => {
      let mark = numbered ? count_note(count - n) : flat_ellipses;
      (put(n == count ? xs : List.take(xs, n) @ [last(mark)]): Any.t);
    };
    Some({
      count,
      build,
      even,
      least,
      numbered,
    });
  };
  let ann = (a: IdTagged.IdTag.t) => {
    ...a,
    ids: List.take(a.ids, limit + 1),
  };
  let e = s => as_exp(exp(s));
  let p = s => as_pat(pat(s));
  let t = s => as_typ(typ(s));
  switch (node) {
  | Exp({ term: ListLit(([_, ..._] as xs, ty)), annotation }) =>
    make(
      ~count=list_length(xs),
      xs,
      ys =>
        Exp({
          term: ListLit((ys, ty)),
          annotation: ann(annotation),
        }),
      e,
    )
  | Exp({ term: Tuple([_, ..._] as xs), annotation }) =>
    let even =
      List.for_all(
        List.take(xs, limit),
        ~f=
          fun
          | Grammar.Labeled(_) => true
          | Unlabeled(_) => false,
      );
    make(
      ~least=1,
      ~count=tuple_length(xs),
      ~even,
      xs,
      ys =>
        Exp({
          term: Tuple(ys),
          annotation: ann(annotation),
        }),
      s => Unlabeled(e(s)),
    );
  | Pat({ term: ListLit(xs), annotation }) =>
    make(
      xs,
      ys =>
        Pat({
          term: ListLit(ys),
          annotation: ann(annotation),
        }),
      s => p(s),
    )
  | Pat({ term: Tuple(xs), annotation }) =>
    make(
      ~least=1,
      xs,
      ys =>
        Pat({
          term: Tuple(ys),
          annotation: ann(annotation),
        }),
      s => Unlabeled(p(s)),
    )
  | Typ({ term: Prod(xs), annotation }) =>
    make(
      ~least=1,
      xs,
      ys =>
        Typ({
          term: Prod(ys),
          annotation: ann(annotation),
        }),
      s => Unlabeled(t(s)),
    )
  | Typ({ term: TypTuple(xs), annotation }) =>
    make(
      ~least=1,
      xs,
      ys =>
        Typ({
          term: TypTuple(ys),
          annotation: ann(annotation),
        }),
      t,
    )
  | Typ({ term: Sum(xs), annotation }) =>
    make(
      xs,
      ys =>
        Typ({
          term: Sum(ys),
          annotation: ann(annotation),
        }),
      s => ConstructorMap.Variant(s, ConstructorMap.empty_variant_ann, None),
    )
  | Typ({ term: Sig(xs), annotation }) =>
    make(
      xs,
      ys =>
        Typ({
          term: Sig(ys),
          annotation: ann(annotation),
        }),
      s => IdTagged.fresh(Invalid(s): Sig.term),
    )
  | Exp({ term: Module(xs), annotation }) =>
    make(
      xs,
      ys =>
        Exp({
          term: Module(ys),
          annotation: ann(annotation),
        }),
      s => IdTagged.fresh(Invalid(s): Mod.term),
    )
  /* A new form must keep all required children until its syntax has
     a way to replace a suffix with a single item of the right sort. */
  | _ => None
  };
};

/* Slots have distinct ids even when the original term shares children.
   Reading those ids from the segment avoids depending on the order in
   which OCaml evaluates constructor arguments. */
type slot = {
  original: Any.t,
  mutable shown: Any.t,
};

let skeleton = (limit, node) => {
  /* A sequence of empty slots says little about a list of strings, lists
     or constructor applications. Reserve their smallest recognizable forms
     before filling the earlier items. A small number no wider
     than a count is more useful whole. Include these in the prefix trial
     together so a row of numbers doesn't cost one print per number. */
  let minimum = (x: Any.t): Any.t =>
    switch (node: Any.t, x) {
    | (
        Exp({ term: ListLit(_), _ }),
        Exp({ term: Atom((Int(_) | Nat(_) | SInt(_)) as a), _ }),
      )
        when columns(Atom.to_literal(a)) <= columns(count_note(1)) => x
    | (Exp({ term: ListLit(_), _ }), Exp({ term: Atom(String(_)), _ })) =>
      Exp(Exp.fresh(Atom(String(flat_ellipses))))
    | (
        Exp({ term: ListLit(_), _ }),
        Exp({ term: ListLit(([_, ..._], _)), _ }),
      ) =>
      Exp(
        Exp.fresh(ListLit(([as_exp(exp(flat_ellipses))], Typ.unsettled))),
      )
    | (
        Exp({ term: ListLit(_), _ }),
        Exp({ term: Ap(Forward, { term: Constructor(_), _ }, _), _ }),
      ) =>
      Exp(
        Exp.fresh(
          Ap(
            Forward,
            as_exp(exp(flat_ellipses)),
            as_exp(exp(flat_ellipses)),
          ),
        ),
      )
    /* A fresh hole is the minimum for every sort without a reservation. */
    | _ => hole(x)
    };
  /* Stop even on variadic syntax with no prefix policy, such as a case
     expression with thousands of rules in a proof. */
  let check = guard(limit);
  let pending = ref([]);
  let bare =
    layer(
      node,
      original => {
        check();
        let shown =
          switch (original) {
          /* The tail marker already stands for everything omitted. */
          | Exp({ term: Var(n), _ })
              when String.is_prefix(n, ~prefix=flat_ellipses) => original
          /* Only synthesized expression markers already include a count. */
          | _ => minimum(original)
          };
        pending :=
          [
            {
              original,
              shown,
            },
            ...pending^,
          ];
        shown;
      },
    );
  let slots = List.rev(pending^);
  let fill = () => {
    let rest = ref(slots);
    layer(
      node,
      _ => {
        let slot = List.hd_exn(rest^);
        rest := List.tl_exn(rest^);
        slot.shown;
      },
    );
  };
  (bare, List.filter(slots, ~f=s => !phys_equal(s.original, s.shown)), fill);
};

/* Text cuts only. The quotes, if any, come from the printer too. */
let token = (node: Any.t): option(int => Any.t) => {
  let cut = (make, s) => Some(w => make(prefix(w, s)));
  let atom = (var, make, a) =>
    switch ((a: Atom.t)) {
    | String(s) =>
      let quotes = columns(Atom.to_literal(String("")));
      Some(
        w =>
          w <= quotes
            ? var(flat_ellipses)
            : make(String(prefix(w - quotes, s)): Atom.t),
      );
    | Bool(_) => cut(var, Atom.to_literal(a))
    | Int(_)
    | SInt(_)
    | Nat(_)
    | Float(_) =>
      Some(width => var(shorten_number(~width, Atom.to_literal(a))))
    };
  switch (node) {
  | Exp({ term: Atom(a), _ }) =>
    atom(exp, a => Exp(Exp.fresh(Atom(a))), a)
  | Pat({ term: Atom(a), _ }) =>
    atom(pat, a => Pat(IdTagged.fresh(Atom(a): Pat.term)), a)
  | Exp({ term: Invalid(s), _ }) =>
    cut(s => Exp(Exp.fresh(Invalid(s))), s)
  | Pat({ term: Invalid(s), _ }) =>
    cut(s => Pat(IdTagged.fresh(Invalid(s): Pat.term)), s)
  | Exp({
      term: Var(s) | Constructor(s, _) | LabelLit(s) | LivelitName(s),
      _,
    }) =>
    cut(exp, s)
  | Exp({ term: Undefined, _ }) => cut(exp, Token.undefined)
  | Pat({ term: Var(s) | Constructor(s, _) | LabelLit(s), _ }) =>
    cut(pat, s)
  | Typ({ term: Var(x), _ }) => cut(typ, TyVar.written(x))
  | Typ({ term: Label(s), _ }) => cut(typ, s)
  | TPat({ term: Var(x), _ }) =>
    cut(
      s => TPat(TPat.fresh(Var(TyVar.of_written(s)))),
      TyVar.written(x),
    )
  | Label({ term: Label(s) | Invalid(s), _ }) => cut(label, s)
  /* Only cut tokens with a known spelling and a sort-preserving
     replacement. Other syntax is opened through its children. */
  | _ => None
  };
};

/* On long sequences, spend the budget on complete leading items instead
   of printing a row of holes once for every child we put back. Interpolate
   between measured prefixes. This only chooses the next trial: the printer
   still has to accept that trial in context. A miss narrows the interval.
   After a miss, finish the bracket even if the items vary wildly: an
   overestimate at a larger budget must not discard a fitting prefix. */
let batch = (~cleanup, room, budget, width, offer, count, build) => {
  let trial = n =>
    Option.map(
      whole(~cleanup, room, build(n, true)),
      ~f=x => {
        let fits = Option.is_some(offer(x));
        (fits, width^);
      },
    );
  let cap = min(count - 1, room);
  let rec search = (n, w, step, hi, fuel) =>
    /* A measured miss bounds the search from above. In that case try
       at least one more item, switching to bisection after two guesses. */
    if (n < hi && w < budget && (hi < cap || step > 0)) {
      let next = fuel > 0 ? min(hi, n + max(1, step)) : (n + hi + 1) / 2;
      switch (trial(next)) {
      | Some((fits, measured)) =>
        let delta = max(1, measured - w);
        let project = left => left * (next - n) / delta;
        if (fits) {
          search(next, measured, project(budget - measured), hi, fuel - 1);
        } else {
          search(n, w, project(budget - w), next - 1, fuel - 1);
        };
      | None => search(n, w, 0, next - 1, 0)
      };
    };
  switch (trial(1)) {
  | Some((true, w)) =>
    search(1, w, 1, cap, 3);
    true;
  | Some((false, measured)) =>
    /* When even the first item is too wide, try one recognizable
       part of it before resorting to holes. A string can lose just
       the excess. A nested group can keep its first entry and count. */
    switch (build(1, true)) {
    | Exp({ term: ListLit(([first, ...tail], ty)), _ } as list) =>
      let partial =
        switch (first.term) {
        | Atom(String(_) as a) =>
          Option.map(token(Exp(first)), ~f=cut =>
            cut(max(1, columns(Atom.to_literal(a)) - (measured - budget)))
          )
        /* Structured items use their own prefix policy, if any. */
        | _ =>
          Option.bind(sequence(room, Exp(first)), ~f=seq =>
            seq.numbered && seq.count > 1
              ? whole(~cleanup, room, seq.build(1, true)) : None
          )
        };
      Option.exists(partial, ~f=x =>
        Option.is_some(
          offer(
            Exp({
              ...list,
              term: ListLit(([as_exp(x), ...tail], ty)),
            }),
          ),
        )
      );
    /* Only lists can replace an item without losing its field label. */
    | _ => false
    }
  | None => false
  };
};

/* Choose the largest prefix whose placeholders fit. A count can be
   longer than the last item it replaces, so try the whole group before
   bisecting. A single unnamed field would add an explicit _=, and a
   singleton group of arguments would become a different application. */
let group = (~cleanup, room, budget, width, node, offer) => {
  let trial = x => {
    switch (
      try(Some(skeleton(room, x))) {
      | Large => None
      }
    ) {
    | None => None
    | Some((bare, slots, fill)) =>
      Option.map(offer(bare), ~f=seg => (seg, slots, fill))
    };
  };

  switch (sequence(room, node)) {
  | None => (false, trial(node))
  | Some({ count, build, even, numbered, least }) =>
    /* On small groups the ordinary search can afford to reserve a
       minimum for every item. On large ones try a batch first, and
       if even one whole item fails, open just the first. */
    let many = numbered && count > 8;
    if (many && batch(~cleanup, room, budget, width, offer, count, build)) {
      (even, None);
    } else {
      let cap = many ? 1 : min(count, room);

      let rec search = (lo, hi, found) =>
        if (lo > hi) {
          found;
        } else {
          let mid = (lo + hi) / 2;
          switch (trial(build(mid, numbered))) {
          | Some(_) as yes => search(mid + 1, hi, yes)
          | None => search(lo, mid - 1, found)
          };
        };

      let found =
        switch (trial(build(cap, numbered))) {
        | Some(_) as yes => yes
        | None => search(least, cap - 1, None)
        };
      let selected =
        switch (found) {
        | None when numbered && least == 0 => trial(build(0, false))
        | Some(_)
        | None => found
        };
      (even, selected);
    };
  };
};

/* The printer determines the order. A record shares the extra space
   between fields, paying for a label before filling its value. */
let in_order = (budget, used, even, seg, slots, visit) => {
  let by_id =
    List.fold(slots, ~init=Id.Map.empty, ~f=(m, s) =>
      Id.Map.set(m, ~key=Any.rep_id(s.shown), ~data=s)
    );
  let ordered = List.filter_map(Segment.ids(seg), ~f=Id.Map.find(by_id));
  if (even) {
    let pairs = List.chunks_of(ordered, ~length=2);
    let fields = List.length(pairs);
    /* Divide what is left again before each field, so that the next ones get
       what a short field did not need. */
    List.iteri(
      pairs,
      ~f=(i, pair) => {
        let left = fields - i;
        let until = used^ + (budget - used^ + left - 1) / left;
        List.iter(pair, ~f=slot => visit(until, slot));
      },
    );
  } else {
    List.iter(ordered, ~f=slot => visit(budget, slot));
  };
};

/* A successful trial carries the segment along, so the caller doesn't need
   to print the winning candidate again. */
let shorten = (~render, available, root) => {
  let limit = max(1, available);
  let best = ref(None);
  let used = ref(0);
  let measured = ref(0);
  let try_show = (budget, node) => {
    let (seg, width) = render(node);
    measured := width;
    if (width <= budget) {
      best := Some((node, seg, width));
      used := width;
      Some(seg);
    } else {
      None;
    };
  };
  let rec grow = (~cleanup, budget, put, original, credit) => {
    /* As in [whole], nothing inside a type is cleaned up. */
    let (cleanup, node) =
      switch ((original: Any.t)) {
      | Exp(e) => (cleanup, cleanup ? Exp(value(e)) : original)
      | Pat(p) => (cleanup, cleanup ? Pat(pattern(p)) : original)
      | Typ(_) => (false, original)
      | TPat(_)
      | Rul(_)
      | Drv(_)
      | Mod(_)
      | Sig(_)
      | MPat(_)
      | Label(_)
      | Any(_) => (cleanup, original)
      };
    let offer = put(budget);
    /* A runtime numeric literal has no recorded lexeme. Its exact token
       comes from Atom.to_literal. Skip building a segment for thousands of
       digits only to discard it at every step of a drag. */
    let room = budget - used^ + credit;
    let too_long =
      switch (node) {
      | Exp({
          term: Atom((Int(_) | SInt(_) | Nat(_) | Float(_)) as a),
          annotation: { lexeme: None, _ },
        }) =>
        columns(Atom.to_literal(a)) > room
      /* Anything without that precise literal spelling needs the printer. */
      | _ => false
      };
    /* Each list item needs at least one visible token. Avoid sending
       the entire list to the printer when the work guard still permits it. */
    let many_items =
      switch (node) {
      | Exp({ term: ListLit((xs, _)), _ }) =>
        !List.is_empty(List.drop(xs, room))
      /* Only list literals can take this shortcut. The ordinary guard
         bounds work on every shape. */
      | _ => false
      };
    if (many_items
        || too_long
        || !
             Option.exists(whole(~cleanup, room, node), ~f=x =>
               Option.is_some(offer(x))
             )) {
      switch (token(node)) {
      | Some(cut) =>
        /* A cut may itself need a space next to another token. */
        let rec fit = w =>
          if (w > 0 && Option.is_none(offer(cut(w)))) {
            fit(w - 1);
          };
        fit(room);
      | None =>
        let (even, parts) =
          group(~cleanup, room, budget, measured, node, offer);
        Option.iter(
          parts,
          ~f=((seg, slots, fill)) => {
            let visit = (budget, slot) => {
              let put_child = (budget, x) => {
                let prev = slot.shown;
                slot.shown = x;
                let next = put(budget, fill());
                if (Option.is_none(next)) {
                  slot.shown = prev;
                };
                next;
              };
              let credit =
                switch (slot.shown) {
                | Exp({ term: Atom(String(_) as a), _ }) =>
                  columns(Atom.to_literal(a))
                /* Only string slots reserve a quoted token. Start every
                   other fill with credit for the mark it replaces. */
                | _ => ellipsis_cost
                };
              grow(~cleanup, budget, put_child, slot.original, credit);
            };
            in_order(budget, used, even, seg, slots, visit);
          },
        );
      };
    };
  };
  grow(~cleanup=true, limit, try_show, root, 0);
  switch (best^) {
  | Some(answer) => answer
  | None =>
    let x = hole(root);
    let (s, w) = render(x);
    (x, s, w);
  };
};

let abbreviate_exp = (~render, ~available=12, e) => {
  let (x, seg, w) =
    shorten(~render=x => render(as_exp(x)), available, Exp(e));
  (as_exp(x), seg, w);
};
let abbreviate_pat = (~render, ~available=12, p) => {
  let (x, _, w) =
    shorten(~render=x => render(as_pat(x)), available, Pat(p));
  (as_pat(x), w);
};
let abbreviate_typ = (~render, ~available=12, t) => {
  let (x, _, w) =
    shorten(~render=x => render(as_typ(x)), available, Typ(t));
  (as_typ(x), w);
};

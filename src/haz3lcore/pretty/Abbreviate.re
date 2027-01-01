/* A probe shows a term in the inline printer's syntax. Try a whole
   term or a list prefix, stopping the walk before an arbitrarily large
   value gets to the printer. Otherwise fill holes in reading order.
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
let cut_label = (s): Label.t => {
  let annotation = IdTagged.IdTag.fresh();
  {
    term: Label(s),
    annotation: {
      ...annotation,
      lexeme: Some(s),
    },
  };
};
let label = (s): Any.t => Label(cut_label(s));

let hole = (x: Any.t): Any.t =>
  switch (x) {
  | Exp(_) => exp(flat_ellipses)
  | Pat(_) => pat(flat_ellipses)
  /* A type variable also works in a sum's name position. Keep actual
     unknown types distinguishable from cuts in the display. */
  | Typ(_) => typ(flat_ellipses)
  | TPat(_) => TPat(TPat.fresh(Var(TyVar.of_written(flat_ellipses))))
  | Label(_) => label(flat_ellipses)
  /* As the item that stands for the rest of them: see [sequence]. */
  | Mod(_) => Mod(IdTagged.fresh(Invalid(flat_ellipses): Mod.term))
  | Sig(_) => Sig(IdTagged.fresh(Invalid(flat_ellipses): Sig.term))
  | Hyp(_) => Hyp(IdTagged.fresh(Var(flat_ellipses): Hyp.term))
  | MPat(_) => MPat(IdTagged.fresh(Var(flat_ellipses): MPat.term))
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
    /* TermBase already skips constructor annotations. The element types
       on list operations are also invisible, so never make them slots. */
    ~f_typ=
      switch ((root: Any.t)) {
      | Exp({ term: ListLit(_) | Cons(_) | ListConcat(_), _ }) => (
          (_, t) => t
        )
      | _ => visit(x => Typ(x), as_typ)
      },
    ~f_tpat=visit(x => TPat(x), x => Option.value_exn(Any.is_tpat(x))),
    ~f_mod=visit(x => Mod(x), x => Option.value_exn(Any.is_mod(x))),
    ~f_sig=visit(x => Sig(x), x => Option.value_exn(Any.is_sig(x))),
    ~f_hyp=visit(x => Hyp(x), x => Option.value_exn(Any.is_hyp(x))),
    ~f_mpat=visit(x => MPat(x), x => Option.value_exn(Any.is_mpat(x))),
    ~f_rul=visit(x => Rul(x), x => Option.value_exn(Any.is_rul(x))),
    ~f_label=visit(x => Label(x), x => Option.value_exn(Any.is_label(x))),
    root,
  );
};

/* Inside types keep syntax untouched. Elsewhere follow the probe setting
   before replacing any child that identifies an inserted wrapper. */
type cleanup =
  | Syntax
  | ShowImplicit
  | HideImplicit;
let cleanup_for = show => show ? ShowImplicit : HideImplicit;

/* The value in a failed operation can be elsewhere in the sample too, where
   nothing is wrong with it: in the operation it gets ids of its own. */
let own_error_ids = (e: Exp.t): Exp.t => {
  let f_exp = (continue, e: Exp.t) =>
    switch (e.term) {
    | DynamicErrorHole(operation, error) =>
      let operation = Exp.replace_all_ids(operation);
      let operation =
        switch (operation.term) {
        /* A call is written with the builtin's name, not as a function value. */
        | Ap(way, { term: BuiltinFun(name), _ } as fn, arg) => {
            ...operation,
            term: (
              Ap(
                way,
                {
                  ...fn,
                  term: Var(name),
                },
                arg,
              ): Exp.term
            ),
          }
        /* An operator has no name to print. */
        | _ => operation
        };
      {
        ...e,
        term: DynamicErrorHole(operation, error),
      };
    /* Nothing else is such an operation. */
    | _ => continue(e)
    };
  Exp.map_term(~f_exp, e);
};

/* Values have no source syntax for closures. Keep their usual probe names. An
   error stays around its operation, so that a view can mark that. Projectors and casts don't appear in samples. */
let rec value = (cleanup, e: Exp.t): Exp.t =>
  switch (cleanup) {
  | Syntax => e
  | ShowImplicit => visible(cleanup, e)
  | HideImplicit =>
    visible(cleanup, ImplicitQuantification.strip_exp_head(e))
  }
and visible = (cleanup, e: Exp.t): Exp.t =>
  switch (e.term) {
  | Filter(_, x)
  | Projector(_, x)
  | Asc(x, _)
  | Closure(_, x) => value(cleanup, x)
  | Fun(_, _, _, name) =>
    Exp.fresh(Var("<" ++ Option.value(name, ~default="function") ++ ">"))
  | BuiltinFun(name) => Exp.fresh(Var("<" ++ name ++ ">"))
  | DynamicErrorHole(_) => own_error_ids(e)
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
  /* All other forms keep their source syntax. */
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | TypFun(_)
  | Let(_)
  | Theorem(_)
  | Forall(_)
  | FixF(_)
  | TyAlias(_)
  | Use(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Seq(_)
  | Test(_)
  | HintedTest(_)
  | Parens(_)
  | UnOp(_)
  | BinOp(_)
  | Match(_)
  | TupleExtension(_)
  | Module(_)
  | ModuleExp(_) => e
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
/* Nothing under a type is probe data. In particular, signatures keep
   their pattern ascriptions. Count occurrences (even in a shared type)
   without preparing a replacement tree. For mixed sorts and sums use
   the regular walk so binders, variant names and pieces count too. */
let rec check_syntax = (check, node: Any.t) => {
  check();
  let simple = ty =>
    switch (Typ.written_term(ty)) {
    | List(_)
    | Arrow(_)
    | TypTuple(_)
    | TypParamAp(_)
    | ProdExtension(_)
    | Parens(_)
    | Projector(_)
    | Atom(_)
    | Label(_)
    | Deferral
    | DrvQuoteTy(_)
    | Var(_) => true
    /* Other forms need the full syntax walk to count binders, labels and pieces. */
    | _ => false
    };
  switch (node) {
  | Typ(t) when simple(t) =>
    List.iter(TypWalk.parts(t), ~f=t => check_syntax(check, Typ(t)))
  | _ =>
    ignore(
      layer(
        node,
        x => {
          check_syntax(check, x);
          x;
        },
      ),
    )
  };
};

let prepare = (~cleanup, ~check, ~syntax, node) => {
  let step = (k, x) => {
    check();
    k(x);
  };
  Any.map_term(
    ~f_exp=(k, x) => step(k, value(cleanup, x)),
    ~f_pat=(k, x) => step(k, pattern(x)),
    ~f_typ=
      (_, t) => {
        syntax(Typ(t));
        t;
      },
    ~f_tpat=step,
    ~f_mod=step,
    ~f_mpat=step,
    ~f_hyp=step,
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
};

let full_value = (~show_implicit_quantifiers=true, e) =>
  as_exp(
    prepare(
      ~cleanup=cleanup_for(show_implicit_quantifiers),
      ~check=() => (),
      ~syntax=_ => (),
      Exp(e),
    ),
  );

let whole = (~cleanup, limit, node) => {
  let check = guard(limit);
  let syntax = check_syntax(check);
  /* Even the commas would fill the room. Reject on the bounded spine
     before preparing any items, especially for a single omitted list. */
  try(
    {
      switch ((node: Any.t)) {
      | Exp({ term: ListLit((xs, _)), _ })
          when Option.is_some(List.nth(xs, max(0, limit))) =>
        raise(Large)
      | _ => ()
      };
      if (Poly.(cleanup != Syntax)) {
        Some(prepare(~cleanup, ~check, ~syntax, node));
      } else {
        syntax(node);
        Some(node);
      };
    }
  ) {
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
  | Typ(ty) =>
    let annotation = Grammar.written(ty).annotation;
    switch (Typ.written_term(ty)) {
    | Prod(xs) =>
      make(
        ~least=1,
        xs,
        ys =>
          Typ(
            Grammar.typ({
              term: Prod(ys),
              annotation: ann(annotation),
            }),
          ),
        s => Unlabeled(t(s)),
      )
    | TypTuple(xs) =>
      make(
        ~least=1,
        xs,
        ys =>
          Typ(
            Grammar.typ({
              term: TypTuple(ys),
              annotation: ann(annotation),
            }),
          ),
        t,
      )
    | Sum(xs) =>
      make(
        xs,
        ys =>
          Typ(
            Grammar.typ({
              term: Sum(ys),
              annotation: ann(annotation),
            }),
          ),
        s =>
          ConstructorMap.Variant(s, ConstructorMap.empty_variant_ann, None),
      )
    | Sig(sig_) =>
      make(
        Sig.items(sig_),
        ys =>
          Typ(
            Grammar.typ({
              term: Sig(Open(ys)),
              annotation: ann(annotation),
            }),
          ),
        s => IdTagged.fresh(Invalid(s): Sig.term),
      )
    /* Only the collections above can be shortened by omitting entries. */
    | _ => None
    };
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

/* Both prefix selection and slot reservation recognize the application
   by its visible callee, which can itself have an inserted type argument. */
let is_constructor = (cleanup, fn) =>
  switch (value(cleanup, fn).term) {
  | Constructor(_) => true
  | _ => false
  };

let skeleton = (~cleanup, ~reserve, limit, node) => {
  /* Reserve recognizable forms before filling earlier items. Keep a
     small value no wider than a count whole in the prefix trial. */
  let minimum = (x: Any.t): Any.t =>
    switch (x) {
    | Exp({ term: Atom(a), _ })
        when columns(Atom.to_literal(a)) <= columns(count_note(1)) => x
    | Exp({ term: Constructor(name, _) | Var(name), _ })
        when columns(name) <= columns(count_note(1)) => x
    | Exp({ term: LabelLit(l), _ })
        when columns(Token.label_quote(l)) <= columns(count_note(1)) => x
    | Exp({ term: Tuple([]) | ListLit(([], _)), _ }) => x
    | Exp({ term: Parens(_), _ }) =>
      Exp(Exp.fresh(Parens(as_exp(exp(flat_ellipses)))))
    | Exp({ term: Atom(String(_)), _ }) =>
      Exp(Exp.fresh(Atom(String(flat_ellipses))))
    | Exp({ term: ListLit(([_, ..._], _)), _ }) =>
      Exp(
        Exp.fresh(ListLit(([as_exp(exp(flat_ellipses))], Typ.unsettled))),
      )
    | Exp({ term: Ap(Forward, fn, _), _ }) when is_constructor(cleanup, fn) =>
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
          /* Positional arguments and list items reserve the same room.
             Labels and their values share a field budget instead. */
          | Exp(e) when reserve => minimum(Exp(value(cleanup, e)))
          | _ => hole(original)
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

/* The text of a single token, and its cuts. The quotes, if any, come from the
   printer too. */
let token = (node: Any.t): option((string, int => Any.t)) => {
  let cut = (make, s) => Some((s, w => make(prefix(w, s))));
  let atom = (var, make, a) =>
    switch ((a: Atom.t)) {
    | String(s) =>
      let quotes = columns(Atom.to_literal(String("")));
      Some((
        Atom.to_literal(a),
        (
          w =>
            w <= quotes
              ? var(flat_ellipses)
              : make(String(prefix(w - quotes, s)): Atom.t)
        ),
      ));
    | Bool(_) => cut(var, Atom.to_literal(a))
    | Int(_)
    | SInt(_)
    | Nat(_)
    | Float(_) =>
      let text = Atom.to_literal(a);
      Some((text, (width => var(shorten_number(~width, text)))));
    };
  switch (node) {
  /* An operation without a result shows whole, or else what went wrong. */
  | Exp({ term: DynamicErrorHole(operation, error), _ }) =>
    let words =
      switch (operation.term) {
      | Invalid(cut) => cut
      /* What fails is an operation, no such token of ours. */
      | _ => InvalidOperationError.short_msg(error)
      };
    let cut = (w): Any.t => {
      let words = columns(words) <= w ? words : prefix(w, words);
      Exp(Exp.fresh(DynamicErrorHole(Exp.fresh(Invalid(words)), error)));
    };
    Some((words, cut));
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
  | Typ(ty) =>
    switch (Typ.written_term(ty)) {
    | Var(x) => cut(typ, TyVar.written(x))
    | Label(s) => cut(typ, s)
    /* Only names and labels supply a single string to truncate. */
    | _ => None
    }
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

/* A list tries whole prefixes before opening individual items. */
let batch_first = (~cleanup, node: Any.t) =>
  switch (node) {
  | Exp({ term: ListLit(([first, ..._], _)), _ }) =>
    Some(value(cleanup, first))
  | _ => None
  };

/* On sequences, spend the budget on complete leading items instead
   of printing a row of holes once for every child we put back. Interpolate
   between measured prefixes. This only chooses the next trial: the printer
   still has to accept that trial in context. A miss narrows the interval.
   After a miss, finish the bracket even if the items vary wildly: an
   overestimate at a larger budget must not discard a fitting prefix. */
let batch = (~cleanup, room, budget, width, offer, count, build) => {
  let trial = n =>
    switch (whole(~cleanup, room, build(n))) {
    | None => None
    | Some(x) =>
      let fits = Option.is_some(offer(x));
      Some((fits, width^));
    };
  let rec search = (n, w, step, hi, fuel) =>
    if (n < hi && (hi == count || w < budget)) {
      /* Even a projection of zero cannot rule out a shorter next item. */
      let next = fuel > 0 ? min(hi, n + max(1, step)) : (n + hi + 1) / 2;
      /* The full list may still fit where a count of one fails. */
      let next = hi == count && next == count - 1 ? count : next;
      switch (trial(next)) {
      | Some((fits, measured)) =>
        let project = left => left * (next - n) / max(1, measured - w);
        if (fits) {
          search(next, measured, project(budget - measured), hi, fuel - 1);
        } else {
          search(n, w, project(budget - w), next - 1, fuel - 1);
        };
      | None => search(n, w, 0, next - 1, 0)
      };
    } else {
      (n, w);
    };
  /* A pair can fit whole even when its first item with a count does not. */
  if (count == 2 && Option.exists(trial(2), ~f=fst)) {
    true;
  } else {
    switch (trial(1)) {
    | Some((true, w)) =>
      let (n, w) = search(1, w, 1, count == 2 ? 1 : min(count, room), 3);
      /* A quoted prefix can say more than the final count. Give its token
         the same credit as any other slot, then print it in context. */
      if (n == count - 1 && w < budget) {
        switch (whole(~cleanup, room, build(count))) {
        | Some(Exp({ term: ListLit((xs, ty)), _ } as list)) =>
          switch (List.rev(xs)) {
          | [{ term: Atom(String(_)), _ } as last, ...rest] =>
            Option.iter(
              token(Exp(last)),
              ~f=((_, cut)) => {
                let x = as_exp(cut(budget - w + columns(count_note(1))));
                ignore(
                  offer(
                    Exp({
                      ...list,
                      term: ListLit((List.rev([x, ...rest]), ty)),
                    }),
                  ),
                );
              },
            )
          | _ => ()
          }
        | _ => ()
        };
      };
      true;
    | _ => false
    };
  };
};

/* When opening the first list item leaves exactly one more, its tail
   mark is a slot too. Keep it outside the first record's field shares.
   The same fill must see it on later retries of those fields. */
let tail_slot = (node: Any.t, bare: Any.t, fill) =>
  switch (node, bare) {
  | (
      Exp({ term: ListLit(([_, last], _)), _ }),
      Exp({ term: ListLit(([_, mark], _)), _ }),
    ) =>
    let slot = {
      original: Exp(last),
      shown: Exp(mark),
    };
    let filled = () =>
      switch ((fill(): Any.t)) {
      | Exp({ term: ListLit(([x, _], ty)), _ } as list) =>
        Exp({
          ...list,
          term: ListLit(([x, as_exp(slot.shown)], ty)),
        })
      | _ => assert(false)
      };
    (filled, Some(slot));
  | _ => (fill, None)
  };

/* Choose the largest prefix whose placeholders fit. A count can be
   longer than the last item it replaces, so try the whole group before
   bisecting. A single unnamed field would add an explicit _=, and a
   singleton group of arguments would become a different application. */
let group = (~cleanup, ~first, ~enclosed, room, budget, width, node, offer) => {
  let trial = (~wrap=x => x, ~reserve=false, ~complete=false, x) => {
    switch (
      try(Some(skeleton(~cleanup, ~reserve, room, x))) {
      | Large => None
      }
    ) {
    | None => None
    | Some((bare, slots, fill)) =>
      let bare = wrap(bare);
      Option.map(
        offer(bare),
        ~f=seg => {
          let (fill, tail) = tail_slot(node, bare, () => wrap(fill()));
          (seg, slots, fill, complete, tail);
        },
      );
    };
  };
  let select =
      (
        ~wrap=x => x,
        ~reserve=false,
        cap,
        { count, build, numbered, least, _ },
      ) => {
    let rec search = (lo, hi, found) =>
      if (lo > hi) {
        found;
      } else {
        let mid = (lo + hi) / 2;
        switch (trial(~wrap, ~reserve, build(mid, numbered))) {
        | Some(_) as yes => search(mid + 1, hi, yes)
        | None => search(lo, mid - 1, found)
        };
      };
    switch (
      trial(~wrap, ~reserve, ~complete=cap == count, build(cap, numbered))
    ) {
    | Some(_) as yes => yes
    | None => search(least, cap - 1, None)
    };
  };

  switch (sequence(room, node), first, Any.is_module_or_sig(node)) {
  | (None, _, _)
  /* A single declaration has no following items to elide. Its name
     and body can take the remaining space like any other slots. */
  | (Some({ count: 1, _ }), _, true) => (
      false,
      trial(~complete=true, node),
    )
  /* A run of declarations keeps a prefix of whole items. Opening
     individual slots would produce a row of identical ellipses, or a
     declaration with just its type missing. */
  | (Some({ count, build, _ }), _, true) =>
    if (count == 0
        || !
             batch(~cleanup, room, budget, width, offer, count, n =>
               build(n, false)
             )) {
      ignore(offer(build(0, false)));
    };
    (false, None);
  | (Some({ count, even, numbered, _ } as seq), None, _) =>
    let cap = min(count, room);
    /* Like the list fallback, try bare marks if the reservations
       themselves would displace the first item. */
    let reserve = numbered && !even;
    let found =
      switch (select(~reserve, cap, seq)) {
      | None when reserve => select(cap, seq)
      | found => found
      };
    switch (found) {
    /* A single mark can replace the tuple itself only if the enclosing
       syntax keeps the parentheses. */
    | None when numbered && enclosed && count > 1 => (
        even,
        trial(exp(count_note(count))),
      )
    | _ => (even, found)
    };
  | (Some({ count, build, _ }), Some(first), _) =>
    let count_only = () =>
      switch (trial(build(0, true))) {
      | Some(_) as yes => yes
      | None => trial(build(0, false))
      };
    if (batch(~cleanup, room, budget, width, offer, count, n =>
          build(n, true)
        )) {
      (false, None);
    } else {
      /* The first item failed whole. For a record try the smallest field
         in its list context before printing a row of slots. The two counts
         can themselves displace that field. */
      let one = build(1, true);
      switch (sequence(room, Exp(first)), one) {
      | (
          Some({ even: true, _ } as row),
          Exp({ term: ListLit(([_, ...tail], ty)), _ } as list),
        ) =>
        let wrap = (tail, x): Any.t =>
          Exp({
            ...list,
            term: ListLit(([as_exp(x), ...tail], ty)),
          });
        let uncounted = count == 1 ? [] : [as_exp(exp(flat_ellipses))];
        switch (trial(~wrap=wrap(uncounted), row.build(1, false))) {
        | None => (false, count_only())
        | Some(_) as minimum =>
          let found = select(~wrap=wrap(tail), min(row.count, room), row);
          (true, Option.first_some(found, minimum));
        };
      | _ => (
          false,
          /* Let the first item use the count's columns before dropping
             the item altogether, just as for the first record. */
          switch (trial(~reserve=true, one)) {
          | Some(_) as yes => yes
          | None =>
            switch (count > 1 ? trial(~reserve=true, build(1, false)) : None) {
            | Some(_) as yes => yes
            | None => count_only()
            }
          },
        )
      };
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
let shorten = (~show_implicit_quantifiers=true, ~render, available, root) => {
  let limit = max(1, available);
  let best = ref(None);
  let used = ref(0);
  let measured = ref(0);
  let cut_short = ref([]);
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
  let rec grow =
          (~cleanup, ~missed, ~enclosed=false, budget, put, original, credit) => {
    /* As in [whole], nothing inside a type is cleaned up. */
    let (cleanup, node) =
      switch ((original: Any.t)) {
      | Exp(e) => (cleanup, Exp(value(cleanup, e)))
      | Pat(p) => (
          cleanup,
          Poly.(cleanup != Syntax) ? Pat(pattern(p)) : original,
        )
      | Mod(item) => (cleanup, Mod(Mod.module_item_as_written(item)))
      /* The last member can force a binder around the whole signature
         to name an outer T apart from its own T. Guard the scope before
         choosing names. If it is too large even for this trial, mark
         the scope as a whole instead of guessing the spelling of a prefix. */
      | Typ(t) when Poly.(cleanup != Syntax) && TermBase.holds_other_terms(t) => (
          Syntax,
          switch (whole(~cleanup=Syntax, limit, original)) {
          | None => hole(original)
          | Some(_) => Typ(Typ.written_apart(Typ.cut_to_show(t)))
          },
        )
      | Typ(_) => (Syntax, original)
      | TPat(_)
      | Rul(_)
      | Drv(_)
      | Sig(_)
      | Hyp(_)
      | MPat(_)
      | Label(_)
      | Any(_) => (cleanup, original)
      };
    let offer = put(budget);
    /* A runtime literal has no recorded lexeme. Its exact token comes
       from Atom.to_literal. Avoid printing thousands of digits only
       to discard them at every step of a drag. */
    let room = budget - used^ + credit;
    let too_long =
      switch (node) {
      | Exp({
          term: Atom((Int(_) | SInt(_) | Nat(_) | Float(_) | String(_)) as a),
          annotation: { lexeme: None, _ },
        }) =>
        columns(Atom.to_literal(a)) > room
      /* A label may also need quoting, but never less than its name. */
      | Label({ term: Label(name), _ }) => columns(name) > room
      /* Anything without that precise literal spelling needs the printer. */
      | _ => false
      };
    let first = batch_first(~cleanup, node);
    let tried =
      missed || Option.is_some(first) || too_long
        ? None : whole(~cleanup, room, node);
    if (Option.exists(tried, ~f=x => Option.is_some(offer(x)))) {
      true;
    } else {
      switch (token(node)) {
      | Some((_, cut)) =>
        /* A cut may itself need a space next to another token. */
        let rec fit = w =>
          if (w > 0 && Option.is_none(offer(cut(w)))) {
            fit(w - 1);
          };
        /* A one-column cut of an oversized token would only put the
           same mark back in its slot. */
        if (!too_long || room > ellipsis_cost || credit != ellipsis_cost) {
          fit(room);
        };
      | None =>
        let (even, parts) =
          group(
            ~cleanup,
            ~first,
            ~enclosed,
            room,
            budget,
            measured,
            node,
            offer,
          );
        Option.iter(
          parts,
          ~f=((seg, slots, fill, complete, tail)) => {
            /* Restoring the last slot of a complete group, with every
               earlier slot restored whole, would just reprint the failed
               candidate. This also covers a single child inside parens. */
            let remaining =
              ref(
                complete && (missed || Option.is_some(tried))
                  ? List.length(slots) : 0,
              );
            let put_child = (slot, budget, x) => {
              let prev = slot.shown;
              slot.shown = x;
              let next = put(budget, fill());
              if (Option.is_none(next)) {
                slot.shown = prev;
              };
              next;
            };
            /* The room of what the slot shows now is free for its fill. */
            let credit = slot =>
              Option.value_map(
                token(slot.shown), ~default=ellipsis_cost, ~f=((text, _)) =>
                columns(text)
              );
            let rec visit = (budget, slot, credit) => {
              let enclosed =
                switch (node, slot.original) {
                | (Exp({ term: Parens(_), _ }), _) => true
                | (Exp({ term: Ap(Forward, _, arg), _ }), Exp(e)) =>
                  phys_equal(arg, e)
                | _ => false
                };
              let before = used^;
              let pending = cut_short^;
              decr(remaining);
              if (!
                    grow(
                      ~cleanup,
                      ~enclosed,
                      ~missed=remaining^ == 0,
                      budget,
                      put_child(slot),
                      slot.original,
                      credit,
                    )) {
                remaining := 0;
                /* A sequence prefix, like a cut token, can spend unused room.
                   Credit the columns it took in this very context. */
                let retry =
                  switch (slot.shown) {
                  /* Leave an opened field to its own pending retries. */
                  | Exp({ term: ListLit(_) | Tuple(_) | Module(_), _ })
                  | Pat({ term: ListLit(_) | Tuple(_), _ }) =>
                    phys_equal(pending, cut_short^)
                  | Typ(ty) =>
                    switch (Typ.written_term(ty)) {
                    | Prod(_)
                    | TypTuple(_)
                    | Sum(_)
                    | Sig(_) => phys_equal(pending, cut_short^)
                    /* Without a collection to reopen, retry only a token. */
                    | _ => Option.is_some(token(slot.shown))
                    }
                  | x => Option.is_some(token(x))
                  };
                if (budget < limit && retry) {
                  let credit = credit + used^ - before;
                  cut_short :=
                    [(() => visit(limit, slot, credit)), ...cut_short^];
                };
              };
            };
            in_order(budget, used, even, seg, slots, (b, s) =>
              visit(b, s, credit(s))
            );
            Option.iter(
              tail,
              ~f=slot => {
                let room = budget - used^ + credit(slot);
                Option.iter(whole(~cleanup, room, slot.original), ~f=x =>
                  ignore(put_child(slot, budget, x))
                );
              },
            );
          },
        );
      };
      false;
    };
  };
  ignore(
    grow(
      ~cleanup=cleanup_for(show_implicit_quantifiers),
      ~missed=false,
      limit,
      try_show,
      root,
      0,
    ),
  );
  /* A field that did not use its share leaves room for the parts cut before
     it. A part opened now can hold others to shares of their own. */
  let rec use_what_is_left = () =>
    if (used^ < limit && !List.is_empty(cut_short^)) {
      let parts = List.rev(cut_short^);
      cut_short := [];
      List.iter(parts, ~f=again =>
        if (used^ < limit) {
          again();
        }
      );
      use_what_is_left();
    };
  use_what_is_left();
  switch (best^) {
  | Some(answer) => answer
  | None =>
    let x = hole(root);
    let (s, w) = render(x);
    (x, s, w);
  };
};

let abbreviate_exp = (~show_implicit_quantifiers=?, ~render, ~available=12, e) => {
  let (x, seg, w) =
    shorten(
      ~show_implicit_quantifiers?,
      ~render=x => render(as_exp(x)),
      available,
      Exp(e),
    );
  (as_exp(x), seg, w);
};
[@for_tests]
let abbreviate_pat = (~render, ~available=12, p) => {
  let (x, _, w) =
    shorten(~render=x => render(as_pat(x)), available, Pat(p));
  (as_pat(x), w);
};
[@for_tests]
let abbreviate_typ = (~render, ~available=12, t) => {
  let (x, _, w) =
    shorten(~render=x => render(as_typ(x)), available, Typ(t));
  (as_typ(x), w);
};

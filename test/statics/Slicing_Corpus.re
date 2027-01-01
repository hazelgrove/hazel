/* TypedGen programs for the slicing tests, with each focus's ground truth carried over to statics Ids. */
open Language;
open Poly;
module G = TypedGen;

type origin =
  | Small
  | Large
  | Injected;

type focus = {
  at: Id.t,
  side: Slicer.side,
  root_kind: string,
  frames: list((Id.t, string)),
  sources: list((Id.t, Typ.t)),
  distractors: list(Id.t),
  known: Typ.t,
};

type t = {
  gen: G.program,
  exp: Exp.t,
  origin,
  foci: list(focus),
  ill: option(focus),
  uses: list((Id.t, Id.t)),
  features: list(string),
};

let rec deep = (p: G.program, t: G.ty): G.ty =>
  switch (G.expand_in(p, t)) {
  | Arr(a, b) => Arr(deep(p, a), deep(p, b))
  | Prod(ts) => Prod(List.map(ts, ~f=deep(p)))
  | Lab(ls) => Lab(List.map(ls, ~f=((l, t)) => (l, deep(p, t))))
  | List(t) => List(deep(p, t))
  | Named(n, args) => Named(n, List.map(args, ~f=deep(p)))
  | Forall(a, b) => Forall(a, deep(p, b))
  | t => t
  };

let gapped = (p: G.program, t: G.ty): Typ.t =>
  switch (t) {
  | Unk => TypGap.gap
  | t => TypGap.known(Test_Slicing_Prelude.parse_typ(G.show(deep(p, t))))
  };

let known = (p: G.program, t: option(G.ty)): Typ.t =>
  Option.value_map(t, ~default=TypGap.gap, ~f=gapped(p));

let focus_of =
    (p: G.program, sites: Stdlib.Hashtbl.t(int, Any.t), f: G.focus)
    : option(focus) => {
  let id = nid =>
    Stdlib.Hashtbl.find_opt(sites, nid) |> Option.map(~f=Any.rep_id);
  switch (id(f.at)) {
  | None => None
  | Some(at) =>
    Some({
      at,
      side: f.side == Syn ? Syn : Ana,
      root_kind: f.root_kind,
      frames:
        List.filter_map(f.frames, ~f=((n, k)) =>
          id(n) |> Option.map(~f=i => (i, k))
        ),
      sources:
        List.filter_map(f.sources, ~f=((n, t)) =>
          id(n) |> Option.map(~f=i => (i, known(p, t)))
        ),
      distractors: List.filter_map(f.distractors, ~f=id),
      known: known(p, f.side == Syn ? Some(f.ty) : f.expected),
    })
  };
};

let of_program = (~origin, p: G.program): result(t, string) =>
  switch (G.parse(p.src)) {
  | None => Error("parse failed: " ++ p.src)
  | Some(exp) =>
    switch (G.locate(p, exp)) {
    | Error(e) => Error("structure: " ++ e ++ "\n" ++ p.src)
    | Ok(sites) =>
      Ok({
        gen: p,
        exp,
        origin,
        foci: List.filter_map(p.foci, ~f=focus_of(p, sites)),
        ill: Option.bind(p.ill, ~f=focus_of(p, sites)),
        uses:
          List.filter_map(p.uses, ~f=((u, b)) =>
            switch (
              Stdlib.Hashtbl.find_opt(sites, u),
              Stdlib.Hashtbl.find_opt(sites, b),
            ) {
            | (Some(u), Some(b)) => Some((Any.rep_id(u), Any.rep_id(b)))
            | _ => None
            }
          ),
        features: p.features,
      })
    }
  };

let failed = ref([]);

let kinds = 6;

let random = (n: int): option(t) => {
  let drawn = (~cfg) => G.generate(~cfg, G.seed + 7919 * n);
  let injected = p => G.inject_error(p, n / kinds);
  let (origin, program) =
    switch (n mod kinds) {
    | 0
    | 1 => (Small, Some(drawn(~cfg=G.small)))
    | 2
    | 3 => (Large, Some(drawn(~cfg=G.large)))
    | 4 => (
        Injected,
        switch (injected(drawn(~cfg=G.large))) {
        | Some(p) when !G.long && Result.is_error(G.fast_parse(p.src)) =>
          injected(drawn(~cfg=G.small))
        | program => program
        },
      )
    | _ => (Small, None)
    };
  Option.bind(program, ~f=p =>
    switch (of_program(~origin, p)) {
    | Ok(c) => Some(c)
    | Error(e) =>
      failed := [e, ...failed^];
      None;
    }
  );
};

let overlaps = (ctx: Ctx.t, f: focus): Typ.t =>
  switch (f.sources) {
  | [(_, a), (_, b), ..._] => TypGap.slice_meet(ctx, a, b)
  | _ => TypGap.gap
  };

open Util;

type t = Id.Map.t(Measured.measurement);
let empty = Id.Map.empty;
let find = (id, spans) => Id.Map.find(spans, id);

/* Only after consuming the closing parenthesis do we have the wrapper's ID.
   Give it the invocation's span without touching any wrapped piece. */
let materialize = (spans, trigger, wrapper) =>
  Option.iter(find(trigger, spans^), ~f=span =>
    spans :=
      Id.Map.set(Id.Map.remove(spans^, trigger), ~key=wrapper, ~data=span)
  );

/* The end of the last line, even when an earlier line was wider. */
let advance = (point: Point.t, text: string): Point.t =>
  switch (String.rsplit2(text, ~on='\n')) {
  | None => {
      ...point,
      col: point.col + Token.columns(text),
    }
  | Some((before, line)) => {
      row: point.row + StringUtil.num_linebreaks(before) + 1,
      col: Token.columns(line),
    }
  };

/* A tile spans its first through last shard. Recovery can see the same
   inserted hole again on each key of a word, always at its first point. */
let extend = (origin, last, token, previous) =>
  switch (previous) {
  | None =>
    Some(
      Measured.{
        origin,
        last,
      },
    )
  | Some(_) when String.is_empty(token) => previous
  | Some(span) =>
    Some({
      ...span,
      last,
    })
  };

/* Each attempt starts at the beginning, including retries with a trailing
   hole and the switch to recovery. */
let start = (spans: ref(t)) => {
  spans := empty;
  let point = ref(Point.zero);
  (~gap="", ~id=?, ~replaces=?, token) => {
    let origin = advance(point^, gap);
    let last = advance(origin, token);
    point := last;
    let origin =
      switch (replaces) {
      | Some((old_id, prefix)) =>
        let start: Point.t = {
          row: origin.row,
          col: origin.col - Token.columns(prefix),
        };
        /* Drop the replaced token's span when it belonged solely to this
           prefix (e.g. an unclosed `let` becoming `lett`), not when an
           earlier shard still carries that id (e.g. `let x = 1 input`). */
        switch (find(old_id, spans^)) {
        | Some(old) when Point.equal(old.origin, start) =>
          spans := Id.Map.remove(spans^, old_id)
        | Some(_)
        | None => ()
        };
        start;
      | None => origin
      };
    Option.iter(id, ~f=id =>
      spans := Id.Map.change(spans^, id, ~f=extend(origin, last, token))
    );
  };
};

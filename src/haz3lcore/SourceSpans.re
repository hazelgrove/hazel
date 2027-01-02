open Util;

type t = Id.Map.t(Measured.measurement);
let empty = Id.Map.empty;
let find = (id, spans) => Id.Map.find(spans, id);

/* A projector is created only once its closing parenthesis is read.
   Give it the invocation's span, leaving the wrapped pieces untouched. */
let materialize = (spans, trigger, projector) =>
  Option.iter(find(trigger, spans^), ~f=span =>
    spans :=
      Id.Map.set(Id.Map.remove(spans^, trigger), ~key=projector, ~data=span)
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

/* Start each parse attempt at the beginning, including retries with a
   trailing hole and the switch to recovery. A tile spans all its shards. */
let start = (spans: ref(t)) => {
  spans := empty;
  let point = ref(Point.zero);
  (~gap="", ~id=?, token) => {
    let origin = advance(point^, gap);
    let last = advance(origin, token);
    point := last;
    Option.iter(id, ~f=id =>
      spans :=
        Id.Map.change(
          spans^,
          id,
          ~f=
            fun
            | None =>
              Some(
                Measured.{
                  origin,
                  last,
                },
              )
            /* Recovery can see the same inserted hole on each key of a word. */
            | Some(_) as old when String.is_empty(token) => old
            | Some(span) =>
              Some({
                ...span,
                last,
              }),
        )
    );
  };
};

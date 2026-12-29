open Haz3lcore;

let notice_ms = 300;
let cap_ms = 2000;

let after_frame = ref(f => f());
let after_ms = ref((_, f) => f());

type answer =
  | Asked
  | Answered(PageReply.t)
  | Failed;

type flight = {
  request_id: int,
  mutable answer,
  mutable value_done: bool,
};

type held = {
  command: CodeEditable.Update.t,
  cursor: Zipper.t,
  replay: unit => unit,
  mutable active: bool,
  mutable close_notice: option(unit => unit),
};

type state = {
  mutable flight: option(flight),
  mutable confirmed: option((int, PageReply.t)),
  mutable held: option(held),
  mutable following: list(unit => unit),
  mutable draining: bool,
};

let slide: state = {
  flight: None,
  confirmed: None,
  held: None,
  following: [],
  draining: false,
};

let close_notice = (h: held) =>
  switch (h.close_notice) {
  | Some(close) =>
    h.close_notice = None;
    close();
  | None => ()
  };

let drop_held = () =>
  switch (slide.held) {
  | Some(h) =>
    h.active = false;
    close_notice(h);
    slide.held = None;
  | None => ()
  };

let reset = () => {
  drop_held();
  slide.flight = None;
  slide.confirmed = None;
  slide.following = [];
  slide.draining = false;
};

let is_waiting = () => Option.is_some(slide.held) || slide.draining;

let confirmed_base = () => slide.confirmed;

let live = (request_id: int) =>
  switch (slide.flight) {
  | Some(f) => f.request_id == request_id
  | None => false
  };

let accepts = (request_id: int) => live(request_id);

let start_flight = (~request_id, ~expects_value) => {
  /* Keep slide.confirmed across edits and undo (c770c47fe4) so the worker
     can diff the next reply against the last confirmed answer. */
  slide.flight =
    Some({
      request_id,
      answer: Asked,
      value_done: !expects_value,
    });
};

let is_settled = () =>
  switch (slide.flight) {
  | None => true
  | Some({ answer: Answered(_) | Failed, value_done: true, _ }) => true
  | Some(_) => false
  };

let advance = () =>
  switch (slide.held, slide.following) {
  | (Some(_), _) => ()
  | (None, []) => slide.draining = false
  | (None, [next, ...rest]) =>
    slide.draining = true;
    slide.following = rest;
    next();
  };

let behind = (action: unit => unit): bool =>
  if (Option.is_some(slide.held) || slide.draining) {
    slide.following = slide.following @ [action];
    true;
  } else {
    false;
  };

let hold =
    (
      ~pending: bool,
      ~replay: unit => unit,
      command: CodeEditable.Update.t,
      model: CodeEditable.Model.t,
    )
    : bool =>
  if (!SlideCommands.needs(~pending, command)) {
    false;
  } else if (Option.is_some(slide.held)) {
    slide.following = slide.following @ [replay];
    true;
  } else {
    let cursor = Zipper.clear_unparsed_buffer(model.editor.state.zipper);
    let h = {
      command,
      cursor,
      replay,
      active: true,
      close_notice: None,
    };
    slide.held = Some(h);
    after_ms^(notice_ms, () =>
      if (h.active) {
        h.close_notice = Some(SlideCommands.notice^("Checking…"));
      }
    );
    after_ms^(cap_ms, () =>
      if (h.active) {
        drop_held();
        advance();
      }
    );
    true;
  };

let resume = (~pending: bool, model: CodeEditable.Model.t): unit =>
  if (!pending) {
    switch (slide.held) {
    | None => ()
    | Some(h) =>
      drop_held();
      if (SlideCommands.still_here(h.command, h.cursor, model)) {
        slide.draining = true;
        h.replay();
      } else {
        advance();
      };
    };
  };

let deliver = (~refresh, request_id, reply_opt) =>
  switch (slide.flight) {
  | Some(f) when f.request_id == request_id =>
    switch (f.answer) {
    | Asked =>
      switch (reply_opt) {
      | None =>
        f.answer = Failed;
        drop_held();
        refresh();
        advance();
        None;
      | Some(reply) =>
        switch (PageReply.expand(slide.confirmed, reply)) {
        | None =>
          f.answer = Failed;
          drop_held();
          refresh();
          advance();
          None;
        | Some(full) =>
          f.answer = Answered(full);
          slide.confirmed = Some((request_id, full));
          refresh();
          Some(full);
        }
      }
    | Answered(_)
    | Failed => None
    }
  | Some(_)
  | None => None
  };

let result = (request_id, apply) =>
  switch (slide.flight) {
  | Some(f) when f.request_id == request_id =>
    /* A lost Checked must not clear the flight on Result alone (717fb3e237). */
    f.value_done = true;
    apply();
  | Some(_)
  | None => ()
  };

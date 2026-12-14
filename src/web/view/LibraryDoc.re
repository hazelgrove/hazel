open Haz3lcore;
open Poly;

/* The standard library as a document the app shows at the program level.
   Shown, it is the code that runs (installed from the editor's own
   parse); edited, it applies as it changes
   (re-baked, installed here and in the worker) and is kept in the browser
   until reset. */

/* the shipped source, as loaded at boot (StdlibServed); None if it didn't
   load (the blob may have: the library runs, but can't be shown) */
let shipped: ref(option(string)) = ref(None);

/* where an edited library's source is kept (HazelDB) */
let key = "stdlib:text";

/* an edit is a whole copy of the library, so it is kept with the shipped
   library it was made over: a newer one replaces it (restore) */
[@deriving sexp]
type kept_edit = {
  base: string,
  text: string,
};

let digest = (text: string): string =>
  Stdlib.Digest.to_hex(Stdlib.Digest.string(text));

/* the source as last applied */
let source: ref(string) = ref("");

/* the code that runs is the seeded parse of this text (LibraryBake.parse:
   the shipped blob, or an applied text), so an editor fresh from that parse
   shows it, ids and all */
let running_parse: ref(option(string)) = ref(None);

let ship = (text: option(string)): unit => {
  shipped := text;
  source := Option.value(text, ~default="");
  running_parse := text;
};

/* bumped by each install after boot: a slide shown again re-checks and
   re-runs once per change (Workspace.calculate) */
let generation: ref(int) = ref(0);

/* the last source parsed, and its segment */
let parsed: ref(option((string, Segment.t))) = ref(None);

let segment = (text: string): Segment.t =>
  switch (parsed^) {
  | Some((t, seg)) when t == text => seg
  | Some(_)
  | None =>
    let seg =
      switch (LibraryBake.parse(text)) {
      | Ok({segment, _}) => segment
      /* an edit the fast path refuses: the editor's own parser */
      | Error(_) => Parser.to_segment(text, ~root=Mod) |> Option.value_exn
      };
    parsed := Some((text, seg));
    seg;
  };

/* the library's editor, kept across zooming out and back (its probes with
   it), one for every slide as the library is */
let kept: ref(option(CellEditor.Model.t)) = ref(None);

/* the segment installed with its own ids, by an apply (None: only the
   running parse, if any) */
let installed: ref(option(Segment.t)) = ref(None);

/* the library's editor changed since the code that runs was installed */
let dirty: ref(bool) = ref(false);

/* the kept editor, or one over the applied source, caret at the start:
   fresh from the running parse, it is the code that runs */
let editor = (): CellEditor.Model.t =>
  switch (kept^) {
  | Some(ed) => ed
  | None =>
    let ed = ScratchFocus.cell_of_seg(~root=Mod, segment(source^));
    if (running_parse^ == Some(source^)) {
      installed := Some(ed.editor.editor.syntax.segment);
    };
    ed;
  };

let text_of = (ed: CellEditor.Model.t): string =>
  Printer.of_segment(~holes="?", ed.editor.editor.syntax.segment);

/* [~ship]: as the shipped library, which Exercises, Tutorial and grading
   see too (the served one was unusable); else over it */
let install = (~ship, baked: Language.Library.baked): unit => {
  Language.Library.install_baked(~edit=!ship, baked);
  (ship ? WorkerClient.ship_library : WorkerClient.install_library)(
    Marshal.to_string(baked, []),
  );
};

/* static errors in the applied source: it applies anyway, as any program
   with errors runs */
let errors: ref(int) = ref(0);

/* why the library as edited can't be baked at all (its shape, not its
   errors): the code that runs is the last that could */
let refused: ref(option(string)) = ref(None);

/* the last bake's analysis, so the next is incremental */
let last_statics: ref(option(DefStatics.t)) = ref(None);

/* [seg], whose text is [text], baked with its own ids and installed here
   and in the worker: the code that runs is then the code an editor of
   [seg] shows. Kept (or forgotten, if it is the shipped source); slides
   run again. Whether it changed anything, or why it can't be baked at all
   (its shape, not its errors) */
let apply_segment_now =
    (~ship=false, text: string, seg: Segment.t): result(bool, string) =>
  switch (installed^) {
  | Some(i) when phys_equal(i, seg) => Ok(false)
  | Some(_)
  | None =>
    /* read through completion, as statics reads a program: an open form
       (`let q = (1 + 2`) closes on its line instead of taking every later
       member, which would vanish from the library (or overflow the stack) */
    switch (MakeTerm.semantic_term(~root=Mod, seg).term) {
    | Module(items) =>
      switch (
        LibraryBake.of_items(~strict=false, ~prev=?last_statics^, items)
      ) {
      | Error(msg) =>
        refused := Some(msg);
        Error(msg);
      | Ok({baked, errors: n, statics}) =>
        refused := None;
        install(~ship, baked);
        errors := n;
        last_statics := Some(statics);
        installed := Some(seg);
        dirty := false;
        running_parse :=
          (
            switch (parsed^) {
            | Some((t, s)) when t == text && phys_equal(s, seg) =>
              Some(text)
            | Some(_)
            | None => None
            }
          );
        /* the editor made next shows this parse, and these ids */
        parsed := Some((text, seg));
        if (text != source^) {
          source := text;
          /* kept only with the library it was made over */
          switch (shipped^) {
          | Some(base) when base == text => HazelDB.kv_remove(key)
          | Some(base) =>
            HazelDB.kv_save_sexp(
              key,
              sexp_of_kept_edit,
              {
                base: digest(base),
                text,
              },
            )
          | None => ()
          };
        };
        incr(generation);
        Ok(true);
      }
    | _ =>
      let msg = "the library did not parse as module items";
      refused := Some(msg);
      Error(msg);
    }
  };

/* timed (a performance measure, for the benchmarks) */
let apply_segment =
    (~ship=?, text: string, seg: Segment.t): result(bool, string) => {
  let perf = Js_of_ocaml.Js.Unsafe.global##.performance;
  perf##mark(Js_of_ocaml.Js.string("stdlib:apply:start")) |> ignore;
  let r = apply_segment_now(~ship?, text, seg);
  perf##measure(
    Js_of_ocaml.Js.string("stdlib:apply"),
    Js_of_ocaml.Js.string("stdlib:apply:start"),
  )
  |> ignore;
  r;
};

let apply = (~ship=?, text: string): result(bool, string) =>
  apply_segment(~ship?, text, segment(text));

/* an edit applies once typing pauses: a bake per keystroke is too slow
   to type through */
let apply_after_ms = 300.0;
let apply_timer: ref(option(Js_of_ocaml.Dom_html.timeout_id)) = ref(None);

let cancel_apply = () => {
  Option.iter(
    ~f=id => Js_of_ocaml.Dom_html.window##clearTimeout(id),
    apply_timer^,
  );
  apply_timer := None;
};

/* [fire] (which applies) once no edit has come for apply_after_ms */
let apply_when_idle = (~fire: unit => unit): unit => {
  dirty := true;
  cancel_apply();
  apply_timer :=
    Some(
      Js_of_ocaml.Dom_html.window##setTimeout(
        Js_of_ocaml.Js.wrap_callback(() => {
          apply_timer := None;
          fire();
        }),
        apply_after_ms,
      ),
    );
};

/* the library as [ed] holds it, if edited since the last install */
let apply_editor = (ed: CellEditor.Model.t): result(bool, string) =>
  ! dirty^ && Option.is_some(installed^)
    ? Ok(false)
    : apply_segment(text_of(ed), ed.editor.editor.syntax.segment);

let reset = (): unit => {
  kept := None;
  Option.iter(shipped^, ~f=text => ignore(apply(text)));
};

/* why no library is installed, if none is */
let failure: ref(option(string)) = ref(None);

/* at boot, the served blob [why] unusable: the shipped source baked here
   instead (slower), for this thread and the worker */
let unserved = (why: string): unit =>
  switch (shipped^) {
  | None => failure := Some(why)
  | Some(text) =>
    switch (apply(~ship=true, text)) {
    | Ok(_) => generation := 0
    | Error(msg) => failure := Some(why ++ "; " ++ msg)
    }
  };

/* the library's probes, as targets for a slide's run: once the code that
   runs is the editor's (installed from its parse), so its ids are the
   editor's. Never automatic probes: only those placed in it */
let targets_memo = Util.Slot.mk();
let targets = (~settings: Language.CoreSettings.t): Language.Sample.targets =>
  switch (kept^, installed^) {
  | (Some(ed), Some(_)) =>
    let z = ed.editor.editor.state.zipper;
    let statics = ed.editor.statics;
    Util.Slot.get(
      ~same=
        ((z: Zipper.t, s, p), (z': Zipper.t, s', p')) =>
          phys_equal(z.refractors, z'.refractors)
          && phys_equal(s, s')
          && p == p',
      targets_memo,
      (z, statics, settings.probe_all),
      () =>
        Haz3lcore.CachedStatics.with_targets(
          ~settings={
            ...settings,
            probe_all: false,
          },
          z,
          statics,
        ).
          targets,
    );
  | (Some(_), None)
  | (None, _) => Language.Sample.no_targets
  };

let edited = (): bool =>
  switch (shipped^) {
  | Some(text) => source^ != text
  | None => false
  };

/* at boot: an edit kept from an earlier session, applied in place of the
   shipped library it was made over. Made over another (or kept before
   edits recorded theirs), it is dropped: applied, it would hide everything
   the newer library changed */
let restore = (): unit =>
  switch (HazelDB.kv_get(key)) {
  | None => ()
  | Some(_) =>
    switch (shipped^, HazelDB.kv_get_sexp(key, kept_edit_of_sexp)) {
    /* the shipped source didn't load: nothing to check the edit against,
       so it waits, kept */
    | (None, _) => ()
    | (Some(shipped), Some({base, text})) when base == digest(shipped) =>
      switch (apply(text)) {
      /* before any slide is checked: nothing to re-check */
      | Ok(_) => generation := 0
      | Error(msg) => print_endline("stdlib: the kept edit fails: " ++ msg)
      }
    | (Some(_), Some(_) | None) =>
      print_endline("stdlib: dropped an edit made over an older library");
      HazelDB.kv_remove(key);
    }
  };

/* statics only, against the builtins alone (the library never sees
   itself); never a worker request: the slide's evaluation keeps the
   worker */
let calculate =
    (
      ~settings: Language.CoreSettings.t,
      ~is_edited,
      ~statics_mode,
      /* the slide's samples: the library's probes sample the slide's run,
         so they come from there */
      ~dynamics: Language.Dynamics.Map.t,
      ed: CellEditor.Model.t,
    )
    : CellEditor.Model.t =>
  CellEditor.Update.calculate(
    ~extra_dynamics=dynamics,
    ~settings={
      ...settings,
      dynamics: false,
    },
    /* never analyzed yet: as a slide's load is */
    ~is_edited=is_edited || Id.Map.is_empty(ed.editor.statics.info_map),
    /* typing defers statics, as in a slide */
    ~statics_mode,
    /* per item: a monolithic pass over the library overflows the stack */
    ~compositional=true,
    ~ctx=Language.Builtins.ctx_base(Some(Language.Operators.default_mode)),
    ~queue_worker=None,
    ~stitch=x => x,
    ed,
  );

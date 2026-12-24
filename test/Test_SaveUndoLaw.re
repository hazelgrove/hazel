open Alcotest;
open Web;
module Places = Test_UndoPlaces;

/* One law over all that saves, undoes and changes slides. A random session is
   run on the page as Main runs it, and beside it on a plain account of what the
   user should have. After each step the page shows what the account says, and so
   does a page loaded from what is stored, as if the tab had been closed then:
   with the writes that had not reached the database lost, but for what the page
   put in its journal as it was left. */

type place =
  | Pad(int) /* counted round, as there may be fewer */
  | Doc(int)
  | Shortcuts
  | Lesson(int)
  | CodeExercise;

[@deriving show({ with_path: false })]
type op =
  | Type(string)
  | Erase
  | Go(int) /* an index into the places */
  | AddSlide(int) /* its name, in Documentation, where the user is asked */
  | DeleteSlide
  | Rename(int) /* an index into the names */
  | Reset
  | Toggle /* a setting, which is a step too */
  | Reply /* a line in the conversation of the slide */
  | NewChat
  | DeleteChat /* the open one */
  | ExportAll
  | ImportAll /* the last file exported */
  | ImportSlide(int) /* an index into the texts */
  | OpenLink(int, int) /* a name and a text */
  | OpenOwnLink /* the link of the slide shown */
  | OpenBadLink
  | Undo
  | Redo
  | Autosave
  | Reload;

let names = [|
  "A",
  "B",
  "A:agent",
  "_meta",
  "Scratchpad 1",
  "Scratchpad 2",
  "Scratchpad 1:agent",
|];
let texts = [|"1", "a + 1", "let x = 1 in x", "1\n", ""|];
let nth = (a, i) => a[i % Array.length(a)];

/* === The page === */

type page = {
  mutable m: History.Model.t,
  mutable file: option(string),
  /* what the next prompt is answered with */
  mutable answer: option(string),
};

let leaves_slide = (action: Page.Update.t): bool =>
  switch (action) {
  | Editors(
      SwitchMode(_) | ShowConfig(_) |
      Scratch(SwitchSlide(_) | AddSlide | AddDrvSlide),
    ) =>
    true
  /* as in Main */
  | _ => false
  };

/* As Main.apply, but for calculate. */
let rec act_at = (~now, page: page, action: Page.Update.t): unit => {
  let scheduled = Queue.create();
  let before = page.m;
  if (leaves_slide(action)) {
    ShareLink.before_leaving_slide(~crashed=false, ~save=() =>
      Page.Store.save(before.current)
    );
  };
  let updated =
    History.Update.update(
      ~import_log=_ => (),
      ~get_log_and=_ => (),
      ~schedule_action=Queue.enqueue(scheduled),
      ~now,
      action,
      before,
    );
  page.m = updated.model;
  switch (action) {
  | Save => ShareLink.after_save(~crashed=false)
  | _ => ()
  };
  let content = (m: History.Model.t) =>
    Editors.Model.open_content(m.current.editors);
  ShareLink.after_change(
    ~crashed=false,
    ~changed=() => !Poly.equal(content(before), content(page.m)),
    ~save=() => Page.Store.save(page.m.current),
  );
  Queue.iter(scheduled, ~f=act_at(~now, page));
};
let act = page => act_at(~now=Test_Undo.tick(), page);
let editors = (page, a: Editors.Update.t) => act(page, Editors(a));

/* The writes made so far reach the database. */
let commit = () => {
  HazelDB.committed := HazelDB.cache^;
  HazelDB.pending := Util.Maps.StringMap.empty;
};

/* Leave the page and load it anew. */
let load_anew = (~href=?, m: History.Model.t): History.Model.t => {
  Page.Store.save_on_leave(~crashed=false, m.current);
  HazelDB.cache := HazelDB.committed^;
  HazelDB.pending := Util.Maps.StringMap.empty;
  HazelDB.journaled := Util.Maps.StringMap.empty;
  HazelDB.recover_journal();
  Hashtbl.clear(ScratchMode.Persist.last_saved_agent);
  Hashtbl.clear(ScratchMode.Persist.last_agent_save_ts);
  Option.iter(href, ~f=h =>
    FakePage.Js.(
      Unsafe.set(Unsafe.get(FakePage.window, "location"), "href", string(h))
    )
  );
  History.Model.load();
};

let address = (): string =>
  FakePage.Js.(
    to_string(Unsafe.get(Unsafe.get(FakePage.window, "location"), "href"))
  );

/* What a load would find now, with nothing changed by looking. */
let peek = (m: History.Model.t, f: History.Model.t => 'a): 'a => {
  let (cache, committed, pending, journaled) =
    HazelDB.(cache^, committed^, pending^, journaled^);
  let href = address();
  let agents = Hashtbl.copy(ScratchMode.Persist.last_saved_agent);
  let times = Hashtbl.copy(ScratchMode.Persist.last_agent_save_ts);
  let put_back = (into, from) => {
    Hashtbl.clear(into);
    Hashtbl.iteri(from, ~f=(~key, ~data) => Hashtbl.set(into, ~key, ~data));
  };
  Exn.protect(
    ~f=() => f(load_anew(~href, m)),
    ~finally=
      () => {
        HazelDB.cache := cache;
        HazelDB.committed := committed;
        HazelDB.pending := pending;
        HazelDB.journaled := journaled;
        /* its journal is as empty as the page's is */
        Test_HazelDB.fake_storage();
        FakePage.Js.(
          Unsafe.set(
            Unsafe.get(FakePage.window, "location"),
            "href",
            string(href),
          )
        );
        put_back(ScratchMode.Persist.last_saved_agent, agents);
        put_back(ScratchMode.Persist.last_agent_save_ts, times);
      },
  );
};

let marks = (agent: Agent.Persistent.t): list(string) => {
  let s = agent |> Agent.Persistent.sexp_of_t |> Sexp.to_string;
  let rec go = (from, acc) =>
    switch (String.substr_index(s, ~pos=from, ~pattern="<R")) {
    | None => acc
    | Some(i) =>
      let j = String.index_from_exn(s, i, '>');
      go(j, [String.sub(s, ~pos=i, ~len=j - i + 1), ...acc]);
    };
  go(0, []) |> List.dedup_and_sort(~compare=String.compare);
};

/* A slide's text and conversation. */
let contents = (sp: ScratchMode.Scratchpad.t): (string, list(string)) =>
  switch (sp.kind) {
  | Code({ editor, agent }) => (
      CellEditor.Model.to_string(editor),
      marks(Agent.Persistent.persist(agent)),
    )
  | Drv(_) => ("a derivation", [])
  };

let prefix_of = (mode: Editors.Model.mode) =>
  switch (mode) {
  | Scratch => Some("scratch")
  | Documentation => Some("doc")
  | Tutorial
  | Exercises
  | Config => None
  };
let pads_of = (m: History.Model.t): option(ScratchMode.Model.t) =>
  switch (m.current.editors) {
  | Scratch(s)
  | Documentation(s) => Some(s)
  | Tutorial(_)
  | Exercises(_)
  | Config(_) => None
  };
let icons = (m: History.Model.t): bool =>
  m.current.globals.settings.secondary_icons;
let place_key = (m: History.Model.t): string =>
  Editors.Model.editor_key(m.current.editors);

/* === The account === */

type pad = {
  uid: int,
  name: string,
  text: option(string) /* None: not seen yet */,
};
/* What undo takes back. */
type work = {
  scratch: list(pad),
  doc: list(pad),
  others: Map.M(String).t(string) /* the editors of the other modes */,
  icons: bool,
};
type at = {
  mode: Editors.Model.mode,
  here: string /* the place of another mode; "" for pads */,
  pad: int /* the uid, for pads */
};
type step = {
  before: work,
  after: work,
  from: at,
  upto: at,
};
type account = {
  work,
  at,
  chats: Map.M(Int).t(list(string)),
  undo: list(step),
  redo: list(step),
  next: int /* uid or reply */,
  exported: option((list(pad), int, Map.M(Int).t(list(string)), bool)),
  /* What was there before the link in the address, if one is: its slide is
     saved once it is edited or left, and until then is only looked at. */
  before_link: option((work, at, ShareLink.t)),
};

let pads = (mode: Editors.Model.mode, w: work) =>
  switch (mode) {
  | Documentation => w.doc
  | Scratch
  | Tutorial
  | Exercises
  | Config => w.scratch
  };
let with_pads = (mode: Editors.Model.mode, ps, w: work) =>
  switch (mode) {
  | Documentation => {
      ...w,
      doc: ps,
    }
  | Scratch
  | Tutorial
  | Exercises
  | Config => {
      ...w,
      scratch: ps,
    }
  };
let find_pad = (uid, ps) => List.find_exn(ps, ~f=p => p.uid == uid);
let chat = (a: account, uid) =>
  Map.find(a.chats, uid) |> Option.value(~default=[]);
let set_text = (a: account, text: string): work =>
  switch (prefix_of(a.at.mode)) {
  | Some(_) =>
    with_pads(
      a.at.mode,
      List.map(pads(a.at.mode, a.work), ~f=p =>
        p.uid == a.at.pad
          ? {
            ...p,
            text: Some(text),
          }
          : p
      ),
      a.work,
    )
  | None => {
      ...a.work,
      others: Map.set(a.work.others, ~key=a.at.here, ~data=text),
    }
  };
let step = (a: account, ~upto=a.at, after: work): account => {
  ...a,
  work: after,
  at: upto,
  undo: [
    {
      before: a.work,
      after,
      from: a.at,
      upto,
    },
    ...a.undo,
  ],
  redo: [],
};
/* `old`, with what has been seen of it since. */
let seen_since = (old: work, now: work): work => {
  let fill = (old, now) =>
    List.map(old, ~f=p =>
      switch (p.text) {
      | Some(_) => p
      | None =>
        switch (List.find(now, ~f=q => q.uid == p.uid)) {
        | Some({ text, _ }) => {
            ...p,
            text,
          }
        | None => p
        }
      }
    );
  {
    ...old,
    scratch: fill(old.scratch, now.scratch),
    doc: fill(old.doc, now.doc),
    others:
      Map.merge(old.others, now.others, ~f=(~key as _, e) =>
        switch (e) {
        | `Both(x, _)
        | `Left(x)
        | `Right(x) => Some(x)
        }
      ),
  };
};

/* Whether a slide may take this name beside those: neither its text nor its
   conversation is kept where something else is. */
let is_free = (name, others: list(pad)) => {
  let keys = n => [n, n ++ ":agent"];
  let used = ["_meta", ...List.concat_map(others, ~f=p => keys(p.name))];
  !List.exists(keys(name), ~f=List.mem(used, ~equal=String.equal));
};

let page_text = (m: History.Model.t): string =>
  switch (pads_of(m)) {
  | Some(s) => fst(contents(List.nth_exn(s.scratchpads, s.current)))
  | None => Places.text_of(m)
  };

let same = (what, expected, got) =>
  if (!String.equal(expected, got)) {
    failf("%s: %S, not %S", what, got, expected);
  };
let list = String.concat(~sep=" | ");

/* A page shows what the account says; it may show a slide for the first time. */
let shows = (~what, a: account, m: History.Model.t): account => {
  let say = s => what ++ ", " ++ s;
  same(
    say("the mode"),
    Editors.Model.show_mode(a.at.mode),
    Editors.Model.show_mode(Editors.Model.mode_of(m.current.editors)),
  );
  if (!Bool.equal(a.work.icons, icons(m))) {
    failf("%s", say("the setting"));
  };
  let text = page_text(m);
  switch (pads_of(m)) {
  | None =>
    same(say("the place"), a.at.here, place_key(m));
    switch (Map.find(a.work.others, a.at.here)) {
    | Some(t) => same(say("the text"), t, text)
    | None => ()
    };
  | Some(s) =>
    let ps = pads(a.at.mode, a.work);
    same(
      say("the slides"),
      list(List.map(ps, ~f=p => p.name)),
      list(ScratchMode.Model.scratchpad_names(s)),
    );
    let mine = find_pad(a.at.pad, ps);
    let sp = List.nth_exn(s.scratchpads, s.current);
    same(say("the slide"), mine.name, sp.name);
    Option.iter(mine.text, ~f=t => same(say("the text"), t, text));
    same(
      say("the conversation"),
      list(chat(a, mine.uid)),
      list(snd(contents(sp))),
    );
  };
  {
    ...a,
    work: set_text(a, text),
  };
};

/* What is stored of the slides that are not on screen. */
let stores = (~what, a: account): unit =>
  List.iter(
    [Scratch, Documentation]: list(Editors.Model.mode),
    ~f=mode => {
      let prefix = Option.value_exn(prefix_of(mode));
      let ps = pads(mode, a.work);
      let known = List.filter(ps, ~f=p => Option.is_some(p.text));
      /* A link stays in the address until its slide is saved: a load then finds
         the slide by the link, not in the list. */
      if (!ShareLink.in_address()
          && (!List.is_empty(known) || Poly.equal(mode, a.at.mode))) {
        Option.iter(ScratchMode.Persist.load_meta(prefix), ~f=meta =>
          same(
            what ++ ", the stored slides",
            list(List.map(ps, ~f=p => p.name)),
            list(meta.names),
          )
        );
      };
      List.iter(known, ~f=p =>
        if (!(Poly.equal(mode, a.at.mode) && p.uid == a.at.pad)) {
          let (text, talk) =
            contents(
              ScratchMode.Persist.load_scratchpad(
                ~settings=Language.CoreSettings.on,
                prefix,
                p.name,
              ),
            );
          let say = s => what ++ ", " ++ prefix ++ ":" ++ p.name ++ ", " ++ s;
          same(say("the text"), Option.value_exn(p.text), text);
          same(say("the conversation"), list(chat(a, p.uid)), list(talk));
        }
      );
    },
  );

let config_index = () =>
  "config:"
  ++ (
    switch (Editors.Store.load_config(~settings=Language.CoreSettings.on)) {
    | m =>
      string_of_int(
        ConfigurationMode.Model.switch_config(Shortcuts, m).current,
      )
    }
  );

/* === One step on both === */

let click = page => {
  let m = Places.click(page.m);
  page.m = m;
};

let go = (page, a: account, place: place): account => {
  let in_mode = (mode: Editors.Model.mode) =>
    if (!Poly.equal(Editors.Model.mode_of(page.m.current.editors), mode)) {
      editors(page, SwitchMode(mode));
    };
  let to_pad = (mode, i) => {
    in_mode(mode);
    let ps = pads(mode, a.work);
    let i = i % List.length(ps);
    editors(page, Scratch(SwitchSlide(i)));
    {
      mode,
      here: "",
      pad: List.nth_exn(ps, i).uid,
    };
  };
  let elsewhere = (mode, here) => {
    mode,
    here,
    pad: 0,
  };
  let at =
    switch (place) {
    | Pad(i) => to_pad(Scratch, i)
    | Doc(i) => to_pad(Documentation, i)
    | Shortcuts =>
      editors(page, ShowConfig(Shortcuts));
      elsewhere(Config, config_index());
    | Lesson(i) =>
      in_mode(Tutorial);
      editors(page, Tutorial(SwitchExercise(i)));
      elsewhere(Tutorial, "tutorial:" ++ string_of_int(i));
    | CodeExercise =>
      let i = Lazy.force(Places.code_exercise);
      in_mode(Exercises);
      editors(page, Exercises(SwitchExercise(i)));
      elsewhere(Exercises, "exercises:" ++ string_of_int(i));
    };
  click(page);
  {
    ...a,
    at,
  };
};

let fresh_pad = (a: account, name, text) => (
  {
    uid: a.next,
    name,
    text,
  },
  {
    ...a,
    next: a.next + 1,
  },
);

/* The step history allows here, if any. */
let navigate = (page, a: account, ~undo): account => {
  let what = undo ? "undo" : "redo";
  let allowed =
    switch (undo ? a.undo : a.redo) {
    | [s, ..._] when Poly.equal(undo ? s.upto : s.from, a.at) => Some(s)
    | [_, ..._]
    | [] => None
    };
  switch (allowed, act(page, undo ? Test_Undo.undo : Test_Undo.redo)) {
  | (None, ()) => failf("%s should be refused", what)
  | (Some(s), ()) => {
      ...a,
      work: seen_since(undo ? s.before : s.after, a.work),
      at: undo ? s.from : s.upto,
      undo: undo ? List.tl_exn(a.undo) : [s, ...a.undo],
      redo: undo ? [s, ...a.redo] : List.tl_exn(a.redo),
    }
  | exception Updated.InvalidAction =>
    switch (allowed) {
    | Some(_) => failf("%s was refused", what)
    | None => a
    }
  };
};

/* A load forgets the steps. */
let loaded = (a: account) => {
  ...a,
  undo: [],
  redo: [],
};

/* Another address in place of this one. */
let forget_link = (a: account): account =>
  switch (a.before_link) {
  | Some((work, at, _)) when ShareLink.in_address() => {
      ...a,
      work: {
        ...work,
        icons: a.work.icons,
      },
      at,
      before_link: None,
    }
  | _ => {
      ...a,
      before_link: None,
    }
  };

/* The slide a link opens: one with its name and text, or a new one. */
let place_link = (a: account, link: ShareLink.t): account => {
  let rec place = (candidate, n) => {
    let next = () => place(Printf.sprintf("%s (%d)", link.name, n), n + 1);
    let p =
      List.find(a.work.scratch, ~f=p => String.equal(p.name, candidate));
    switch (p) {
    | Some({ text: Some(t), uid, _ }) when String.equal(t, link.text) =>
      `Old(uid)
    | Some({ text: None, _ }) => failwith("a scratchpad not seen")
    | Some(_) => next()
    | None when is_free(candidate, a.work.scratch) => `New(candidate)
    | None => next()
    };
  };
  let at = pad => {
    mode: Scratch,
    here: "",
    pad,
  };
  loaded(
    switch (place(link.name, 2)) {
    | `Old(uid) => {
        ...a,
        at: at(uid),
      }
    | `New(name) =>
      let (p, a) = fresh_pad(a, name, Some(link.text));
      {
        ...a,
        work: {
          ...a.work,
          scratch: a.work.scratch @ [p],
        },
        at: at(p.uid),
      };
    },
  );
};

let open_link = (page, a: account, link: ShareLink.t): account => {
  let a = forget_link(a);
  let a = {
    ...a,
    before_link: Some((a.work, a.at, link)),
  };
  page.m = load_anew(~href=ShareLink.url(link), page.m);
  commit();
  click(page);
  place_link(a, link);
};

let current_code = (m: History.Model.t) =>
  switch (pads_of(m)) {
  | Some(s) =>
    switch (List.nth_exn(s.scratchpads, s.current)) {
    | { kind: Code(code), name, _ } => Some((name, code))
    | { kind: Drv(_), _ } => None
    }
  | None => None
  };

let blank = lazy(fst(contents(ScratchMode.Scratchpad.blank_code("blank"))));

let run_op = (~places: list(place), page, a: account, op: op): account => {
  let edited = () => {
    let text = page_text(page.m);
    step(a, set_text(a, text));
  };
  let in_pads = Option.is_some(prefix_of(a.at.mode));
  let ps = pads(a.at.mode, a.work);
  let typable = !in_pads || Option.is_some(current_code(page.m));
  switch (op) {
  | Type(_)
  | Erase when !typable => a
  | Type(text) =>
    let before = page_text(page.m);
    let now = Test_Undo.tick();
    String.iter(text, ~f=c =>
      act_at(~now, page, Test_Undo.insert(String.make(1, c)))
    );
    if (String.equal(before, page_text(page.m))) {
      failf("typing changed nothing in %S", before);
    };
    edited();
  | Erase =>
    switch (act(page, Globals(ActiveEditor(Destruct(Line(Left)))))) {
    | () => edited()
    | exception (Haz3lcore.Action.Failure.Exception(_)) => a
    }
  | Go(i) => go(page, a, List.nth_exn(places, i % List.length(places)))
  | AddSlide(n) when in_pads && List.length(a.work.scratch) < 6 =>
    let asked = Poly.equal(a.at.mode, Documentation);
    let name = nth(names, n);
    page.answer = Some(name);
    editors(page, Scratch(AddSlide));
    if (asked && !is_free(name, ps)) {
      /* asked again, and canceled: still a step */
      click(page);
      step(a, a.work);
    } else {
      let name =
        asked
          ? name
          : {
            let rec first = i => {
              let name = "Scratchpad " ++ string_of_int(i);
              is_free(name, ps) ? name : first(i + 1);
            };
            first(1);
          };
      click(page);
      let (p, a) = fresh_pad(a, name, Some(Lazy.force(blank)));
      step(
        a,
        ~upto={
          ...a.at,
          pad: p.uid,
        },
        with_pads(a.at.mode, ps @ [p], a.work),
      );
    };
  | DeleteSlide when in_pads =>
    let i = List.findi_exn(ps, ~f=(_, p) => p.uid == a.at.pad) |> fst;
    editors(page, Scratch(DeleteSlide));
    click(page);
    let rest = List.filter(ps, ~f=p => p.uid != a.at.pad);
    let (rest, a) =
      if (List.is_empty(rest)) {
        let (p, a) = fresh_pad(a, "Scratchpad 1", Some(Lazy.force(blank)));
        ([p], a);
      } else {
        (rest, a);
      };
    step(
      a,
      ~upto={
        ...a.at,
        pad: List.nth_exn(rest, max(i - 1, 0)).uid,
      },
      with_pads(a.at.mode, rest, a.work),
    );
  | Rename(n) when in_pads =>
    let name = nth(names, n);
    page.answer = Some(name);
    editors(page, Scratch(RenameSlide));
    if (is_free(name, List.filter(ps, ~f=p => p.uid != a.at.pad))) {
      let renamed =
        List.map(ps, ~f=p =>
          p.uid == a.at.pad
            ? {
              ...p,
              name,
            }
            : p
        );
      step(a, with_pads(a.at.mode, renamed, a.work));
    } else {
      a;
    };
  | Reset when in_pads =>
    editors(page, Scratch(ResetCurrent));
    edited();
  | ImportSlide(n) when Option.is_some(current_code(page.m)) =>
    let text = nth(texts, n);
    let data =
      CellEditor.Model.persist(
        CellEditor.Model.unpersist(
          ~settings=Language.CoreSettings.on,
          {
            editor: {
              root: Exp,
              zipper: Haz3lcore.PersistentZipper.of_text(text ++ "\n"),
            },
            result: EvalResult.Model.init |> EvalResult.Model.persist,
          },
        ),
      )
      |> CellEditor.Model.sexp_of_persistent
      |> Sexp.to_string;
    editors(page, Scratch(FinishImportScratchpad(Some(data))));
    edited();
  | Toggle =>
    act(page, Globals(Set(SecondaryIcons)));
    step(
      a,
      {
        ...a.work,
        icons: !a.work.icons,
      },
    );
  | Reply =>
    switch (current_code(page.m)) {
    | None => a
    | Some((_, code)) =>
      let line = Printf.sprintf("<R%04d>", a.next);
      editors(
        page,
        Scratch(
          AgentAction(
            AppendSlashCommandOutput(
              code.agent.chat_system.current,
              Notice(line),
            ),
          ),
        ),
      );
      {
        ...a,
        next: a.next + 1,
        chats:
          Map.set(a.chats, ~key=a.at.pad, ~data=chat(a, a.at.pad) @ [line]),
      };
    }
  | NewChat =>
    if (Option.is_some(current_code(page.m))) {
      editors(
        page,
        Scratch(AgentAction(ChatSystemAction(NewChat("", "")))),
      );
    };
    a;
  | DeleteChat =>
    switch (current_code(page.m)) {
    | None => a
    | Some((_, code))
        when
          List.length(Util.Id.Map.to_alist(code.agent.chat_system.chat_map))
          < 2 => a
    | Some((_, code)) =>
      editors(
        page,
        Scratch(
          AgentAction(
            ChatSystemAction(DeleteChat(code.agent.chat_system.current)),
          ),
        ),
      );
      let left =
        switch (current_code(page.m)) {
        | Some((_, code)) => marks(Agent.Persistent.persist(code.agent))
        | None => failwith("the slide is gone")
        };
      if (!
            List.for_all(
              left,
              ~f=List.mem(chat(a, a.at.pad), ~equal=String.equal),
            )) {
        failf("deleting a chat brought another back");
      };
      {
        ...a,
        chats: Map.set(a.chats, ~key=a.at.pad, ~data=left),
      };
    }
  | ExportAll =>
    Page.Store.save(page.m.current);
    page.file =
      Some(
        Test_Undo.import_json(
          ~scratch={
            let (current, names) = Editors.Store.scratch_defaults();
            ScratchMode.Persist.export_all(
              "scratch",
              ~default_names=names,
              ~default_current=current,
            );
          },
          page.m.current.globals.settings,
        ),
      );
    let open_ =
      ScratchMode.Persist.load_meta("scratch")
      |> Option.value_map(~default=0, ~f=(m: ScratchMode.Persist.slide_meta) =>
           m.current
         );
    {
      ...a,
      exported: Some((a.work.scratch, open_, a.chats, a.work.icons)),
      /* it saved what the link opened */
      before_link:
        Option.map(a.before_link, ~f=((_, _, link)) =>
          (a.work, a.at, link)
        ),
    };
  | ImportAll =>
    switch (page.file, a.exported) {
    | (Some(file), Some((scratch, open_, chats, icons))) =>
      /* a link still in the address is opened again, beside the import */
      let link =
        ShareLink.in_address()
          ? Option.map(a.before_link, ~f=((_, _, link)) => link) : None;
      act(page, Globals(FinishImportAll(Some(file))));
      click(page);
      /* its slides are others, though of the same names */
      let (a, scratch) =
        List.fold_map(
          scratch,
          ~init=a,
          ~f=(a, old) => {
            let (p, a) = fresh_pad(a, old.name, old.text);
            let said = Map.find(chats, old.uid) |> Option.value(~default=[]);
            (
              {
                ...a,
                chats: Map.set(a.chats, ~key=p.uid, ~data=said),
              },
              p,
            );
          },
        );
      let at =
        switch (a.at.mode) {
        | Scratch => {
            ...a.at,
            pad: List.nth_exn(scratch, open_).uid,
          }
        | Documentation
        | Config => a.at
        /* the file opens a lesson and an exercise */
        | Tutorial
        | Exercises => {
            ...a.at,
            here: place_key(page.m),
          }
        };
      let a =
        loaded({
          ...a,
          at,
          work: {
            ...a.work,
            scratch,
            icons,
          },
        });
      switch (link) {
      | Some(link) =>
        place_link(
          {
            ...a,
            before_link: Some((a.work, a.at, link)),
          },
          link,
        )
      | None => a
      };
    | (_, _) => a
    }
  | OpenLink(n, t) =>
    open_link(
      page,
      a,
      {
        name: nth(names, n),
        text:
          nth(texts, t)
          |> (
            /* as the page prints it */
            text =>
              CellEditor.Model.to_string(
                CellEditor.Model.unpersist(
                  ~settings=Language.CoreSettings.on,
                  {
                    editor: {
                      root: Exp,
                      zipper:
                        Haz3lcore.PersistentZipper.of_text(text ++ "\n"),
                    },
                    result: EvalResult.Model.init |> EvalResult.Model.persist,
                  },
                ),
              )
          ),
      },
    )
  | OpenOwnLink =>
    switch (pads_of(page.m)) {
    | Some(s) =>
      switch (
        ScratchMode.Update.share_link(List.nth_exn(s.scratchpads, s.current))
      ) {
      | Some(link) => open_link(page, a, link)
      | None => a
      }
    | None => a
    }
  | OpenBadLink =>
    let a = forget_link(a);
    page.m =
      load_anew(
        ~href="http://localhost/?name=A&share=%25E0%25A4%25A",
        page.m,
      );
    commit();
    click(page);
    loaded(a);
  | Undo => navigate(page, a, ~undo=true)
  | Redo => navigate(page, a, ~undo=false)
  | Autosave =>
    act(page, Save);
    commit();
    a;
  | Reload =>
    page.m = load_anew(~href=address(), page.m);
    commit();
    click(page);
    loaded(a);
  | AddSlide(_)
  | DeleteSlide
  | Rename(_)
  | Reset
  | ImportSlide(_) => a
  };
};

let check_all = (~what, page, a: account): account => {
  let a = shows(~what, a, page.m);
  peek(
    page.m,
    m => {
      let what = what ++ ", then a reload";
      /* what the reload would save again */
      let a' = shows(~what, a, m);
      stores(~what, a');
    },
  );
  a;
};

let quick_places =
  lazy([Pad(0), Pad(1), Pad(2), Doc(0), Doc(1), Shortcuts]);
let all_places =
  lazy(
    Lazy.force(quick_places)
    @ [Lesson(0), Lesson(Lazy.force(Places.probes_lesson)), CodeExercise]
  );

/* The page, its store and its address for the length of `f`. */
let on_a_page = (f: page => unit): unit => {
  let journaled = HazelDB.journaled^;
  let committed = HazelDB.committed^;
  let page_ref = ref(None);
  let prompt = () =>
    switch (page_ref^) {
    | Some({ answer: Some(name), _ } as page) =>
      page.answer = None;
      FakePage.Js.some(FakePage.Js.string(name));
    | Some(_)
    | None => FakePage.Js.null
    };
  let start = () => {
    HazelDB.committed := HazelDB.cache^;
    HazelDB.journaled := Util.Maps.StringMap.empty;
    Test_HazelDB.fake_storage();
    Hashtbl.clear(ScratchMode.Persist.last_saved_agent);
    Hashtbl.clear(ScratchMode.Persist.last_agent_save_ts);
    Editors.StoreMode.save(Scratch);
    let page = {
      m: History.Model.load(),
      file: None,
      answer: None,
    };
    page_ref := Some(page);
    f(page);
  };
  Exn.protect(
    ~f=
      () =>
        Test_Undo.with_store(() =>
          Test_ShareLink.at_address("http://localhost/", _ =>
            FakePage.with_props(
              FakePage.window,
              FakePage.Js.[
                ("confirm", Unsafe.inject(wrap_callback(_ => _true))),
                (
                  "prompt",
                  Unsafe.inject(wrap_callback((_, _) => prompt())),
                ),
              ],
              start,
            )
          )
        ),
    ~finally=
      () => {
        HazelDB.journaled := journaled;
        HazelDB.committed := committed;
      },
  );
};

let first_account = (page): account => {
  let pad_list = (from, names) =>
    List.mapi(names, ~f=(i, name) =>
      {
        uid: from + i,
        name,
        text: None,
      }
    );
  let (scratch_current, scratch) = Editors.Store.scratch_defaults();
  let (_, doc) = Editors.Store.doc_defaults();
  {
    work: {
      scratch: pad_list(1, scratch),
      doc: pad_list(1000, doc),
      others: Map.empty((module String)),
      icons: icons(page.m),
    },
    at: {
      mode: Scratch,
      here: "",
      pad: 1 + scratch_current,
    },
    chats: Map.empty((module Int)),
    undo: [],
    redo: [],
    next: 2000,
    exported: None,
    before_link: None,
  };
};

let holds = (places: list(place), ops: list(op)): bool => {
  on_a_page(page => {
    let a = first_account(page);
    click(page);
    /* every scratchpad is seen once, as opening a link compares them */
    let a =
      List.foldi(a.work.scratch, ~init=a, ~f=(i, a, _) =>
        shows(~what="the start", go(page, a, Pad(i)), page.m)
      );
    let a = go(page, a, Pad(0));
    let _: account =
      List.foldi(
        ops,
        ~init=a,
        ~f=(i, a, op) => {
          let what = Printf.sprintf("step %d, %s", i + 1, show_op(op));
          run_op(~places, page, a, op) |> check_all(~what, page);
        },
      );
    ();
  });
  true;
};

let gen_op = (places: list(place)): QCheck.Gen.t(op) => {
  open QCheck.Gen;
  let name = int_range(0, Array.length(names) - 1);
  let text = int_range(0, Array.length(texts) - 1);
  oneof_weighted([
    (8, map(s => Type(s), oneof_list(["a", "bc", "1", "xyz"]))),
    (1, return(Erase)),
    (5, map(i => Go(i), int_range(0, 2))),
    (5, map(i => Go(i), int_range(3, List.length(places) - 1))),
    (3, map(i => AddSlide(i), name)),
    (3, return(DeleteSlide)),
    (3, map(i => Rename(i), name)),
    (1, return(Reset)),
    (1, return(Toggle)),
    (4, return(Reply)),
    (1, return(NewChat)),
    (1, return(DeleteChat)),
    (1, return(ExportAll)),
    (1, return(ImportAll)),
    (1, map(i => ImportSlide(i), text)),
    (2, map2((n, t) => OpenLink(n, t), name, text)),
    (1, return(OpenOwnLink)),
    (1, return(OpenBadLink)),
    (8, return(Undo)),
    (6, return(Redo)),
    (2, return(Autosave)),
    (2, return(Reload)),
  ]);
};

let arb_ops = (~longest, places): QCheck.arbitrary(list(op)) =>
  QCheck.make(
    ~print=ops => String.concat(~sep="; ", List.map(ops, ~f=show_op)),
    ~shrink=QCheck.Shrink.list,
    QCheck.Gen.list_size(QCheck.Gen.int_range(3, longest), gen_op(places)),
  );

let law = (name, speed, ~count, places: Lazy.t(list(place))) =>
  test_case(
    name,
    speed,
    () => {
      let count =
        Stdlib.Sys.getenv_opt("SAVE_UNDO_COUNT")
        |> Option.value_map(~default=count, ~f=int_of_string);
      QCheck.Test.check_exn(
        ~rand=QCheck_base_runner.random_state(),
        QCheck.Test.make(
          ~name,
          ~count,
          arb_ops(~longest=25, Lazy.force(places)),
          holds(Lazy.force(places)),
        ),
      );
    },
  );

/* The smallest of the sessions that have failed. */
let failed_once = [
  ("a reply on a link's slide", [OpenOwnLink, Reply]),
  ("a setting while a link is open", [OpenLink(1, 4), Toggle]),
  /* its code is then stored where its conversation was */
  ("undoing a rename to \"<name>:agent\"", [Reply, Rename(6), Undo]),
  ("an import beside a link", [ExportAll, OpenLink(2, 2), ImportAll]),
];

let tests = (
  "SaveUndoLaw",
  [
    law(
      "page and storage agree over slides, names, links and imports",
      `Quick,
      ~count=20,
      quick_places,
    ),
    law("and with lessons and exercises", `Slow, ~count=20, all_places),
    ...List.map(failed_once, ~f=((name, ops)) =>
         test_case(name, `Quick, () =>
           ignore(holds(Lazy.force(quick_places), ops): bool)
         )
       ),
  ],
);

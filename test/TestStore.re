open Web;

let with_clean_store = (f, ()) => {
  HazelDB.kv_clear();
  Exn.protect(~f, ~finally=HazelDB.kv_clear);
};

let save_code_slide = (prefix, name, text) => {
  let editor =
    CellEditor.Model.from_persistent_zipper(
      ~root=Exp,
      Haz3lcore.PersistentZipper.of_slide_text(text),
    );
  ScratchMode.Persist.save_slide_kind(
    prefix,
    name,
    CodePersist({
      editor: Some(editor),
      agent: Agent.Persistent.persist(Agent.Utils.init()),
    }),
  );
};

/* Independent actions in a history are separated by a pause. */
let clock = ref(0.);
let after_pause = () => {
  clock := clock^ +. UndoStep.pause_ms;
  clock^;
};

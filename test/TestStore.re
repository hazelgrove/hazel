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

/* Both configuration editors open together. Give each a short non-theme. */
let small_config = () => {
  let slides =
    List.map(ConfigurationMode.Model.all_of_config_type, ~f=kind =>
      (
        ConfigurationMode.Model.persistence_key(kind),
        Some(
          CellEditor.Model.from_persistent_zipper(
            ~root=Exp,
            Haz3lcore.PersistentZipper.of_slide_text("1"),
          ),
        ),
      )
    );
  (0, slides);
};

open Web;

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

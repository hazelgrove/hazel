/* A page for the tests that need one to act on and are not about loading it.
   Page.Store.load builds every lesson, which takes a second or more; this is
   the page of a fresh visit with one lesson in it. Going to another mode loads
   that mode from the store, as on any page. */
open Web;

/* The lesson of this title. Only this one is built: all of them
   (TutorialText.all) take over half a second. */
let lesson = (title: string): Tutorial.spec =>
  List.find_exn(TutorialSettings.lessons, ~f=lesson =>
    String.equal(lesson.title, title)
  ).
    spec
  |> Lazy.force;

let of_lesson =
    (~settings=Settings.Model.init, spec: Tutorial.spec): Page.Model.t => {
  let editors: Editors.Model.t =
    Tutorial({
      current: 0,
      exercises: [
        TutorialsMode.Exercise.of_model(
          TutorialMode.Model.of_spec(
            ~settings=settings.core,
            ~instructor_mode=false,
            spec,
          ),
        ),
      ],
    });
  {
    globals: Globals.Model.init(~settings, ()),
    editors,
    explain_this: ExplainThisModel.init,
    selection: Editors.Selection.default_selection(editors),
  };
};

/* On the lesson a fresh visit opens. */
let first = (): Page.Model.t =>
  of_lesson(Lazy.force(List.hd_exn(TutorialSettings.lessons).spec));

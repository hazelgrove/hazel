/* Building Tutorial.spec records from the .hzt lesson sources embedded by
   the tutorialslides library: the files are compiled in as raw text
   (ppx_blob), so editing a lesson means editing its .hzt and rebuilding.
   The marker format is documented in hazel-programs/tutorial/README.md; the
   inverse direction (spec -> text) lives in src/CLI/TutorialDecode.re. */

/* A lesson as it is before anyone opens it: what the menu and the store need.
   Forcing `spec` parses its programs, once. */
type lesson = {
  id: Haz3lcore.Id.t,
  title: string,
  spec: Lazy.t(Tutorial.spec),
};

/* The lesson at an index of the list, from its filename and source. */
let lesson_of: (int, (string, string)) => lesson;

/* Every lesson in Tutorialslides.Slides.all, in that list's order. */
let lessons: list(lesson);

/* The spec of every lesson, which parses those not parsed yet. */
let all: unit => list(Tutorial.spec);

/* How many lesson programs have been parsed; for tests. */
let parses: ref(int);

/* The title a lesson falls back to when its .hzt has no `@title`: the
   filename with its number kept and the rest title-cased, and any directory
   segments as the SlidePath folders it sits in.

     title_of("01-holes.hzt")        == "01 - Holes"
     title_of("basics/01-holes.hzt") == "Basics / 01 - Holes"

   A "task" or "extra" token right after the number is called out as its own
   segment: "26-task-grove-name.hzt" == "26 - Task - Grove Name". */
let title_of: string => string;

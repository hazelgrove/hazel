/* Building Tutorial.spec records from the .hzt lesson sources embedded by
   the tutorialslides library: the files are compiled in as raw text
   (ppx_blob), so editing a lesson means editing its .hzt and rebuilding.
   The marker format is documented in hazel-programs/tutorial/README.md; the
   CLI and the browser both use this writer. */
let to_text: Tutorial.spec => string;

/* A lesson as it is before anyone opens it: what the menu and the store need.
   Forcing `spec` parses its programs, once. */
type lesson = {
  id: Haz3lcore.Id.t,
  title: string,
  spec: Lazy.t(Tutorial.spec),
};

/* The lesson at an index of the list, from its filename and source. */
let lesson_of: (int, (string, string)) => lesson;

/* Whether a lesson's source has a solution, read as `lesson_of` reads it but
   without parsing its programs. */
let has_solution: string => bool;

/* Every lesson in Tutorialslides.Slides.all, in that list's order. */
let lessons: list(lesson);

/* The spec of every lesson, which parses those not parsed yet. */
let all: unit => list(Tutorial.spec);

/* The title a lesson falls back to when its .hzt has no `@title`: the
   filename with its number kept and the rest title-cased, and any directory
   segments as the SlidePath folders it sits in.

     title_of("01-holes.hzt")        == "01 - Holes"
     title_of("basics/01-holes.hzt") == "Basics / 01 - Holes"

   A "task" or "extra" token right after the number is called out as its own
   segment: "26-task-grove-name.hzt" == "26 - Task - Grove Name". */
let title_of: string => string;

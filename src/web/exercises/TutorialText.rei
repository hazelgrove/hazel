/* Building Tutorial.spec records from the .hzt lesson sources embedded by
   the tutorialslides library: the files are compiled in as raw text
   (ppx_blob) and parsed here at startup, so editing a lesson means editing
   its .hzt and rebuilding. The marker format is documented in
   hazel-programs/tutorial/README.md; `to_text` is the inverse (spec -> text),
   used by Tutorials mode's Export and `hazel tutorial-decode`. */

/* Parse a single .hzt lesson source; `rel` names it in error messages and
   derives its module name and fallback title. Fails on unknown or repeated
   markers. */
let of_text: (~rel: string, string) => Tutorial.spec;

/* Every lesson in Tutorialslides.Slides.all, in that list's order. */
let all: list(Tutorial.spec);

/* Render a lesson spec back to its .hzt source text. */
let to_text: Tutorial.spec => string;

/* Suggested .hzt filename for exporting a lesson (kebab-cased leaf title). */
let filename_of: Tutorial.spec => string;

/* The title a lesson falls back to when its .hzt has no `@title`: the
   filename with its number kept and the rest title-cased, and any directory
   segments as the SlidePath folders it sits in.

     title_of("01-holes.hzt")        == "01 - Holes"
     title_of("basics/01-holes.hzt") == "Basics / 01 - Holes"

   A "task" or "extra" token right after the number is called out as its own
   segment: "26-task-grove-name.hzt" == "26 - Task - Grove Name". */
let title_of: string => string;

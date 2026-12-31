let filename = "haz3l-demo";

/* The tutorial sequence is the .hzt text in hazel-programs/tutorial/,
   embedded at compile time and parsed as each is first used (see
   TutorialText). */
let lessons: list(TutorialText.lesson) = TutorialText.lessons;

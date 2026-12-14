let filename = "haz3l-demo";
let log_key = filename;

/* The tutorial sequence is the .hzt text in hazel-programs/tutorial/,
   embedded at compile time and parsed on first use (see TutorialText). */
let lessons: Lazy.t(list(Tutorial.spec)) = TutorialText.all;

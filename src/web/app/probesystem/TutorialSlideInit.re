open Haz3lcore;

/* Apply lesson defaults on entry. Auto-probe is optional; samples and colors
 * always reset, so manual choices do not leak into the next lesson. */
let apply = (init: TutorialProbeConfig.initial) => {
  ProbeProj.Settings.go(SetWindow(init.samples));
  ProbeProj.Settings.go(SetSampleBase(init.colors));
  init.autoprobe;
};

/* The current Probes lesson and the settings saved on entry to its folder.
 * Moving between Probes lessons keeps that snapshot; leaving restores it. */
let last_applied: ref(option(string)) = ref(None);
let previous: ref(option(TutorialProbeConfig.initial)) = ref(None);

let maybe_apply_on_change =
    (~autoprobe: AutoProbe.t, lesson: option(Tutorial.p('a)))
    : option(AutoProbe.t) => {
  let module_name =
    switch (lesson) {
    | Some(lesson) when Tutorial.is_probes_lesson(lesson) =>
      Some(lesson.module_name)
    | Some(_)
    | None => None
    };
  if (!Option.equal(String.equal, module_name, last_applied^)) {
    last_applied := module_name;
    switch (module_name) {
    | Some(name) =>
      if (Option.is_none(previous^)) {
        previous :=
          Some({
            autoprobe: Some(autoprobe),
            samples: ProbeProj.Settings.s^.window,
            colors: ProbeProj.Settings.s^.sample_base,
          });
      };
      apply(TutorialProbeConfig.of_slide(name).initial);
    | None =>
      let saved = previous^;
      previous := None;
      Option.bind(saved, ~f=apply);
    };
  } else {
    None;
  };
};

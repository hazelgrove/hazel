open Haz3lcore;

/* Apply lesson defaults on entry. Auto-probe is optional; samples and colors
 * always reset, so manual choices do not leak into the next lesson. */
let apply =
    (~set_autoprobe: AutoProbe.t => unit, init: TutorialProbeConfig.initial)
    : unit => {
  Option.iter(init.autoprobe, ~f=set_autoprobe);
  ProbeProj.Settings.go(SetWindow(init.samples));
  ProbeProj.Settings.go(SetSampleBase(init.colors));
};

/* The current Probes lesson and the settings saved on entry to its folder.
 * Moving between Probes lessons keeps that snapshot; leaving restores it. */
let last_applied: ref(option(string)) = ref(None);
let previous: ref(option(TutorialProbeConfig.initial)) = ref(None);

/* The user's own auto-probe choice: `autoprobe`, unless a Probes lesson has
 * replaced it. */
let user_autoprobe = (~autoprobe: AutoProbe.t): AutoProbe.t =>
  switch (previous^) {
  | Some({ autoprobe: Some(saved), _ }) => saved
  | Some({ autoprobe: None, _ })
  | None => autoprobe
  };

/* Replaces the choice that leaving the Probes lessons will restore, if in one. */
let set_user_autoprobe = (autoprobe: AutoProbe.t): unit =>
  previous :=
    Option.map(previous^, ~f=(saved: TutorialProbeConfig.initial) =>
      {
        ...saved,
        autoprobe: Some(autoprobe),
      }
    );

let maybe_apply_on_change =
    (
      ~autoprobe: AutoProbe.t,
      ~set_autoprobe: AutoProbe.t => unit,
      lesson: option(Tutorial.p('a)),
    )
    : unit => {
  let module_name =
    switch (lesson) {
    | Some(lesson) when Tutorial.is_probes_lesson(lesson) =>
      Some(lesson.module_name)
    | _ => None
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
      apply(~set_autoprobe, TutorialProbeConfig.of_slide(name).initial);
    | None =>
      Option.iter(previous^, ~f=apply(~set_autoprobe));
      previous := None;
    };
  };
};

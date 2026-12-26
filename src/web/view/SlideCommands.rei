/* Shows a message and gives back how to close it. Tests replace it. */
let notice: ref((string, unit) => unit);

/* The probed calls that a command needs to know about, if it needs any. */
let probe_sites: CodeEditable.Update.t => option(list(Haz3lcore.Id.t));

let needs: (CodeEditable.Update.t, CodeEditable.Model.t) => bool;
let still_here:
  (CodeEditable.Update.t, Haz3lcore.Zipper.t, CodeEditable.Model.t) => bool;

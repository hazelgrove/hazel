open Util;

/* PROBE SYSTEM STATE LOCATIONS
 *
 * The probe system maintains state in several places:
 *
 * | State             | Location                        | Scope      | Counts as edit?   |
 * |-------------------|---------------------------------|------------|-------------------|
 * | Manual probes     | Refractors.manuals              | Per-editor | Yes               |
 * | Multi probe IDs   | Refractors.multis.ids           | Per-editor | User anchors      |
 * | Multi ephemerals  | Refractors.multis.ephemerals    | Per-editor | No                |
 * | Multi suppressed  | Refractors.multis.suppressed    | Per-editor | With user anchors |
 * | Auto probe target | Refractors.autoprobe_target     | Per-editor | No                |
 * | Sample focus      | Refractors.sample_focus         | Per-editor | No                |
 * | Pending cursor    | Refractors.pending_probe_cursor | Per-editor | No                |
 * | Display settings  | ProbeProj.Settings.s            | Global     | No                |
 * | Window offsets    | ProbeProj.Settings.offset       | Per-probe  | No                |
 * | Sample lengths    | ProbeProj.SampleLength.lengths  | Per-sample | No                |
 *
 * Per-editor state is stored in the zipper and flows through model updates.
 * Global/per-probe state in ProbeProj.re uses mutable refs for simplicity.
 *
 * PersistentZipper serializes the entire zipper. Only user choices count
 * when deciding whether an instructor cell or config differs from its
 * default. Automatic anchors follow the caret and ephemerals are rebuilt. */

/* Simplified entry type for refractors.
 * Unlike projectors, we don't need to store the full ProjectorCore.t:
 * - id is redundant (it's the map key)
 * - syntax is dummy (refractors don't replace syntax, they overlay)
 * When the full Base.projector is needed (for rendering), use to_projector */

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type entry = {
  kind: ProjectorCore.Kind.t,
  model: string,
};

module Map = {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = Id.Map.t(entry);
};

module RefractorList = {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = list((Id.t, entry));
};

/* Groups multi-probe related state together.
 * - ids: Set-like map (Id.Map.t(unit)) of multi-probe IDs
 * - ephemerals: Projector instances for rendering multi probes */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type multi_state = {
  ids: Id.Map.t(unit),
  suppressed: Id.Map.t(unit),
  ephemerals: Map.t,
};

let empty_multi_state = {
  ids: Id.Map.empty,
  suppressed: Id.Map.empty,
  ephemerals: Id.Map.empty,
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type request_kind =
  /* adding or focusing a probe: always captures */
  | Explicit
  /* the automatic requests (post-edit alignment, new autoprobe lines,
     autoprobe re-anchoring): move the focus only to fill a gap, i.e. when
     the probe would otherwise show ⊖ */
  | Fill_gap
  /* unpinning: moves the focus only if its call has no sample */
  | If_lost;

/* A request to move the sample focus to the first of these probes that
   evaluation gives samples. THE LIFE OF A REQUEST, in ProbeFocus.re, says
   what sets it and what ends it. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type pending_probe_cursor = {
  ids: list(Id.t),
  kind: request_kind,
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  manuals: RefractorList.t,
  multis: multi_state,
  sample_focus: Language.Sample.Focus.t,
  /* anchor ids of the top-level def being auto-probed; usually one (the body),
     but `let f(args) = body` sugar also anchors the param pattern, so it's a list. */
  autoprobe_target: list(Id.t),
  /* A program's result and the exact sample being stepped are local to a cell. */
  tail_target: option(Util.Id.t),
  stepping: option(Language.Sample.span_ref),
  /* That anchor is the whole program's, which Auto Probe's All mode takes. */
  [@sexp.bool]
  autoprobe_all: bool,
  pending_probe_cursor: option(pending_probe_cursor),
  /* The last action edited the program, and has not yet requested the focus
     for the line it edited: the next pass, which has the program after the
     edit, does that (ProbeFocus.request_edited_line). Kept in the state, and
     set by the action, because undo and redo, which restore a state, are no
     edits. */
  [@sexp.bool]
  line_edited: bool,
};

let init = {
  manuals: [],
  multis: empty_multi_state,
  sample_focus: Language.Sample.Focus.init,
  autoprobe_target: [],
  autoprobe_all: false,
  tail_target: None,
  stepping: None,
  pending_probe_cursor: None,
  line_edited: false,
};

let entry_at = (id: Id.t, refractors: t): option(entry) =>
  Option.first_some(
    List.Assoc.find(refractors.manuals, id, ~equal=Id.equal),
    Id.Map.find(refractors.multis.ephemerals, id),
  );

let kind_at = (id: Id.t, refractors: t): option(ProjectorCore.Kind.t) =>
  entry_at(id, refractors) |> Option.map(~f=(entry: entry) => entry.kind);

/* Whether the probe on this term takes part in choosing the sample focus.
 * Every automatic choice of a call asks this, or draws from
 * `focus_probe_ids`. */
let chooses_focus = (id: Id.t, refractors: t): bool =>
  Option.exists(
    kind_at(id, refractors),
    ~f=ProjectorCore.Kind.shows_samples_per_call,
  );

/* The probes for which `chooses_focus` holds, ephemerals first. */
let focus_probe_ids = (refractors: t): list(Id.t) =>
  Id.Map.to_alist(refractors.multis.ephemerals)
  @ refractors.manuals
  |> List.filter_map(~f=((id, entry: entry)) =>
       ProjectorCore.Kind.shows_samples_per_call(entry.kind)
         ? Some(id) : None
     );

/* Exercise source export and Zipper.refresh_ids retain only manuals. */
let for_serialization = (refractors: t): t => {
  ...init,
  manuals: refractors.manuals,
};

/* Refractors store a simplified `entry` type in Zipper.Refractor.Map
 * (just kind + model), avoiding redundant id/syntax in serialization.
 * When the full Base.projector is needed for rendering, use `to_projector`. */
let mk_entry = (~model=?, kind: ProjectorCore.Kind.t): entry => {
  let (module P) = ProjectorInit.to_module(kind);
  let model =
    model
    |> Option.value_or_thunk(
         ~default=
           () => {
             /* Create dummy syntax just to get the initial model string */
             P.init(Exp(Language.IdTagged.FreshGrammar.Exp.tuple([])))
             |> OptUtil.get_or_fail("Refractor.mk_entry")
           },
         _,
       );
  {
    kind,
    model,
  };
};

/* Construct full Base.projector from entry and id, for rendering.
 * Takes the actual syntax segment so projectors can access the
 * underlying term (needed for syntax rewriting in rich probes). */
let to_projector =
    (syntax: Base.piece, id: Id.t, entry: entry): Base.projector =>
  ProjectorCore.mk(~id, entry.kind, syntax, entry.model);

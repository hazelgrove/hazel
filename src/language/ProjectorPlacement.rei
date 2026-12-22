/* Where a projector instance draws its primary UI: in place in the code, or
   docked in the projector panel, leaving a chip at the code site.
   Haz3lcore.ProjectorCore.Placement is this module. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Inline
  | Sidebar;
let toggle: t => t;
let is_sidebar: t => bool;

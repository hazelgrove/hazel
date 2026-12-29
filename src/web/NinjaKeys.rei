/** A command for the ninja-keys web component. */
type item;
let item:
  (
    ~id: string,
    ~title: string,
    ~section: string=?,
    ~mdIcon: string=?,
    ~hotkey: string=?,
    ~keywords: string=?,
    unit => unit
  ) =>
  item;
let open_command_palette: unit => unit;
let initialize:
  (
    ~overrides: list((string, option(string)))=?,
    list(ContextualAction.t)
  ) =>
  unit;

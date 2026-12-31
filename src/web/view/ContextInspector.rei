let alias_view: string => Util.WebUtil.Node.t;
let ctx_view:
  (~width: int=?, ~globals: Globals.t, Language.Ctx.t) => Util.WebUtil.Node.t;
let in_editor: string => unit;
let tree:
  (
    ~globals: Globals.t,
    ~query: string,
    ~width: int,
    ~rows: int,
    Language.Ctx.t
  ) =>
  Util.WebUtil.Node.t;
let view:
  (
    ~width: int=?,
    ~rows: int=?,
    ~globals: Globals.t,
    option(Language.Statics.Info.t)
  ) =>
  Util.WebUtil.Node.t;

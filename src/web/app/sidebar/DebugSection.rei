module type S = {
  let title: string;
  let view: (~globals: Globals.t) => list(Util.WebUtil.Node.t);
};

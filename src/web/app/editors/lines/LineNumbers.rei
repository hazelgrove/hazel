module Model = CodeWithStatics.Model;
module View: {
  let view: (Model.t, bool, bool) => list(Util.WebUtil.Node.t);
};

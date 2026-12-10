let path_of_mold: Haz3lcore.Grout.shape => list(Util.SvgUtil.Path.cmd);
let view:
  Core.Memo.fn(
    (FontMetrics.t, Haz3lcore.Grout.shape),
    Virtual_dom.Vdom.Node.t,
  );

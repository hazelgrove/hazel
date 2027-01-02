open Util;
open Virtual_dom.Vdom;

/* Node.span converts each immediate child to a new raw JS node, even
   when given precisely the same OCaml node. Group siblings so the diff
   reaches shared raw children after one step. Key each group by *all*
   its children, weakly, so removing any one releases the group. */
type branch = {
  more: PhysMemo.t(list(Node.t), branch),
  mutable group: option(list(Node.t)),
};

let branch = () => {
  more: PhysMemo.create(),
  group: None,
};
let width = 8;

let group = (wrap, root, chunks) => {
  let rec take = (at, n, acc, rest) =>
    switch (rest) {
    | [] => None
    | [chunk, ...tail] =>
      let next = PhysMemo.find_or_add(at.more, chunk, ~compute=branch);
      if (n > 1) {
        take(next, n - 1, [chunk, ...acc], tail);
      } else {
        let result =
          switch (next.group) {
          | Some(nodes) => nodes
          | None =>
            let children = List.concat(List.rev([chunk, ...acc]));
            let nodes = [wrap(children)];
            next.group = Some(nodes);
            nodes;
          };
        Some((result, tail));
      };
    };
  take(root, width, [], chunks);
};

let make = wrap => {
  let root = branch();
  let rec level = (acc, rest) =>
    switch (group(wrap, root, rest)) {
    | Some((nodes, tail)) => level([nodes, ...acc], tail)
    | None =>
      switch (acc) {
      | [] => List.concat(rest)
      | _ => level([], List.rev_append(acc, rest))
      }
    };
  level([], _);
};

let text =
  make(children => Node.span(~attrs=[Attr.class_("code-run")], children));
let marks =
  make(children => Node.div(~attrs=[Attr.class_("mark-run")], children));

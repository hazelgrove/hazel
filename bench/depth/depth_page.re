/* In a page: installs the parts that run there (run.js). In node:

     depth_page.bc.js FAMILY N DIR

   writes what each part starts from, for the family's program of depth N, to
   files of DIR. It takes a node with a huge stack. */

open Haz3lcore;

/* The program's text to nodes on the page. What else is on the page is not
   measured: only opening the program in Hazel itself shows that. */
let draw = (z: Zipper.t): unit => {
  let syntax = CachedSyntax.init(z);
  let nodes =
    Web.Code.view(
      ~measured=syntax.measured,
      ~settings=Web.Settings.Model.init,
      ~shape_map=syntax.shape_map,
      ~refractor_rows=syntax.refractor_rows,
      ~font_metrics=Web.FontMetrics.init,
      ~term_data=syntax.term_data,
      ~buffer_ids=[],
      syntax.segment,
    );
  let node = Virtual_dom.Vdom.Node.(to_dom(span(nodes)));
  Js_of_ocaml.(
    Js.Unsafe.coerce(Dom_html.document##.body)##appendChild(node)
  );
};

switch (Array.to_list(Sys.argv)) {
| [_, family, n, dir] =>
  DepthStages.(inputs(program(family, int_of_string(n))))
  |> List.iter(((name, input)) =>
       Out_channel.with_open_bin(Filename.concat(dir, name), channel =>
         output_string(channel, Marshal.to_string(input, []))
       )
     )
| _ => DepthStages.(install([part("draw", draw), ...page_parts]))
};

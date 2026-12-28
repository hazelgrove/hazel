open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Language;

/* An inline code name wearing its sort's token color (editor.css's
   `.code .token.<Sort>`), also inside error messages. */
let token_view = (cls: string, name: string): Node.t =>
  span(
    ~attrs=[clss(["code", "code-name"])],
    [span(~attrs=[clss(["token", cls])], [text(name)])],
  );

let label_view = (label: string): Node.t =>
  token_view("Label", Haz3lcore.Token.quote_label_when_necessary(label));

let member_view = (name: string): Node.t =>
  token_view("Mod", Haz3lcore.Token.quote_label_when_necessary(name));

/* A type is a piece of the line of its own, as in any message: its `div` would
   break a `span` around it. */
let parts_view =
    (~note_ctx=?, ~view_type: Typ.t => Node.t, parts: list(Message.part))
    : list(Node.t) => {
  let is_type: Message.part => bool =
    fun
    | Typ(_) => true
    | Text(_)
    | Label(_)
    | Code(_) => false;
  let part_view: Message.part => Node.t =
    fun
    | Text(s) => text(s)
    | Label(l) => label_view(l)
    /* Within the line, which code's own `div` would break. */
    | Code(s) => span_c("code", [text(s)])
    | Typ(ty) => view_type(ty);
  parts
  |> List.group(~break=(a, b) => is_type(a) || is_type(b))
  |> List.map(
       ~f=
         fun
         | [Message.Typ(_) as part] => part_view(part)
         | parts => {
             let attrs =
               switch (note_ctx) {
               | None => []
               | Some(ctx) => [
                   clss(["ci-note"]),
                   Attr.title(
                     Haz3lcore.ErrorPrint.string_of_parts(ctx, parts),
                   ),
                 ]
               };
             span(~attrs, List.map(parts, ~f=part_view));
           },
     );
};

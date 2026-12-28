/* Inline names and parts of a message. A note accompanies a type in
   both the cursor bar and a type projector. */
open Virtual_dom.Vdom;
open Language;

let label_view: string => Node.t;
let member_view: string => Node.t;
let parts_view:
  (~note_ctx: Ctx.t=?, ~view_type: Typ.t => Node.t, list(Message.part)) =>
  list(Node.t);

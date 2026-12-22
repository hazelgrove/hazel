include (module type of {
  include FlatTypes;
});
let seg_to_doc: Segment.t => Doc.t;
let doc_to_seg: Doc.t => Segment.t;

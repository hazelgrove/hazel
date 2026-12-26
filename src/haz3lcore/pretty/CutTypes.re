open Poly;
open Language;

let cut_label = [TyVar.written(Typ.cut_mark)];

let rec to_copy = (segment: Segment.t): Segment.t =>
  List.map(~f=piece_to_copy, segment)
and piece_to_copy = (piece: Piece.t): Piece.t =>
  switch (piece) {
  | Tile({ sort: Typ, _ } as tile) when Tile.label(tile) == cut_label =>
    let (form, sort) = Form.classify_label(Sort.Typ, [Token.explicit_hole]);
    Tile({
      ...tile,
      form,
      sort,
    });
  | Tile(tile) =>
    Tile({
      ...tile,
      children: List.map(~f=to_copy, tile.children),
    })
  | Projector(projector) =>
    Projector({
      ...projector,
      syntax: to_copy(projector.syntax),
    })
  | Splice(s) =>
    Splice({
      ...s,
      content: to_copy(s.content),
    })
  | Grout(_)
  | Secondary(_) => piece
  };

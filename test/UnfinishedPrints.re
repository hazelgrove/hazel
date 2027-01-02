open Haz3lcore;

/* An unfinished program prints with nothing in it that nobody typed, and reads
   back as the same program, on one line and on several. */

let read = (text: string): Language.Exp.t =>
  Option.value_exn(Parser.to_term(text, ~root=Exp));

let pieces = (text: string): Segment.t =>
  Option.value_exn(Parser.to_segment(text, ~root=Exp));

let print = (~inline: bool): (Language.Exp.t => Segment.t) =>
  ExpToSegment.exp_to_segment(
    ~ctx=ExpToSegment.in_scope_everywhere,
    ~settings=ExpToSegment.Settings.editable(~inline),
  );

/* The text of a print, with [hole] where an operand is missing. */
let text = (~hole: string, printed: Segment.t): string =>
  Printer.of_segment(
    ~holes=hole,
    ~concave_holes=" ",
    ~refractors=[],
    printed,
  );

/* What the pieces of a print are read as, once they settle in an editor. */
let read_pieces = (printed: Segment.t): Language.Exp.t => {
  let concave = Nib.Shape.concave();
  let pieces = Segment.regrout((concave, concave), printed);
  MakeTerm.from_zip_for_sem(Zipper.unzip(pieces), ~root=Exp).term;
};

/* Without space and parentheses. */
let tokens = (seg: Segment.t): string =>
  String.filter(text(~hole="", seg), ~f=c =>
    !Char.is_whitespace(c) && !List.mem(['(', ')'], c, ~equal=Char.equal)
  );

/* THE PROPERTIES, of a program's text [typed] and its print. Parentheses that
   the printer adds are overlooked. */

/* The print is read as the program it was printed from: its pieces, and its
   text, whether a missing operand is left blank there or written `?`. */
let reads_back = (typed: string, printed: Segment.t): bool => {
  let same = Test_Printed.Law.overlooking_parens.exp(read(typed));
  same(read_pieces(printed))
  && List.for_all([" ", "?"], ~f=hole => same(read(text(~hole, printed))));
};

/* The print has the tokens that were typed, in their order, and no others but
   the `;` between two items of a module, of which either brace may be there. */
let adds_nothing = (typed: string, printed: Segment.t): bool => {
  let overlook =
    String.exists(typed, ~f=c => Char.equal(c, '{') || Char.equal(c, '}'))
      ? String.filter(~f=c => !Char.equal(c, ';')) : Fn.id;
  String.equal(
    overlook(tokens(pieces(typed))),
    overlook(tokens(printed)),
  );
};

/* Printing what the print is read as gives the same text. */
let stays = (~inline: bool, printed: Segment.t): bool => {
  let again = print(~inline, read_pieces(printed));
  String.equal(text(~hole="", printed), text(~hole="", again));
};

/* The first property that a program's print breaks, on one line or on several,
   with that print. */
let broken = (typed: string): option((string, string)) =>
  List.find_map(
    [true, false],
    ~f=inline => {
      let printed = print(~inline, read(typed));
      let property =
        !reads_back(typed, printed)
          ? Some("reads_back")
          : !adds_nothing(typed, printed)
              ? Some("adds_nothing")
              : !stays(~inline, printed) ? Some("stays") : None;
      Option.map(property, ~f=name => (name, text(~hole="?", printed)));
    },
  );

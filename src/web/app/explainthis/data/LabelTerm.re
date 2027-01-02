open ExplainThisForm;
open Example;

let label_piece = name => {
  open Haz3lcore;
  let short = abbreviate(name);
  /* The dots stand for omitted text and do not participate in the
     original label's spelling or sort. */
  let text =
    Token.is_quoted_label(Token.quote_label_when_necessary(name))
      ? Token.label_quote(short) : short;
  Piece.mk_tile((Form.Tok(text), Sort.Label), []);
};

let label = (n: string): form => {
  id: Label,
  syntactic_form: [label_piece(n)],
  colorings: [],
  expandable_id: None,
  explanation:
    sprintf(
      "%s is a label for an element within a Tuple or Tuple type.",
      code_label(n),
    ),
  examples: [],
};
let labels = (n: string): group => singleton(label(n));

/* The label of a module path or member access; [what] names the sort of
   member, e.g. "type member". */
let module_member = (n: string, ~what: string): group =>
  singleton({
    id: ModuleMember,
    syntactic_form: [label_piece(n)],
    colorings: [],
    expandable_id: None,
    explanation:
      sprintf(
        "%s names a %s. A single dot selects from a module and two dots select from a signature.",
        code_label(n),
        what,
      ),
    examples: [],
  });

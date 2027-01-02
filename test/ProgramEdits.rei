open Language;

/* Random edits of programs, and random probes on them. For any expression, and
   dense for those of Programs.

   What an edit does not touch keeps its ids, as when a person edits, and what it
   writes has new ones. It may well make the program ill typed. The places it
   could be at are numbered: the int says which one, modulo how many there are,
   so that an edit can be drawn before the program is known. */

type change =
  /* another type written in its place */
  | Write(string)
  | Add_labels
  | Drop_labels
  | Rename_labels
  /* the fields of a tuple type or the constructors of a sum */
  | Reverse
  /* the first of them is there twice */
  | Repeat
  /* the last constructor of a sum, if it is there before too */
  | Change_repeated;

type place =
  | Any_type
  /* of a definition at the top */
  | Annotation
  | Type_argument;

type line =
  | Use_float
  | Test_first;
type edit =
  | Type(int, change, place)
  /* the name of a module's type replaced by what it stands for */
  | Spell_out(int)
  | Break_signature(int, string, bool)
  /* a number or pattern literal, and whether to edit a derivation term */
  | Number(int, bool)
  | Label(int, Label.term)
  /* a variable, and whether its uses are renamed too */
  | Rename(int, bool)
  /* a definition, and whether it can shadow another */
  | Add(int, bool)
  | Delete(int)
  /* two definitions one after the other */
  | Swap(int)
  /* a type function applied to another type, and to a value of that */
  | Apply(int)
  /* an expression replaced by a literal, mostly of another type, and often
     the body of a function or an entry without a label */
  | Misplace(int)
  /* Change only a module boundary or the identity used by a call. */
  | Reseal(int)
  | Move_member(int)
  | Redirect(int)
  /* a line that binds nothing put before a definition */
  | Put_before(int, line)
  /* an expression in the place of another, with its ids */
  | Repeat_ids(int);

let gen: QCheck.Gen.t(edit);
/* Put_before and Repeat_ids, which only a check of the types is asked for:
   evaluation tells two expressions by their ids. */
let gen_placing: QCheck.Gen.t(edit);
let show: edit => string;

/* If there is no place for an edit of a type, a label or a number in a
   derivation term, one of another type or number. If there is none for that
   either, or for any other edit, the program as it is: then a run differs from
   the one before at most in its probes. */
let apply: (edit, Exp.t) => Exp.t;

/* Which probes a run has: on every expression and pattern, on a few, often a
   module or an ascription of a module's type, or none */
type probing;
let gen_probing: QCheck.Gen.t(probing);
let show_probing: probing => string;
let probes_of: (Exp.t, probing) => Test_Evaluator_Prelude.probes;

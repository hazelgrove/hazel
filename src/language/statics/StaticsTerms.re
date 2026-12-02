/* The term sorts statics works with. It reads what a user writes, so a
   statics file that opens this sees the written sorts (SyntaxTerm) under
   the usual names; the elaboration it builds is of the Internal sorts, in
   Elab. */

module Elab = {
  module Exp = Exp;
  module Pat = Pat;
  module Typ = Typ;
  module Any = Any;
  module Label = Label;
  module TupleEntry = TupleEntry;
  module TPat = TPat;
  module Rul = Rul;
  module Mod = Mod;
  module Sig = Sig;
  module MPat = MPat;
};

module Exp = SyntaxTerm.Exp;
module Pat = SyntaxTerm.Pat;
module Typ = SyntaxTerm.Typ;
module TPat = SyntaxTerm.TPat;
module Mod = SyntaxTerm.Mod;
module Sig = SyntaxTerm.Sig;
module MPat = SyntaxTerm.MPat;
module Label = SyntaxTerm.Label;
module Rul = SyntaxTerm.Rul;
module Any = SyntaxTerm.Any;
module TupleEntry = SyntaxTerm.TupleEntry;

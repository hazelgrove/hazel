Check each reference separately. A file with one permitted read can otherwise
hide a missed read on another line. Use aliases and same-named values to check
that the declaration determines which references count.

  $ cat > uses.ml <<'EOF'
  > module T = Language.Typ
  > let _ = T.written_arrow
  > let _ = T.written_sig
  > let _ = T.written_void
  > let _ = T.written_tuple
  > let _ = T.written_any_module
  > let _ = T.written_unknown
  > let _ = T.var_of
  > let _ = T.is_syn_switch
  > let _ = T.tuple_elements
  > let written_unknown = false
  > let _ = written_unknown
  > let _ = T.is_unknown
  > module F = Language.IdTagged.FreshGrammar
  > module Builder = F.Typ
  > let _ = Builder.var "Shortcut"
  > let _ = Builder.labeled
  > let _ = Language.Grammar.UnitGrammar.Typ.prod_entries
  > let _ = F.Exp.var
  > let _ = F.Pat.var
  > let _ = Language.Grammar.map_typ_annotation
  > EOF
  $ ocamlc -bin-annot -I ../src/language/.language.objs/byte -c uses.ml
  $ (cd .. && echo scripts/uses.cmt | scripts/check_typ.exe)
  uses.ml read 2
  uses.ml read 3
  uses.ml read 4
  uses.ml read 5
  uses.ml read 6
  uses.ml read 7
  uses.ml read 8
  uses.ml read 9
  uses.ml read 10
  uses.ml build 16
  uses.ml build 17
  uses.ml build 18

open Haz3lcore;
open Language;
open EditingPrelude;

let exp_to_segment_settings = ExpToSegment.Settings.editable(~inline=true);

/* A term with each multihole replaced by its tokens, for comparing terms
   up to how a hole reads back: MakeTerm sorts and groups a hole's pieces
   by the forms beside them (`^w^:Void x` reads `x` as a type, `"s":Nat w`
   reads the `:` as an operator in a type hole), so the same tokens can
   group differently inside a hole without anything outside it changing.
   The tokens are compared, parens, spacing and the holes between them
   aside (grout prints as `?`, and where it falls is the grouping too).
   An item of a module or a signature that is a multihole compares the
   same way: the items a hole is split into (MakeTerm.flatten_mod,
   flatten_sig) are holes of one piece, which read back as the piece
   (`{ let w x }` in a signature is `let w` and a hole holding the pattern
   `x`; its print `{ let w; x }` reads `x` as an item no form reads, and a
   hole holding only a `?` as an empty item). An item that is a token no
   form reads, or empty, is compared as it is. */
let holes_as_text = (e: Exp.t): Exp.t => {
  let text = (hole: Any.t) =>
    print_seg(
      ExpToSegment.any_to_segment(
        ~ctx=ExpToSegment.in_scope_everywhere,
        ~settings=exp_to_segment_settings,
        hole,
      ),
    )
    |> String.filter(~f=c => !Char.equal(c, '(') && !Char.equal(c, ')'))
    |> String.split_on_chars(~on=[' ', '\n', '\r', '\t'])
    |> List.filter(~f=w => !String.is_empty(w) && !String.equal(w, "?"))
    |> String.concat(~sep=" ");
  /* An item's hole may get parentheses (`{ x y }` prints as `{ (x y) }`). */
  let rec is_hole = (e: Exp.t): bool =>
    switch (e.term) {
    | MultiHole(_) => true
    | Parens(e) => is_hole(e)
    | _ => false
    };
  let item_as_text = (m: Mod.t): Mod.t =>
    switch (text(Mod(m))) {
    | "" => Mod.fresh(EmptyHole)
    | tokens => Mod.fresh(Invalid(tokens))
    };
  /* Replace only holes. For every other form, continue rebuilds the form
     from its children so that holes deeper inside it are checked too. */
  Exp.map_term(
    ~f_exp=
      (continue, e) =>
        switch (e.term) {
        | MultiHole(_) => Exp.fresh(Invalid(text(Exp(e))))
        | _ => continue(e)
        },
    ~f_pat=
      (continue, p) =>
        switch (p.term) {
        | MultiHole(_) => Pat.fresh(Invalid(text(Pat(p))))
        | _ => continue(p)
        },
    ~f_typ=
      (continue, t) =>
        switch (t.term) {
        | Unknown(Hole(MultiHole(_))) =>
          Typ.fresh(Unknown(Hole(Invalid(text(Typ(t))))))
        | _ => continue(t)
        },
    ~f_tpat=
      (continue, tp) =>
        switch (tp.term) {
        | MultiHole(_) => TPat.fresh(Invalid(text(TPat(tp))))
        | _ => continue(tp)
        },
    ~f_mpat=
      (continue, mp) =>
        switch (mp.term) {
        | MultiHole(_) => MPat.fresh(Invalid(text(MPat(mp))))
        | _ => continue(mp)
        },
    ~f_mod=
      (continue, m) =>
        switch (m.term) {
        | MultiHole(_) => item_as_text(m)
        | ModExp(e) when is_hole(e) => item_as_text(m)
        | _ => continue(m)
        },
    ~f_sig=
      (continue, s) =>
        switch (s.term) {
        | MultiHole(_) =>
          switch (text(Sig(s))) {
          | "" => Sig.fresh(EmptyHole)
          | tokens => Sig.fresh(Invalid(tokens))
          }
        | _ => continue(s)
        },
    e,
  );
};

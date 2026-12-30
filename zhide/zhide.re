open Language;
/* Each family wraps its argument in a value member at once: so R^n(X) hides
   iff X hides, whatever else is in the family. */
let families = [
  ("plain", "type R(a)={module N:a;let xs:[R(a)]} in "),
  ("alias", "type R(a)={type S=a;module N:S;let xs:[R(a)]} in "),
  ("identity", "type R(a)={type F(b)=b;module N:F(a);let xs:[R(a)]} in "),
  ("member", "type R(a)={module K:{type S=a};module N:K.S;let xs:[R(a)]} in "),
  ("field", "type R(a)={type P=(l=a);module N:P..l;let xs:[R(a)]} in "),
  ("tuple entry", "type Q(a)=(slot={module N:a;let xs:[Q(a)..slot]}) in type R(a)=Q(a)..slot in "),
  ("sig entry", "type Q(a)={type Slot={module N:a;let xs:[Q(a)..Slot]}} in type R(a)=Q(a)..Slot in "),
  ("applied entry", "type Q={type Slot(a)={module N:a;let xs:[Q..Slot(a)]}} in type R(a)=Q..Slot(a) in "),
];
let arguments = [
  ("{type T}", true), ("{type V=U;type T}", true), ("{type T;let x:U}", true), ("{type V=U}", false), ("{let x:U}", false), ("H", true), ("HU(U)", true), ("VU(U)", false),
];
let cmp_arguments = [
  ("Int", false), ("Int -> Int", true), ("(U -> U)", true), ("U", true), ("[U]", true), ("{type T}", false), ("{type T;let x:T}", true), ("{type V=U;let f:V->V}", true), ("{let f:Int->Int}", true), ("{type V=U}", false), ("H", true), ("HF(U)", true), ("HF(Int)", true), ("VU(U)", false),
];
let run = (what, arguments, ask) =>
  List.iter(families, ~f=((fname, fam)) =>
    List.iter([1, 2, 3, 4], ~f=n => {
      let bad = ref([]);
      List.iter(arguments, ~f=((arg, hides)) => {
        let ty = Fn.apply_n_times(~n, t => "R(" ++ t ++ ")", arg);
        let src = "type H={type T;let x:T} in type HF(b)={let f:b->b} in type HU(b)={type V=b;type T} in type VU(b)={type V=b} in " ++ fam ++ "fun (m:{type U;module M:" ++ ty ++ "}) -> m";
        try({
          let e = Test_Evaluator_Prelude.parse_exp(src);
          let (info, _) = StandaloneProgram.statics_and_elab(e);
          let found = ref(None);
          Id.Map.iter(info, ~f=(i: Info.t) => switch (i) { | InfoExp({ user_term: { term: Var(x), _ }, ctx, elab_syn_ty, _ }) when String.equal(TyVar.show(TyVar.of_written("m")), TyVar.show(TyVar.of_written("m"))) => ignore(x); found := Some((ctx, elab_syn_ty)) | _ => () });
          let (ctx, t) = Option.value_exn(found^);
          let ms = t => switch (Typ.head_sig(ctx, t)) { | Some(s) => Typ.sig_members(~ctx, s) | None => [] };
          switch (Sig.find_value(ms(t), "M")) {
          | Some(t) => if (!Bool.equal(ask(ctx, t), hides)) { bad := [arg, ...bad^] }
          | None => bad := ["NOMEMBER " ++ arg, ...bad^]
          };
        }) { | ex => bad := [String.prefix(Exn.to_string(ex), 80), ...bad^] };
      });
      Stdlib.print_endline(what ++ " " ++ fname ++ " depth " ++ Int.to_string(n) ++ ": " ++ (List.is_empty(bad^) ? "right" : "WRONG for " ++ String.concat(~sep="  ", List.rev(bad^))));
    })
  );

let () = run("hides", arguments, Typ.hides_members);
let () = run("equality", cmp_arguments, (ctx, t) => Option.is_some(Typ.comparison_error(ctx, t)));

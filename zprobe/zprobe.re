open Language;
let show = e =>
  Haz3lcore.ExpToSegment.(
    exp_to_segment(
      ~ctx=in_scope_everywhere,
      ~settings=Settings.of_core(~inline=true, CoreSettings.on),
      e,
    )
  )
  |> Haz3lcore.Printer.of_segment(~holes="?");
let gaps = e => {
  let found = ref([]);
  let f_typ = (continue, t) => {
    if (Test_TypeSafety.has_gap(t) && !Typ.is_syn_switch(t)) {
      found := [Typ.show(t), ...found^];
    };
    continue(t);
  };
  ignore(Exp.map_term(~f_typ, e));
  found^;
};
let () = {
  let args = Array.to_list(Stdlib.Sys.argv) |> (x => List.drop(x, 1));
  List.iter(
    args,
    ~f=path => {
      let src = In_channel.read_all(path);
      Stdlib.print_endline("==== " ++ Stdlib.Filename.basename(path));
      try({
        let exp = Test_Evaluator_Prelude.parse_exp(src);
        let (info, elab) = StandaloneProgram.statics_and_elab(exp);
        Stdlib.print_endline("errors: " ++ Bool.to_string(Test_TypeSafety.has_static_error(info)));
        Stdlib.print_endline("elab: " ++ show(elab));
        List.iter(gaps(elab), ~f=t => Stdlib.print_endline("GAP " ++ t));
        let first = Substitution.in_exp(Builtins.env_init, elab);
        let strip = e =>
          Exp.map_term(
            ~f_typ=(continue, t) => IdTagged.with_called([], continue(t)),
            e,
          );
        let rec go = (n, e) =>
          if (n < 12) {
            switch (Test_Evaluator_Prelude.single_step(e)) {
            | None => ()
            | Some(next) =>
              let bad = e =>
                switch (Test_TypeSafety.has_no_static_error(e)) {
                | Holds => "ok"
                | Fails(_) => "BAD"
                };
              Stdlib.print_endline(
                "step " ++ Int.to_string(n) ++ ": " ++ bad(next) ++ ", no names: " ++ bad(strip(next)),
              );
              if (String.equal(bad(next), "BAD")) {
                let strip_t = Typ.map_term(~f_typ=(k, t) => IdTagged.with_called([], k(t)));
                let ctx = Builtins.ctx_init(None);
                let f_exp = (k, e: Exp.t) => {
                  switch (e.term) {
                  | Asc({ term: Module(_), _ } as m, t) =>
                    let (_, _, im) = Statics.uexp_to_info_map(~ctx, ~ancestors=[], m, Statics.Map.empty);
                    let lit = Test_Evaluator_Prelude.elaborated_type(im, m);
                    let say = (what, t) =>
                      Stdlib.print_endline(what ++ ": hides " ++ Bool.to_string(Typ.hides_members(ctx, t))
                        ++ " consistent " ++ Bool.to_string(Typ.is_consistent(ctx, t, lit))
                        ++ " written " ++ Bool.to_string(Option.is_some(ModuleHelpers.at_written_signature(ctx, ~ana=t, lit)))
                        ++ " inside " ++ Bool.to_string(Option.is_some(ModuleHelpers.at_written_signature(~is_inside=true, ctx, ~ana=t, lit))));
                    say("named", t);
                    say("nameless", strip_t(t));
                    let walk = t => {
                      let rec w = (n, t) => if (n < 4) {
                        Stdlib.print_endline("  " ++ Int.to_string(n) ++ " hides " ++ Bool.to_string(Typ.hides_members(ctx, t)) ++ " rec " ++ Bool.to_string(Option.is_some(Typ.recursive_head(t))) ++ " " ++ Typ.pretty_print(t));
                        switch (Typ.head_sig(ctx, t)) {
                        | Some(s) => switch (Sig.find_value(Typ.sig_members(~ctx, s), "N")) { | Some(t) => w(n + 1, t) | None => () }
                        | None => ()
                        };
                      };
                      w(0, t);
                    };
                    walk(t); walk(strip_t(t));
                    Stdlib.print_endline("RAW " ++ Typ.show(t));
                  | _ => ()
                  };
                  k(e);
                };
                ignore(Exp.map_term(~f_exp, next));
              };
              go(n + 1, next);
            };
          };
        go(1, first);
        let r = try(Test_TypeSafety.check_example(info, exp, elab) ? "complete" : "incomplete") { | ex => Exn.to_string(ex) };
        Stdlib.print_endline("judge: " ++ r);
      }) {
      | ex => Stdlib.print_endline("EXN " ++ Exn.to_string(ex))
      };
    },
  );
};

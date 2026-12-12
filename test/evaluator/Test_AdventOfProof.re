open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Test_ProofMap.Harness;

/* Every theorem in hazel-programs/advent-of-proof-2026 is proven, with
 * nothing left open. */

let folder = "hazel-programs/advent-of-proof-2026";

let resolve = (path: string): string =>
  List.find(
    ~f=Stdlib.Sys.file_exists,
    [path, Filename.concat("../../..", path)],
  )
  |> Option.value(~default=path);

let read = (path: string): string => {
  let ic = Stdlib.open_in_bin(path);
  let text = Stdlib.really_input_string(ic, Stdlib.in_channel_length(ic));
  Stdlib.close_in(ic);
  text;
};

let name_of_mark = (mark: ProofMark.t): string =>
  List.hd_exn(String.split_on_chars(ProofMark.show(mark), ~on=[' ', '(']));

/* The status the stepper's header shows, followed, when it isn't
 * proven, by its open conditions and each broken step's goal. */
let status = (pm: ProofMap.t, proof: Proof.t): string => {
  let label = Web.Obligations.Status.(label(of_proof(pm, proof)));
  let open_conditions =
    ProofMap.pending_obligations(pm, proof)
    |> List.map(~f=(ob: Obligation.t) => "  open " ++ print_exp(ob.goal));
  let rec broken = (p: Proof.t) => {
    let here =
      switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
      | Some({marks: [_, ..._] as marks, incoming, _}) => [
          "  "
          ++ String.concat(~sep=", ", List.map(~f=name_of_mark, marks))
          ++ " at "
          ++ Option.value_map(~default="?", ~f=print_exp, incoming),
        ]
      | Some(_)
      | None => []
      };
    here @ List.concat_map(~f=broken, Proof.children(p));
  };
  String.concat(~sep="\n", [label, ...open_conditions @ broken(proof)]);
};

let file_is_proven = (file: string) =>
  test_case(
    file,
    `Quick,
    () => {
      let (state, _, elab) =
        read(resolve(Filename.concat(folder, file)))
        |> parse_exp
        |> eval_with_proof;
      let pm = EvaluatorState.get_proof_map(state);
      let names = Test_ProverDocs.theorem_names(elab);
      check(bool, "has theorems", true, !List.is_empty(names));
      check(
        list(string),
        "every theorem is proven",
        List.map(~f=name => name ++ ": proven", names),
        List.map(
          ~f=name => name ++ ": " ++ status(pm, proof_of_named(name, elab)),
          names,
        ),
      );
    },
  );

let tests = (
  "AdventOfProof",
  Stdlib.Sys.readdir(resolve(folder))
  |> Array.to_list
  |> List.filter(~f=file => Filename.check_suffix(file, ".hz"))
  |> List.sort(~compare=String.compare)
  |> List.map(~f=file_is_proven),
);

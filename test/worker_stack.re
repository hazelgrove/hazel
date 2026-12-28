/* Send the same requests as the loop test to the actual worker bundle. */
open WorkerServer;
let run = requests => {
  let requests =
    requests
    |> List.map(~f=w => Active.encode_request(Evaluate(w)))
    |> Array.of_list
    |> Js.array;
  let replies: Js.t(Js.js_array(Active.response)) =
    Js.Unsafe.fun_call(
      Js.Unsafe.get(Js.Unsafe.global, "runWorker"),
      [|Js.Unsafe.inject(requests)|],
    );
  Js.to_array(replies)
  |> Array.to_list
  |> List.map(~f=Active.decode_response);
};
Test_WorkerProgram.check_long_result(
  run(Test_WorkerProgram.long_requests()),
);
Test_WorkerProgram.check_deep_context(request => run([request]));

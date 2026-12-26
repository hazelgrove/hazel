let tests: (string, list(Alcotest.test_case(unit)));
let long_requests: unit => list(WorkerProgram.posted);
let check_long_result: list(WorkerServer.ServerMessage.t) => unit;

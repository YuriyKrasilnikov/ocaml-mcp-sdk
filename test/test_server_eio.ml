let () =
  Alcotest.run "mcp-server-eio"
    (List.concat [
      Server_eio_tests.Happy.tests;
      Server_eio_tests.Negative.tests;
      Server_eio_tests.Boundary.tests;
      Server_eio_tests.Equivalence.tests;
      Server_eio_tests.Invariants.tests;
      Server_eio_tests.State.tests;
      Server_eio_tests.Combinatorial.tests;
      Server_eio_tests.Idempotency.tests;
      Server_eio_tests.Cancellation.tests;
      Server_eio_tests.Progress.tests;
      Server_eio_tests.Hooks.tests;
      Server_eio_tests.Stdio.tests;
      Server_eio_tests.Timeouts.tests;
      Server_eio_tests.Rate_limiting.tests;
      Server_eio_tests.Multi_session.tests;
    ])

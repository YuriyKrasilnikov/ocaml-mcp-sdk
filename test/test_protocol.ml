let () =
  Alcotest.run "mcp-protocol"
    (List.concat [
      Protocol_tests.Id.tests;
      Protocol_tests.Error.tests;
      Protocol_tests.Types.tests;
      Protocol_tests.Codec.tests;
    ])
